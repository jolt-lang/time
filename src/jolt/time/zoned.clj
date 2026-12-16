(ns jolt.time.zoned
  "ZonedDateTime, OffsetDateTime, OffsetTime, and Clock, plus the deferred
  atZone/atOffset on LocalDateTime and Instant. Each zoned value keeps an
  underlying LocalDateTime/LocalTime and delegates its date/time arithmetic to it,
  re-wrapping with the same offset/zone."
  (:require [jolt.host :as host]
            [jolt.time.impl :as impl :refer [civil-from-days days-from-civil]]
            [jolt.time.util :as u]
            [jolt.time.enums :as e]
            [jolt.time.local :as l]
            [jolt.time.amount :as a]
            [jolt.time.instant :as inst]
            [jolt.time.temporal :as t]
            [jolt.time.zones :as z]))

(defn- statics! [names members] (doseq [n names] (__register-class-statics! n members)))
(def ^:private nps u/nanos-per-sec)
(def ^:private npd u/nanos-per-day)

(defn- offset-suffix [secs] (z/zo-id secs))

;; Fast ISO-8601 formatting tables (avoids core util's apply/repeat pad helpers
;; and intermediate string allocations on toString hot paths).
(def ^:private digits2 (mapv (fn [n] (if (< n 10) (str "0" n) (str n))) (range 100)))
(def ^:private dash2   (mapv (fn [n] (str "-" (nth digits2 n))) (range 32)))
(def ^:private colon2  (mapv (fn [n] (str ":" (nth digits2 n))) (range 60)))
(def ^:private thour   (mapv (fn [n] (str "T" (nth digits2 n))) (range 24)))
(def ^:private dot1    (mapv (fn [n] (str "." n)) (range 10)))
(def ^:private years-1970-2099 (mapv str (range 1970 2100)))

(defn- format-iso-year [y]
  (if (and (>= y 1970) (< y 2100))
    (nth years-1970-2099 (- y 1970))
    (cond
      (and (>= y 0) (<= y 9999))
      (str (nth digits2 (quot y 100)) (nth digits2 (rem y 100)))
      (neg? y)
      (let [ay (- y)]
        (if (<= ay 9999)
          (str "-" (nth digits2 (quot ay 100)) (nth digits2 (rem ay 100)))
          (str "-" ay)))
      :else
      (str "+" y))))

(def ^:private last-iso-date (volatile! nil))

(defn- iso-date-str-fast [ed]
  (let [c @last-iso-date]
    (if (and c (= ed (nth c 0)))
      (nth c 1)
      (let [z2   (+ ed 719468)
            era  (quot (if (>= z2 0) z2 (- z2 146096)) 146097)
            doe  (- z2 (* era 146097))
            yoe  (quot (+ doe (- (quot doe 1460)) (quot doe 36524) (- (quot doe 146096))) 365)
            y0   (+ yoe (* era 400))
            doy  (- doe (+ (* 365 yoe) (quot yoe 4) (- (quot yoe 100))))
            mp   (quot (+ (* 5 doy) 2) 153)
            d    (+ (- doy (quot (+ (* 153 mp) 2) 5)) 1)
            mo   (+ mp (if (< mp 10) 3 -9))
            y    (if (<= mo 2) (inc y0) y0)
            s    (str (format-iso-year y) (nth dash2 mo) (nth dash2 d))]
        (vreset! last-iso-date [ed s])
        s))))

(defn- iso-datetime-offset-str [ed nod off-str]
  (let [dstr (iso-date-str-fast ed)
        sod  (quot nod 1000000000)
        nano (- nod (* sod 1000000000))
        h    (quot sod 3600)
        remh (- sod (* h 3600))
        mi   (quot remh 60)
        s    (- remh (* mi 60))]
    (cond
      (zero? nano)
      (if (zero? s)
        (str dstr (nth thour h) (nth colon2 mi) off-str)
        (str dstr (nth thour h) (nth colon2 mi) (nth colon2 s) off-str))

      (zero? (rem nano 1000000))
      (let [ms (quot nano 1000000)]
        (str dstr (nth thour h) (nth colon2 mi) (nth colon2 s)
             (nth dot1 (quot ms 100)) (nth digits2 (rem ms 100)) off-str))

      (zero? (rem nano 1000))
      (let [us (quot nano 1000)
            u1 (quot us 10000)
            r1 (- us (* u1 10000))]
        (str dstr (nth thour h) (nth colon2 mi) (nth colon2 s)
             "." (nth digits2 u1) (nth digits2 (quot r1 100)) (nth digits2 (rem r1 100)) off-str))

      :else
      (let [n1 (quot nano 100000000) r1 (- nano (* n1 100000000))
            n2 (quot r1 1000000)     r2 (- r1 (* n2 1000000))
            n3 (quot r2 10000)       r3 (- r2 (* n3 10000))
            n4 (quot r3 100)         n5 (- r3 (* n4 100))]
        (str dstr (nth thour h) (nth colon2 mi) (nth colon2 s)
             (nth dot1 n1) (nth digits2 n2) (nth digits2 n3) (nth digits2 n4) (nth digits2 n5) off-str)))))

;; the ZonedDateTime methods below call the OffsetDateTime constructor
;; (toOffsetDateTime), which the OffsetDateTime section defines further down.
;; Declare it so the reference resolves when the method map is compiled.
(declare odt)

;; --- compareTo ---------------------------------------------------------------
;; java.time's compareTo casts its argument, so a value of another type is a
;; ClassCastException, and it answers a field DIFFERENCE where it has one, not a
;; sign. Core's own types answer that way only in jolt releases after 0.8.22, so the order
;; of a LocalDateTime is computed here rather than asked of it.
(defn- cast-to! [pred cls o]
  (when-not (and (impl/jt? o) (pred o))
    (throw (jolt.host/throwable "java.lang.ClassCastException"
                                (str "class " (.getName (class o)) " cannot be cast to class " cls))))
  o)
(defn- first-nonzero [& cs] (or (some #(when-not (zero? %) %) cs) 0))
;; LocalDateTime.compareTo: the date's field differences, then LocalTime's
;; Integer.compare of each field (the nano of day orders the same way)
(defn- ldt-cmp [ea na eb nb]
  (let [[ya ma da] (civil-from-days ea) [yb mb db] (civil-from-days eb)]
    (first-nonzero (- ya yb) (- ma mb) (- da db) (compare na nb))))
;; Long.compare on the epoch seconds, then the nano-of-second difference
(defn- instant-cmp [na nb]
  (let [sa (u/floor-div na nps) sb (u/floor-div nb nps)]
    (if (= sa sb) (- (u/floor-mod na nps) (u/floor-mod nb nps)) (compare sa sb))))

;; --- ZonedDateTime -----------------------------------------------------------
(defn zdt [ed nod off zid] (impl/value :jolt.time/zoned-date-time {:ed ed :nod nod :off off :zid zid}))
(defn- zdt-ed [x] (impl/field x :ed))
(defn- zdt-nod [x] (impl/field x :nod))
(defn- zdt-off [x] (impl/field x :off))
(defn- zdt-zid [x] (impl/field x :zid))
(defn zdt? [x] (= :jolt.time/zoned-date-time (impl/type-of x)))
(defn- zdt-ldt [x] (l/local-dt (zdt-ed x) (zdt-nod x)))
(defn- zdt->nanos [x] (- (+ (* (zdt-ed x) npd) (zdt-nod x)) (* (zdt-off x) nps)))
(defn- zdt->ms [x] (u/floor-div (zdt->nanos x) 1000000))
(defn- rewrap [x ldt] (zdt (l/ldt-epoch-day ldt) (l/ldt-nod ldt) (zdt-off x) (zdt-zid x)))

(defn zoned-of-ldt [ldt zone]
  (let [[id off0] (z/resolve-zone zone)
        lsecs (+ (* (l/ldt-epoch-day ldt) 86400) (u/floor-div (l/ldt-nod ldt) nps))
        info (z/zone-info-at-local id off0 lsecs)]
    (case (:kind info)
      :gap (let [gap (:gap info)
                 adj (l/ldt-plus-nanos ldt (* gap nps))
                 off (:new info)]
             (zdt (l/ldt-epoch-day adj) (l/ldt-nod adj) off (z/zone-id id off)))
      :overlap (let [off (:old info)]
                 (zdt (l/ldt-epoch-day ldt) (l/ldt-nod ldt) off (z/zone-id id off)))
      (let [off (:offset info)]
        (zdt (l/ldt-epoch-day ldt) (l/ldt-nod ldt) off (z/zone-id id off))))))
(defn zoned-of-instant [nanos zone]
  (let [[id off0] (z/resolve-zone zone)
        off (z/zone-offset-at-instant id off0 (u/floor-div nanos nps))
        local (+ nanos (* off nps))]
    (zdt (u/floor-div local npd) (u/floor-mod local npd) off (z/zone-id id off))))

(defn- zdt->string [x]
  (let [id (z/zid-id (zdt-zid x))
        suf (z/zo-id (zdt-off x))
        base (iso-datetime-offset-str (zdt-ed x) (zdt-nod x) suf)]
    (if (or (= id suf)
            (and (pos? (count id))
                 (let [c (nth id 0)] (or (= c \+) (= c \-) (= c \Z)))))
      base
      (str base "[" id "]"))))

(declare parse-offset-dt-iso odt->nanos)
(defn parse-zoned [s]
  ;; ISO_ZONED_DATE_TIME: an ISO_OFFSET_DATE_TIME, then an optional [zone]. The
  ;; offset fixes the instant, which is read in the zone, or at the offset when
  ;; no zone is named. The zone must exist.
  (let [s (str s)
        bad! (fn [why] (throw (jolt.host/throwable "java.time.format.DateTimeParseException"
                                                   (str "Text '" s "' could not be parsed" why))))
        zb (.indexOf s "[")
        body (if (neg? zb) s (subs s 0 zb))
        zone (when-not (neg? zb)
               (when-not (= \] (nth s (dec (count s)))) (bad! ""))
               (let [id (subs s (inc zb) (dec (count s)))]
                 (try (z/zone-id-of-strict id)
                      (catch Throwable e (bad! (str ": " (ex-message e)))))))
        o (parse-offset-dt-iso body s)]
    (zoned-of-instant (odt->nanos o) (or zone (z/zo-id (impl/field o :off))))))

;; ChronoZonedDateTime.compareTo: the instant, then the local date-time, then
;; the zone id
(defn- zdt-cmp [a b]
  (first-nonzero (instant-cmp (zdt->nanos a) (zdt->nanos b))
                 (ldt-cmp (zdt-ed a) (zdt-nod a) (zdt-ed b) (zdt-nod b))
                 ;; String.compareTo: jolt 0.8.22's compare answers strings only by sign
                 (.compareTo ^String (z/zid-id (zdt-zid a)) (z/zid-id (zdt-zid b)))))

(impl/register-type! :jolt.time/zoned-date-time
  {:eq (fn [a b] (= [(zdt-ed a) (zdt-nod a) (zdt-off a) (z/zid-id (zdt-zid a))]
                    [(zdt-ed b) (zdt-nod b) (zdt-off b) (z/zid-id (zdt-zid b))]))
   :hash (fn [x] (hash (zdt->nanos x))) :str zdt->string
   :cmp zdt-cmp
   :classes #{"java.time.ZonedDateTime" "ZonedDateTime"
              "java.time.chrono.ChronoZonedDateTime" "ChronoZonedDateTime"
              "java.time.temporal.Temporal" "Temporal" "java.time.temporal.TemporalAccessor" "TemporalAccessor"
              "java.lang.Comparable" "Comparable"}})

(defn- other-nanos [o]
  (condp = (impl/type-of o)
    :jolt.time/zoned-date-time (zdt->nanos o)
    :jolt.time/offset-date-time (- (+ (* (impl/field o :ed) npd) (impl/field o :nod)) (* (impl/field o :off) nps))
    :jolt.time/instant (inst/inst-nanos o)
    (throw (ex-info "not a comparable instant" {:o o}))))

(__register-class-methods! :jolt.time/zoned-date-time
  (merge
   {"getYear" (fn [x] (first (civil-from-days (zdt-ed x)))) "getMonthValue" (fn [x] (second (civil-from-days (zdt-ed x))))
    "getMonth" (fn [x] (e/month (second (civil-from-days (zdt-ed x))))) "getDayOfMonth" (fn [x] (nth (civil-from-days (zdt-ed x)) 2))
    "getDayOfWeek" (fn [x] (e/dow (inc (u/floor-mod (+ (zdt-ed x) 3) 7))))
    "getHour" (fn [x] (t/get-field (zdt-ldt x) "HOUR_OF_DAY")) "getMinute" (fn [x] (t/get-field (zdt-ldt x) "MINUTE_OF_HOUR"))
    "getSecond" (fn [x] (t/get-field (zdt-ldt x) "SECOND_OF_MINUTE")) "getNano" (fn [x] (t/get-field (zdt-ldt x) "NANO_OF_SECOND"))
    "getOffset" (fn [x] (z/zone-offset (zdt-off x))) "getZone" (fn [x] (zdt-zid x))
    "toInstant" (fn [x & _] (inst/instant (zdt->nanos x)))
    "toLocalDate" (fn [x] (l/local-date (zdt-ed x))) "toLocalTime" (fn [x] (l/local-time (zdt-nod x)))
    "toLocalDateTime" (fn [x] (zdt-ldt x))
    "toOffsetDateTime" (fn [x] (odt (zdt-ed x) (zdt-nod x) (zdt-off x)))
    "toEpochSecond" (fn [x] (u/floor-div (zdt->ms x) 1000))
    "plusDays" (fn [x n] (rewrap x (l/local-dt (+ (zdt-ed x) (u/->long n)) (zdt-nod x))))
    "minusDays" (fn [x n] (rewrap x (l/local-dt (- (zdt-ed x) (u/->long n)) (zdt-nod x))))
    "plusWeeks" (fn [x n] (rewrap x (l/local-dt (+ (zdt-ed x) (* 7 (u/->long n))) (zdt-nod x))))
    "plusMonths" (fn [x n] (rewrap x (t/plus-unit (zdt-ldt x) (u/->long n) "MONTHS")))
    "minusMonths" (fn [x n] (rewrap x (t/plus-unit (zdt-ldt x) (- (u/->long n)) "MONTHS")))
    "plusYears" (fn [x n] (rewrap x (t/plus-unit (zdt-ldt x) (u/->long n) "YEARS")))
    "minusYears" (fn [x n] (rewrap x (t/plus-unit (zdt-ldt x) (- (u/->long n)) "YEARS")))
    "plusHours" (fn [x n] (rewrap x (l/ldt-plus-nanos (zdt-ldt x) (* (u/->long n) 3600 nps))))
    "minusHours" (fn [x n] (rewrap x (l/ldt-plus-nanos (zdt-ldt x) (- (* (u/->long n) 3600 nps)))))
    "plusMinutes" (fn [x n] (rewrap x (l/ldt-plus-nanos (zdt-ldt x) (* (u/->long n) 60 nps))))
    "plusSeconds" (fn [x n] (rewrap x (l/ldt-plus-nanos (zdt-ldt x) (* (u/->long n) nps))))
    "plusNanos" (fn [x n] (rewrap x (l/ldt-plus-nanos (zdt-ldt x) (u/->long n))))
    "minusSeconds" (fn [x n] (rewrap x (l/ldt-plus-nanos (zdt-ldt x) (- (* (u/->long n) nps)))))
    "minusMinutes" (fn [x n] (rewrap x (l/ldt-plus-nanos (zdt-ldt x) (- (* (u/->long n) 60 nps)))))
    "minusNanos" (fn [x n] (rewrap x (l/ldt-plus-nanos (zdt-ldt x) (- (u/->long n)))))
    "withYear" (fn [x v] (rewrap x (t/with-field (zdt-ldt x) "YEAR" (u/->long v))))
    "withMonth" (fn [x v] (rewrap x (t/with-field (zdt-ldt x) "MONTH_OF_YEAR" (u/->long v))))
    "withDayOfMonth" (fn [x v] (rewrap x (t/with-field (zdt-ldt x) "DAY_OF_MONTH" (u/->long v))))
    "withHour" (fn [x v] (rewrap x (t/with-field (zdt-ldt x) "HOUR_OF_DAY" (u/->long v))))
    "withMinute" (fn [x v] (rewrap x (t/with-field (zdt-ldt x) "MINUTE_OF_HOUR" (u/->long v))))
    "withSecond" (fn [x v] (rewrap x (t/with-field (zdt-ldt x) "SECOND_OF_MINUTE" (u/->long v))))
    "withNano" (fn [x v] (rewrap x (t/with-field (zdt-ldt x) "NANO_OF_SECOND" (u/->long v))))
    "truncatedTo" (fn [x unit] (rewrap x (l/local-dt (zdt-ed x) (let [d (or (u/chrono-unit-nanos (u/upper (e/cu-name unit))) 1)] (* (quot (zdt-nod x) d) d)))))
    "withZoneSameInstant" (fn [x zone] (zoned-of-instant (zdt->nanos x) zone))
    "withZoneSameLocal" (fn [x zone] (zoned-of-ldt (zdt-ldt x) zone))
    "plus" (fn ([x amt] (rewrap x (if (a/dur? amt) (l/ldt-plus-nanos (zdt-ldt x) (a/dur-total-nanos amt)) (t/plus-period (zdt-ldt x) amt 1))))
               ([x n unit] (rewrap x (t/plus-unit (zdt-ldt x) (u/->long n) (u/upper (e/cu-name unit))))))
    "minus" (fn ([x amt] (rewrap x (if (a/dur? amt) (l/ldt-plus-nanos (zdt-ldt x) (- (a/dur-total-nanos amt))) (t/plus-period (zdt-ldt x) amt -1))))
                ([x n unit] (rewrap x (t/plus-unit (zdt-ldt x) (- (u/->long n)) (u/upper (e/cu-name unit))))))
    "until" (fn [x o unit] (t/unit-between (u/upper (e/cu-name unit)) (zdt-ldt x) (zdt-ldt o)))
    "get" (fn [x f] (t/get-field (zdt-ldt x) (e/cf-name f))) "getLong" (fn [x f] (t/get-field (zdt-ldt x) (e/cf-name f)))
    "isBefore" (fn [x o] (< (zdt->nanos x) (other-nanos o))) "isAfter" (fn [x o] (> (zdt->nanos x) (other-nanos o)))
    "isEqual" (fn [x o] (= (zdt->nanos x) (other-nanos o)))
    "compareTo" (fn [x o] (zdt-cmp x (cast-to! zdt? "java.time.chrono.ChronoZonedDateTime" o)))
    "equals" (fn [x o] (boolean (and (impl/jt? o) (zdt? o) (= (zdt->nanos x) (zdt->nanos o)) (= (z/zid-id (zdt-zid x)) (z/zid-id (zdt-zid o))))))
    "hashCode" (fn [x] (hash (zdt->nanos x))) "toString" zdt->string}))

;; --- what zone a `now` answers in ---------------------------------------------
;; The java.time value types live in core, which has no zone layer, so core's
;; `now` reads epoch millis and splits them into fields with no offset applied.
;; That is right for core alone and wrong once this library is loaded: it made
;; LocalDate/now answer the UTC date on every machine, and ignore a zone even
;; when handed one — (LocalDate/now (ZoneId/of "Australia/Sydney")) came back a
;; day behind. ZonedDateTime/now was the only member of the family that honoured
;; a zone. These re-register the rest over core's, the way fmt.clj already
;; re-registers the formatter-aware LocalDate/parse over core's ISO-only one.
(defn- now-zone
  "The zone a `now` answers in: a Clock's own zone, a zone designator passed
  directly, or the machine's."
  [arg]
  (cond
    (and (impl/jt? arg) (= :jolt.time/clock (impl/type-of arg))) (impl/field arg :zone)
    (some? arg) arg
    :else (z/default-zone-id)))

(defn- now-local-nanos
  "[local-nanos offset-seconds] for a Clock / zone designator / nil. clock-millis
  honours a fixed, offset or tick Clock and falls back to the wall clock for
  anything else, so a bare ZoneId argument reads the wall clock in that zone."
  [arg]
  (if (nil? arg)
    (let [ms (System/currentTimeMillis)
          secs (if (>= ms 0) (quot ms 1000) (u/floor-div ms 1000))
          off (z/default-zone-offset-at-sec secs)]
      [(+ (* ms 1000000) (* off nps)) off])
    (let [ms (impl/clock-millis arg)
          secs (if (>= ms 0) (quot ms 1000) (u/floor-div ms 1000))
          zone (now-zone arg)
          off (case (impl/type-of zone)
                :jolt.time/zone-offset (z/zo-secs zone)
                :jolt.time/zone-id (z/zone-offset-at-instant (z/zid-id zone) (z/zid-off zone) secs)
                (let [[id off0] (z/resolve-zone zone)]
                  (z/zone-offset-at-instant id off0 secs)))]
      [(+ (* ms 1000000) (* off nps)) off])))

(statics! ["ZonedDateTime" "java.time.ZonedDateTime"]
  {"of" (fn ([ldt zone] (zoned-of-ldt ldt zone))
            ([d tm zone] (zoned-of-ldt (l/local-dt (l/ld-epoch-day d) (l/lt-nano-of-day tm)) zone))
            ([y mo d h mi s nano zone] (zoned-of-ldt (l/local-dt (days-from-civil (u/->long y) (u/->long mo) (u/->long d))
                                                                 (u/hmsn->nano (u/->long h) (u/->long mi) (u/->long s) (u/->long nano))) zone)))
   "ofInstant" (fn ([i zone] (zoned-of-instant (inst/inst-nanos i) zone))
                   ([ldt _off zone] (zoned-of-ldt ldt zone)))
   "now" (fn [& args] (let [clk (first args)]
                       (zoned-of-instant (* (impl/clock-millis clk) 1000000) (now-zone clk))))
   "parse" (fn [s & _] (parse-zoned (str s)))})

;; --- OffsetDateTime ----------------------------------------------------------
(defn odt [ed nod off]
  (let [t (host/tagged-table :jolt.time/offset-date-time)]
    (host/ref-put! t :jolt.time/type :jolt.time/offset-date-time)
    (host/ref-put! t :ed ed)
    (host/ref-put! t :nod nod)
    (host/ref-put! t :off off)
    t))
(defn- odt-ed [x] (host/ref-get x :ed))
(defn- odt-nod [x] (host/ref-get x :nod))
(defn- odt-off [x] (host/ref-get x :off))
(defn odt? [x] (= :jolt.time/offset-date-time (impl/type-of x)))

;; ISO_OFFSET_DATE_TIME single-pass scanner. The JDK rejects +hhmm because it
;; stops after +hh. Out of range fields throw here, since days-from-civil and
;; hmsn->nano do not validate ranges.
(defn- month-length [y m]
  (case (int m)
    2 (if (and (zero? (mod y 4)) (or (pos? (mod y 100)) (zero? (mod y 400)))) 29 28)
    (4 6 9 11) 30
    31))

(def ^:private pow10-table [1 10 100 1000 10000 100000 1000000 10000000 100000000 1000000000])

(defn- parse-2digits [s i]
  (let [d1 (- (int (nth s i)) 48)
        d2 (- (int (nth s (inc i))) 48)]
    (if (and (>= d1 0) (<= d1 9) (>= d2 0) (<= d2 9))
      (+ (* d1 10) d2)
      -1)))

(defn- odt-parse-fail! [text why]
  (throw (host/throwable "java.time.format.DateTimeParseException"
                         (str "Text '" text "' could not be parsed" why))))

(defn- parse-odt-finish [s text len y mo d h mi sec nano off-i]
  (when (>= off-i len) (odt-parse-fail! text ""))
  (let [oc (nth s off-i)
        off (cond
              (or (= oc \Z) (= oc \z))
              (if (= (inc off-i) len) 0 (odt-parse-fail! text ""))

              (or (= oc \+) (= oc \-))
              (let [sign (if (= oc \-) -1 1)
                    rlen (- len off-i)]
                (cond
                  (= rlen 6)
                  (let [oh (parse-2digits s (+ off-i 1))
                        om (if (= \: (nth s (+ off-i 3))) (parse-2digits s (+ off-i 4)) -1)]
                    (if (and (>= oh 0) (>= om 0) (<= om 59))
                      (* sign (+ (* oh 3600) (* om 60)))
                      (odt-parse-fail! text "")))

                  (= rlen 3)
                  (let [oh (parse-2digits s (+ off-i 1))]
                    (if (>= oh 0)
                      (* sign oh 3600)
                      (odt-parse-fail! text "")))

                  (= rlen 9)
                  (let [oh (parse-2digits s (+ off-i 1))
                        om (if (= \: (nth s (+ off-i 3))) (parse-2digits s (+ off-i 4)) -1)
                        os (if (= \: (nth s (+ off-i 6))) (parse-2digits s (+ off-i 7)) -1)]
                    (if (and (>= oh 0) (>= om 0) (<= om 59) (>= os 0) (<= os 59))
                      (* sign (+ (* oh 3600) (* om 60) os))
                      (odt-parse-fail! text "")))

                  :else (odt-parse-fail! text "")))

              :else (odt-parse-fail! text ""))]
    (when-not (and (<= 1 mo 12)
                   (<= 1 d (if (<= d 28) 28 (month-length y mo)))
                   (< h 24) (< mi 60) (< sec 60))
      (odt-parse-fail! text ": field value out of range"))
    (when (> (if (neg? off) (- off) off) 64800)
      (odt-parse-fail! text ": Zone offset not in valid range: -18:00 to +18:00"))
    (odt (days-from-civil y mo d)
         (+ (* (+ (* h 3600) (* mi 60) sec) 1000000000) nano)
         off)))

(defn- parse-odt-after-year [s text len y pos]
  (when (or (> (+ pos 13) len)
            (not= \- (nth s pos))
            (not= \- (nth s (+ pos 3)))
            (let [tc (nth s (+ pos 6))] (and (not= tc \T) (not= tc \t)))
            (not= \: (nth s (+ pos 9))))
    (odt-parse-fail! text ""))
  (let [mo (parse-2digits s (+ pos 1))
        d  (parse-2digits s (+ pos 4))
        h  (parse-2digits s (+ pos 7))
        mi (parse-2digits s (+ pos 10))]
    (when (or (neg? mo) (neg? d) (neg? h) (neg? mi))
      (odt-parse-fail! text ""))
    (let [i (+ pos 12)
          has-sec (= \: (nth s i))]
      (if has-sec
        (do
          (when (> (+ i 4) len) (odt-parse-fail! text ""))
          (let [sec (parse-2digits s (inc i))]
            (when (neg? sec) (odt-parse-fail! text ""))
            (let [j (+ i 3)]
              (if (= \. (nth s j))
                (loop [k (inc j) acc 0 nd 0]
                  (if (and (< k len) (< nd 9))
                    (let [dv (- (int (nth s k)) 48)]
                      (if (and (>= dv 0) (<= dv 9))
                        (recur (inc k) (+ (* acc 10) dv) (inc nd))
                        (parse-odt-finish s text len y mo d h mi sec (* acc (nth pow10-table (- 9 nd))) k)))
                    (parse-odt-finish s text len y mo d h mi sec (* acc (nth pow10-table (- 9 nd))) k)))
                (parse-odt-finish s text len y mo d h mi sec 0 j)))))
        (parse-odt-finish s text len y mo d h mi 0 0 i)))))

(defn parse-offset-dt-iso
  ([s] (parse-offset-dt-iso s s))
  ;; text is the whole input, for the message, when s is part of it
  ([s text]
   (let [s (if (string? s) s (str s))
         len (count s)]
     (when (< len 17) (odt-parse-fail! text ""))
     (let [c0 (nth s 0)
           d0 (- (int c0) 48)]
       (if (and (>= d0 0) (<= d0 9))
         ;; Common fast path: 4-digit unsigned year
         (let [d1 (- (int (nth s 1)) 48)
               d2 (- (int (nth s 2)) 48)
               d3 (- (int (nth s 3)) 48)]
           (if (and (>= d1 0) (<= d1 9)
                    (>= d2 0) (<= d2 9)
                    (>= d3 0) (<= d3 9))
             (parse-odt-after-year s text len (+ (* d0 1000) (* d1 100) (* d2 10) d3) 4)
             (odt-parse-fail! text "")))
         (if (or (= c0 \-) (= c0 \+))
           ;; Signed year: -\d{4,9} or +\d{5,9}
           (let [neg? (= c0 \-)]
             (loop [j 1 acc 0 nd 0]
               (if (and (< j len) (<= nd 9))
                 (let [dv (- (int (nth s j)) 48)]
                   (if (and (>= dv 0) (<= dv 9))
                     (recur (inc j) (+ (* acc 10) dv) (inc nd))
                     (if (and (<= nd 9) (if neg? (>= nd 4) (>= nd 5)))
                       (parse-odt-after-year s text len (if neg? (- acc) acc) j)
                       (odt-parse-fail! text ""))))
                 (odt-parse-fail! text ""))))
           (odt-parse-fail! text "")))))))

(defn- odt-ldt [x] (l/local-dt (odt-ed x) (odt-nod x)))
(defn- odt->nanos [x] (- (+ (* (odt-ed x) npd) (odt-nod x)) (* (odt-off x) nps)))
(defn- orewrap [x ldt] (odt (l/ldt-epoch-day ldt) (l/ldt-nod ldt) (odt-off x)))
(defn- offset-of-ldt [ldt off] (odt (l/ldt-epoch-day ldt) (l/ldt-nod ldt) (z/parse-zone-offset (if (impl/jt? off) (z/zo-id (z/zo-secs off)) off))))
(defn- odt->string [x] (iso-datetime-offset-str (odt-ed x) (odt-nod x) (z/zo-id (odt-off x))))

;; OffsetDateTime.compareTo: with one offset, the local date-time alone; else the
;; instant, with the local date-time breaking a tie
(defn- odt-cmp [a b]
  (let [local (ldt-cmp (odt-ed a) (odt-nod a) (odt-ed b) (odt-nod b))]
    (if (= (odt-off a) (odt-off b))
      local
      (first-nonzero (instant-cmp (odt->nanos a) (odt->nanos b)) local))))

(impl/register-type! :jolt.time/offset-date-time
  {:eq (fn [a b] (= (odt->nanos a) (odt->nanos b))) :hash (fn [x] (hash (odt->nanos x))) :str odt->string
   :cmp odt-cmp
   :classes #{"java.time.OffsetDateTime" "OffsetDateTime" "java.time.temporal.Temporal" "Temporal"
              "java.time.temporal.TemporalAccessor" "TemporalAccessor" "java.lang.Comparable" "Comparable"}})

(__register-class-methods! :jolt.time/offset-date-time
  {"getYear" (fn [x] (first (civil-from-days (odt-ed x)))) "getMonthValue" (fn [x] (second (civil-from-days (odt-ed x))))
   "getDayOfMonth" (fn [x] (nth (civil-from-days (odt-ed x)) 2)) "getHour" (fn [x] (t/get-field (odt-ldt x) "HOUR_OF_DAY"))
   "getOffset" (fn [x] (z/zone-offset (odt-off x)))
   "toInstant" (fn [x & _] (inst/instant (odt->nanos x)))
   "toLocalDate" (fn [x] (l/local-date (odt-ed x))) "toLocalTime" (fn [x] (l/local-time (odt-nod x)))
   "toLocalDateTime" (fn [x] (odt-ldt x))
   "toZonedDateTime" (fn [x] (zdt (odt-ed x) (odt-nod x) (odt-off x) (z/zone-id (z/zo-id (odt-off x)) (odt-off x))))
   "toEpochSecond" (fn [x] (u/floor-div (odt->nanos x) nps))
   "plusDays" (fn [x n] (orewrap x (l/local-dt (+ (odt-ed x) (u/->long n)) (odt-nod x))))
   "plusHours" (fn [x n] (orewrap x (l/ldt-plus-nanos (odt-ldt x) (* (u/->long n) 3600 nps))))
   "plusSeconds" (fn [x n] (orewrap x (l/ldt-plus-nanos (odt-ldt x) (* (u/->long n) nps))))
   "withOffsetSameInstant" (fn [x off] (let [secs (z/zo-secs off) local (+ (odt->nanos x) (* secs nps))]
                                         (odt (u/floor-div local npd) (u/floor-mod local npd) secs)))
   "withOffsetSameLocal" (fn [x off] (odt (odt-ed x) (odt-nod x) (z/zo-secs off)))
   "atZoneSameInstant" (fn [x zone] (zoned-of-instant (odt->nanos x) zone))
   "get" (fn [x f] (t/get-field (odt-ldt x) (e/cf-name f))) "getLong" (fn [x f] (t/get-field (odt-ldt x) (e/cf-name f)))
   "isBefore" (fn [x o] (< (odt->nanos x) (other-nanos o))) "isAfter" (fn [x o] (> (odt->nanos x) (other-nanos o)))
   "isEqual" (fn [x o] (= (odt->nanos x) (other-nanos o)))
   "compareTo" (fn [x o] (odt-cmp x (cast-to! odt? "java.time.OffsetDateTime" o)))
   "equals" (fn [x o] (boolean (and (impl/jt? o) (odt? o) (= (odt->nanos x) (odt->nanos o)))))
   "hashCode" (fn [x] (hash (odt->nanos x))) "toString" odt->string})

(defn- odt-from-ms-off [ms off]
  (let [secs (if (>= ms 0) (quot ms 1000) (u/floor-div ms 1000))
        rem-ms (- ms (* secs 1000))
        local-secs (+ secs off)
        ed (if (>= local-secs 0) (quot local-secs 86400) (u/floor-div local-secs 86400))
        sod (- local-secs (* ed 86400))]
    (odt ed (+ (* sod 1000000000) (* rem-ms 1000000)) off)))

(defn- now-default-odt []
  (let [ms (System/currentTimeMillis)
        secs (if (>= ms 0) (quot ms 1000) (u/floor-div ms 1000))
        rem-ms (- ms (* secs 1000))
        off (z/default-zone-offset-at-sec secs)
        local-secs (+ secs off)
        ed (if (>= local-secs 0) (quot local-secs 86400) (u/floor-div local-secs 86400))
        sod (- local-secs (* ed 86400))]
    (odt ed (+ (* sod 1000000000) (* rem-ms 1000000)) off)))

(defn- now-arg-odt [arg]
  (if (nil? arg)
    (now-default-odt)
    (case (impl/type-of arg)
      :jolt.time/zone-offset
      (odt-from-ms-off (System/currentTimeMillis) (z/zo-secs arg))

      :jolt.time/zone-id
      (let [ms (System/currentTimeMillis)
            secs (if (>= ms 0) (quot ms 1000) (u/floor-div ms 1000))
            off (z/zone-offset-at-instant (z/zid-id arg) (z/zid-off arg) secs)]
        (odt-from-ms-off ms off))

      (let [ms (impl/clock-millis arg)
            secs (if (>= ms 0) (quot ms 1000) (u/floor-div ms 1000))
            zone (now-zone arg)
            off (case (impl/type-of zone)
                  :jolt.time/zone-offset (z/zo-secs zone)
                  :jolt.time/zone-id (z/zone-offset-at-instant (z/zid-id zone) (z/zid-off zone) secs)
                  (let [[id off0] (z/resolve-zone zone)]
                    (z/zone-offset-at-instant id off0 secs)))]
        (odt-from-ms-off ms off)))))

(statics! ["OffsetDateTime" "java.time.OffsetDateTime"]
  {"of" (fn ([ldt off] (offset-of-ldt ldt off))
            ([d tm off] (offset-of-ldt (l/local-dt (l/ld-epoch-day d) (l/lt-nano-of-day tm)) off))
            ([y mo d h mi s nano off] (offset-of-ldt (l/local-dt (days-from-civil (u/->long y) (u/->long mo) (u/->long d)) (u/hmsn->nano (u/->long h) (u/->long mi) (u/->long s) (u/->long nano))) off)))
   "now" (fn ([] (now-default-odt))
             ([arg] (now-arg-odt arg)))
   "ofInstant" (fn [i zone] (let [nanos (inst/inst-nanos i) [id off0] (z/resolve-zone zone)
                                  off (z/zone-offset-at-instant id off0 (u/floor-div nanos nps)) local (+ nanos (* off nps))]
                              (odt (u/floor-div local npd) (u/floor-mod local npd) off)))
   "MIN" (odt (days-from-civil -999999999 1 1) 0 (* 18 3600))
   "MAX" (odt (days-from-civil 999999999 12 31) (dec npd) (* -18 3600))
   "parse" (fn ([s] (parse-offset-dt-iso s))
               ([s _] (parse-offset-dt-iso s)))})

;; --- OffsetTime --------------------------------------------------------------
(defn ot [nod off] (impl/value :jolt.time/offset-time {:nod nod :off off}))
(defn- ot-nod [x] (impl/field x :nod)) (defn- ot-off [x] (impl/field x :off))
(defn- zo-secs* [off] (cond (and (impl/jt? off) (z/zo? off)) (z/zo-secs off)
                            (and (impl/jt? off) (z/zid? off)) (z/zid-off off) :else (z/parse-zone-offset off)))
(defn- ot? [x] (= :jolt.time/offset-time (impl/type-of x)))
(defn- ot-cmp [a b]
  (let [c (compare (- (ot-nod a) (* (ot-off a) nps)) (- (ot-nod b) (* (ot-off b) nps)))]
    (if (zero? c) (compare (ot-nod a) (ot-nod b)) c)))
(impl/register-type! :jolt.time/offset-time
  {:eq (fn [a b] (and (= (ot-nod a) (ot-nod b)) (= (ot-off a) (ot-off b)))) :hash (fn [x] (ot-nod x))
   :str (fn [x] (str (u/iso-time-str (ot-nod x)) (offset-suffix (ot-off x))))
   ;; OffsetTime.compareTo: the UTC-equivalent instant first, local time as the
   ;; tie-break.
   :cmp ot-cmp
   :classes #{"java.time.OffsetTime" "OffsetTime" "java.time.temporal.Temporal" "Temporal" "java.lang.Comparable" "Comparable"}})
(__register-class-methods! :jolt.time/offset-time
  {"getHour" (fn [x] (l/lt-hour (ot-nod x))) "getMinute" (fn [x] (l/lt-minute (ot-nod x)))
   "getSecond" (fn [x] (l/lt-second (ot-nod x))) "getNano" (fn [x] (l/lt-nano (ot-nod x)))
   "getOffset" (fn [x] (z/zone-offset (ot-off x))) "toLocalTime" (fn [x] (l/local-time (ot-nod x)))
   "compareTo" (fn [x o] (ot-cmp x (cast-to! ot? "java.time.OffsetTime" o)))
   "isBefore" (fn [x o] (< (- (ot-nod x) (* (ot-off x) nps)) (- (ot-nod o) (* (ot-off o) nps))))
   "isAfter" (fn [x o] (> (- (ot-nod x) (* (ot-off x) nps)) (- (ot-nod o) (* (ot-off o) nps))))
   "equals" (fn [x o] (boolean (and (impl/jt? o) (= :jolt.time/offset-time (impl/type-of o))
                                    (= (ot-nod x) (ot-nod o)) (= (ot-off x) (ot-off o)))))
   "hashCode" (fn [x] (ot-nod x))
   "toString" (fn [x] (str (u/iso-time-str (ot-nod x)) (offset-suffix (ot-off x))))})
;; ISO parse: "HH:mm[:ss[.fff]]±offset" — the offset is REQUIRED, as on the JVM
;; (ISO_OFFSET_TIME); its absence throws DateTimeParseException.
(defn parse-offset-time-iso [s]
  (let [s (str s)
        op (some (fn [i] (when (#{\Z \z \+ \-} (nth s i)) i)) (range (count s)))]
    (when-not op
      (throw (jolt.host/throwable "java.time.format.DateTimeParseException"
                                  (str "Text '" s "' could not be parsed: no zone offset"))))
    (ot (u/parse-hms->nano (subs s 0 op)) (z/parse-zone-offset (subs s op)))))
(statics! ["OffsetTime" "java.time.OffsetTime"]
  {"of" (fn ([tm off] (ot (l/lt-nano-of-day tm) (zo-secs* off)))
            ([h m s nano off] (ot (u/hmsn->nano (u/->long h) (u/->long m) (u/->long s) (u/->long nano)) (zo-secs* off))))
   "parse" (fn [s & _] (parse-offset-time-iso s))
   "MIN" (ot 0 (* 18 3600))
   "MAX" (ot (dec npd) (* -18 3600))})

;; --- X/from: the TemporalAccessor query --------------------------------------
;; Re-register the core from statics with the zoned/offset types added, and
;; supply the zoned-type ones — the same layering the formatter-aware parse
;; uses (the last registration of a member wins).
(defn- from-dte! [what x]
  (throw (jolt.host/throwable "java.time.DateTimeException"
                              (str "Unable to obtain " what " from TemporalAccessor: " (pr-str x)))))
(defn- t-kind [x] (when (impl/jt? x) (impl/type-of x)))
(defn- ednod-of [x]          ; [epoch-day nano-of-day] when the date+time are there
  (condp = (t-kind x)
    :jolt.time/local-date-time [(l/ldt-epoch-day x) (l/ldt-nod x)]
    :jolt.time/offset-date-time [(odt-ed x) (odt-nod x)]
    :jolt.time/zoned-date-time [(zdt-ed x) (zdt-nod x)]
    nil))
(statics! ["LocalDate" "java.time.LocalDate"]
  {"from" (fn [x] (cond (= :jolt.time/local-date (t-kind x)) x
                        (ednod-of x) (l/local-date (first (ednod-of x)))
                        :else (from-dte! "LocalDate" x)))})
(statics! ["LocalTime" "java.time.LocalTime"]
  {"from" (fn [x] (cond (= :jolt.time/local-time (t-kind x)) x
                        (= :jolt.time/offset-time (t-kind x)) (l/local-time (ot-nod x))
                        (ednod-of x) (l/local-time (second (ednod-of x)))
                        :else (from-dte! "LocalTime" x)))})
(statics! ["LocalDateTime" "java.time.LocalDateTime"]
  {"from" (fn [x] (cond (= :jolt.time/local-date-time (t-kind x)) x
                        (ednod-of x) (let [[ed nod] (ednod-of x)] (l/local-dt ed nod))
                        :else (from-dte! "LocalDateTime" x)))})
(statics! ["OffsetDateTime" "java.time.OffsetDateTime"]
  {"from" (fn [x] (condp = (t-kind x)
                    :jolt.time/offset-date-time x
                    :jolt.time/zoned-date-time (odt (zdt-ed x) (zdt-nod x) (zdt-off x))
                    (from-dte! "OffsetDateTime" x)))})
(statics! ["OffsetTime" "java.time.OffsetTime"]
  {"from" (fn [x] (condp = (t-kind x)
                    :jolt.time/offset-time x
                    :jolt.time/offset-date-time (ot (odt-nod x) (odt-off x))
                    :jolt.time/zoned-date-time (ot (zdt-nod x) (zdt-off x))
                    (from-dte! "OffsetTime" x)))})
(statics! ["ZonedDateTime" "java.time.ZonedDateTime"]
  {"from" (fn [x] (condp = (t-kind x)
                    :jolt.time/zoned-date-time x
                    :jolt.time/offset-date-time (zdt (odt-ed x) (odt-nod x) (odt-off x)
                                                     (z/zone-id (z/zo-id (odt-off x)) (odt-off x)))
                    (from-dte! "ZonedDateTime" x)))})
(statics! ["Instant" "java.time.Instant"]
  {"from" (fn [x] (condp = (t-kind x)
                    :jolt.time/instant x
                    :jolt.time/offset-date-time (inst/instant (odt->nanos x))
                    :jolt.time/zoned-date-time (inst/instant (zdt->nanos x))
                    ;; anything else keeps the core arm's permissive behavior
                    ;; (an ldt reads as UTC), which tick relies on.
                    (inst/instant (a/temporal-nanos x))))})

;; --- Clock -------------------------------------------------------------------
(defn- clock [kind ms zone base] (impl/value :jolt.time/clock {:kind kind :ms ms :zone zone :base base}))
(defn- clk-millis [c]
  (case (impl/field c :kind)
    :fixed (impl/field c :ms)
    :offset (+ (clk-millis (impl/field c :base)) (impl/field c :ms))
    :tick (let [base (impl/field c :base) dm (impl/field c :ms) m (clk-millis base)] (if (pos? dm) (* (u/floor-div m dm) dm) m))
    (System/currentTimeMillis)))
(impl/register-type! :jolt.time/clock
  {:eq (fn [a b] (= (impl/field a :ms) (impl/field b :ms))) :hash (fn [_] 0) :str (fn [_] "Clock") :cmp nil
   :classes #{"java.time.Clock" "Clock"}})
(__register-class-methods! :jolt.time/clock
  {"instant" (fn [c] (inst/instant (* (clk-millis c) 1000000))) "millis" (fn [c] (clk-millis c))
   "getZone" (fn [c] (impl/field c :zone)) "toString" (fn [_] "Clock")})
(statics! ["Clock" "java.time.Clock"]
  {"systemUTC" (fn [] (clock :system 0 (z/zone-id "Z" 0) nil))
   "systemDefaultZone" (fn [] (clock :system 0 (z/zone-id-of (z/default-zone-id)) nil))
   "system" (fn [zone] (clock :system 0 (z/zone-id-of zone) nil))
   "fixed" (fn [i zone] (clock :fixed (u/floor-div (inst/inst-nanos i) 1000000) (z/zone-id-of zone) nil))
   "offset" (fn [clk dur] (clock :offset (u/floor-div (a/dur-total-nanos dur) 1000000) (impl/field clk :zone) clk))
   "tick" (fn [clk dur] (clock :tick (u/floor-div (a/dur-total-nanos dur) 1000000) (impl/field clk :zone) clk))})

;; --- zone-aware `now` for the core value types --------------------------------
(statics! ["LocalDate" "java.time.LocalDate"]
  {"now" (fn [& args] (l/local-date (u/floor-div (first (now-local-nanos (first args))) npd)))})

(statics! ["LocalTime" "java.time.LocalTime"]
  {"now" (fn [& args] (l/local-time (u/floor-mod (first (now-local-nanos (first args))) npd)))})

(statics! ["LocalDateTime" "java.time.LocalDateTime"]
  {"now" (fn [& args] (let [[local _] (now-local-nanos (first args))]
                        (l/local-dt (u/floor-div local npd) (u/floor-mod local npd))))})

;; --- LocalDateTime from an instant --------------------------------------------
;; Both read a zone or an offset, which core does not have, so core's
;; ofEpochSecond ignores its third argument and core has no ofInstant; these
;; replace the one and add the other (jolt-lang/jolt#1197). ofInstant is the
;; wall time atZone gives. ofEpochSecond's parameter is a ZoneOffset on the JVM,
;; so a ZoneId is a ClassCastException there too, and its nano is range-checked.
(defn- ldt-of-epoch-second [secs nano off]
  (when-not (z/zo? off)
    (throw (jolt.host/throwable "java.lang.ClassCastException"
                                (str "class " (.getName (class off))
                                     " cannot be cast to class java.time.ZoneOffset"))))
  (let [nano (u/->long nano)]
    (when-not (<= 0 nano 999999999)
      (throw (jolt.host/throwable "java.time.DateTimeException"
                                  (str "Invalid value for NanoOfSecond (valid values 0 - 999999999): " nano))))
    (let [local (+ (* (+ (u/->long secs) (z/zo-secs off)) nps) nano)]
      (l/local-dt (u/floor-div local npd) (u/floor-mod local npd)))))

(statics! ["LocalDateTime" "java.time.LocalDateTime"]
  {"ofInstant" (fn [i zone] (zdt-ldt (zoned-of-instant (inst/inst-nanos i) zone)))
   "ofEpochSecond" ldt-of-epoch-second})

;; LocalDate/ofInstant and LocalTime/ofInstant (JDK 9) are the date and the time
;; of the same wall time.
(statics! ["LocalDate" "java.time.LocalDate"]
  {"ofInstant" (fn [i zone] (l/local-date (zdt-ed (zoned-of-instant (inst/inst-nanos i) zone))))})
(statics! ["LocalTime" "java.time.LocalTime"]
  {"ofInstant" (fn [i zone] (l/local-time (zdt-nod (zoned-of-instant (inst/inst-nanos i) zone))))})

;; --- the deferred atZone / atOffset ------------------------------------------
(__register-class-methods! :jolt.time/local-date-time
  {"atZone" (fn [x zone] (zoned-of-ldt x zone))
   "atOffset" (fn [x off] (offset-of-ldt x off))})
(__register-class-methods! :jolt.time/instant
  {"atZone" (fn [x zone] (zoned-of-instant (inst/inst-nanos x) zone))
   "atOffset" (fn [x off] (let [secs (zo-secs* off) local (+ (inst/inst-nanos x) (* secs nps))]
                            (odt (u/floor-div local npd) (u/floor-mod local npd) secs)))})
(__register-class-methods! :jolt.time/local-date
  {"atStartOfDay" (fn [x & args] (if (and (seq args) (impl/jt? (first args)))
                                   (zoned-of-ldt (l/local-dt (l/ld-epoch-day x) 0) (first args))
                                   (l/local-dt (l/ld-epoch-day x) 0)))})

;; wire zoned/offset into Duration/between + the clock-aware statics
(a/register-nanos! :jolt.time/zoned-date-time zdt->nanos)
(a/register-nanos! :jolt.time/offset-date-time odt->nanos)

;; --- fill out the generic surface on ZonedDateTime / OffsetDateTime ----------
(defn- unit-nm [u] (u/upper (if (and (impl/jt? u) (= :jolt.time/chrono-unit (impl/type-of u))) (e/cu-name u) (str u))))
(defn- is-supported [ldt a]
  (cond (and (impl/jt? a) (= :jolt.time/chrono-unit (impl/type-of a))) (not= "FOREVER" (e/cu-name a))
        (and (impl/jt? a) (= :jolt.time/chrono-field (impl/type-of a))) true
        :else false))

(__register-class-methods! :jolt.time/zoned-date-time
  {"isSupported" (fn [x a] (is-supported (zdt-ldt x) a))
   "range" (fn [x f] (t/temporal-range (zdt-ldt x) (e/cf-name f)))
   "with" (fn ([x adj] (rewrap x (t/apply-adjuster (zdt-ldt x) adj)))
              ([x f v] (rewrap x (t/with-field (zdt-ldt x) (e/cf-name f) (u/->long v)))))})

(__register-class-methods! :jolt.time/offset-date-time
  {"getMonth" (fn [x] (e/month (second (civil-from-days (odt-ed x)))))
   "getDayOfWeek" (fn [x] (e/dow (inc (u/floor-mod (+ (odt-ed x) 3) 7))))
   "getMinute" (fn [x] (t/get-field (odt-ldt x) "MINUTE_OF_HOUR")) "getSecond" (fn [x] (t/get-field (odt-ldt x) "SECOND_OF_MINUTE"))
   "getNano" (fn [x] (t/get-field (odt-ldt x) "NANO_OF_SECOND"))
   "toOffsetTime" (fn [x] (ot (odt-nod x) (odt-off x)))
   "minusDays" (fn [x n] (orewrap x (l/local-dt (- (odt-ed x) (u/->long n)) (odt-nod x))))
   "plusMonths" (fn [x n] (orewrap x (t/plus-unit (odt-ldt x) (u/->long n) "MONTHS")))
   "minusMonths" (fn [x n] (orewrap x (t/plus-unit (odt-ldt x) (- (u/->long n)) "MONTHS")))
   "plusYears" (fn [x n] (orewrap x (t/plus-unit (odt-ldt x) (u/->long n) "YEARS")))
   "minusYears" (fn [x n] (orewrap x (t/plus-unit (odt-ldt x) (- (u/->long n)) "YEARS")))
   "minusHours" (fn [x n] (orewrap x (l/ldt-plus-nanos (odt-ldt x) (- (* (u/->long n) 3600 nps)))))
   "plusMinutes" (fn [x n] (orewrap x (l/ldt-plus-nanos (odt-ldt x) (* (u/->long n) 60 nps))))
   "minusMinutes" (fn [x n] (orewrap x (l/ldt-plus-nanos (odt-ldt x) (- (* (u/->long n) 60 nps)))))
   "minusSeconds" (fn [x n] (orewrap x (l/ldt-plus-nanos (odt-ldt x) (- (* (u/->long n) nps)))))
   "plusNanos" (fn [x n] (orewrap x (l/ldt-plus-nanos (odt-ldt x) (u/->long n))))
   "minusNanos" (fn [x n] (orewrap x (l/ldt-plus-nanos (odt-ldt x) (- (u/->long n)))))
   "withYear" (fn [x v] (orewrap x (t/with-field (odt-ldt x) "YEAR" (u/->long v))))
   "withMonth" (fn [x v] (orewrap x (t/with-field (odt-ldt x) "MONTH_OF_YEAR" (u/->long v))))
   "withDayOfMonth" (fn [x v] (orewrap x (t/with-field (odt-ldt x) "DAY_OF_MONTH" (u/->long v))))
   "withHour" (fn [x v] (orewrap x (t/with-field (odt-ldt x) "HOUR_OF_DAY" (u/->long v))))
   "withMinute" (fn [x v] (orewrap x (t/with-field (odt-ldt x) "MINUTE_OF_HOUR" (u/->long v))))
   "withSecond" (fn [x v] (orewrap x (t/with-field (odt-ldt x) "SECOND_OF_MINUTE" (u/->long v))))
   "withNano" (fn [x v] (orewrap x (t/with-field (odt-ldt x) "NANO_OF_SECOND" (u/->long v))))
   "truncatedTo" (fn [x unit] (orewrap x (l/local-dt (odt-ed x) (let [d (or (u/chrono-unit-nanos (unit-nm unit)) 1)] (* (quot (odt-nod x) d) d)))))
   "toEpochSecond" (fn [x] (u/floor-div (odt->nanos x) nps))
   "plus" (fn ([x amt] (orewrap x (if (a/dur? amt) (l/ldt-plus-nanos (odt-ldt x) (a/dur-total-nanos amt)) (t/plus-period (odt-ldt x) amt 1))))
              ([x n unit] (orewrap x (t/plus-unit (odt-ldt x) (u/->long n) (unit-nm unit)))))
   "minus" (fn ([x amt] (orewrap x (if (a/dur? amt) (l/ldt-plus-nanos (odt-ldt x) (- (a/dur-total-nanos amt))) (t/plus-period (odt-ldt x) amt -1))))
               ([x n unit] (orewrap x (t/plus-unit (odt-ldt x) (- (u/->long n)) (unit-nm unit)))))
   "until" (fn [x o unit] (t/unit-between (unit-nm unit) (odt-ldt x) (odt-ldt o)))
   "with" (fn ([x adj] (orewrap x (t/apply-adjuster (odt-ldt x) adj)))
              ([x f v] (orewrap x (t/with-field (odt-ldt x) (e/cf-name f) (u/->long v)))))
   "isSupported" (fn [x a] (is-supported (odt-ldt x) a))
   "range" (fn [x f] (t/temporal-range (odt-ldt x) (e/cf-name f)))
   "isEqual" (fn [x o] (= (odt->nanos x) (other-nanos o)))
   "hashCode" (fn [x] (hash (odt->nanos x)))})

;; ZDT/ODT support INSTANT_SECONDS + OFFSET_SECONDS (fields-test iterates all fields)
(let [zget (fn [x f] (case (e/cf-name f)
                       "INSTANT_SECONDS" (u/floor-div (zdt->nanos x) nps)
                       "OFFSET_SECONDS" (zdt-off x)
                       (t/get-field (zdt-ldt x) (e/cf-name f))))
      oget (fn [x f] (case (e/cf-name f)
                       "INSTANT_SECONDS" (u/floor-div (odt->nanos x) nps)
                       "OFFSET_SECONDS" (odt-off x)
                       (t/get-field (odt-ldt x) (e/cf-name f))))]
  (__register-class-methods! :jolt.time/zoned-date-time {"get" zget "getLong" zget})
  (__register-class-methods! :jolt.time/offset-date-time {"get" oget "getLong" oget}))

;; OffsetTime as a TemporalAccessor: OFFSET_SECONDS is its own, every other field
;; and unit answers as its LocalTime does (time-of-day fields and time units
;; supported, date ones not), which is how the JDK defines it.
(letfn [(offset-field? [f] (and (impl/jt? f) (= :jolt.time/chrono-field (impl/type-of f))
                                (= "OFFSET_SECONDS" (e/cf-name f))))
        (oget [x f] (if (offset-field? f) (ot-off x) (.getLong (l/local-time (ot-nod x)) f)))]
  (__register-class-methods! :jolt.time/offset-time
    {"isSupported" (fn [x a] (or (offset-field? a) (.isSupported (l/local-time (ot-nod x)) a)))
     "get" (fn [x f] (if (offset-field? f) (ot-off x) (.get (l/local-time (ot-nod x)) f)))
     "getLong" oget}))
