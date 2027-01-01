(ns jolt.time.zoned
  "ZonedDateTime, OffsetDateTime, OffsetTime, and Clock, plus the deferred
  atZone/atOffset on LocalDateTime and Instant. Each zoned value keeps an
  underlying LocalDateTime/LocalTime and delegates its date/time arithmetic to it:
  an offset type keeps its offset, a ZonedDateTime finds the zone's again."
  (:require [jolt.host :as host]
            [jolt.time.impl :as impl :refer [civil-from-days days-from-civil]]
            [jolt.time.util :as u]
            [jolt.time.enums :as e]
            [jolt.time.local :as l]
            [jolt.time.amount :as a]
            [jolt.time.instant :as inst]
            [jolt.time.temporal :as t]
            [jolt.time.parsed :as p]
            [jolt.time.zones :as z]))

(defn- statics! [names members] (doseq [n names] (__register-class-statics! n members)))
(def ^:private nps u/nanos-per-sec)
(def ^:private npd u/nanos-per-day)

;; Formatter-aware parse hooks registered by jolt.time.fmt when it loads, so
;; ZonedDateTime/OffsetDateTime/OffsetTime never need fmt to overwrite their
;; static tables across split providers.
(defonce ^:private fmt-parsers (atom {}))
(defn register-fmt-parser! [type-name f] (swap! fmt-parsers assoc type-name f))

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
(defn- refuse-cast! [cls o]
  (throw (if (nil? o)
           (jolt.host/throwable "java.lang.NullPointerException" "other")
           (jolt.host/throwable "java.lang.ClassCastException"
                                (str "class " (.getName (class o)) " cannot be cast to class " cls)))))
(defn- cast-to! [pred cls o]
  (if (and (impl/jt? o) (pred o)) o (refuse-cast! cls o)))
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

(defn- zone-parts "ZONE's id and standing offset, as [id offset]." [zone]
  (if (z/zid? zone) [(z/zid-id zone) (z/zid-off zone)] (z/resolve-zone zone)))
(defn- zone-value "The ZoneId ID at OFF: ZONE itself when that is what it is." [zone id off]
  (if (and (z/zid? zone) (= off (z/zid-off zone))) zone (z/zone-id id off)))
(defn- zoned-at
  "Epoch day ED and nano of day NOD, a local time, in ZONE. One the clocks skipped
  moves past the gap; one they went back over takes PREFERRED, an offset in seconds,
  when it is one of the two, else the earlier time's."
  [ed nod zone preferred]
  (let [[id off0] (zone-parts zone)
        info (z/zone-info-at-local id off0 (+ (* ed 86400) (quot nod nps)))]
    (case (:kind info)
      :normal (let [off (:offset info)] (zdt ed nod off (zone-value zone id off)))
      :overlap (let [off (if (= preferred (:new info)) (:new info) (:old info))]
                 (zdt ed nod off (zone-value zone id off)))
      (let [local (+ nod (* (- (:new info) (:old info)) nps))]
        (zdt (+ ed (u/floor-div local npd)) (u/floor-mod local npd) (:new info) (zone-value zone id (:new info)))))))
(defn zoned-of-ldt
  "LDT in ZONE, as zoned-at resolves it."
  ([ldt zone] (zoned-of-ldt ldt zone nil))
  ([ldt zone preferred] (zoned-at (l/ldt-epoch-day ldt) (l/ldt-nod ldt) zone preferred)))
(defn zoned-of-instant [nanos zone]
  (let [[id off0] (z/resolve-zone zone)
        off (z/zone-offset-at-instant id off0 (u/floor-div nanos nps))
        local (+ nanos (* off nps))]
    (zdt (u/floor-div local npd) (u/floor-mod local npd) off (z/zone-id id off))))

;; ZonedDateTime's arithmetic, as the JDK resolves it: a change to the local
;; fields (a day, a month, withHour) finds the new local time's offset, keeping
;; the one it had in an overlap; an amount of time moves the instant.
(defn- rewrap [x ldt] (zoned-of-ldt ldt (zdt-zid x) (zdt-off x)))
;; LocalDate's plusDays answers for a day past the last one there is
(defn- plus-days [x n]
  (let [ed (+ (zdt-ed x) n)
        ed (if (<= -365243219162 ed 365241780471) ed (l/ld-epoch-day (.plusDays (l/local-date (zdt-ed x)) n)))]
    (zoned-at ed (zdt-nod x) (zdt-zid x) (zdt-off x))))
(defn- plus-nanos [x nanos]
  (let [local (+ (zdt-nod x) nanos)
        ed (+ (zdt-ed x) (u/floor-div local npd)) nod (u/floor-mod local npd)
        zone (zdt-zid x) off (zdt-off x)
        new (z/zone-offset-at-instant (z/zid-id zone) (z/zid-off zone) (- (+ (* ed 86400) (quot nod nps)) off))]
    (if (= new off)
      (zdt ed nod off zone)
      (let [local (+ nod (* (- new off) nps))]
        (zdt (+ ed (u/floor-div local npd)) (u/floor-mod local npd) new (zone-value zone (z/zid-id zone) new))))))
(def ^:private time-units #{"NANOS" "MICROS" "MILLIS" "SECONDS" "MINUTES" "HOURS" "HALF_DAYS"})
(defn- unit-label [unit]
  (u/upper (cond (string? unit) unit
                 (= :jolt.time/iso-unit (impl/type-of unit)) (impl/field unit :name)
                 :else (e/cu-name unit))))
(defn- plus-unit [x n unit]
  (let [unit (unit-label unit)]
    (if (time-units unit)
      (plus-nanos x (* n (u/chrono-unit-nanos unit)))
      (rewrap x (t/plus-unit (zdt-ldt x) n unit)))))
(defn- at-overlap [x which]
  (let [ldt (zdt-ldt x) [id std] (z/resolve-zone (zdt-zid x))
        info (z/zone-info-at-local id std (+ (* (zdt-ed x) 86400) (quot (zdt-nod x) nps)))]
    (if (= :overlap (:kind info)) (zoned-of-ldt ldt (zdt-zid x) (which info)) x)))

(defn- zdt->string [x]
  (let [id (z/zid-id (zdt-zid x))
        suf (z/zo-id (zdt-off x))
        base (iso-datetime-offset-str (zdt-ed x) (zdt-nod x) suf)]
    (if (or (= id suf) (= id "Z") (z/fixed-offset-zone? id))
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

;; what isBefore, isAfter and isEqual compare with: a value of their own class
(defn- zdt-peer-nanos [o]
  (if (zdt? o) (zdt->nanos o) (refuse-cast! "java.time.chrono.ChronoZonedDateTime" o)))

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
    "plusDays" (fn [x n] (plus-days x (u/->long n)))
    "minusDays" (fn [x n] (plus-days x (- (u/->long n))))
    "plusWeeks" (fn [x n] (plus-days x (* 7 (u/->long n))))
    "plusMonths" (fn [x n] (rewrap x (t/plus-unit (zdt-ldt x) (u/->long n) "MONTHS")))
    "minusMonths" (fn [x n] (rewrap x (t/plus-unit (zdt-ldt x) (- (u/->long n)) "MONTHS")))
    "plusYears" (fn [x n] (rewrap x (t/plus-unit (zdt-ldt x) (u/->long n) "YEARS")))
    "minusYears" (fn [x n] (rewrap x (t/plus-unit (zdt-ldt x) (- (u/->long n)) "YEARS")))
    "plusHours" (fn [x n] (plus-nanos x (* (u/->long n) 3600 nps)))
    "minusHours" (fn [x n] (plus-nanos x (- (* (u/->long n) 3600 nps))))
    "plusMinutes" (fn [x n] (plus-nanos x (* (u/->long n) 60 nps)))
    "plusSeconds" (fn [x n] (plus-nanos x (* (u/->long n) nps)))
    "plusNanos" (fn [x n] (plus-nanos x (u/->long n)))
    "minusSeconds" (fn [x n] (plus-nanos x (- (* (u/->long n) nps))))
    "minusMinutes" (fn [x n] (plus-nanos x (- (* (u/->long n) 60 nps))))
    "minusNanos" (fn [x n] (plus-nanos x (- (u/->long n))))
    "withYear" (fn [x v] (rewrap x (t/with-field (zdt-ldt x) "YEAR" (u/->long v))))
    "withMonth" (fn [x v] (rewrap x (t/with-field (zdt-ldt x) "MONTH_OF_YEAR" (u/->long v))))
    "withDayOfMonth" (fn [x v] (rewrap x (t/with-field (zdt-ldt x) "DAY_OF_MONTH" (u/->long v))))
    "withHour" (fn [x v] (rewrap x (t/with-field (zdt-ldt x) "HOUR_OF_DAY" (u/->long v))))
    "withMinute" (fn [x v] (rewrap x (t/with-field (zdt-ldt x) "MINUTE_OF_HOUR" (u/->long v))))
    "withSecond" (fn [x v] (rewrap x (t/with-field (zdt-ldt x) "SECOND_OF_MINUTE" (u/->long v))))
    "withNano" (fn [x v] (rewrap x (t/with-field (zdt-ldt x) "NANO_OF_SECOND" (u/->long v))))
    "withZoneSameInstant" (fn [x zone] (zoned-of-instant (zdt->nanos x) zone))
    "withZoneSameLocal" (fn [x zone] (zoned-of-ldt (zdt-ldt x) zone))
    "withEarlierOffsetAtOverlap" (fn [x] (at-overlap x :old))
    "withLaterOffsetAtOverlap" (fn [x] (at-overlap x :new))
    "isBefore" (fn [x o] (< (zdt->nanos x) (zdt-peer-nanos o))) "isAfter" (fn [x o] (> (zdt->nanos x) (zdt-peer-nanos o)))
    "isEqual" (fn [x o] (= (zdt->nanos x) (zdt-peer-nanos o)))
    "compareTo" (fn [x o] (zdt-cmp x (cast-to! zdt? "java.time.chrono.ChronoZonedDateTime" o)))
    "equals" (fn [x o] (boolean (and (impl/jt? o) (zdt? o) (= (zdt->nanos x) (zdt->nanos o)) (= (z/zid-id (zdt-zid x)) (z/zid-id (zdt-zid o))))))
    "hashCode" (fn [x] (hash (zdt->nanos x))) "toString" zdt->string}))

;; --- what zone a `now` answers in ---------------------------------------------
;; The java.time value types live in core. Up to jolt 0.8.37 core's `now` split
;; epoch millis into fields with no offset applied, so LocalDate/now answered the
;; UTC date on every machine and ignored a zone or a Clock's. Later ones read them
;; as here (jolt#2548). These re-register core's for the older releases, the way
;; fmt.clj re-registers the formatter-aware LocalDate/parse over core's ISO-only
;; one, and can go once this library needs a later jolt.
(defn- own-kind?
  "Is c a Clock this library made? A program's own is a proxy of the class."
  [c] (= :jolt.time/clock (impl/type-of c)))
(defn- clock? [c] (or (own-kind? c) (instance? java.time.Clock c)))
(defn- zone? [z]
  (case (impl/type-of z) (:jolt.time/zone-id :jolt.time/zone-offset) true false))
(defn- zone-of-clock [c] (if (own-kind? c) (impl/field c :zone) (.getZone c)))

(defn- cast-clock
  "C, or the JDK's exception for what is no Clock; nil's names the parameter NM."
  [nm c]
  (cond (nil? c) (throw (NullPointerException. nm))
        (clock? c) c
        :else (refuse-cast! "java.time.Clock" c)))

(defn- now-arg
  "The argument of a `now`, a Clock or a ZoneId. nil is a NullPointerException, as
  from either JDK overload, and none takes anything else."
  [arg]
  (cond (nil? arg) (throw (NullPointerException. "zone"))
        (or (clock? arg) (zone? arg)) arg
        :else (throw (IllegalArgumentException. "No matching method now found taking 1 args"))))

(defn- now-zone
  "The zone a `now` answers in: a Clock's own, or the ZoneId passed directly."
  [arg]
  (if (clock? arg) (zone-of-clock arg) arg))

(defn- wall-nanos [] (* (System/currentTimeMillis) 1000000))
(defn- clock-nanos
  "The epoch nanos a Clock reads, or the wall clock's for a ZoneId, whose `now` is
  the wall clock in that zone."
  [c]
  (cond
    (own-kind? c)
    (case (impl/field c :kind)
      :fixed (impl/field c :nanos)
      :offset (+ (clock-nanos (impl/field c :base)) (impl/field c :nanos))
      :tick (let [nanos (clock-nanos (impl/field c :base))] (- nanos (u/floor-mod nanos (impl/field c :nanos))))
      (wall-nanos))
    (clock? c) (inst/inst-nanos (.instant c))
    :else (wall-nanos)))

(defn- now-local-nanos
  "[local-nanos offset-seconds] in the machine's zone, or for a Clock or ZoneId."
  ([]
   (let [nanos (wall-nanos)
         off (z/default-zone-offset-at-sec (u/floor-div nanos nps))]
     [(+ nanos (* off nps)) off]))
  ([arg]
   (let [nanos (clock-nanos arg)
         secs (u/floor-div nanos nps)
         zone (now-zone arg)
         off (if (= :jolt.time/zone-offset (impl/type-of zone))
               (z/zo-secs zone)
               (z/zone-offset-at-instant (z/zid-id zone) (z/zid-off zone) secs))]
     [(+ nanos (* off nps)) off])))
(defn- local-now
  "now-local-nanos' nanos for the arguments of a `now` of the local types."
  ([] (first (now-local-nanos)))
  ([arg] (first (now-local-nanos (now-arg arg)))))

(statics! ["ZonedDateTime" "java.time.ZonedDateTime"]
  {"of" (fn ([ldt zone] (zoned-of-ldt ldt zone))
            ([d tm zone] (zoned-of-ldt (l/local-dt (l/ld-epoch-day d) (l/lt-nano-of-day tm)) zone))
            ([y mo d h mi s nano zone] (zoned-of-ldt (java.time.LocalDateTime/of y mo d h mi s nano) zone)))
   "ofInstant" (fn ([i zone] (zoned-of-instant (inst/inst-nanos i) zone))
                   ([ldt _off zone] (zoned-of-ldt ldt zone)))
   "now" (fn ([] (zoned-of-instant (wall-nanos) (z/default-zone-id)))
             ([arg] (now-arg arg) (zoned-of-instant (clock-nanos arg) (now-zone arg))))
   "parse" (fn ([s] (if-let [fp (get @fmt-parsers "ZonedDateTime")] (fp s) (parse-zoned (str s))))
               ([s fmt] (if-let [fp (get @fmt-parsers "ZonedDateTime")] (fp s fmt) (parse-zoned (str s)))))})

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
(defn- odt-peer-nanos [o] (if (odt? o) (odt->nanos o) (refuse-cast! "java.time.OffsetDateTime" o)))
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

(defn- odt-equal? [a b]
  (and (= (odt-nod a) (odt-nod b)) (= (odt-ed a) (odt-ed b)) (= (odt-off a) (odt-off b))))

(impl/register-type! :jolt.time/offset-date-time
  {:eq odt-equal? :hash (fn [x] (hash (odt->nanos x))) :str odt->string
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
   "isBefore" (fn [x o] (< (odt->nanos x) (odt-peer-nanos o))) "isAfter" (fn [x o] (> (odt->nanos x) (odt-peer-nanos o)))
   "isEqual" (fn [x o] (= (odt->nanos x) (odt-peer-nanos o)))
   "compareTo" (fn [x o] (odt-cmp x (cast-to! odt? "java.time.OffsetDateTime" o)))
   "equals" (fn [x o] (boolean (and (impl/jt? o) (odt? o) (odt-equal? x o))))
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
  (case (impl/type-of arg)
    :jolt.time/zone-offset
    (odt-from-ms-off (System/currentTimeMillis) (z/zo-secs arg))

    :jolt.time/zone-id
    (let [ms (System/currentTimeMillis)
          secs (if (>= ms 0) (quot ms 1000) (u/floor-div ms 1000))
          off (z/zone-offset-at-instant (z/zid-id arg) (z/zid-off arg) secs)]
      (odt-from-ms-off ms off))

    (let [[local off] (now-local-nanos arg)]
      (odt (u/floor-div local npd) (u/floor-mod local npd) off))))

(statics! ["OffsetDateTime" "java.time.OffsetDateTime"]
  {"of" (fn ([ldt off] (offset-of-ldt ldt off))
            ([d tm off] (offset-of-ldt (l/local-dt (l/ld-epoch-day d) (l/lt-nano-of-day tm)) off))
            ([y mo d h mi s nano off] (offset-of-ldt (java.time.LocalDateTime/of y mo d h mi s nano) off)))
   "now" (fn ([] (now-default-odt))
             ([arg] (now-arg-odt (now-arg arg))))
   "ofInstant" (fn [i zone] (let [nanos (inst/inst-nanos i) [id off0] (z/resolve-zone zone)
                                  off (z/zone-offset-at-instant id off0 (u/floor-div nanos nps)) local (+ nanos (* off nps))]
                              (odt (u/floor-div local npd) (u/floor-mod local npd) off)))
   "MIN" (odt (days-from-civil -999999999 1 1) 0 (* 18 3600))
   "MAX" (odt (days-from-civil 999999999 12 31) (dec npd) (* -18 3600))
   "parse" (fn ([s] (if-let [fp (get @fmt-parsers "OffsetDateTime")] (fp s) (parse-offset-dt-iso s)))
               ([s fmt] (if-let [fp (get @fmt-parsers "OffsetDateTime")] (fp s fmt) (parse-offset-dt-iso s))))})

;; --- OffsetTime --------------------------------------------------------------
(defn ot [nod off] (impl/value :jolt.time/offset-time {:nod nod :off off}))
(defn- ot-nod [x] (impl/field x :nod)) (defn- ot-off [x] (impl/field x :off))
(defn- zo-secs* [off] (cond (and (impl/jt? off) (z/zo? off)) (z/zo-secs off)
                            (and (impl/jt? off) (z/zid? off)) (z/zid-off off) :else (z/parse-zone-offset off)))
(defn- ot? [x] (identical? :jolt.time/offset-time (impl/type-of x)))
(defn- ot->nanos [x] (- (ot-nod x) (* (ot-off x) nps)))
(defn- ot-cmp [a b]
  (let [c (compare (ot->nanos a) (ot->nanos b))]
    (if (zero? c) (compare (ot-nod a) (ot-nod b)) c)))
;; nanos from the OffsetTime O to X on the UTC line; another class is refused
(defn- ot-since [x o]
  (if (ot? o)
    (let [nanos (- (impl/field x :nod) (impl/field o :nod)) a (impl/field x :off) b (impl/field o :off)]
      (if (= a b) nanos (- nanos (* (- a b) nps))))
    (refuse-cast! "java.time.OffsetTime" o)))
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
   "isBefore" (fn [x o] (neg? (ot-since x o)))
   "isAfter" (fn [x o] (pos? (ot-since x o)))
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
            ([h m s nano off] (ot (l/lt-nano-of-day (java.time.LocalTime/of h m s nano)) (zo-secs* off))))
   "now" (fn ([] (.toOffsetTime (now-default-odt))) ([arg] (.toOffsetTime (now-arg-odt (now-arg arg)))))
   "parse" (fn ([s] (if-let [fp (get @fmt-parsers "OffsetTime")] (fp s) (parse-offset-time-iso s)))
               ([s fmt] (if-let [fp (get @fmt-parsers "OffsetTime")] (fp s fmt) (parse-offset-time-iso s))))
   "MIN" (ot 0 (* 18 3600))
   "MAX" (ot (dec npd) (* -18 3600))})

;; --- X/from: the TemporalAccessor query --------------------------------------
;; Re-register the core from statics with the zoned/offset types added, and
;; supply the zoned-type ones — the same layering the formatter-aware parse
;; uses (the last registration of a member wins).
(defn- from-dte!
  ([what x] (from-dte! what x nil))
  ([what x cause]
   (if (nil? x)
     (throw (jolt.host/throwable "java.lang.NullPointerException" "temporal"))
     (throw (jolt.host/throwable "java.time.DateTimeException"
                                 (str "Unable to obtain " what " from TemporalAccessor: "
                                      x " of type " (.getName (class x)))
                                 cause)))))
(defn- t-kind [x] (when (impl/jt? x) (impl/type-of x)))
(defn- ed-of [x]
  (case (t-kind x)
    :jolt.time/local-date (l/ld-epoch-day x)
    :jolt.time/local-date-time (l/ldt-epoch-day x)
    (:jolt.time/offset-date-time :jolt.time/zoned-date-time) (impl/field x :ed)
    :jolt.time/parsed (impl/field x :date)
    nil))
(defn- nod-of [x]
  (case (t-kind x)
    :jolt.time/local-time (l/lt-nano-of-day x)
    :jolt.time/local-date-time (l/ldt-nod x)
    (:jolt.time/offset-date-time :jolt.time/zoned-date-time :jolt.time/offset-time) (impl/field x :nod)
    :jolt.time/parsed (impl/field x :time)
    nil))
(defn- off-of [x]
  (case (t-kind x)
    (:jolt.time/offset-date-time :jolt.time/zoned-date-time :jolt.time/offset-time) (impl/field x :off)
    :jolt.time/zone-offset (z/zo-secs x)
    :jolt.time/parsed (p/parsed-offset x)
    nil))
(defn- zone-of [x]
  (case (t-kind x)
    :jolt.time/zoned-date-time (zdt-zid x)
    (:jolt.time/offset-date-time :jolt.time/offset-time) (z/zone-offset (impl/field x :off))
    (:jolt.time/zone-id :jolt.time/zone-offset) x
    :jolt.time/parsed (p/parsed-zone x)
    nil))
(defn- nanos-of [x] ; the instant, in nanos from the epoch
  (case (t-kind x)
    :jolt.time/instant (inst/inst-nanos x)
    :jolt.time/offset-date-time (odt->nanos x)
    :jolt.time/zoned-date-time (zdt->nanos x)
    :jolt.time/parsed (when-let [secs (p/parsed-field x "INSTANT_SECONDS")]
                        (+ (* secs nps) (or (p/parsed-field x "NANO_OF_SECOND") 0)))
    nil))
(defn- from!
  "Registers TYPE/from: the value itself when it is of KIND, else what READ makes
  of it, nil being the JDK's DateTimeException."
  [type kind read]
  (statics! [type (str "java.time." type)]
    {"from" (fn [x] (if (= kind (t-kind x)) x (or (read x) (from-dte! type x))))}))
(from! "LocalDate" :jolt.time/local-date #(some-> (ed-of %) l/local-date))
(from! "LocalTime" :jolt.time/local-time #(some-> (nod-of %) l/local-time))
(from! "LocalDateTime" :jolt.time/local-date-time
       #(let [ed (ed-of %) nod (nod-of %)] (when (and ed nod) (l/local-dt ed nod))))
(from! "OffsetDateTime" :jolt.time/offset-date-time
       #(let [ed (ed-of %) nod (nod-of %) off (off-of %)]
          (cond (not off) nil
                (and ed nod) (odt ed nod off)
                :else (some-> (nanos-of %) (zoned-of-instant (z/zone-offset off)) OffsetDateTime/from))))
(from! "OffsetTime" :jolt.time/offset-time
       #(let [nod (nod-of %) off (off-of %)] (when (and nod off) (ot nod off))))
(from! "ZonedDateTime" :jolt.time/zoned-date-time
       #(when-let [zone (zone-of %)]
          (let [nanos (nanos-of %) ed (ed-of %) nod (nod-of %)]
            (cond nanos (zoned-of-instant nanos zone)
                  (and ed nod) (zoned-of-ldt (l/local-dt ed nod) zone)
                  :else nil))))
(from! "Instant" :jolt.time/instant #(some-> (nanos-of %) inst/instant))
(from! "ZoneId" nil zone-of)
(from! "ZoneOffset" :jolt.time/zone-offset #(some-> (off-of %) z/zone-offset))

;; --- Clock -------------------------------------------------------------------
;; :ms is what core's clock-millis reads; a fixed clock also keeps its nanos.
(defn- clock [kind ms zone base extra]
  (impl/value :jolt.time/clock (merge {:kind kind :ms ms :zone zone :base base} extra)))
(defn- clock->string [c]
  (let [base (impl/field c :base) amount #(java.time.Duration/ofNanos (impl/field c :nanos))]
    (case (impl/field c :kind)
      :fixed (str "FixedClock[" (inst/instant (impl/field c :nanos)) "," (impl/field c :zone) "]")
      :offset (str "OffsetClock[" base "," (amount) "]")
      :tick (str "TickClock[" base "," (amount) "]")
      (str "SystemClock[" (impl/field c :zone) "]"))))
(defn- clock-key [c] (mapv #(impl/field c %) [:kind :nanos :zone :base]))
(impl/register-type! :jolt.time/clock
  {:eq (fn [a b] (= (clock-key a) (clock-key b))) :hash (fn [c] (hash (clock-key c))) :str clock->string :cmp nil
   :classes #{"java.time.Clock" "Clock" "java.time.InstantSource" "InstantSource"}})
(defn- clock-zone [x] (or (zone-of x) (z/zone-id-of x)))
(defn- with-clock-zone [c zone]
  (clock (impl/field c :kind) (impl/field c :ms) zone
         (when-let [base (impl/field c :base)]
           (if (own-kind? base) (with-clock-zone base zone) (.withZone base zone)))
         {:nanos (impl/field c :nanos)}))
(__register-class-methods! :jolt.time/clock
  {"instant" (fn [c] (inst/instant (clock-nanos c)))
   "millis" (fn [c] (u/floor-div (clock-nanos c) 1000000))
   "getZone" (fn [c] (impl/field c :zone))
   "withZone" (fn [c zone] (with-clock-zone c (clock-zone zone)))
   "equals" (fn [c o] (= c o)) "hashCode" (fn [c] (hash c)) "toString" clock->string})
(defn- system-clock [zone] (clock :system 0 zone nil nil))
(defn- derived-clock [kind clk dur]
  (let [nanos (a/dur-total-nanos dur)]
    (clock kind (u/floor-div nanos 1000000) (zone-of-clock clk) clk {:nanos nanos})))
(defn- tick-clock [clk dur]
  (cast-clock "baseClock" clk)
  (let [nanos (a/dur-total-nanos dur)]
    (cond (neg? nanos) (throw (jolt.host/throwable "java.lang.IllegalArgumentException" "Tick duration must not be negative"))
          (not (or (zero? (rem nanos 1000000)) (zero? (rem 1000000000 nanos))))
          (throw (jolt.host/throwable "java.lang.IllegalArgumentException" "Invalid tick duration"))
          (<= nanos 1) clk
          :else (derived-clock :tick clk dur))))
(statics! ["Clock" "java.time.Clock"]
  {"systemUTC" (fn [] (system-clock (z/zone-offset 0)))
   "systemDefaultZone" (fn [] (system-clock (z/zone-id-of (z/default-zone-id))))
   "system" (fn [zone] (system-clock (clock-zone zone)))
   "fixed" (fn [i zone] (let [nanos (inst/inst-nanos i)]
                          (clock :fixed (u/floor-div nanos 1000000) (clock-zone zone) nil {:nanos nanos})))
   "offset" (fn [clk dur] (cast-clock "baseClock" clk) (if (zero? (a/dur-total-nanos dur)) clk (derived-clock :offset clk dur)))
   "tick" tick-clock
   "tickMillis" (fn [zone] (tick-clock (system-clock (clock-zone zone)) (java.time.Duration/ofMillis 1)))
   "tickSeconds" (fn [zone] (tick-clock (system-clock (clock-zone zone)) (java.time.Duration/ofSeconds 1)))
   "tickMinutes" (fn [zone] (tick-clock (system-clock (clock-zone zone)) (java.time.Duration/ofMinutes 1)))})
(statics! ["Instant" "java.time.Instant"]
  {"now" (fn ([] (inst/instant (wall-nanos)))
             ([clk] (inst/instant (clock-nanos (cast-clock "clock" clk)))))})

;; --- zone-aware `now` for the core value types --------------------------------
(statics! ["LocalDate" "java.time.LocalDate"]
  {"now" (fn [& args] (l/local-date (u/floor-div (apply local-now args) npd)))})

(statics! ["LocalTime" "java.time.LocalTime"]
  {"now" (fn [& args] (l/local-time (u/floor-mod (apply local-now args) npd)))})

(statics! ["LocalDateTime" "java.time.LocalDateTime"]
  {"now" (fn [& args] (let [local (apply local-now args)]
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

;; --- the Temporal surface of ZonedDateTime, OffsetDateTime and OffsetTime ------
;; Each answers for its own fields (the offset, the instant) and hands the rest to
;; its LocalDateTime or LocalTime, whose core methods know the fields and units.
(defn- own-field [f] ; OFFSET_SECONDS or INSTANT_SECONDS, else nil
  (#{"OFFSET_SECONDS" "INSTANT_SECONDS"} (p/field-key f)))
(defn- unit? [x] (and (impl/jt? x) (#{:jolt.time/chrono-unit :jolt.time/iso-unit} (impl/type-of x))))
(defn- checked-offset [v] (z/zo-secs (z/checked-zone-offset-seconds (p/check "OFFSET_SECONDS" (u/->long v)))))

(defn- date-time-methods
  "The methods of a type made of an LDT, an offset OFF and an instant NANOS, with
  REWRAP putting a changed local date-time back, AT-NANOS another instant, AT-OFFSET
  another offset, ADJUST an adjuster's date-time and offset, PLUS an amount of a unit."
  [{:keys [ldt off nanos rewrap at-nanos at-offset adjust plus from]}]
  (let [get-long (fn [x f]
                   (case (own-field f)
                     "OFFSET_SECONDS" (off x)
                     "INSTANT_SECONDS" (u/floor-div (nanos x) nps)
                     (.getLong (ldt x) f)))
        plus-amount (fn [x amt sign]
                      (if (a/dur? amt)
                        (plus x (* sign (a/dur-total-nanos amt)) "NANOS")
                        (rewrap x (t/plus-period (ldt x) amt sign))))]
    {"isSupported" (fn [x a] (if (unit? a) (not= "FOREVER" (unit-label a)) (some? (p/field-key a))))
     "getLong" get-long
     "get" (fn [x f]
             (case (own-field f)
               "OFFSET_SECONDS" (off x)
               "INSTANT_SECONDS" (throw (jolt.host/throwable
                                          "java.time.temporal.UnsupportedTemporalTypeException"
                                          "Invalid field 'InstantSeconds' for get() method, use getLong() instead"))
               (.get (ldt x) f)))
     "range" (fn [x f] (if (own-field f) (.range f) (.range (ldt x) f)))
     "with" (fn ([x adj]
                 (let [ed (ed-of adj) nod (nod-of adj)]
                   (cond
                     (= :jolt.time/instant (t-kind adj)) (at-nanos x (inst/inst-nanos adj))
                     (= :jolt.time/zone-offset (t-kind adj)) (at-offset x (z/zo-secs adj))
                     (or ed nod) (adjust x (l/local-dt (or ed (l/ldt-epoch-day (ldt x))) (or nod (l/ldt-nod (ldt x))))
                                         (off-of adj))
                     :else (rewrap x (t/apply-adjuster (ldt x) adj)))))
                ([x f v]
                 (case (own-field f)
                   "OFFSET_SECONDS" (at-offset x (checked-offset v))
                   "INSTANT_SECONDS" (at-nanos x (+ (* (u/->long v) nps) (l/lt-nano (l/ldt-nod (ldt x)))))
                   (rewrap x (.with (ldt x) f v)))))
     "plus" (fn ([x amt] (plus-amount x amt 1)) ([x n unit] (plus x (u/->long n) unit)))
     "minus" (fn ([x amt] (plus-amount x amt -1)) ([x n unit] (plus x (- (u/->long n)) unit)))
     "plusWeeks" (fn [x n] (rewrap x (.plusWeeks (ldt x) n)))
     "minusWeeks" (fn [x n] (rewrap x (.minusWeeks (ldt x) n)))
     "truncatedTo" (fn [x unit] (rewrap x (.truncatedTo (ldt x) unit)))
     "until" (fn [x o unit]
               (let [label (unit-label unit) end (nanos (from o))]
                 (if (time-units label)
                   (quot (- end (nanos x)) (u/chrono-unit-nanos label))
                   (.until (ldt x) (ldt (at-nanos x end)) unit))))}))

(__register-class-methods! :jolt.time/zoned-date-time
  (date-time-methods
    {:ldt zdt-ldt :off zdt-off :nanos zdt->nanos :rewrap rewrap :plus plus-unit
     :from #(ZonedDateTime/from %)
     :at-nanos (fn [x nanos] (zoned-of-instant nanos (zdt-zid x)))
     ;; an offset the zone does not have here changes nothing
     :at-offset (fn [x off] (zoned-of-ldt (zdt-ldt x) (zdt-zid x) off))
     :adjust (fn [x ldt off] (zoned-of-ldt ldt (zdt-zid x) (or off (zdt-off x))))}))

(__register-class-methods! :jolt.time/offset-date-time
  (merge
    (date-time-methods
      {:ldt odt-ldt :off odt-off :nanos odt->nanos :rewrap orewrap :from #(OffsetDateTime/from %)
       :plus (fn [x n unit]
               (let [label (unit-label unit)]
                 (orewrap x (if (time-units label)
                              (l/ldt-plus-nanos (odt-ldt x) (* n (u/chrono-unit-nanos label)))
                              (.plus (odt-ldt x) n unit)))))
       :at-nanos (fn [x nanos] (let [local (+ nanos (* (odt-off x) nps))]
                                 (odt (u/floor-div local npd) (u/floor-mod local npd) (odt-off x))))
       :at-offset (fn [x off] (odt (odt-ed x) (odt-nod x) off))
       :adjust (fn [x ldt off] (odt (l/ldt-epoch-day ldt) (l/ldt-nod ldt) (or off (odt-off x))))})
    ;; the rest of LocalDateTime's own methods, at the same offset
    {"getMonth" (fn [x] (.getMonth (odt-ldt x))) "getDayOfWeek" (fn [x] (.getDayOfWeek (odt-ldt x)))
     "getDayOfYear" (fn [x] (l/ld-day-of-year (odt-ed x)))
     "getMinute" (fn [x] (l/lt-minute (odt-nod x))) "getSecond" (fn [x] (l/lt-second (odt-nod x)))
     "getNano" (fn [x] (l/lt-nano (odt-nod x)))
     "toOffsetTime" (fn [x] (ot (odt-nod x) (odt-off x)))
     "atZoneSimilarLocal" (fn [x zone] (zoned-of-ldt (odt-ldt x) zone (odt-off x)))
     "minusDays" (fn [x n] (orewrap x (.minusDays (odt-ldt x) n)))
     "plusMonths" (fn [x n] (orewrap x (.plusMonths (odt-ldt x) n)))
     "minusMonths" (fn [x n] (orewrap x (.minusMonths (odt-ldt x) n)))
     "plusYears" (fn [x n] (orewrap x (.plusYears (odt-ldt x) n)))
     "minusYears" (fn [x n] (orewrap x (.minusYears (odt-ldt x) n)))
     "minusHours" (fn [x n] (orewrap x (.minusHours (odt-ldt x) n)))
     "plusMinutes" (fn [x n] (orewrap x (.plusMinutes (odt-ldt x) n)))
     "minusMinutes" (fn [x n] (orewrap x (.minusMinutes (odt-ldt x) n)))
     "minusSeconds" (fn [x n] (orewrap x (.minusSeconds (odt-ldt x) n)))
     "plusNanos" (fn [x n] (orewrap x (.plusNanos (odt-ldt x) n)))
     "minusNanos" (fn [x n] (orewrap x (.minusNanos (odt-ldt x) n)))
     "withYear" (fn [x v] (orewrap x (.withYear (odt-ldt x) v)))
     "withMonth" (fn [x v] (orewrap x (.withMonth (odt-ldt x) v)))
     "withDayOfMonth" (fn [x v] (orewrap x (.withDayOfMonth (odt-ldt x) v)))
     "withDayOfYear" (fn [x v] (orewrap x (.withDayOfYear (odt-ldt x) v)))
     "withHour" (fn [x v] (orewrap x (.withHour (odt-ldt x) v)))
     "withMinute" (fn [x v] (orewrap x (.withMinute (odt-ldt x) v)))
     "withSecond" (fn [x v] (orewrap x (.withSecond (odt-ldt x) v)))
     "withNano" (fn [x v] (orewrap x (.withNano (odt-ldt x) v)))}))
(__register-class-methods! :jolt.time/zoned-date-time
  {"getDayOfYear" (fn [x] (l/ld-day-of-year (zdt-ed x)))
   "withDayOfYear" (fn [x v] (rewrap x (.withDayOfYear (zdt-ldt x) v)))
   "withFixedOffsetZone" (fn [x] (zdt (zdt-ed x) (zdt-nod x) (zdt-off x) (z/zone-offset (zdt-off x))))})

(defn- ot-time [x] (l/local-time (ot-nod x)))
(defn- ot-with [x t] (ot (l/lt-nano-of-day t) (ot-off x)))
(defn- ot-same-instant [x off] (ot (u/floor-mod (+ (ot-nod x) (* (- off (ot-off x)) nps)) npd) off))
(defn- offset-field? [f] (= "OFFSET_SECONDS" (p/field-key f)))
(__register-class-methods! :jolt.time/offset-time
  {"isSupported" (fn [x a] (or (offset-field? a) (.isSupported (ot-time x) a)))
   "get" (fn [x f] (if (offset-field? f) (ot-off x) (.get (ot-time x) f)))
   "getLong" (fn [x f] (if (offset-field? f) (ot-off x) (.getLong (ot-time x) f)))
   "range" (fn [x f] (if (offset-field? f) (.range f) (.range (ot-time x) f)))
   "with" (fn ([x adj] (case (t-kind adj)
                         :jolt.time/local-time (ot-with x adj)
                         :jolt.time/zone-offset (ot (ot-nod x) (z/zo-secs adj))
                         :jolt.time/offset-time adj
                         (.adjustInto adj x)))
              ([x f v] (if (offset-field? f) (ot (ot-nod x) (checked-offset v)) (ot-with x (.with (ot-time x) f v)))))
   "plus" (fn ([x amt] (ot-with x (.plus (ot-time x) amt))) ([x n unit] (ot-with x (.plus (ot-time x) n unit))))
   "minus" (fn ([x amt] (ot-with x (.minus (ot-time x) amt))) ([x n unit] (ot-with x (.minus (ot-time x) n unit))))
   "plusHours" (fn [x n] (ot-with x (.plusHours (ot-time x) n)))
   "minusHours" (fn [x n] (ot-with x (.minusHours (ot-time x) n)))
   "plusMinutes" (fn [x n] (ot-with x (.plusMinutes (ot-time x) n)))
   "minusMinutes" (fn [x n] (ot-with x (.minusMinutes (ot-time x) n)))
   "plusSeconds" (fn [x n] (ot-with x (.plusSeconds (ot-time x) n)))
   "minusSeconds" (fn [x n] (ot-with x (.minusSeconds (ot-time x) n)))
   "plusNanos" (fn [x n] (ot-with x (.plusNanos (ot-time x) n)))
   "minusNanos" (fn [x n] (ot-with x (.minusNanos (ot-time x) n)))
   "withHour" (fn [x v] (ot-with x (.withHour (ot-time x) v)))
   "withMinute" (fn [x v] (ot-with x (.withMinute (ot-time x) v)))
   "withSecond" (fn [x v] (ot-with x (.withSecond (ot-time x) v)))
   "withNano" (fn [x v] (ot-with x (.withNano (ot-time x) v)))
   "truncatedTo" (fn [x unit] (ot-with x (.truncatedTo (ot-time x) unit)))
   "withOffsetSameLocal" (fn [x off] (ot (ot-nod x) (z/zo-secs off)))
   "withOffsetSameInstant" (fn [x off] (ot-same-instant x (z/zo-secs off)))
   "atDate" (fn [x date] (odt (l/ld-epoch-day date) (ot-nod x) (ot-off x)))
   "isEqual" (fn [x o] (zero? (ot-since x o)))
   "until" (fn [x o unit]
             (let [label (unit-label unit) o (OffsetTime/from o)]
               (if (time-units label)
                 (quot (- (ot->nanos o) (ot->nanos x))
                       (u/chrono-unit-nanos label))
                 (.until (ot-time x) (ot-time o) unit))))})
