(ns jolt.time.zone-offset
  "ZoneOffset — fixed offset from UTC/Greenwich. Kept in its own minimal
  namespace so referencing java.time.ZoneOffset/UTC loads only core's value
  types and this file instead of the full timezone/formatting stack. jolt.time.zones
  re-exports every public helper here for backwards compatibility and adds
  ZoneOffset.getRules on demand."
  (:require [clojure.string :as str]
            [jolt.time.impl :as impl]
            [jolt.time.local :as l]
            [jolt.time.util :as u]))

(defn- statics! [names members] (doseq [n names] (__register-class-statics! n members)))

(defn zone-offset [secs] (impl/value :jolt.time/zone-offset {:secs secs}))
(defn zo-secs [z] (impl/field z :secs))
(defn zo? [z] (= :jolt.time/zone-offset (impl/type-of z)))

(defn- invalid-zone-offset! [message]
  (throw (jolt.host/throwable "java.time.DateTimeException" message)))

(defn- checked-zone-offset-components [hours minutes seconds]
  (let [h (u/->long hours)
        m (u/->long minutes)
        s (u/->long seconds)]
    (when-not (<= -18 h 18)
      (invalid-zone-offset!
       (str "Zone offset hours not in valid range: value " h
            " is not in the range -18 to 18")))
    (cond
      (and (pos? h) (or (neg? m) (neg? s)))
      (invalid-zone-offset!
       "Zone offset minutes and seconds must be positive because hours is positive")

      (and (neg? h) (or (pos? m) (pos? s)))
      (invalid-zone-offset!
       "Zone offset minutes and seconds must be negative because hours is negative")

      (or (and (pos? m) (neg? s))
          (and (neg? m) (pos? s)))
      (invalid-zone-offset!
       "Zone offset minutes and seconds must have the same sign"))
    (when-not (<= -59 m 59)
      (invalid-zone-offset!
       (str "Zone offset minutes not in valid range: value " m
            " is not in the range -59 to 59")))
    (when-not (<= -59 s 59)
      (invalid-zone-offset!
       (str "Zone offset seconds not in valid range: value " s
            " is not in the range -59 to 59")))
    (when (and (= 18 (abs h)) (or (not (zero? m)) (not (zero? s))))
      (invalid-zone-offset! "Zone offset not in valid range: -18:00 to +18:00"))
    (zone-offset (+ (* h 3600) (* m 60) s))))

(defn checked-zone-offset-seconds [seconds]
  (let [secs (u/->long seconds)]
    (when-not (<= (* -18 3600) secs (* 18 3600))
      (invalid-zone-offset! "Zone offset not in valid range: -18:00 to +18:00"))
    (zone-offset secs)))

(def ^:private digits2 (mapv (fn [n] (if (< n 10) (str "0" n) (str n))) (range 100)))
(def ^:private colon2 (mapv (fn [n] (str ":" (nth digits2 n))) (range 60)))

(defn- format-zo-id [secs]
  (if (zero? secs)
    "Z"
    (let [neg (neg? secs)
          a (if neg (- secs) secs)
          h (quot a 3600)
          r (- a (* h 3600))
          m (quot r 60)
          s (- r (* m 60))]
      (if (zero? s)
        (str (if neg "-" "+") (nth digits2 h) (nth colon2 m))
        (str (if neg "-" "+") (nth digits2 h) (nth colon2 m) (nth colon2 s))))))

(def ^:private quarter-hour-offsets
  (mapv (fn [q] (format-zo-id (* (- q 72) 900))) (range 145)))

(defn zo-id [secs]
  (if (zero? secs)
    "Z"
    (if (and (zero? (rem secs 900)) (<= -64800 secs) (<= secs 64800))
      (nth quarter-hour-offsets (+ 72 (quot secs 900)))
      (format-zo-id secs))))

(defn parse-zone-offset [s]
  (let [s (str s)]
    (if (contains? #{"Z" "z" "UTC" "GMT" "+00:00"} s) 0
      (let [sign (if (= \- (nth s 0)) -1 1)
            body (if (#{\+ \-} (nth s 0)) (subs s 1) s)
            parts (str/split body #":")]
        (if (and (= 1 (count parts)) (> (count (first parts)) 2))
          (let [b (first parts)]
            (* sign (+ (* (or (parse-long (subs b 0 2)) 0) 3600)
                       (* (if (>= (count b) 4) (or (parse-long (subs b 2 4)) 0) 0) 60)
                       (if (>= (count b) 6) (or (parse-long (subs b 4 6)) 0) 0))))
          (* sign (+ (* (or (parse-long (nth parts 0)) 0) 3600)
                     (* (if (> (count parts) 1) (or (parse-long (nth parts 1)) 0) 0) 60)
                     (if (> (count parts) 2) (or (parse-long (nth parts 2)) 0) 0))))))))

(impl/register-type! :jolt.time/zone-offset
  {:eq (fn [a b] (= (zo-secs a) (zo-secs b))) :hash zo-secs :str (fn [z] (zo-id (zo-secs z)))
   ;; ZoneOffset.compareTo orders by DESCENDING total seconds: +05:00 sorts
   ;; before +02:00, the way offsets are listed from the date line westward
   :cmp (fn [a b] (- (zo-secs b) (zo-secs a)))
   :classes #{"java.time.ZoneOffset" "ZoneOffset" "java.time.ZoneId" "ZoneId"
              "java.time.temporal.TemporalAccessor" "TemporalAccessor" "java.lang.Comparable" "Comparable"}})

(__register-class-methods! :jolt.time/zone-offset
  {"getId" (fn [z] (zo-id (zo-secs z))) "getTotalSeconds" zo-secs
   "normalized" (fn [z] z)
   "compareTo" (fn [z o]
                 (when-not (and (impl/jt? o) (zo? o))
                   (throw (jolt.host/throwable "java.lang.ClassCastException"
                                               (str "class " (.getName (class o)) " cannot be cast to class java.time.ZoneOffset"))))
                 (- (zo-secs o) (zo-secs z)))
   "equals" (fn [z o] (boolean (and (impl/jt? o) (zo? o) (= (zo-secs z) (zo-secs o)))))
   "hashCode" zo-secs "toString" (fn [z] (zo-id (zo-secs z)))})

;; ZoneOffset/of accepts only the JVM's offset ID forms — Z, +h, +hh, +hh:mm,
;; +hhmm, +hh:mm:ss, +hhmmss (and -) within ±18:00 — and throws DateTimeException
;; otherwise. parse-zone-offset stays lenient for internal callers; only the
;; static is strict ("UTC" reaching it used to answer 0 and malli's
;; (not (validate :time/zone-offset "UTC")) failed).
(defn bad-zone-id! [what s]
  (throw (jolt.host/throwable "java.time.DateTimeException" (str "Invalid ID for " what s))))

(defn zone-offset-of-strict [s0]
  (let [given (str s0)
        ;; +h is read as +0h, and reported so too
        s (if (= 2 (count given)) (str (nth given 0) "0" (nth given 1)) given)
        bad! (fn [why] (bad-zone-id! "ZoneOffset, " (str why ": " s)))
        colon (fn [i] (when-not (= \: (nth s i)) (bad! "colon not found when expected")))
        two (fn [i] (or (when (every? #(<= 48 (int (nth s %)) 57) [i (inc i)])
                          (parse-long (subs s i (+ i 2))))
                        (bad! "non numeric characters found")))]
    (if (= s "Z")
      (zone-offset 0)
      (let [[h m sec] (case (count s)
                        3 [(two 1) 0 0]
                        5 [(two 1) (two 3) 0]
                        6 [(two 1) (do (colon 3) (two 4)) 0]
                        7 [(two 1) (two 3) (two 5)]
                        9 [(two 1) (do (colon 3) (two 4)) (do (colon 6) (two 7))]
                        (bad! "invalid format"))
            sign (case (nth s 0) \+ 1 \- -1 (bad! "plus/minus not found when expected"))]
        (checked-zone-offset-components (* sign h) (* sign m) (* sign sec))))))

(statics! ["ZoneOffset" "java.time.ZoneOffset"]
  {"of" zone-offset-of-strict
   "ofTotalSeconds" checked-zone-offset-seconds
   "ofHours" (fn [h] (checked-zone-offset-components h 0 0))
   "ofHoursMinutes" (fn [h m] (checked-zone-offset-components h m 0))
   "ofHoursMinutesSeconds" checked-zone-offset-components
   "UTC" (zone-offset 0) "MIN" (zone-offset (* -18 3600)) "MAX" (zone-offset (* 18 3600))})

;; --- core's methods that take a zone -----------------------------------------
;; Core has these members and ignores the zone, so no call of one is a miss that a
;; :jolt/provides claim answers. Whoever has a zone to pass has loaded this
;; namespace, so they are replaced here (jolt.time.local first, or it would put
;; core's back). atZone and ofInstant are claimed: the call loads jolt.time.zoned,
;; which registers its own now.
(defn- zone-arg [z]
  (cond (and (impl/jt? z) (#{:jolt.time/zone-id :jolt.time/zone-offset} (impl/type-of z))) z
        (nil? z) (throw (NullPointerException. "zone"))
        :else (throw (jolt.host/throwable "java.lang.ClassCastException"
                                          (str "class " (.getName (class z)) " cannot be cast to class java.time.ZoneId")))))
(__register-class-methods! :jolt.time/local-date
  {"atStartOfDay" (fn ([d] (l/local-dt (l/ld-epoch-day d) 0))
                      ([d zone] (.atZone (l/local-dt (l/ld-epoch-day d) 0) (zone-arg zone))))})

(defn- now-in
  ([] (now-in (java.time.ZoneId/systemDefault)))
  ([zone] (java.time.LocalDateTime/ofInstant (java.time.Instant/now) (zone-arg zone))))
(statics! ["LocalDateTime" "java.time.LocalDateTime"] {"now" now-in})
(statics! ["LocalDate" "java.time.LocalDate"]
  {"now" (fn [& args] (.toLocalDate (apply now-in args)))})
(statics! ["LocalTime" "java.time.LocalTime"]
  {"now" (fn [& args] (.toLocalTime (apply now-in args)))})
