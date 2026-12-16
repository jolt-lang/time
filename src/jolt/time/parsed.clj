(ns jolt.time.parsed
  "What a DateTimeFormatter's parse answers: the fields read from the text,
  resolved into a date, a time, a zone and an instant as java.time.format.Parsed
  does it, for a ResolverStyle.

  A field is named by its ChronoField / IsoFields / JulianFields constant name,
  or, for a week field of a locale's week rules, by [kind first-day minimal-days]
  with kind :dow, :week-of-month, :week-of-year or :week-based-year."
  (:require [clojure.string :as str]
            [jolt.host :as host]
            [jolt.time.impl :as impl :refer [civil-from-days days-from-civil]]
            [jolt.time.util :as u]
            [jolt.time.enums :as e]
            [jolt.time.local :as l]
            [jolt.time.zones :as z]))

(def ^:private npd u/nanos-per-day)
(def ^:private nps u/nanos-per-sec)

(defn date-time-error! [msg] (throw (host/throwable "java.time.DateTimeException" msg)))

;; --- fields -------------------------------------------------------------------
(def ^:private week-field-names
  {:dow "DayOfWeek" :week-of-month "WeekOfMonth" :week-of-year "WeekOfWeekBasedYear"
   :week-based-year "WeekBasedYear"})
(defn field-label
  "The field's toString: DayOfMonth, AmPmOfDay, DayOfWeek[WeekFields[SUNDAY,1]]."
  [f]
  (if (string? f)
    (apply str (map (fn [p] (if (= p "AMPM") "AmPm" (str (subs p 0 1) (str/lower-case (subs p 1)))))
                    (str/split f #"_")))
    (let [[kind fd md] f]
      (str (week-field-names kind) "[WeekFields[" (nth u/day-names (dec fd)) "," md "]]"))))

(defn unsupported! [f]
  (throw (host/throwable "java.time.temporal.UnsupportedTemporalTypeException"
                         (str "Unsupported field: " (field-label f)))))

;; field -> [minimum smallest-maximum largest-maximum]
(def ^:private ranges
  {"NANO_OF_SECOND" [0 999999999 999999999] "NANO_OF_DAY" [0 (dec npd) (dec npd)]
   "MICRO_OF_SECOND" [0 999999 999999] "MICRO_OF_DAY" [0 86399999999 86399999999]
   "MILLI_OF_SECOND" [0 999 999] "MILLI_OF_DAY" [0 86399999 86399999]
   "SECOND_OF_MINUTE" [0 59 59] "SECOND_OF_DAY" [0 86399 86399]
   "MINUTE_OF_HOUR" [0 59 59] "MINUTE_OF_DAY" [0 1439 1439]
   "HOUR_OF_AMPM" [0 11 11] "CLOCK_HOUR_OF_AMPM" [1 12 12]
   "HOUR_OF_DAY" [0 23 23] "CLOCK_HOUR_OF_DAY" [1 24 24] "AMPM_OF_DAY" [0 1 1]
   "DAY_OF_WEEK" [1 7 7] "ALIGNED_DAY_OF_WEEK_IN_MONTH" [1 7 7] "ALIGNED_DAY_OF_WEEK_IN_YEAR" [1 7 7]
   "DAY_OF_MONTH" [1 28 31] "DAY_OF_YEAR" [1 365 366]
   "EPOCH_DAY" [-365243219162 365241780471 365241780471]
   "ALIGNED_WEEK_OF_MONTH" [1 4 5] "ALIGNED_WEEK_OF_YEAR" [1 53 53]
   "MONTH_OF_YEAR" [1 12 12] "PROLEPTIC_MONTH" [-11999999988 11999999999 11999999999]
   "YEAR_OF_ERA" [1 999999999 1000000000] "YEAR" [-999999999 999999999 999999999] "ERA" [0 1 1]
   "INSTANT_SECONDS" [Long/MIN_VALUE Long/MAX_VALUE Long/MAX_VALUE] "OFFSET_SECONDS" [-64800 64800 64800]
   "DAY_OF_QUARTER" [1 90 92] "QUARTER_OF_YEAR" [1 4 4]
   "WEEK_OF_WEEK_BASED_YEAR" [1 52 53] "WEEK_BASED_YEAR" [-999999999 999999999 999999999]
   "JULIAN_DAY" [-365240778574 365244221059 365244221059]
   "MODIFIED_JULIAN_DAY" [-365243178575 365241821058 365241821058]
   "RATA_DIE" [-365242499999 365242499634 365242499634]})
(def ^:private week-ranges
  {:dow [1 7 7] :week-of-month [0 4 6] :week-of-year [1 52 53]
   :week-based-year [-999999999 999999999 999999999]})
(defn field-range [f] (if (string? f) (get ranges f) (get week-ranges (nth f 0))))

(defn check [f v]
  (let [[lo hi-min hi] (field-range f)]
    (if (and (<= lo v) (<= v hi))
      v
      (date-time-error! (str "Invalid value for " (field-label f) " (valid values " lo " - "
                             (if (= hi-min hi) hi (str hi-min "/" hi)) "): " v)))))
(defn- check-unless-lenient [style f v] (if (= style :lenient) v (check f v)))

(def ^:private time-fields
  #{"NANO_OF_SECOND" "NANO_OF_DAY" "MICRO_OF_SECOND" "MICRO_OF_DAY" "MILLI_OF_SECOND" "MILLI_OF_DAY"
    "SECOND_OF_MINUTE" "SECOND_OF_DAY" "MINUTE_OF_HOUR" "MINUTE_OF_DAY" "HOUR_OF_AMPM"
    "CLOCK_HOUR_OF_AMPM" "HOUR_OF_DAY" "CLOCK_HOUR_OF_DAY" "AMPM_OF_DAY"})

;; --- week arithmetic (java.time.temporal.WeekFields) --------------------------
(defn- year-of [ed] (nth (civil-from-days ed) 0))
(defn- year-length [y] (if (u/leap? y) 366 365))
(defn- local-dow [fd ed] (inc (mod (- (l/ld-dow ed) fd) 7)))
(defn- week-offset [md day dow]
  (let [start (mod (- day dow) 7)] (if (> (inc start) md) (- 7 start) (- start))))
(defn- week-number [offset day] (quot (+ 7 offset (dec day)) 7))
(defn- week-of-month [fd md ed]
  (let [dom (nth (civil-from-days ed) 2)] (week-number (week-offset md dom (local-dow fd ed)) dom)))
(defn- year-and-week [fd md ed]
  (let [doy (l/ld-day-of-year ed) y (year-of ed)
        offset (week-offset md doy (local-dow fd ed))
        w (week-number offset doy)]
    (if (zero? w)
      [(dec y) (second (year-and-week fd md (- ed doy)))]
      (let [next-year (week-number offset (+ (year-length y) md))]
        (if (>= w next-year) [(inc y) (inc (- w next-year))] [y w])))))
(defn- date-of-week [fd md wby week dow]
  (let [jan1 (days-from-civil wby 1 1)
        offset (week-offset md 1 (local-dow fd jan1))
        next-year (week-number offset (+ (year-length wby) md))]
    (+ jan1 (- offset) (dec dow) (* 7 (dec (min week (dec next-year)))))))
(defn week-field
  "The week field's value on epoch day ED."
  [[kind fd md] ed]
  (case kind
    :dow (local-dow fd ed)
    :week-of-month (week-of-month fd md ed)
    :week-of-year (second (year-and-week fd md ed))
    :week-based-year (first (year-and-week fd md ed))))

;; --- fields of a date and of a time -------------------------------------------
(defn- day-of-quarter [ed]
  (let [[y m _] (civil-from-days ed)] (inc (- ed (days-from-civil y (inc (* 3 (quot (dec m) 3))) 1)))))
(defn date-field
  "Field F of epoch day ED, or nil for a field a date does not have."
  [f ed]
  (if-not (string? f)
    (week-field f ed)
    (case f
      "YEAR" (year-of ed)
      "MONTH_OF_YEAR" (nth (civil-from-days ed) 1)
      "DAY_OF_MONTH" (nth (civil-from-days ed) 2)
      "YEAR_OF_ERA" (let [y (year-of ed)] (if (pos? y) y (- 1 y)))
      "ERA" (if (pos? (year-of ed)) 1 0)
      "DAY_OF_WEEK" (l/ld-dow ed)
      "DAY_OF_YEAR" (l/ld-day-of-year ed)
      "EPOCH_DAY" ed
      "PROLEPTIC_MONTH" (let [[y m _] (civil-from-days ed)] (+ (* 12 y) (dec m)))
      "ALIGNED_WEEK_OF_MONTH" (inc (quot (dec (nth (civil-from-days ed) 2)) 7))
      "ALIGNED_DAY_OF_WEEK_IN_MONTH" (inc (mod (dec (nth (civil-from-days ed) 2)) 7))
      "ALIGNED_WEEK_OF_YEAR" (inc (quot (dec (l/ld-day-of-year ed)) 7))
      "ALIGNED_DAY_OF_WEEK_IN_YEAR" (inc (mod (dec (l/ld-day-of-year ed)) 7))
      "QUARTER_OF_YEAR" (inc (quot (dec (nth (civil-from-days ed) 1)) 3))
      "DAY_OF_QUARTER" (day-of-quarter ed)
      "WEEK_OF_WEEK_BASED_YEAR" (week-field [:week-of-year 1 4] ed)
      "WEEK_BASED_YEAR" (week-field [:week-based-year 1 4] ed)
      "JULIAN_DAY" (+ ed 2440588)
      "MODIFIED_JULIAN_DAY" (+ ed 40587)
      "RATA_DIE" (+ ed 719163)
      nil)))
(defn time-field
  "Field F of nano-of-day NOD, or nil for a field a time does not have."
  [f nod]
  (case f
    "HOUR_OF_DAY" (quot nod 3600000000000)
    "MINUTE_OF_HOUR" (rem (quot nod 60000000000) 60)
    "SECOND_OF_MINUTE" (rem (quot nod nps) 60)
    "NANO_OF_SECOND" (rem nod nps)
    "CLOCK_HOUR_OF_AMPM" (inc (mod (dec (quot nod 3600000000000)) 12))
    "CLOCK_HOUR_OF_DAY" (let [h (quot nod 3600000000000)] (if (zero? h) 24 h))
    "HOUR_OF_AMPM" (rem (quot nod 3600000000000) 12)
    "AMPM_OF_DAY" (quot nod 43200000000000)
    "MILLI_OF_SECOND" (quot (rem nod nps) 1000000)
    "MICRO_OF_SECOND" (quot (rem nod nps) 1000)
    "NANO_OF_DAY" nod
    "MICRO_OF_DAY" (quot nod 1000)
    "MILLI_OF_DAY" (quot nod 1000000)
    "SECOND_OF_DAY" (quot nod nps)
    "MINUTE_OF_DAY" (quot nod 60000000000)
    nil))

;; --- resolving ----------------------------------------------------------------
;; R is {:fields {field value} :zone :zone-name (0 when the text named the zone by
;; its standard name, 1 by its daylight one, 2 by its generic one) :period :date epoch-day :time nano-of-day
;; :days excess-days}; every step answers the next R.
(defn- fv [r f] (get (:fields r) f))
(defn- drop-fields [r & fs] (assoc r :fields (apply dissoc (:fields r) fs)))
(defn- conflict! [f old v more]
  (date-time-error! (str "Conflict found: " (field-label f) " " old " differs from " (field-label f) " " v more)))
(defn- derive-field
  "Sets F to V, derived from field SRC, unless F is already there and differs."
  [r src f v]
  (let [old (fv r f)]
    (when (and old (not= old v)) (conflict! f old v (str " while resolving  " (field-label src))))
    (assoc-in r [:fields f] v)))
(defn- add-field [r f v]
  (let [old (fv r f)]
    (when (and old (not= old v)) (conflict! f old v ""))
    (assoc-in r [:fields f] v)))
(defn- set-date [r ed]
  (let [old (:date r)]
    (when (and old (not= old ed))
      (date-time-error! (str "Conflict found: Fields resolved to two different dates: "
                             (l/iso-date-str old) " " (l/iso-date-str ed))))
    (assoc r :date ed)))
(defn- set-time [r nod days]
  (let [old (:time r) old-days (or (:days r) 0)]
    (when (and old (not= old nod))
      (date-time-error! (str "Conflict found: Fields resolved to different times: "
                             (u/iso-time-str old) " " (u/iso-time-str nod))))
    (when (and old (not (zero? old-days)) (not (zero? days)) (not= days old-days))
      (date-time-error! (str "Conflict found: Fields resolved to different excess periods: P"
                             old-days "D P" days "D")))
    (assoc r :time nod :days (if (zero? days) old-days days))))

(defn- resolve-hms [r style h mi s n]
  (if (= style :lenient)
    (let [total (+ (* (+ (* h 3600) (* mi 60) s) nps) n)]
      (set-time r (u/floor-mod total npd) (u/floor-div total npd)))
    (do (check "MINUTE_OF_HOUR" mi)
        (check "NANO_OF_SECOND" n)
        (if (and (= style :smart) (= h 24) (zero? mi) (zero? s) (zero? n))
          (set-time r 0 1)
          (do (check "HOUR_OF_DAY" h)
              (check "SECOND_OF_MINUTE" s)
              (set-time r (u/hmsn->nano h mi s n) 0))))))

(defn- instant-fields [r]
  (let [secs (fv r "INSTANT_SECONDS") off (fv r "OFFSET_SECONDS")]
    (if-not (and secs (or (:zone r) off))
      r
      (let [off (if-let [zone (:zone r)]
                  (let [[id std] (z/resolve-zone zone)] (z/zone-offset-at-instant id std secs))
                  off)
            local (+ secs off)]
        (-> (drop-fields r "INSTANT_SECONDS")
            (set-date (u/floor-div local 86400))
            (derive-field "INSTANT_SECONDS" "SECOND_OF_DAY" (u/floor-mod local 86400))
            (derive-field "INSTANT_SECONDS" "OFFSET_SECONDS" off))))))

(defn- proleptic-month [r style]
  (if-let [pm (fv r "PROLEPTIC_MONTH")]
    (do (check-unless-lenient style "PROLEPTIC_MONTH" pm)
        (-> (drop-fields r "PROLEPTIC_MONTH")
            (add-field "MONTH_OF_YEAR" (inc (u/floor-mod pm 12)))
            (add-field "YEAR" (u/floor-div pm 12))))
    r))

(defn- year-of-era [r style]
  (let [yoe (fv r "YEAR_OF_ERA") era (fv r "ERA") year (fv r "YEAR")]
    (cond
      (nil? yoe) (do (when era (check "ERA" era)) r)
      :else
      (let [_ (check-unless-lenient style "YEAR_OF_ERA" yoe)
            r (drop-fields r "YEAR_OF_ERA" "ERA")]
        (cond
          (= era 1) (add-field r "YEAR" yoe)
          (= era 0) (add-field r "YEAR" (- 1 yoe))
          era (date-time-error! (str "Invalid value for era: " era))
          ;; strictly, a year of an unnamed era names no year
          (and (= style :strict) (nil? year)) (assoc-in r [:fields "YEAR_OF_ERA"] yoe)
          :else (add-field r "YEAR" (if (or (nil? year) (pos? year)) yoe (- 1 yoe))))))))

(defn- plus-months [ed n] (l/ld-epoch-day (l/ld-plus-months (l/local-date ed) n)))
(defn- next-or-same [ed dow] (+ ed (mod (- dow (l/ld-dow ed)) 7)))
(defn- strict-month! [style ed m]
  (when (and (= style :strict) (not= m (nth (civil-from-days ed) 1)))
    (date-time-error! "Strict mode rejected resolved date as it is in a different month"))
  ed)
(defn- lenient-aligned [base months weeks dow]
  (next-or-same (+ (plus-months base months) (* 7 (+ weeks (u/floor-div (dec dow) 7))))
                (inc (u/floor-mod (dec dow) 7))))

(defn- ymd [style y m d]
  (if (= style :lenient)
    (+ (plus-months (days-from-civil y 1 1) (dec m)) (dec d))
    (let [m (check "MONTH_OF_YEAR" m) d (check "DAY_OF_MONTH" d)
          d (if (= style :smart) (min d (u/len-of-month y m)) d)]
      (u/check-date y m d)
      (days-from-civil y m d))))
(defn- year-day [style y doy]
  (when-not (= style :lenient)
    (check "DAY_OF_YEAR" doy)
    (when (and (= doy 366) (not (u/leap? y)))
      (date-time-error! (str "Invalid date 'DayOfYear 366' as '" y "' is not a leap year"))))
  (+ (days-from-civil y 1 1) (dec doy)))
(defn- month-week [style y m week-field week dow-field dow]
  (if (= style :lenient)
    (if (= dow-field "DAY_OF_WEEK")
      (lenient-aligned (days-from-civil y 1 1) (dec m) (dec week) dow)
      (+ (plus-months (days-from-civil y 1 1) (dec m)) (* 7 (dec week)) (dec dow)))
    (let [_ (do (check "MONTH_OF_YEAR" m) (check week-field week) (check dow-field dow))
          start (+ (days-from-civil y m 1) (* 7 (dec week)))]
      (strict-month! style (if (= dow-field "DAY_OF_WEEK") (next-or-same start dow) (+ start (dec dow))) m))))
(defn- year-week [style y week-field week dow-field dow]
  (if (= style :lenient)
    (if (= dow-field "DAY_OF_WEEK")
      (lenient-aligned (days-from-civil y 1 1) 0 (dec week) dow)
      (+ (days-from-civil y 1 1) (* 7 (dec week)) (dec dow)))
    (let [_ (do (check week-field week) (check dow-field dow))
          start (+ (days-from-civil y 1 1) (* 7 (dec week)))
          ed (if (= dow-field "DAY_OF_WEEK") (next-or-same start dow) (+ start (dec dow)))]
      (when (and (= style :strict) (not= y (year-of ed)))
        (date-time-error! "Strict mode rejected resolved date as it is in a different year"))
      ed)))

(defn- date-from
  "The date fields FS of R make through F (which takes the year, then their
  values), with them taken out; nil when one is missing."
  [r fs f]
  (when (every? #(fv r %) fs)
    (set-date (apply drop-fields r "YEAR" fs)
              (apply f (check "YEAR" (fv r "YEAR")) (map #(fv r %) fs)))))

(defn- iso-date [r style]
  (if-let [ed (fv r "EPOCH_DAY")]
    (set-date (drop-fields r "EPOCH_DAY") (check "EPOCH_DAY" ed))
    (let [r (-> r (proleptic-month style) (year-of-era style))
          mw (fn [dow] #(month-week style %1 %2 "ALIGNED_WEEK_OF_MONTH" %3 dow %4))
          yw (fn [dow] #(year-week style %1 "ALIGNED_WEEK_OF_YEAR" %2 dow %3))]
      (if-not (fv r "YEAR")
        r
        (or (date-from r ["MONTH_OF_YEAR" "DAY_OF_MONTH"] #(ymd style %1 %2 %3))
            (date-from r ["MONTH_OF_YEAR" "ALIGNED_WEEK_OF_MONTH" "ALIGNED_DAY_OF_WEEK_IN_MONTH"]
                       (mw "ALIGNED_DAY_OF_WEEK_IN_MONTH"))
            (date-from r ["MONTH_OF_YEAR" "ALIGNED_WEEK_OF_MONTH" "DAY_OF_WEEK"] (mw "DAY_OF_WEEK"))
            (date-from r ["DAY_OF_YEAR"] #(year-day style %1 %2))
            (date-from r ["ALIGNED_WEEK_OF_YEAR" "ALIGNED_DAY_OF_WEEK_IN_YEAR"] (yw "ALIGNED_DAY_OF_WEEK_IN_YEAR"))
            (date-from r ["ALIGNED_WEEK_OF_YEAR" "DAY_OF_WEEK"] (yw "DAY_OF_WEEK"))
            r)))))

(defn- rename-hour [r style from to wrap]
  (if-let [h (fv r from)]
    (do (when (or (= style :strict) (and (= style :smart) (not (zero? h)))) (check from h))
        (derive-field (drop-fields r from) from to (if (= h wrap) 0 h)))
    r))
(defn- split-field
  "Takes field F out of R and sets the fields PARTS derive from its value."
  [r style f & parts]
  (if-let [v (fv r f)]
    (do (check-unless-lenient style f v)
        (reduce (fn [r [to g]] (derive-field r f to (g v))) (drop-fields r f) (partition 2 parts)))
    r))
(defn- merge-second-parts [r style]
  (if-let [n (fv r "NANO_OF_SECOND")]
    (let [_ (check-unless-lenient style "NANO_OF_SECOND" n)
          part (fn [r f size]
                 (if-let [v (fv r f)]
                   (do (check-unless-lenient style f v)
                       (derive-field (drop-fields r f) f "NANO_OF_SECOND"
                                     (+ (* v size) (rem (fv r "NANO_OF_SECOND") size))))
                   r))]
      (-> r (part "MICRO_OF_SECOND" 1000) (part "MILLI_OF_SECOND" 1000000)))
    r))

;; a day period is [from to ...] in minutes of the day, TO exclusive, and wraps
;; past midnight when FROM is the larger
(defn- in-period? [[from to] m]
  (if (= from to) (= m from)
      (if (< from to) (and (<= from m) (< m to)) (or (<= from m) (< m to)))))
(defn- period-middle [[from to]]
  (if (<= from to) (quot (+ from to) 2) (rem (quot (+ from to 1440) 2) 1440)))
(defn- period-hour [r style]
  (let [h (fv r "HOUR_OF_AMPM") p (:period r)]
    (if-not (and h p)
      r
      (let [_ (check-unless-lenient style "HOUR_OF_AMPM" h)
            mi (or (fv r "MINUTE_OF_HOUR") 0)]
        (check-unless-lenient style "MINUTE_OF_HOUR" mi)
        (-> (drop-fields r "HOUR_OF_AMPM")
            (derive-field "HOUR_OF_AMPM" "HOUR_OF_DAY"
                          (if (in-period? p (+ (* 60 (+ (rem h 24) 12)) mi)) (+ h 12) h))
            (assoc :period nil))))))

(defn- iso-time [r style]
  (let [r (-> r
              (rename-hour style "CLOCK_HOUR_OF_DAY" "HOUR_OF_DAY" 24)
              (rename-hour style "CLOCK_HOUR_OF_AMPM" "HOUR_OF_AMPM" 12))
        ap (fv r "AMPM_OF_DAY") h (fv r "HOUR_OF_AMPM")
        r (if (and ap h)
            (do (check-unless-lenient style "AMPM_OF_DAY" ap)
                (check-unless-lenient style "HOUR_OF_AMPM" h)
                (derive-field (drop-fields r "AMPM_OF_DAY" "HOUR_OF_AMPM")
                              "AMPM_OF_DAY" "HOUR_OF_DAY" (+ (* 12 ap) h)))
            r)]
    (-> r
        (split-field style "NANO_OF_DAY" "HOUR_OF_DAY" #(quot % 3600000000000)
                     "MINUTE_OF_HOUR" #(rem (quot % 60000000000) 60)
                     "SECOND_OF_MINUTE" #(rem (quot % nps) 60) "NANO_OF_SECOND" #(rem % nps))
        (split-field style "MICRO_OF_DAY" "SECOND_OF_DAY" #(quot % 1000000) "MICRO_OF_SECOND" #(rem % 1000000))
        (split-field style "MILLI_OF_DAY" "SECOND_OF_DAY" #(quot % 1000) "MILLI_OF_SECOND" #(rem % 1000))
        (split-field style "SECOND_OF_DAY" "HOUR_OF_DAY" #(quot % 3600) "MINUTE_OF_HOUR" #(rem (quot % 60) 60)
                     "SECOND_OF_MINUTE" #(rem % 60))
        (split-field style "MINUTE_OF_DAY" "HOUR_OF_DAY" #(quot % 60) "MINUTE_OF_HOUR" #(rem % 60))
        (merge-second-parts style)
        (period-hour style))))

;; --- the fields that are not ChronoFields -------------------------------------
(defn- julian [r style f offset]
  (if-let [v (fv r f)]
    (set-date (drop-fields r f) (- (check-unless-lenient style f v) offset))
    r))
(defn- quarter-day [r style]
  (let [y (fv r "YEAR") q (fv r "QUARTER_OF_YEAR") d (fv r "DAY_OF_QUARTER")]
    (if-not (and y q d)
      r
      (let [_ (check "YEAR" y)
            q (check-unless-lenient style "QUARTER_OF_YEAR" q)
            start (plus-months (days-from-civil y 1 1) (* 3 (dec q)))]
        (when (and (not= style :lenient) (or (< d 1) (> d 90)))
          (if (= style :strict)
            (let [len (- (plus-months start 3) start)]
              (u/check-field "DayOfQuarter" 1 len d))
            (check "DAY_OF_QUARTER" d)))
        (set-date (drop-fields r "YEAR" "QUARTER_OF_YEAR" "DAY_OF_QUARTER") (+ start (dec d)))))))
(defn- week-date [r style wby-field week-field fd md dow-of]
  (let [y (fv r wby-field) w (fv r week-field) dow (fv r "DAY_OF_WEEK")]
    (if-not (and y w dow)
      r
      (let [_ (check wby-field y)
            ed (if (= style :lenient)
                 (+ (date-of-week fd md y 1 (dow-of dow)) (* 7 (dec w)))
                 (let [_ (do (check "DAY_OF_WEEK" dow) (check week-field w))
                       ed (date-of-week fd md y w (dow-of dow))]
                   (when (and (= style :strict) (not= y (first (year-and-week fd md ed))))
                     (date-time-error! (str "Strict mode rejected resolved date as it is in a different "
                                            "week-based-year")))
                   ed))]
        (set-date (drop-fields r wby-field week-field "DAY_OF_WEEK") ed)))))
(defn- month-week-date [r style f fd md]
  (let [y (fv r "YEAR") m (fv r "MONTH_OF_YEAR") w (fv r f) dow (fv r "DAY_OF_WEEK")]
    (if-not (and y m w dow)
      r
      (let [_ (check "YEAR" y)
            lenient? (= style :lenient)
            start (if lenient?
                    (plus-months (days-from-civil y 1 1) (dec m))
                    (days-from-civil y (check "MONTH_OF_YEAR" m) 1))
            w (check-unless-lenient style f w)
            ldow (inc (mod (- (check "DAY_OF_WEEK" dow) fd) 7))
            ed (+ start (* 7 (- w (week-of-month fd md start))) (- ldow (local-dow fd start)))]
        (set-date (drop-fields r "YEAR" "MONTH_OF_YEAR" f "DAY_OF_WEEK")
                  (if lenient? ed (strict-month! style ed m)))))))
(defn- locale-week [r style]
  (if-let [[_ fd md] (some (fn [[f _]] (when-not (string? f) f)) (:fields r))]
    (let [dow-field [:dow fd md]
          r (if-let [d (fv r dow-field)]
              (derive-field (drop-fields r dow-field) dow-field "DAY_OF_WEEK"
                            (inc (mod (+ (dec fd) (dec (check dow-field d))) 7)))
              r)]
      (-> r
          (month-week-date style [:week-of-month fd md] fd md)
          (week-date style [:week-based-year fd md] [:week-of-year fd md] fd md #(inc (mod (- % fd) 7)))))
    r))
(defn- other-fields [r style]
  (if (empty? (:fields r))
    r
    (-> r
        (locale-week style)
        (week-date style "WEEK_BASED_YEAR" "WEEK_OF_WEEK_BASED_YEAR" 1 4 identity)
        (quarter-day style)
        (julian style "JULIAN_DAY" 2440588)
        (julian style "MODIFIED_JULIAN_DAY" 40587)
        (julian style "RATA_DIE" 719163))))

;; --- finishing ----------------------------------------------------------------
(defn- second-parts->nano [r]
  (let [ms (fv r "MILLI_OF_SECOND") us (fv r "MICRO_OF_SECOND")]
    (cond
      (and ms us) (let [c (+ (* ms 1000) (rem us 1000))]
                    (-> (derive-field r "MILLI_OF_SECOND" "MICRO_OF_SECOND" c)
                        (drop-fields "MILLI_OF_SECOND" "MICRO_OF_SECOND")
                        (assoc-in [:fields "NANO_OF_SECOND"] (* c 1000))))
      ms (-> (drop-fields r "MILLI_OF_SECOND") (assoc-in [:fields "NANO_OF_SECOND"] (* ms 1000000)))
      us (-> (drop-fields r "MICRO_OF_SECOND") (assoc-in [:fields "NANO_OF_SECOND"] (* us 1000)))
      :else r)))
(defn- middle-of-half-day [r style]
  (cond
    (or (= style :strict) (some #(fv r %) ["HOUR_OF_DAY" "MINUTE_OF_HOUR" "SECOND_OF_MINUTE" "NANO_OF_SECOND"]))
    r
    (:period r) (let [m (period-middle (:period r))]
                  (resolve-hms (assoc r :period nil) style (quot m 60) (rem m 60) 0 0))
    (fv r "AMPM_OF_DAY") (let [ap (check-unless-lenient style "AMPM_OF_DAY" (fv r "AMPM_OF_DAY"))]
                           (resolve-hms (drop-fields r "AMPM_OF_DAY") style (+ (* 12 ap) 6) 0 0 0))
    :else r))
(defn- partial-time [r style]
  (let [h (fv r "HOUR_OF_DAY") mi (fv r "MINUTE_OF_HOUR") s (fv r "SECOND_OF_MINUTE") n (fv r "NANO_OF_SECOND")]
    ;; a missing field defaults to zero unless a smaller one is there
    (if (or (nil? h) (and (nil? mi) (or s n)) (and mi (nil? s) n))
      r
      (resolve-hms (drop-fields r "HOUR_OF_DAY" "MINUTE_OF_HOUR" "SECOND_OF_MINUTE" "NANO_OF_SECOND")
                   style h (or mi 0) (or s 0) (or n 0)))))
(defn- lenient-time [r style]
  (let [r (if (:time r) r (-> r second-parts->nano (middle-of-half-day style) (partial-time style)))]
    (when-not (= style :lenient)
      (doseq [[f v] (:fields r) :when (time-fields f)] (check f v)))
    r))

(defn- cross-check [r]
  (let [{:keys [date time period]} r
        against (fn [r get-field shown]
                  (reduce (fn [r [f v]]
                            (let [x (get-field f)]
                              (cond (nil? x) r
                                    (= x v) (drop-fields r f)
                                    :else (date-time-error!
                                            (str "Conflict found: Field " (field-label f) " " x " differs from "
                                                 (field-label f) " " v " derived from " shown)))))
                          r (:fields r)))]
    (when (and time period (not (in-period? period (quot time 60000000000))))
      (let [hm (fn [m] (str (u/pad2 (quot m 60)) ":" (u/pad2 (rem m 60))))]
        (date-time-error! (str "Conflict found: Resolved time " (u/iso-time-str time) " conflicts with DayPeriod("
                               (hm (nth period 0))
                               (if (= (nth period 0) (nth period 1)) "" (str "-" (hm (nth period 1)))) ")"))))
    (cond-> r
      (and date (seq (:fields r))) (against #(date-field % date) (l/iso-date-str date))
      (and time (seq (:fields r))) (against #(when (string? %) (time-field % time)) (u/iso-time-str time)))))

(defn- excess-days [r]
  (if (and (:date r) (:time r) (not (zero? (or (:days r) 0))))
    (assoc r :date (+ (:date r) (:days r)) :days 0)
    r))
(defn- fractions [r]
  (if (and (nil? (:time r))
           (some #(fv r %) ["INSTANT_SECONDS" "SECOND_OF_DAY" "SECOND_OF_MINUTE"]))
    (let [n (or (fv r "NANO_OF_SECOND") 0)]
      (update r :fields assoc "NANO_OF_SECOND" n "MICRO_OF_SECOND" (quot n 1000) "MILLI_OF_SECOND" (quot n 1000000)))
    r))
(defn- check-offset [secs] (z/zo-secs (z/checked-zone-offset-seconds secs)))
(defn- zone-offset-of
  "ZONE's offset at a local time; in an overlap the one a standard or daylight
  name in the text picks, else the earlier time's."
  [zone zone-name local]
  (let [[id std] (z/resolve-zone zone) info (z/zone-info-at-local id std local)]
    (cond (not= :overlap (:kind info)) (z/zone-offset-at-local id std local)
          (= zone-name 0) (:new info)
          :else (:old info))))
(defn- instant [r]
  (let [{:keys [date time zone]} r off (fv r "OFFSET_SECONDS")]
    (if-not (and date time (or off zone) (not (fv r "INSTANT_SECONDS")))
      r
      (let [local (+ (* date 86400) (quot time nps))
            off (if off (check-offset off) (zone-offset-of zone (:zone-name r) local))]
        (assoc-in r [:fields "INSTANT_SECONDS"] (- local off))))))

(defn parsed-value [r]
  (impl/value :jolt.time/parsed
              {:fields (:fields r) :zone (:zone r) :zone-name (:zone-name r) :date (:date r) :time (:time r) :days (or (:days r) 0)}))

(defn simple-date
  "The epoch day YEAR, MONTH and DAY name when all three are there and in range."
  [y m d]
  (when (and y m d (<= -999999999 y 999999999) (<= 1 m 12) (<= 1 d 31) (or (<= d 28) (<= d (u/len-of-month y m))))
    (days-from-civil y m d)))
(defn simple-time
  "The nano of day the time fields name, from the hour down with none skipped, all in range."
  [h mi s n]
  (when (and h (<= 0 h 23)
             (if mi (<= 0 mi 59) (not (or s n)))
             (if s (<= 0 s 59) (not n))
             (or (nil? n) (<= 0 n 999999999)))
    (u/hmsn->nano h (or mi 0) (or s 0) (or n 0))))
(defn plain
  "The usual parse resolved straight away: a year, month and day, a time from its
  hour down, or both, with or without an offset and a day of the week that agrees,
  when all of it is in range. Answers (K epoch-day nano-of-day offset), or nil for
  anything that takes the resolver, every error included."
  [r style k]
  (let [fs (:fields r) f #(get fs %)]
    (when-not (or (:period r) (= style :lenient))
      (let [yoe (when (= style :smart) (f "YEAR_OF_ERA"))
            y (if yoe (when (pos? yoe) yoe) (f "YEAR"))
            m (f "MONTH_OF_YEAR") d (f "DAY_OF_MONTH")
            h (f "HOUR_OF_DAY") mi (f "MINUTE_OF_HOUR") s (f "SECOND_OF_MINUTE") n (f "NANO_OF_SECOND")
            off (f "OFFSET_SECONDS") dow (f "DAY_OF_WEEK")
            date (simple-date y m d) time (simple-time h mi s n)
            used (+ (if date 3 0) (if dow 1 0) (if off 1 0)
                    (if time (+ 1 (if mi 1 0) (if s 1 0) (if n 1 0)) 0))]
        (when (and (or date time) (= used (count fs))
                   (or (nil? off) (<= -64800 off 64800))
                   (or (nil? dow) (and date (= dow (l/ld-dow date)))))
          (k date time off))))))

(defn- resolve-all [r style]
  (-> r
      instant-fields
      (iso-date style)
      (iso-time style)
      (other-fields style)
      (lenient-time style)
      cross-check
      excess-days
      fractions
      instant
      parsed-value))
(defn resolve-fields
  "The resolved TemporalAccessor of R (fields, zone, day period) under STYLE, one
  of :strict, :smart and :lenient; KEEP, a set of fields or nil, the only ones
  resolved."
  [r style keep]
  (let [r (if keep (update r :fields select-keys keep) r)]
    (or (plain r style
               (fn [date time off]
                 (parsed-value (instant (assoc r :date date :time time
                                               :fields (if off {"OFFSET_SECONDS" off} {}))))))
        (resolve-all r style))))

;; --- java.time.format.Parsed --------------------------------------------------
(defn parsed? [x] (= :jolt.time/parsed (impl/type-of x)))
(defn field-key
  "The name of a ChronoField, IsoFields or JulianFields constant; nil for anything else."
  [f]
  (when (impl/jt? f)
    (case (impl/type-of f)
      :jolt.time/chrono-field (e/cf-name f)
      (:jolt.time/iso-field :jolt.time/julian-field) (impl/field f :name)
      nil)))
(defn parsed-field [p f]
  (let [v (get (impl/field p :fields) f)]
    (cond v v
          (and (impl/field p :date) (date-field f (impl/field p :date))) (date-field f (impl/field p :date))
          (and (impl/field p :time) (string? f)) (time-field f (impl/field p :time))
          :else nil)))
(defn parsed-offset [p]
  (or (some-> (get (impl/field p :fields) "OFFSET_SECONDS") check-offset)
      (when-let [zone (impl/field p :zone)] (when (z/zo? zone) (z/zo-secs zone)))))

(defn parsed-zone
  "The zone the text (or the formatter) named, or its offset as a ZoneOffset."
  [p]
  (or (impl/field p :zone) (some-> (parsed-offset p) z/zone-offset)))

(defn- parsed->string [p]
  (let [date (impl/field p :date) time (impl/field p :time) zone (impl/field p :zone)]
    (str "{" (str/join ", " (map (fn [[f v]] (str (field-label f) "=" v)) (impl/field p :fields))) "},ISO"
         (when zone (str "," zone "," (or (impl/field p :zone-name) -1)))
         (when (or date time) " resolved to ")
         (when date (l/iso-date-str date))
         (when (and date time) "T")
         (when time (u/iso-time-str time)))))

(impl/register-type! :jolt.time/parsed
  {:eq (fn [a b] (identical? a b)) :hash (fn [p] (hash (impl/field p :fields))) :str parsed->string :cmp nil
   :class "java.time.format.Parsed"
   :classes #{"java.time.format.Parsed" "java.time.temporal.TemporalAccessor" "TemporalAccessor"}})

(defn- get-long [p f]
  (let [k (field-key f)] (or (parsed-field p k) (unsupported! k))))
(__register-class-methods! :jolt.time/parsed
  {"isSupported" (fn [p f] (let [k (field-key f)] (boolean (and k (parsed-field p k)))))
   "getLong" get-long
   "get" (fn [p f] (let [v (get-long p f) k (field-key f) [lo _ hi] (field-range k)]
                     (when-not (and (<= -2147483648 lo) (<= hi 2147483647))
                       (throw (host/throwable "java.time.temporal.UnsupportedTemporalTypeException"
                                              (str "Invalid field " (field-label k)
                                                   " for get() method, use getLong() instead"))))
                     (check k v)))
   "query" (fn [p q] (.queryFrom q p))
   "toString" parsed->string})
