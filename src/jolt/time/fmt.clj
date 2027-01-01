(ns jolt.time.fmt
  "DateTimeFormatter and DateTimeFormatterBuilder, and the formatter-taking parse
  of the java.time types. jolt.time.pattern holds the elements a formatter is made
  of, jolt.time.parsed what a parse resolves to."
  (:require [clojure.string :as str]
            [jolt.host :as host]
            [jolt.time.impl :as impl]
            [jolt.time.util :as u]
            [jolt.time.enums :as e]
            [jolt.time.format-data :as fd]
            [jolt.time.local :as l]
            [jolt.time.locale :as loc]
            [jolt.time.parsed :as p]
            [jolt.time.pattern :as pat]
            [jolt.time.year :as y]
            [jolt.time.zone-names :as zn]
            [jolt.time.instant :as inst]
            [jolt.time.zones :as z]
            [jolt.time.zoned :as zd]))

(defn- statics! [names members] (doseq [n names] (__register-class-statics! n members)))
(defn- null! [msg] (throw (host/throwable "java.lang.NullPointerException" msg)))

;; --- the formatter ------------------------------------------------------------
;; {:items :locale :zone :style :keep} and :run, the items compiled for the
;; locale the first time they are used. :style is a ResolverStyle, :keep the set
;; of fields withResolverFields leaves to resolve.
(def ^:private fmt-keys [:items :locale :zone :style :keep])
(defn- run-for [items locale]
  (delay (pat/compile-items items {:locale (loc/locale-id locale) :week (fd/week (loc/country locale))})))
(defn- fmt-value [m]
  (impl/value :jolt.time/dt-formatter (assoc m :run (run-for (:items m) (:locale m)))))
(defn- fmt-with [f k v]
  (let [m (assoc (into {} (map (fn [k] [k (impl/field f k)])) fmt-keys) k v)]
    (if (= k :locale) (fmt-value m) (impl/value :jolt.time/dt-formatter (assoc m :run (impl/field f :run))))))
(defn- formatter
  ([b] (formatter b (loc/default-locale)))
  ([b locale] (formatter b locale (loc/resolver-style "SMART")))
  ([b locale style] (fmt-value {:items (pat/items b) :locale locale :style style})))
(defn fmt? [f] (and (impl/jt? f) (= :jolt.time/dt-formatter (impl/type-of f))))
(defn- check-formatter [f]
  (cond (nil? f) (null! "formatter")
        (fmt? f) f
        :else (throw (host/throwable "java.lang.ClassCastException"
                                     (str "class " (.getName (class f)) " cannot be cast to class "
                                          "java.time.format.DateTimeFormatter")))))
(defn- run-of [f] @(impl/field f :run))
(defn- fmt->string [f] (pat/describe-all (impl/field f :items)))

;; --- what a value prints from -------------------------------------------------
(defn- date-view [v ed nod off zone] (pat/->View v ed nod off zone nil))
(defn- other-view
  "Any other TemporalAccessor: its fields through isSupported and getLong."
  [v]
  (pat/->View v nil nil nil nil
              (fn [f]
                (when (string? f)
                  (when-let [c (try (e/chrono-field f) (catch Exception _ nil))]
                    (when (.isSupported v c) (.getLong v c)))))))
(defn- year-fields [yr] {"YEAR" yr "YEAR_OF_ERA" (if (pos? yr) yr (- 1 yr)) "ERA" (if (pos? yr) 1 0)})
(defn- month-fields [m] {"MONTH_OF_YEAR" m "QUARTER_OF_YEAR" (inc (quot (dec m) 3))})
(defn- instant-view [v]
  (let [nanos (inst/inst-nanos v) nano (u/floor-mod nanos u/nanos-per-sec)]
    (pat/->View v nil nil nil nil
                {"INSTANT_SECONDS" (u/floor-div nanos u/nanos-per-sec) "NANO_OF_SECOND" nano
                 "MICRO_OF_SECOND" (quot nano 1000) "MILLI_OF_SECOND" (quot nano 1000000)})))
(defn- view-of [v]
  (case (when (impl/jt? v) (impl/type-of v))
    :jolt.time/local-date (date-view v (l/ld-epoch-day v) nil nil nil)
    :jolt.time/local-time (date-view v nil (l/lt-nano-of-day v) nil nil)
    :jolt.time/local-date-time (date-view v (l/ldt-epoch-day v) (l/ldt-nod v) nil nil)
    :jolt.time/zoned-date-time (date-view v (impl/field v :ed) (impl/field v :nod) (impl/field v :off) (impl/field v :zid))
    :jolt.time/offset-date-time (date-view v (impl/field v :ed) (impl/field v :nod) (impl/field v :off) nil)
    :jolt.time/offset-time (date-view v nil (impl/field v :nod) (impl/field v :off) nil)
    :jolt.time/instant (instant-view v)
    :jolt.time/year-month (let [yr (y/ym-year v) m (y/ym-month v)]
                            (pat/->View v nil nil nil nil
                                        (assoc (year-fields yr) "MONTH_OF_YEAR" m
                                               "PROLEPTIC_MONTH" (+ (* 12 yr) (dec m))
                                               "QUARTER_OF_YEAR" (inc (quot (dec m) 3)))))
    :jolt.time/year (pat/->View v nil nil nil nil (year-fields (y/year-val v)))
    :jolt.time/month (pat/->View v nil nil nil nil (month-fields (.getValue v)))
    :jolt.time/month-day (pat/->View v nil nil nil nil (assoc (month-fields (.getMonthValue v))
                                                              "DAY_OF_MONTH" (.getDayOfMonth v)))
    :jolt.time/day-of-week (pat/->View v nil nil nil nil {"DAY_OF_WEEK" (.getValue v)})
    :jolt.time/parsed (pat/->View v (impl/field v :date) (impl/field v :time) nil (impl/field v :zone)
                                  (impl/field v :fields))
    ;; a java.util.Date prints as its instant in UTC, which the JDK refuses
    nil (cond (nil? v) (null! "temporal")
              (instance? java.util.Date v) (view-of (zd/zoned-of-instant (* (.getTime v) 1000000) (z/zone-offset 0)))
              :else (throw (host/throwable "java.lang.ClassCastException"
                                           (str "Cannot cast " (.getName (class v)) " to java.time.temporal.TemporalAccessor"))))
    (other-view v)))

(defn- in-zone
  "View W read in a formatter's override zone, as java.time applies it: a value
  that names an instant becomes that instant in the zone; anything else keeps its
  fields and has the zone."
  [w zone]
  (cond
    (= zone (:zone w)) w
    (pat/view-field w "INSTANT_SECONDS")
    (let [secs (pat/view-field w "INSTANT_SECONDS")
          x (zd/zoned-of-instant (+ (* secs u/nanos-per-sec) (or (pat/view-field w "NANO_OF_SECOND") 0)) zone)]
      (date-view (:source w) (impl/field x :ed) (impl/field x :nod) (impl/field x :off) (impl/field x :zid)))
    (and (:off w) (not= (:off w) (second (z/resolve-zone zone))))
    (p/date-time-error! (str "Unable to apply override zone '" zone "' because the temporal object being formatted "
                             "has a different offset but does not represent an instant: " (:source w)))
    :else (assoc w :zone zone)))

(defn do-format [f v]
  (let [zone (impl/field (check-formatter f) :zone)
        w (view-of v)
        w (if zone (in-zone w zone) w)
        sb (StringBuilder.)]
    ((:print (run-of f)) w sb false)
    (.toString sb)))

;; --- parsing ------------------------------------------------------------------
(defn- shown-text [text] (if (> (count text) 64) (str (subs text 0 64) "...") text))
(defn- parse-error!
  ([text why] (parse-error! text why nil))
  ([text why cause]
   (throw (host/throwable "java.time.format.DateTimeParseException"
                          (str "Text '" (shown-text text) "' could not be parsed" why) cause))))
(defn- style-key [f]
  (case (loc/resolver-style-name (impl/field f :style)) "STRICT" :strict "SMART" :smart :lenient))
(defn- resolved [f st]
  (p/resolve-fields (if (:zone st) st (assoc st :zone (impl/field f :zone))) (style-key f) (impl/field f :keep)))
(defn- parse-whole
  "Parses all of TEXT, resolves it, and answers (QUERY parsed)."
  [f text query]
  (when (nil? text) (null! "text"))
  (let [text (str text)
        st ((:parse (run-of (check-formatter f))) pat/start-state text 0)]
    (cond
      (integer? st) (parse-error! text (str " at index " (- -1 st)))
      (< (:pos st) (count text)) (parse-error! text (str ", unparsed text found at index " (:pos st)))
      :else (try (query (resolved f st))
                 (catch RuntimeException ex (parse-error! text (str ": " (ex-message ex)) ex))))))
(defn- parse-from
  "Parses TEXT from the ParsePosition POSITION, which it moves past what it read."
  [f text position]
  (let [st ((:parse (run-of f)) pat/start-state (str text) (.getIndex position))]
    (when (integer? st)
      (.setErrorIndex position (- -1 st))
      (parse-error! (str text) (str " at index " (- -1 st))))
    (.setIndex position (:pos st))
    (resolved f st)))
(defn- parse-type
  "Parses TEXT with F for a type: DIRECT makes it of an epoch day, nano of day and
  offset, each nil when the text has none, and answers nil when it needs more; FROM
  makes it of the resolved text."
  [f text direct from]
  (let [f (check-formatter f) run (run-of f) text (str text) style (style-key f) quick (:quick run)]
    (or (when-not (impl/field f :keep)
          (or (when quick (quick text style direct))
              (let [st ((:parse run) pat/start-state text 0)]
                (when (and (not (integer? st)) (= (:pos st) (count text))) (p/plain st style direct)))))
        (parse-whole f text from))))
(defn- position? [x] (instance? java.text.ParsePosition x))
(defn- parse-best [f text queries]
  (parse-whole f text
               (fn [parsed]
                 (or (some (fn [q] (try (.queryFrom q parsed) (catch RuntimeException _ nil))) queries)
                     (p/date-time-error! "Unable to convert parsed text using any of the specified queries")))))

(impl/register-type! :jolt.time/dt-formatter
  {:eq (fn [a b] (identical? a b)) :hash (fn [f] (hash (fmt->string f)))
   :str fmt->string :cmp nil :classes #{"java.time.format.DateTimeFormatter" "DateTimeFormatter"}})

(__register-class-methods! :jolt.time/dt-formatter
  {"format" do-format
   "formatTo" (fn [f v out] (.append out (do-format f v)) nil)
   "withLocale" (fn [f l] (if (nil? l) (null! "locale") (fmt-with f :locale l)))
   "localizedBy" (fn [f l] (if (nil? l) (null! "locale") (fmt-with f :locale l)))
   "withZone" (fn [f zone] (fmt-with f :zone zone))
   "withResolverStyle" (fn [f rs] (if (nil? rs) (null! "resolverStyle") (fmt-with f :style rs)))
   "withResolverFields" (fn [f & fields]
                          (let [fs (if (and (= 1 (count fields)) (not (p/field-key (first fields)))) (first fields) fields)]
                            (fmt-with f :keep (when fs (into #{} (map p/field-key) fs)))))
   "getResolverStyle" (fn [f] (impl/field f :style))
   "getZone" (fn [f] (impl/field f :zone))
   "getLocale" (fn [f] (impl/field f :locale))
   "parse" (fn ([f text] (parse-whole f text identity))
               ([f text query] (if (position? query)
                                 (parse-from f text query)
                                 (parse-whole f text #(.queryFrom query %)))))
   "parseBest" (fn [f text & queries]
                 (parse-best f text (if (and (= 1 (count queries)) (seqable? (first queries))) (first queries) queries)))
   "toString" fmt->string})

;; register .format on every temporal
(doseq [tk [:jolt.time/local-date :jolt.time/local-time :jolt.time/local-date-time
            :jolt.time/zoned-date-time :jolt.time/offset-date-time :jolt.time/offset-time
            :jolt.time/year-month :jolt.time/year :jolt.time/month-day]]
  (__register-class-methods! tk {"format" (fn [v f] (do-format f v))}))

;; --- DateTimeFormatterBuilder -------------------------------------------------
(defn- swap-builder! [b f & args] (apply swap! (impl/field b :parts) f args) b)
(defn- field-of [f]
  (or (p/field-key f)
      (if (nil? f)
        (null! "field")
        (throw (host/throwable "java.lang.IllegalArgumentException" (str "Unsupported formatter field: " f))))))
(defn- builder [] (impl/value :jolt.time/dtf-builder {:parts (atom pat/empty-builder)}))
(__register-class-ctor! "DateTimeFormatterBuilder" (fn [] (builder)))
(__register-class-ctor! "java.time.format.DateTimeFormatterBuilder" (fn [] (builder)))
(impl/register-type! :jolt.time/dtf-builder
  {:eq (fn [a b] (identical? a b)) :hash (fn [_] 0) :str (fn [_] "java.time.format.DateTimeFormatterBuilder") :cmp nil
   :classes #{"java.time.format.DateTimeFormatterBuilder" "DateTimeFormatterBuilder"}})

(defn- int-of [n] (u/->long n))
(defn- reduced-base [field base width]
  (if (number? base)
    (let [b (int-of base)] [b b])
    (let [date (LocalDate/from base)] [(p/date-field field (l/ld-epoch-day date)) date])))
(defn- append-reduced [b field width max-width base]
  (let [field (field-of field) [base shown] (reduced-base field base width)]
    (swap-builder! b pat/reduced-value field (int-of width) (int-of max-width) base (str shown))))
(defn- append-text [b field style]
  (cond (nil? style) (null! "textStyle")
        (map? style) (swap-builder! b pat/text-map (field-of field) (into {} (map (fn [[k v]] [(int-of k) v])) style))
        :else (swap-builder! b pat/text (field-of field) (loc/text-style-name style))))
(defn- full? [style name]
  (case (loc/text-style-name style)
    "FULL" true
    "SHORT" false
    (throw (host/throwable "java.lang.IllegalArgumentException" "Style must be either full or short"))))
(defn- localized-style [date time]
  (cond (and date time) (if (= date time)
                          [:date-time (loc/format-style date)]
                          (throw (host/throwable "java.lang.UnsupportedOperationException"
                                                 "a localized formatter with two different styles is not supported")))
        date [:date (loc/format-style date)]
        time [:time (loc/format-style time)]
        :else (throw (host/throwable "java.lang.IllegalArgumentException"
                                     "Either the date or time style must be non-null"))))

;; a zone has no narrow name, and NARROW_STANDALONE reads as the short one
(defn- zone-text [style generic?]
  (when (nil? style) (null! "textStyle"))
  (let [n (loc/text-style-name style)]
    {:k :zone-text :generic? generic? :full? (str/starts-with? n "FULL") :style n}))

(__register-class-methods! :jolt.time/dtf-builder
  {"appendPattern" (fn [b s] (if (nil? s) (null! "pattern") (swap-builder! b pat/add-pattern (str s))))
   "appendLiteral" (fn [b s] (if (nil? s) (null! "literal") (swap-builder! b pat/literal (str s))))
   "appendValue" (fn ([b field] (swap-builder! b pat/value (field-of field)))
                     ([b field width] (swap-builder! b pat/value (field-of field) (int-of width)))
                     ([b field min max sign]
                      (if (nil? sign)
                        (null! "signStyle")
                        (swap-builder! b pat/value (field-of field) (int-of min) (int-of max) (loc/sign-style sign)))))
   "appendValueReduced" append-reduced
   "appendFraction" (fn [b field min max point]
                      (swap-builder! b pat/fraction (field-of field) (int-of min) (int-of max) point))
   "appendText" (fn ([b field] (swap-builder! b pat/text (field-of field) "FULL"))
                    ([b field style] (append-text b field style)))
   "appendInstant" (fn ([b] (swap-builder! b pat/add {:k :instant :digits -2}))
                       ([b digits]
                        (if (<= -1 (int-of digits) 9)
                          (swap-builder! b pat/add {:k :instant :digits (int-of digits)})
                          (throw (host/throwable
                                   "java.lang.IllegalArgumentException"
                                   (str "The fractional digits must be from -1 to 9 inclusive but was " digits))))))
   "appendOffsetId" (fn [b] (swap-builder! b pat/offset "+HH:MM:ss" "Z"))
   "appendOffset" (fn [b pattern none] (swap-builder! b pat/offset (str pattern) (str none)))
   "appendLocalizedOffset" (fn [b style] (swap-builder! b pat/add {:k :localized-offset :full? (full? style "style")}))
   "appendZoneId" (fn [b] (swap-builder! b pat/add {:k :zone-id :shown "ZoneId()"}))
   "appendZoneRegionId" (fn [b] (swap-builder! b pat/add {:k :zone-id :shown "ZoneRegionId()"}))
   "appendZoneOrOffsetId" (fn [b] (swap-builder! b pat/add {:k :zone-id :shown "ZoneOrOffsetId()"}))
   "appendZoneText" (fn [b style & _]
                      (swap-builder! b pat/add (zone-text style false)))
   "appendGenericZoneText" (fn [b style & _]
                             (swap-builder! b pat/add (zone-text style true)))
   "appendDayPeriodText" (fn [b style]
                           (swap-builder! b pat/add {:k :day-period
                                                     :style (first (str/split (loc/text-style-name style) #"_"))}))
   "appendLocalized" (fn [b date time] (swap-builder! b pat/add {:k :localized :style (localized-style date time)}))
   "append" (fn [b f] (swap-builder! b pat/add {:k :group :items (impl/field (check-formatter f) :items)}))
   "appendOptional" (fn [b f]
                      (swap-builder! b pat/add {:k :group :optional? true :items (impl/field (check-formatter f) :items)}))
   "optionalStart" (fn [b] (swap-builder! b pat/open-optional))
   "optionalEnd" (fn [b] (swap-builder! b pat/close-optional))
   "padNext" (fn ([b width] (swap-builder! b pat/pad-next (int-of width) \space))
                 ([b width c] (swap-builder! b pat/pad-next (int-of width) c)))
   "parseDefaulting" (fn [b field v] (swap-builder! b pat/add {:k :default :f (field-of field) :value (int-of v)}))
   "parseCaseSensitive" (fn [b] (swap-builder! b pat/add {:k :case :on? true}))
   "parseCaseInsensitive" (fn [b] (swap-builder! b pat/add {:k :case :on? false}))
   "parseStrict" (fn [b] (swap-builder! b pat/add {:k :strict :on? true}))
   "parseLenient" (fn [b] (swap-builder! b pat/add {:k :strict :on? false}))
   "toFormatter" (fn ([b] (formatter @(impl/field b :parts)))
                     ([b locale] (if (nil? locale) (null! "locale") (formatter @(impl/field b :parts) locale))))})

;; --- DateTimeFormatter's statics ----------------------------------------------
(defn- group ([els] {:k :group :items els}) ([els optional?] {:k :group :items els :optional? optional?}))
(def ^:private no-case {:k :case :on? false})
(defn- strict [on?] {:k :strict :on? on?})
(defn- build [& steps] (reduce (fn [b step] (if (map? step) (pat/add b step) (step b))) pat/empty-builder steps))
(defn- lit [s] #(pat/literal % s))
(defn- num2 [f] #(pat/value % f 2))
(defn- year10 [f] #(pat/value % f 4 10 :exceeds-pad))
(defn- off [pattern none] #(pat/offset % pattern none))
(def ^:private offset-id (off "+HH:MM:ss" "Z"))

;; the ISO constants, built as the JDK builds them
(def ^:private date-items
  (pat/items (build (year10 "YEAR") (lit "-") (num2 "MONTH_OF_YEAR") (lit "-") (num2 "DAY_OF_MONTH"))))
(def ^:private time-items
  (pat/items (build (num2 "HOUR_OF_DAY") (lit ":") (num2 "MINUTE_OF_HOUR") pat/open-optional
                    (lit ":") (num2 "SECOND_OF_MINUTE") pat/open-optional
                    #(pat/fraction % "NANO_OF_SECOND" 0 9 true))))
(def ^:private date-time-items (pat/items (build no-case (group date-items) (lit "T") (group time-items))))
(def ^:private offset-date-time-items
  (pat/items (build no-case (group date-time-items) (strict false) offset-id (strict true))))
(def ^:private region-in-brackets
  [(lit "[") {:k :case :on? true} {:k :zone-id :shown "ZoneRegionId()"} (lit "]")])
(defn- iso [& steps] (formatter (apply build steps) (loc/default-locale) (loc/resolver-style "STRICT")))

(defn- unwrapped [items] (fmt-value {:items items :locale (loc/default-locale) :style (loc/resolver-style "STRICT")}))
(def ^:private iso-constants
  {"ISO_LOCAL_DATE" (unwrapped date-items)
   "ISO_LOCAL_TIME" (unwrapped time-items)
   "ISO_LOCAL_DATE_TIME" (unwrapped date-time-items)
   "ISO_DATE" (iso no-case (group date-items) pat/open-optional offset-id)
   "ISO_TIME" (iso no-case (group time-items) pat/open-optional offset-id)
   "ISO_DATE_TIME" (apply iso (group date-time-items) pat/open-optional offset-id pat/open-optional region-in-brackets)
   "ISO_INSTANT" (iso no-case {:k :instant :digits -2})
   "ISO_OFFSET_DATE_TIME" (unwrapped offset-date-time-items)
   "ISO_OFFSET_TIME" (iso no-case (group time-items) offset-id)
   "ISO_OFFSET_DATE" (iso no-case (group date-items) offset-id)
   "ISO_ZONED_DATE_TIME" (apply iso (group offset-date-time-items) pat/open-optional region-in-brackets)
   "ISO_ORDINAL_DATE" (iso no-case (year10 "YEAR") (lit "-") #(pat/value % "DAY_OF_YEAR" 3)
                           pat/open-optional offset-id)
   "ISO_WEEK_DATE" (iso no-case (year10 "WEEK_BASED_YEAR") (lit "-W") (num2 "WEEK_OF_WEEK_BASED_YEAR") (lit "-")
                        #(pat/value % "DAY_OF_WEEK" 1) pat/open-optional offset-id)
   "BASIC_ISO_DATE" (iso no-case #(pat/value % "YEAR" 4) (num2 "MONTH_OF_YEAR") (num2 "DAY_OF_MONTH")
                         pat/open-optional (strict false) (off "+HHMMss" "Z") (strict true))
   "RFC_1123_DATE_TIME"
   (let [names (fn [f names] #(pat/text-map % f (zipmap (iterate inc 1) names)))]
     (formatter (build no-case (strict false) pat/open-optional
                       (names "DAY_OF_WEEK" ["Mon" "Tue" "Wed" "Thu" "Fri" "Sat" "Sun"]) (lit ", ") pat/close-optional
                       #(pat/value % "DAY_OF_MONTH" 1 2 :not-negative) (lit " ")
                       (names "MONTH_OF_YEAR" ["Jan" "Feb" "Mar" "Apr" "May" "Jun" "Jul" "Aug" "Sep" "Oct" "Nov" "Dec"])
                       (lit " ") #(pat/value % "YEAR" 4) (lit " ") (num2 "HOUR_OF_DAY") (lit ":")
                       (num2 "MINUTE_OF_HOUR") pat/open-optional (lit ":") (num2 "SECOND_OF_MINUTE") pat/close-optional
                       (lit " ") (off "+HHMM" "GMT"))))})
(defn- iso-constant [n] (get iso-constants n))

(defn- of-style [date time] (formatter (build {:k :localized :style (localized-style date time)})))
;; pattern -> {:items :locale :run} of the patterns asked for lately, since a program
;; tends to call ofPattern with the same few on every use. Emptied when it fills.
(def ^:private known-patterns (atom {}))
(defn- pattern-formatter [pattern locale]
  (let [known (get @known-patterns pattern)
        known (if (and known (identical? locale (:locale known)))
                known
                (let [items (pat/items (pat/add-pattern pat/empty-builder pattern))
                      made {:items items :locale locale :run (run-for items locale)}]
                  (swap! known-patterns (fn [m] (assoc (if (>= (count m) 256) {} m) pattern made)))
                  made))]
    (impl/value :jolt.time/dt-formatter (assoc known :style (loc/resolver-style "SMART")))))
(defn- of-pattern [pattern & locale]
  (if (nil? pattern)
    (null! "pattern")
    (pattern-formatter (str pattern) (if (seq locale) (first locale) (loc/default-locale)))))
(statics! ["DateTimeFormatter" "java.time.format.DateTimeFormatter"]
  (assoc iso-constants
         "ofPattern" of-pattern
         "ofLocalizedDate" (fn [style] (of-style style nil))
         "ofLocalizedTime" (fn [style] (of-style nil style))
         "ofLocalizedDateTime" (fn ([style] (of-style style style)) ([date time] (of-style date time)))))

;; --- the types' parse(text, formatter) ----------------------------------------
;; The one-argument form reads the ISO shape with the type's own scanner and, when
;; that refuses the text, leaves the error to the JDK's formatter for it.
(defn- make-parse-fn [direct from iso scan]
  (fn ([text] (if (nil? text)
                (null! "text")
                (or (try (scan (str text)) (catch RuntimeException _ nil))
                    (parse-whole iso text from))))
      ([text f] (if (nil? text) (null! "text") (parse-type f text direct from)))))

(defn- register-parse! [type direct from iso scan]
  (statics! [type (str "java.time." type)]
    {"parse" (make-parse-fn direct from iso scan)}))

(register-parse! "LocalDate" (fn [ed _ _] (when ed (l/local-date ed)))
                 #(LocalDate/from %) (iso-constant "ISO_LOCAL_DATE")
                 #(l/local-date (l/parse-iso-date %)))
(register-parse! "LocalTime" (fn [_ nod _] (when nod (l/local-time nod)))
                 #(LocalTime/from %) (iso-constant "ISO_LOCAL_TIME")
                 #(l/local-time (u/parse-hms->nano %)))
(register-parse! "LocalDateTime" (fn [ed nod _] (when (and ed nod) (l/local-dt ed nod)))
                 #(LocalDateTime/from %) (iso-constant "ISO_LOCAL_DATE_TIME")
                 #(let [i (str/index-of % "T")]
                    (l/local-dt (l/parse-iso-date (subs % 0 i)) (u/parse-hms->nano (subs % (inc i))))))
(zd/register-fmt-parser! "ZonedDateTime"
  (make-parse-fn (constantly nil) #(ZonedDateTime/from %) (iso-constant "ISO_ZONED_DATE_TIME") zd/parse-zoned))
(zd/register-fmt-parser! "OffsetTime"
  (make-parse-fn (constantly nil) #(OffsetTime/from %) (iso-constant "ISO_OFFSET_TIME") zd/parse-offset-time-iso))
(zd/register-fmt-parser! "OffsetDateTime"
  (make-parse-fn (fn [ed nod off] (when (and ed nod off) (zd/odt ed nod off)))
                 #(OffsetDateTime/from %) (iso-constant "ISO_OFFSET_DATE_TIME") zd/parse-offset-dt-iso))
(register-parse! "YearMonth" (constantly nil)
                 #(YearMonth/from %)
                 (iso (year10 "YEAR") (lit "-") (num2 "MONTH_OF_YEAR")) (constantly nil))
;; lenient, unlike the year of the other types: "123" and "+2024" are years
(register-parse! "Year" (constantly nil)
                 #(Year/from %) (iso (strict false) #(pat/value % "YEAR" 1 10 :normal))
                 #(Year/of (y/parse-year %)))
;; MonthDay/from takes February 30 in jolt up to 0.8.36
(defn- month-day-from [parsed]
  (let [md (MonthDay/from parsed)]
    (if (<= (.getDayOfMonth md) (u/len-of-month 2000 (.getMonthValue md)))
      md
      (l/from-dte! "MonthDay" parsed))))
(register-parse! "MonthDay" (constantly nil)
                 month-day-from
                 (iso (lit "--") (num2 "MONTH_OF_YEAR") (lit "-") (num2 "DAY_OF_MONTH"))
                 #(let [[m d] (y/parse-month-day %)] (MonthDay/of m d)))

;; --- the names of a zone ------------------------------------------------------
;; ZoneId.getDisplayName is the zone's generic name in a style and locale, and
;; java.util.TimeZone's the standard or daylight one.
(defn- zone-display-name [zone style locale]
  (when (nil? style) (null! "textStyle"))
  (when (nil? locale) (null! "locale"))
  (let [id (str zone) n (loc/text-style-name style)]
    (or (when-not (or (= n "NARROW") (z/zo? zone))
          (zn/zone-name (zn/locale-of (loc/locale-id locale)) id (str/starts-with? n "FULL") :generic))
        id)))
(doseq [t [:jolt.time/zone-id :jolt.time/zone-offset]]
  (__register-class-methods! t {"getDisplayName" zone-display-name}))

(defn- time-zone-name
  ([tz] (time-zone-name tz false 1 (loc/default-locale)))
  ([tz locale] (time-zone-name tz false 1 locale))
  ([tz daylight? style] (time-zone-name tz daylight? style (loc/default-locale)))
  ([tz daylight? style locale]
   (when-not (#{0 1} style)
     (throw (host/throwable "java.lang.IllegalArgumentException" (str "Illegal style: " style))))
   (when (nil? locale) (null! "locale"))
   (let [id (.getID ^java.util.TimeZone tz) names (zn/locale-of (loc/locale-id locale))
         named #(zn/zone-name names % (= 1 style) (if daylight? :daylight :standard))]
     (or (named id) id))))
(host/extend-class! "java.util.TimeZone" {:methods {"getDisplayName" time-zone-name}})
(statics! ["java.util.TimeZone" "TimeZone"] {"SHORT" 0 "LONG" 1})
