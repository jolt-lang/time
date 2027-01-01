(ns jolt.time.fmt-test
  "Stage 6 gate: DateTimeFormatter. JVM-certified values. Run under JOLT_NO_JAVA_TIME=1."
  (:require [clojure.edn]
            [clojure.string]
            [clojure.test :refer [deftest is]]
            [jolt.time.fmt]
            [jolt.time.impl])
  (:import [java.time LocalDate LocalDateTime LocalTime Instant YearMonth]
           [java.time.format DateTimeFormatter FormatStyle ResolverStyle]))

(deftest patterns
  (is (= "2020-03-05" (.format (DateTimeFormatter/ofPattern "yyyy-MM-dd") (LocalDate/of 2020 3 5))))
  (is (= "Mar 5, 2020" (.format (DateTimeFormatter/ofPattern "MMM d, yyyy") (LocalDate/of 2020 3 5))))
  (is (= "March" (.format (DateTimeFormatter/ofPattern "MMMM") (LocalDate/of 2020 3 5))))
  ;; 2020-03-05 is a Thursday
  (is (= "Thursday" (.format (DateTimeFormatter/ofPattern "EEEE") (LocalDate/of 2020 3 5))))
  (is (= "Thu" (.format (DateTimeFormatter/ofPattern "EEE") (LocalDate/of 2020 3 5))))
  (is (= "2020-03-05T13:45:30" (.format (DateTimeFormatter/ofPattern "yyyy-MM-dd'T'HH:mm:ss") (LocalDateTime/of 2020 3 5 13 45 30))))
  (is (= "1:45 PM" (.format (DateTimeFormatter/ofPattern "h:mm a") (LocalDateTime/of 2020 3 5 13 45))))
  (is (= "05/03/2020" (.format (DateTimeFormatter/ofPattern "dd/MM/yyyy") (LocalDate/of 2020 3 5)))))

;; java.time's ISO constants print the second's fraction only when it is
;; non-zero, with as many digits as carry a value (up to nine); values from
;; the reference.
(deftest iso-fraction
  (let [z (java.time.ZoneId/of "Australia/Sydney")
        zdt (fn [nano] (java.time.ZonedDateTime/of 2026 1 15 12 0 0 nano z))
        f DateTimeFormatter/ISO_ZONED_DATE_TIME]
    (is (= "2026-01-15T12:00:00+11:00[Australia/Sydney]" (.format f (zdt 0))))
    (is (= "2026-01-15T12:00:00.123+11:00[Australia/Sydney]" (.format f (zdt 123000000))))
    (is (= "2026-01-15T12:00:00.123456789+11:00[Australia/Sydney]" (.format f (zdt 123456789))))
    (is (= "2026-01-15T12:00:00.00012+11:00[Australia/Sydney]" (.format f (zdt 120000))))
    (is (= "2026-01-15T12:00:00.005+11:00" (.format DateTimeFormatter/ISO_OFFSET_DATE_TIME (zdt 5000000))))
    (is (= "2026-01-15T12:00:00+11:00" (.format DateTimeFormatter/ISO_OFFSET_DATE_TIME (zdt 0))))
    (is (= "12:00:00.5" (.format DateTimeFormatter/ISO_LOCAL_TIME (java.time.LocalTime/of 12 0 0 500000000))))
    (is (= "2026-01-15T12:00:00" (.format DateTimeFormatter/ISO_LOCAL_DATE_TIME (LocalDateTime/of 2026 1 15 12 0 0))))
    ;; what it prints, it parses back
    (is (= (zdt 123456789) (java.time.ZonedDateTime/parse (.format f (zdt 123456789)))))
    (is (= (zdt 0) (java.time.ZonedDateTime/parse (.format f (zdt 0))))))
  ;; ISO_INSTANT prints the fraction in groups of three digits, not trimmed
  (is (= ["1970-01-01T00:00:00Z" "1970-01-01T00:00:00.500Z" "1970-01-01T00:00:00.000120Z"
          "1970-01-01T00:00:00.123456789Z" "1970-01-01T00:00:00.005Z"]
         (mapv #(.format DateTimeFormatter/ISO_INSTANT (java.time.Instant/ofEpochSecond 0 %))
               [0 500000000 120000 123456789 5000000])))
  ;; a locale does not change what an ISO constant is
  (is (= "12:00:00.5" (.format (.withLocale DateTimeFormatter/ISO_LOCAL_TIME java.util.Locale/US)
                               (java.time.LocalTime/of 12 0 0 500000000))))
  (is (= "2026-01-15T12:00:00.5+11:00[Australia/Sydney]"
         (.format (.withLocale DateTimeFormatter/ISO_ZONED_DATE_TIME java.util.Locale/US)
                  (java.time.ZonedDateTime/of 2026 1 15 12 0 0 500000000 (java.time.ZoneId/of "Australia/Sydney"))))))

(deftest iso-constants
  (is (= "2020-03-05" (.format DateTimeFormatter/ISO_LOCAL_DATE (LocalDate/of 2020 3 5))))
  (is (= "13:45:30" (.format DateTimeFormatter/ISO_LOCAL_TIME (LocalDateTime/of 2020 3 5 13 45 30))))
  (is (= "2020-03-05T13:45:30" (.format DateTimeFormatter/ISO_LOCAL_DATE_TIME (LocalDateTime/of 2020 3 5 13 45 30)))))

;; A formatter's override zone (withZone): a value carrying an instant (Instant,
;; ZonedDateTime, OffsetDateTime) is moved into that zone before its fields are
;; read; ISO_INSTANT prints the instant itself either way. withZone used to be
;; ignored, so an Instant printed as UTC with a "Z" zone. Values from the
;; reference JVM, independent of the machine's zone.
(def ^:private tor (java.time.ZoneId/of "America/Toronto"))
(def ^:private kol (java.time.ZoneId/of "Asia/Kolkata"))
(def ^:private i0 (java.time.Instant/ofEpochMilli 1143233340123))
(def ^:private paris (java.time.ZonedDateTime/ofInstant i0 (java.time.ZoneId/of "Europe/Paris")))
(def ^:private plus2 (java.time.OffsetDateTime/ofInstant i0 (java.time.ZoneOffset/ofHours 2)))

(deftest with-zone-formats-in-the-override-zone
  (let [fmt (fn [f z v] (.format (.withZone f z) v))]
    (is (= "2006-03-24T15:49:00.123-05:00[America/Toronto]" (fmt DateTimeFormatter/ISO_ZONED_DATE_TIME tor i0)))
    (is (= "2006-03-25T02:19:00.123+05:30[Asia/Kolkata]" (fmt DateTimeFormatter/ISO_ZONED_DATE_TIME kol i0)))
    (is (= "2006-03-24T23:49:00.123+03:00" (fmt DateTimeFormatter/ISO_ZONED_DATE_TIME (java.time.ZoneOffset/ofHours 3) i0)))
    (is (= "2006-03-24T20:49:00.123Z" (fmt DateTimeFormatter/ISO_ZONED_DATE_TIME java.time.ZoneOffset/UTC i0)))
    (is (= "2006-03-24T15:49:00.123-05:00[America/Toronto]" (fmt DateTimeFormatter/ISO_ZONED_DATE_TIME tor paris)))
    (is (= "2006-03-24T15:49:00.123-05:00[America/Toronto]" (fmt DateTimeFormatter/ISO_ZONED_DATE_TIME tor plus2)))
    (is (= "2006-03-24T15:49:00.123-05:00" (fmt DateTimeFormatter/ISO_OFFSET_DATE_TIME tor i0)))
    (is (= "2006-03-25T02:19:00.123" (fmt DateTimeFormatter/ISO_LOCAL_DATE_TIME kol i0)))
    (is (= "2006-03-24T15:49:00.123" (fmt DateTimeFormatter/ISO_LOCAL_DATE_TIME tor paris)))
    (is (= "2006-03-25T02:19:00.123+05:30[Asia/Kolkata]" (fmt DateTimeFormatter/ISO_DATE_TIME kol i0)))
    (is (= "2006-03-25" (fmt DateTimeFormatter/ISO_LOCAL_DATE kol i0)))
    (is (= "2006-03-25+05:30" (fmt DateTimeFormatter/ISO_DATE kol i0)))
    (is (= "02:19:00.123" (fmt DateTimeFormatter/ISO_LOCAL_TIME kol i0)))
    (is (= "02:19:00.123+05:30" (fmt DateTimeFormatter/ISO_TIME kol i0)))
    (is (= "2006-03-25+05:30" (fmt DateTimeFormatter/ISO_OFFSET_DATE kol i0)))
    (is (= "02:19:00.123+05:30" (fmt DateTimeFormatter/ISO_OFFSET_TIME kol i0)))
    (is (= "Sat, 25 Mar 2006 02:19:00 +0530" (fmt DateTimeFormatter/RFC_1123_DATE_TIME kol i0)))
    (is (= "Fri, 24 Mar 2006 20:49:00 GMT" (fmt DateTimeFormatter/RFC_1123_DATE_TIME java.time.ZoneOffset/UTC i0)))
    ;; ISO_INSTANT prints the instant, whatever the zone
    (is (= "2006-03-24T20:49:00.123Z" (fmt DateTimeFormatter/ISO_INSTANT tor i0)))
    (is (= "2006-03-24T20:49:00.123Z" (fmt DateTimeFormatter/ISO_INSTANT tor paris)))
    (is (= "2006-03-24T20:49:00.123Z" (.format DateTimeFormatter/ISO_INSTANT paris)))
    ;; ofPattern
    (is (= "2006-03-24 15:49:00.123 -05:00 America/Toronto"
           (fmt (DateTimeFormatter/ofPattern "yyyy-MM-dd HH:mm:ss.SSS XXX VV") tor i0)))
    (is (= "2006-03-24 23:49:00.123 +03:00 +03:00"
           (fmt (DateTimeFormatter/ofPattern "yyyy-MM-dd HH:mm:ss.SSS XXX VV") (java.time.ZoneOffset/ofHours 3) i0)))
    (is (= "2006-03-24 15:49 EST" (fmt (DateTimeFormatter/ofPattern "yyyy-MM-dd HH:mm z") tor i0)))
    (is (= "2006-03-25 02:19 IST" (fmt (DateTimeFormatter/ofPattern "yyyy-MM-dd HH:mm z") kol i0)))
    (is (= "2006-03-24 21:49 CET" (.format (DateTimeFormatter/ofPattern "yyyy-MM-dd HH:mm z") paris)))
    ;; a value with no instant keeps its fields; the zone only answers zone letters
    (is (= "2020-01-02T03:04:05" (fmt DateTimeFormatter/ISO_LOCAL_DATE_TIME tor (LocalDateTime/of 2020 1 2 3 4 5))))
    (is (= "2020-01-02T03:04:05" (fmt DateTimeFormatter/ISO_DATE_TIME tor (LocalDateTime/of 2020 1 2 3 4 5))))
    (is (= "2020-01-02 03:04 EST" (fmt (DateTimeFormatter/ofPattern "yyyy-MM-dd HH:mm z") tor (LocalDateTime/of 2020 1 2 3 4 5))))
    ;; withZone and withLocale keep each other
    (is (= "mars" (fmt (DateTimeFormatter/ofPattern "MMMM" java.util.Locale/FRENCH) tor i0)))
    (is (= "15:49" (.format (.withLocale (.withZone (DateTimeFormatter/ofPattern "HH:mm") tor) java.util.Locale/FRENCH) i0)))
    (is (= tor (.getZone (.withZone DateTimeFormatter/ISO_LOCAL_DATE_TIME tor))))
    (is (nil? (.getZone DateTimeFormatter/ISO_LOCAL_DATE_TIME)))))

(deftest iso-optional-offset-and-zone
  ;; ISO_DATE_TIME, ISO_DATE and ISO_TIME print the offset (and ISO_DATE_TIME
  ;; the region) when the value has one
  (is (= "2006-03-24T21:49:00.123+01:00[Europe/Paris]" (.format DateTimeFormatter/ISO_DATE_TIME paris)))
  (is (= "2006-03-24T22:49:00.123+02:00" (.format DateTimeFormatter/ISO_DATE_TIME plus2)))
  (is (= "2006-03-24+01:00" (.format DateTimeFormatter/ISO_DATE paris)))
  (is (= "21:49:00.123+01:00" (.format DateTimeFormatter/ISO_TIME paris)))
  (is (= "2020-01-02T03:04:05" (.format DateTimeFormatter/ISO_DATE_TIME (LocalDateTime/of 2020 1 2 3 4 5))))
  (is (= "2006-03-24T22:49:00.123+02:00" (.format DateTimeFormatter/ISO_ZONED_DATE_TIME plus2)))
  (is (= "Tue, 3 Jun 2008 11:05:30 GMT"
         (.format DateTimeFormatter/RFC_1123_DATE_TIME (java.time.ZonedDateTime/of 2008 6 3 11 5 30 0 java.time.ZoneOffset/UTC)))))

(deftest text-fields-parse
  (let [rfc DateTimeFormatter/RFC_1123_DATE_TIME
        zdt (fn [s f] (str (java.time.ZonedDateTime/parse s f)))]
    (is (= "2026-01-02T14:48:06Z" (zdt "Fri, 02 Jan 2026 14:48:06 GMT" rfc)))
    (is (= "2026-01-02T14:48:06Z" (zdt "Fri, 2 Jan 2026 14:48:06 GMT" rfc)))
    (is (= "2026-01-02T14:48:06+02:00" (zdt "Fri, 2 Jan 2026 14:48:06 +0200" rfc)))
    (is (= "2026-01-02T14:48:06Z" (str (.toInstant (java.time.ZonedDateTime/parse "Fri, 02 Jan 2026 14:48:06 GMT" rfc)))))
    (is (= "2026-01-02T14:48:06Z" (str (java.time.OffsetDateTime/parse "Fri, 02 Jan 2026 14:48:06 GMT" rfc))))
    (is (= "2026-05-04" (str (LocalDate/parse "Monday 4 May 2026" (DateTimeFormatter/ofPattern "EEEE d MMMM yyyy" java.util.Locale/ENGLISH)))))
    (is (= "2026-03-04" (str (LocalDate/parse "4 mars 2026" (DateTimeFormatter/ofPattern "d MMMM yyyy" java.util.Locale/FRENCH)))))
    (is (thrown? java.time.format.DateTimeParseException
                 (java.time.ZonedDateTime/parse "Fri, 02 Foo 2026 14:48:06 GMT" rfc)))))

(deftest with-zone-parses-in-the-override-zone
  (let [f (fn [z] (.withZone (DateTimeFormatter/ofPattern "yyyy-MM-dd HH:mm") z))]
    (is (= "2020-01-02T03:04-05:00[America/Toronto]" (str (java.time.ZonedDateTime/parse "2020-01-02 03:04" (f tor)))))
    (is (= "2020-01-02T03:04+05:30[Asia/Kolkata]" (str (java.time.ZonedDateTime/parse "2020-01-02 03:04" (f kol)))))
    (is (= "2020-01-02T08:04:00Z" (str (java.time.Instant/from (.parse (f tor) "2020-01-02 03:04")))))
    (is (= "2020-01-02T08:04:00Z"
           (str (.parse (f tor) "2020-01-02 03:04"
                        (reify java.time.temporal.TemporalQuery (queryFrom [_ t] (java.time.Instant/from t)))))))
    (is (= "2020-01-01T21:04-05:00[America/Toronto]"
           (str (java.time.ZonedDateTime/parse "2020-01-02T03:04:00+01:00" (.withZone DateTimeFormatter/ISO_OFFSET_DATE_TIME tor)))))
    (is (= "2020-01-02T03:04" (str (LocalDateTime/parse "2020-01-02 03:04" (f tor)))))
    (is (= "2020-01-02T03:04+03:00" (str (java.time.OffsetDateTime/parse "2020-01-02 03:04" (f (java.time.ZoneOffset/ofHours 3))))))
    ;; the region in an ISO_ZONED_DATE_TIME string is kept
    (is (= "2020-07-06T10:59:13.417+02:00[Europe/Paris]"
           (str (java.time.ZonedDateTime/parse "2020-07-06T10:59:13.417+02:00[Europe/Paris]" DateTimeFormatter/ISO_ZONED_DATE_TIME))))))

(deftest localized
  (is (= "Mar 5, 2020" (.format (DateTimeFormatter/ofLocalizedDate FormatStyle/MEDIUM) (LocalDate/of 2020 3 5))))
  (is (string? (.format (.withLocale (DateTimeFormatter/ofPattern "yyyy") (java.util.Locale. "en")) (LocalDate/of 2020 1 1)))))

(deftest localized-per-locale
  ;; Selmer's locale date assertions, as produced by the reference JVM; the date
  ;; is 2014-03-01T00:00. Note (java.util.Locale. "en_US") is a malformed
  ;; *language* subtag and resolves to ROOT (ISO-ish patterns), not to English
  ;; and not to US.
  (let [d (LocalDateTime/of 2014 3 1 0 0 0)
        fmt (fn [f id] (.format (.withLocale f (java.util.Locale. id)) d))]
    ;; month name from the bundled table; no OS locale needed
    (is (= "mars" (fmt (DateTimeFormatter/ofPattern "MMMM") "fr")))
    (is (= "00:00" (fmt (DateTimeFormatter/ofLocalizedTime FormatStyle/SHORT) "en_US")))
    (is (= "00:00" (fmt (DateTimeFormatter/ofLocalizedTime FormatStyle/SHORT) "zh")))
    (is (= "2014-03-01" (fmt (DateTimeFormatter/ofLocalizedDate FormatStyle/SHORT) "en_US")))
    (is (= "2014/3/1" (fmt (DateTimeFormatter/ofLocalizedDate FormatStyle/SHORT) "zh")))
    (is (= "2014-03-01 00:00" (fmt (DateTimeFormatter/ofLocalizedDateTime FormatStyle/SHORT) "en_US")))
    (is (= "2014/3/1 00:00" (fmt (DateTimeFormatter/ofLocalizedDateTime FormatStyle/SHORT) "zh")))
    (is (= "2014年3月1日 00:00:00" (fmt (DateTimeFormatter/ofLocalizedDateTime FormatStyle/MEDIUM) "zh")))
    (is (= "2014年3月1日" (fmt (DateTimeFormatter/ofLocalizedDate FormatStyle/LONG) "zh")))
    ;; ROOT wide month is "Mar", not "March" — CLDR ROOT abbreviates, verified on the
    ;; reference JVM. Selmer accepts either shape here and says so in its own comment.
    (is (= "2014 Mar 1" (fmt (DateTimeFormatter/ofLocalizedDate FormatStyle/LONG) "en_US")))
    ;; day name from the bundled table; 2014-03-01 is a Saturday
    (is (= "星期六" (fmt (DateTimeFormatter/ofPattern "EEEE") "zh")))))

(deftest localized-resolution
  (let [d (LocalDate/of 2014 3 1)
        short-date (fn [locale] (.format (.withLocale (DateTimeFormatter/ofLocalizedDate FormatStyle/SHORT) locale) d))]
    ;; narrowing: zh-CN has no entry of its own and falls back to zh
    (is (= "2014年3月1日"
           (.format (.withLocale (DateTimeFormatter/ofLocalizedDate FormatStyle/LONG) (java.util.Locale. "zh" "CN")) d)))
    ;; a well-formed but unknown id lands on ROOT
    (is (= "2014-03-01" (short-date (java.util.Locale. "tlh"))))
    (is (= "2014-03-01" (short-date (java.util.Locale. "xx" "YY"))))
    ;; US proper is not ROOT
    (is (= "3/1/14" (short-date (java.util.Locale. "en" "US"))))
    ;; the two-arg ctor joins language and country like the constants do
    (is (= "01.03.14" (short-date (java.util.Locale. "de" "DE"))))
    (is (= (short-date (java.util.Locale. "de" "DE")) (short-date java.util.Locale/GERMANY)))))

(deftest via-temporal-method
  (is (= "2020-03-05" (.format (LocalDate/of 2020 3 5) (DateTimeFormatter/ofPattern "yyyy-MM-dd")))))

(deftest builder-append-fraction
  ;; appendFraction maps onto the pattern model as '.' + maxWidth 'S' characters,
  ;; so output is fixed-width (the JVM trims trailing zeros toward minWidth; the
  ;; values here have none, so both agree).
  (let [bb (fn [] (doto (java.time.format.DateTimeFormatterBuilder.)
                    (.appendPattern "HH:mm:ss")))
        t (java.time.LocalTime/of 12 34 56 123456789)
        nano java.time.temporal.ChronoField/NANO_OF_SECOND]
    (is (= "12:34:56.123456789"
           (.format (.toFormatter (.appendFraction (bb) nano 0 9 true)) t)))
    (is (= "12:34:56.123"
           (.format (.toFormatter (.appendFraction (bb) nano 0 3 true)) t)))
    (is (= "12:34:56123"
           (.format (.toFormatter (.appendFraction (bb) nano 0 3 false)) t)))
    (is (= "12:34:56.123"
           (.format (.toFormatter (.appendFraction (bb) java.time.temporal.ChronoField/MILLI_OF_SECOND 0 3 true)) t)))))

(deftest builder-append-fraction-round-trip
  (let [f (.toFormatter (doto (java.time.format.DateTimeFormatterBuilder.)
                          (.appendPattern "HH:mm:ss")
                          (.appendFraction java.time.temporal.ChronoField/NANO_OF_SECOND 0 9 true)))
        s (.format f (java.time.LocalTime/of 12 34 56 123456789))]
    (is (= "12:34:56.123456789" s))
    (is (= s (.format f (.parse f s))))))

(deftest builder-append-fraction-checks-the-field
  (is (= "Field must have a fixed set of values: DayOfMonth"
         (try (.appendFraction (java.time.format.DateTimeFormatterBuilder.)
                               java.time.temporal.ChronoField/DAY_OF_MONTH 0 3 true)
              (catch IllegalArgumentException e (ex-message e))))))

(deftest builder-append-fraction-micro
  ;; malli.experimental.time's formatters append MICRO_OF_SECOND
  (let [t (java.time.LocalTime/of 12 34 56 123456789)
        f (.toFormatter (doto (java.time.format.DateTimeFormatterBuilder.)
                          (.appendPattern "HH:mm:ss")
                          (.appendFraction java.time.temporal.ChronoField/MICRO_OF_SECOND 0 6 true)))]
    (is (= "12:34:56.123456" (.format f t)))))

(deftest builder-append-offset-and-defaults
  ;; the malli.transform string->date builder shape: optional fraction,
  ;; optional offsets, parse defaults
  (let [f (.toFormatter (doto (java.time.format.DateTimeFormatterBuilder.)
                          (.appendPattern "yyyy-MM-dd['T'HH:mm:ss]")
                          (.optionalStart)
                          (.appendFraction java.time.temporal.ChronoField/MICRO_OF_SECOND 0 9 true)
                          (.optionalEnd)
                          (.optionalStart)
                          (.appendOffset "+HHMMss" "Z")
                          (.optionalEnd)
                          (.parseDefaulting java.time.temporal.ChronoField/HOUR_OF_DAY 0)
                          (.parseDefaulting java.time.temporal.ChronoField/OFFSET_SECONDS 0)))]
    (is (= "2020-03-05T13:45:30" (str (LocalDateTime/parse "2020-03-05T13:45:30Z" f))))
    (is (= "2020-03-05T00:00:00Z" (str (Instant/from (.parse f "2020-03-05")))))
    (is (= "2020-03-05T13:45:30.123456" (str (LocalDateTime/parse "2020-03-05T13:45:30.123456" f)))))
  (let [f (.toFormatter (doto (java.time.format.DateTimeFormatterBuilder.)
                          (.appendPattern "HH:mm:ss")
                          (.appendOffset "+HH:MM:ss" "Z")))]
    (is (= "12:34:56+01:00"
           (.format f (java.time.OffsetDateTime/of 2020 1 1 12 34 56 0
                                                   (java.time.ZoneOffset/ofHours 1)))))))

;; On the JDK (str ChronoField/NANO_OF_SECOND) is the display name
;; "NanoOfSecond"; only .name is the constant. Run the builder with the field's
;; str answering the display name, as it does there, so nothing in the builder
;; leans on str for the constant name.
(defn- display-name [nm]
  (apply str (map (fn [part] (str (subs part 0 1) (.toLowerCase (subs part 1))))
                  (.split nm "_"))))

(defn- with-jdk-field-str [f]
  (let [reg @#'jolt.time.impl/registry
        spec (get @reg :jolt.time/chrono-field)]
    (swap! reg assoc :jolt.time/chrono-field
           (assoc spec :str (fn [fld] (display-name (jolt.time.impl/field fld :name)))))
    (try (f) (finally (swap! reg assoc :jolt.time/chrono-field spec)))))

(deftest builder-reads-field-name-not-str
  (with-jdk-field-str
    (fn []
      (is (= "NanoOfSecond" (str java.time.temporal.ChronoField/NANO_OF_SECOND)))
      (let [t (java.time.LocalTime/of 12 34 56 123456789)
            build (fn [field w]
                    (.toFormatter (doto (java.time.format.DateTimeFormatterBuilder.)
                                    (.appendPattern "HH:mm:ss")
                                    (.appendFraction field 0 w true))))]
        (is (= "12:34:56.123456789"
               (.format (build java.time.temporal.ChronoField/NANO_OF_SECOND 9) t)))
        (is (= "12:34:56.123456"
               (.format (build java.time.temporal.ChronoField/MICRO_OF_SECOND 6) t)))
        (is (= "12:34:56.123"
               (.format (build java.time.temporal.ChronoField/MILLI_OF_SECOND 3) t)))))))

;; FormatStyle is a JDK enum: constants in declaration order, the Enum methods,
;; and the #object print form. Values from JDK 21. Needs a jolt that has
;; jolt.host/register-enum!; an older one only gets the constants.
(deftest format-style-enum
  (is (= "MEDIUM" (str FormatStyle/MEDIUM)))
  (when (resolve 'jolt.host/register-enum!)
  (is (= ["FULL" "LONG" "MEDIUM" "SHORT"] (mapv str (FormatStyle/values))))
  (is (= ["FULL" "LONG" "MEDIUM" "SHORT"] (mapv #(.name %) (FormatStyle/values))))
  (is (= [0 1 2 3] (mapv #(.ordinal %) (FormatStyle/values))))
  (is (= -3 (.compareTo FormatStyle/FULL FormatStyle/SHORT)))
  (is (= FormatStyle/MEDIUM (FormatStyle/valueOf "MEDIUM")))
  (is (identical? FormatStyle/MEDIUM (FormatStyle/valueOf "MEDIUM")))
  (is (= FormatStyle/LONG (Enum/valueOf FormatStyle "LONG")))
  (is (thrown? IllegalArgumentException (FormatStyle/valueOf "NOPE")))
  (is (.isEnum FormatStyle))
  (is (instance? Enum FormatStyle/SHORT))
  (is (= FormatStyle (.getDeclaringClass FormatStyle/SHORT)))
  (is (= [FormatStyle/FULL FormatStyle/SHORT] (sort [FormatStyle/SHORT FormatStyle/FULL])))
  (is (re-matches #"#object\[java\.time\.format\.FormatStyle 0x[0-9a-f]+ \"SHORT\"\]"
                  (pr-str FormatStyle/SHORT)))
  (is (= 4 (count (java.util.EnumSet/allOf FormatStyle))))
  ;; still drives the localized formatters
  (is (= "Mar 5, 2020" (.format (DateTimeFormatter/ofLocalizedDate (FormatStyle/valueOf "MEDIUM"))
                                (LocalDate/of 2020 3 5))))))

;; TextStyle is an enum, and drives Month / DayOfWeek / ChronoField
;; .getDisplayName through the names this library registers. The display names
;; need a jolt whose java.time reads them (the :field-names point); an older one
;; still gets the TextStyle constants.
(defn- field-names-point? []
  (try (jolt.host/extension-value :field-names "") true (catch Exception _ false)))
(deftest text-style-enum
  (is (= "SHORT" (str java.time.format.TextStyle/SHORT)))
  (when (resolve 'jolt.host/register-enum!)
    (is (= ["FULL" "FULL_STANDALONE" "SHORT" "SHORT_STANDALONE" "NARROW" "NARROW_STANDALONE"]
           (mapv #(.name %) (java.time.format.TextStyle/values))))
    (is (= [false true false true false true] (mapv #(.isStandalone %) (java.time.format.TextStyle/values))))
    (is (= java.time.format.TextStyle/SHORT_STANDALONE (.asStandalone java.time.format.TextStyle/SHORT)))
    (is (= java.time.format.TextStyle/NARROW (.asNormal java.time.format.TextStyle/NARROW_STANDALONE)))
    (is (identical? java.time.format.TextStyle/FULL (java.time.format.TextStyle/valueOf "FULL")))
    (is (.isEnum java.time.format.TextStyle))))
(deftest locale-prints-as-the-jdk
  (is (= "en_US" (str java.util.Locale/US)))
  (is (= "" (str java.util.Locale/ROOT)))
  (is (= "en-US" (.toLanguageTag java.util.Locale/US)))
  (is (= "und" (.toLanguageTag java.util.Locale/ROOT)))
  (is (= ["en" "US"] [(.getLanguage java.util.Locale/US) (.getCountry java.util.Locale/US)]))
  ;; locale data still resolves for a Locale printed with an underscore
  (is (= "décembre" (.format (java.text.SimpleDateFormat. "MMMM" java.util.Locale/FRENCH)
                             (java.util.Date. (* 1000 60 60 24 340))))))
(deftest display-names-by-style-and-locale
  (when (field-names-point?)
    (let [m java.time.Month/MARCH d java.time.DayOfWeek/SATURDAY
          styles [java.time.format.TextStyle/FULL java.time.format.TextStyle/SHORT java.time.format.TextStyle/NARROW
                  java.time.format.TextStyle/FULL_STANDALONE java.time.format.TextStyle/SHORT_STANDALONE]
          month (fn [l] (mapv #(.getDisplayName m % l) styles))
          dow (fn [l] (mapv #(.getDisplayName d % l) (take 3 styles)))
          field (fn [f l] (.getDisplayName f l))]
      ;; every value as JDK 21 renders it
      (is (= ["Mar" "Mar" "3" "Mar" "Mar"] (month java.util.Locale/ROOT)))
      (is (= ["March" "Mar" "M" "March" "Mar"] (month java.util.Locale/US)))
      (is (= ["mars" "mars" "M" "mars" "mars"] (month java.util.Locale/FRENCH)))
      (is (= ["März" "März" "M" "März" "Mär"] (month java.util.Locale/GERMAN)))
      (is (= ["3月" "3月" "3" "3月" "3月"] (month java.util.Locale/JAPANESE)))
      (is (= ["Saturday" "Sat" "S"] (dow java.util.Locale/US)))
      (is (= ["samedi" "sam." "S"] (dow java.util.Locale/FRENCH)))
      (is (= ["土曜日" "土" "土"] (dow java.util.Locale/JAPANESE)))
      (is (= ["zaterdag" "za" "Z"] (dow (java.util.Locale. "nl"))))
      (is (= "Day of the Week" (field java.time.temporal.ChronoField/DAY_OF_WEEK java.util.Locale/ROOT)))
      (is (= "day of the week" (field java.time.temporal.ChronoField/DAY_OF_WEEK java.util.Locale/US)))
      (is (= "jour de la semaine" (field java.time.temporal.ChronoField/DAY_OF_WEEK java.util.Locale/FRENCH)))
      (is (= "Tageshälfte" (field java.time.temporal.ChronoField/AMPM_OF_DAY java.util.Locale/GERMAN)))
      (is (= "year" (field java.time.temporal.ChronoField/YEAR java.util.Locale/US)))
      (is (= "Year" (field java.time.temporal.ChronoField/YEAR java.util.Locale/ROOT)))
      (is (= "EpochDay" (field java.time.temporal.ChronoField/EPOCH_DAY java.util.Locale/FRENCH))))))

;; A Locale is language, script, country and variant, printed and tagged as the
;; JDK does (every value as JDK 21 renders it).
(deftest locale-parts
  (let [row (fn [l] [(str l) (.toLanguageTag l) (.getLanguage l) (.getCountry l) (.getVariant l) (.getScript l)])]
    (is (= ["zh_TW_#Hant" "zh-Hant-TW" "zh" "TW" "" "Hant"] (row (java.util.Locale/forLanguageTag "zh-Hant-TW"))))
    (is (= ["" "und" "" "" "" ""] (row (java.util.Locale/forLanguageTag "und"))))
    (is (= ["en_US_POSIX" "en-US-POSIX" "en" "US" "POSIX" ""] (row (java.util.Locale. "en" "US" "POSIX"))))
    (is (= ["de_CH_x" "de-CH-x-lvariant-x" "de" "CH" "x" ""] (row (java.util.Locale. "de" "CH" "x"))))
    (is (= ["sr__#Latn" "sr-Latn" "sr" "" "" "Latn"] (row (java.util.Locale/forLanguageTag "sr-Latn"))))
    (is (= ["es_419" "es-419" "es" "419" "" ""] (row (java.util.Locale/forLanguageTag "es-419"))))
    (is (= ["en_US" "en-US" "en" "US" "" ""] (row (java.util.Locale. "EN" "us"))))
    (is (= ["fr_CA" "fr-CA" "fr" "CA" "" ""] (row (java.util.Locale/of "fr" "CA"))))
    (is (= (java.util.Locale. "en" "US" "POSIX") (java.util.Locale/forLanguageTag "en-US-POSIX")))
    (is (not= (java.util.Locale. "en" "US" "POSIX") java.util.Locale/US))))

;; A country falls back to its language for names, and carries its own number
;; and currency symbols where the JDK's differ (JDK 21).
(deftest country-locales
  (when (field-names-point?)
    (is (= "März" (.getDisplayName java.time.Month/MARCH java.time.format.TextStyle/FULL java.util.Locale/GERMANY)))
    (is (= "Jahr" (.getDisplayName java.time.temporal.ChronoField/YEAR (java.util.Locale. "de" "AT"))))
    (is (= "1\u00a0234\u00a0567,50" (String/format (java.util.Locale. "de" "AT") "%,.2f" (to-array [1234567.5]))))
    (is (= "1’234’567.50" (String/format (java.util.Locale. "de" "CH") "%,.2f" (to-array [1234567.5]))))
    (is (= "1,234,567.50" (String/format (java.util.Locale. "es" "MX") "%,.2f" (to-array [1234567.5]))))
    (is (= "€\u00a01.234,50" (.format (java.text.NumberFormat/getCurrencyInstance (java.util.Locale. "de" "AT")) 1234.5)))
    (is (= "$1,234.50" (.format (java.text.NumberFormat/getCurrencyInstance (java.util.Locale. "es" "MX")) 1234.5)))
    (is (= "CHF\u00a01’234.50" (.format (java.text.NumberFormat/getCurrencyInstance (java.util.Locale. "de" "CH")) 1234.5)))))

;; Locale display names, in the default display locale (en) and in the bundled
;; ones, as JDK 21 renders them; a display locale with no table reads its
;; language's, then ROOT's (English).
(deftest locale-display-names
  (let [de-ch (java.util.Locale/forLanguageTag "de-CH") tw (java.util.Locale/forLanguageTag "zh-Hant-TW")
        posix (java.util.Locale. "en" "US" "POSIX")]
    (is (= "German (Germany)" (.getDisplayName java.util.Locale/GERMANY)))
    (is (= "French" (.getDisplayLanguage java.util.Locale/FRANCE)))
    (is (= "Japan" (.getDisplayCountry java.util.Locale/JAPAN)))
    (is (= "Chinese (Traditional, Taiwan)" (.getDisplayName tw)))
    (is (= "English (United States, Computer)" (.getDisplayName posix)))
    (is (= "English (United States, POSIX)" (.getDisplayName posix java.util.Locale/ROOT)))
    (is (= "allemand (Suisse)" (.getDisplayName de-ch java.util.Locale/FRENCH)))
    (is (= "Deutsch (Schweiz)" (.getDisplayName de-ch (java.util.Locale. "de" "AT"))))
    (is (= "中国語 (繁体字、台湾)" (.getDisplayName tw java.util.Locale/JAPANESE)))
    (is (= "中文 (繁体，台湾)" (.getDisplayName tw java.util.Locale/CHINESE)))
    (is (= "xx (QQ)" (.getDisplayName (java.util.Locale. "xx" "QQ"))))
    (is (= "France" (.getDisplayName (java.util.Locale. "" "FR"))))
    (is (= "" (.getDisplayName java.util.Locale/ROOT)))
    (is (= "Traditional" (.getDisplayScript tw)))
    (is (= "Computer" (.getDisplayVariant posix)))))

(deftest locale-display-names-regions
  (let [de java.util.Locale/GERMANY tw (java.util.Locale/forLanguageTag "zh-Hant-TW")]
    (is (= "德文 (德國)" (.getDisplayName de (java.util.Locale/forLanguageTag "zh-HK"))))
    (is (= "德文 (德國)" (.getDisplayName de java.util.Locale/TAIWAN)))
    (is (= "中文 (繁體字，台灣)" (.getDisplayName tw (java.util.Locale/forLanguageTag "zh-HK"))))
    (is (= "德语 (德国)" (.getDisplayName de java.util.Locale/PRC)))
    (is (= "chinois (idéogrammes han traditionnels, Taïwan)" (.getDisplayName tw (java.util.Locale. "fr" "CA"))))
    (is (= "latín (Estados Unidos)" (.getDisplayName (java.util.Locale/forLanguageTag "und-Latn-US") (java.util.Locale. "es" "MX"))))
    (is (= "Latin (United States)" (.getDisplayName (java.util.Locale/forLanguageTag "und-Latn-US"))))
    (is (= "Mongolian (Mongolian)" (.getDisplayName (java.util.Locale/forLanguageTag "mn-Mong"))))
    (is (= "Cantonese" (.getDisplayName (java.util.Locale/forLanguageTag "yue"))))
    (is (= "Spanish (Latin America)" (.getDisplayName (java.util.Locale/forLanguageTag "es-419"))))
    (is (= "world" (.getDisplayName (java.util.Locale. "" "001"))))
    (is (= ["zh_TW" "zh_CN"] [(str java.util.Locale/TAIWAN) (str java.util.Locale/PRC)]))))

;; A [...] section in an ofPattern pattern is optional: it parses when the input
;; carries it and is skipped when it doesn't. Values from the reference.
(deftest optional-sections
  (let [p (fn [s] (DateTimeFormatter/ofPattern s))
        ldt (fn [s pat] (str (LocalDateTime/parse s (p pat))))
        lt (fn [s pat] (str (java.time.LocalTime/parse s (p pat))))]
    (is (= "2026-12-01T13:00:00.123456" (ldt "2026-12-01 13:00:00.123456" "yyyy-MM-dd HH:mm:ss[.SSSSSS]")))
    (is (= "2026-12-01T13:00:00.987654" (ldt "2026-12-01 13:00:00.987654" "yyyy-MM-dd HH:mm:ss[.SSSSSS]")))
    (is (= "13:00:00.123456" (lt "13:00:00.123456" "HH:mm:ss[.SSSSSS]")))
    (is (= "13:00:00.123" (lt "13:00:00.123" "HH:mm:ss[.SSS]")))
    (is (= "2026-12-01T13:00:00.123" (ldt "2026-12-01 13:00:00.123" "yyyy-MM-dd HH:mm:ss[.SSS]")))
    ;; the section absent from the input
    (is (= "2026-12-01T13:00" (ldt "2026-12-01 13:00:00" "yyyy-MM-dd HH:mm:ss[.SSSSSS]")))
    (is (= "13:00" (lt "13:00:00" "HH:mm:ss[.SSSSSS]")))
    (is (= "2026-12-01T13:00" (ldt "2026-12-01 13:00" "yyyy-MM-dd HH:mm[:ss][.SSS]")))
    (is (= "2026-12-01T13:00:05.120" (ldt "2026-12-01 13:00:05.120" "yyyy-MM-dd HH:mm[:ss][.SSS]")))
    ;; the fixed fraction is unchanged
    (is (= "2026-12-01T13:00:00.123456" (ldt "2026-12-01 13:00:00.123456" "yyyy-MM-dd HH:mm:ss.SSSSSS")))
    ;; the strict TemporalQuery arity
    (let [q (reify java.time.temporal.TemporalQuery (queryFrom [_ t] (LocalDateTime/from t)))
          f (p "yyyy-MM-dd HH:mm:ss[.SSSSSS]")]
      (is (= "2026-12-01T13:00:00.123456" (str (.parse f "2026-12-01 13:00:00.123456" q))))
      (is (= "2026-12-01T13:00" (str (.parse f "2026-12-01 13:00:00" q)))))))

;; A [...] section prints without its brackets when the value has every field
;; the section names, and is left out otherwise. Values from the reference.
(deftest optional-sections-format
  (let [fmt (fn [pat v] (.format (DateTimeFormatter/ofPattern pat) v))
        ldt (LocalDateTime/of 2026 12 1 13 0 5 123456000)
        ld (LocalDate/of 2026 12 1)
        lt (java.time.LocalTime/of 13 0 5 123456000)
        odt (java.time.OffsetDateTime/of ldt (java.time.ZoneOffset/ofHours 11))
        zdt (java.time.ZonedDateTime/of ldt (java.time.ZoneId/of "Australia/Sydney"))]
    (is (= "2026-12-01 13:00:05.123456" (fmt "yyyy-MM-dd HH:mm:ss[.SSSSSS]" ldt)))
    (is (= "2026-12-01" (fmt "yyyy-MM-dd[ HH:mm]" ld)))
    (is (= "13:00" (fmt "HH:mm[ yyyy-MM-dd]" lt)))
    (is (= "2026-12-01T13:00" (fmt "yyyy-MM-dd'T'HH:mm[XXX]" ldt)))
    (is (= "2026-12-01T13:00+11:00" (fmt "yyyy-MM-dd'T'HH:mm[XXX]" odt)))
    (is (= "13:00" (fmt "HH:mm[Z]" ldt)))
    (is (= "2026-12-01 13:00 Australia/Sydney" (fmt "yyyy-MM-dd HH:mm[ VV]" zdt)))
    (is (= "2026-12-01 13:00" (fmt "yyyy-MM-dd HH:mm[ VV]" odt)))
    (is (= "2026-12-01 13:00" (fmt "yyyy-MM-dd HH:mm[ VV]" ldt)))
    ;; nested: the inner section decides only itself
    (is (= "2026-12-01 13:00:05" (fmt "yyyy-MM-dd[ HH:mm[:ss]]" ldt)))
    (is (= "2026-12-01" (fmt "yyyy-MM-dd[ HH:mm[:ss]]" ld)))
    (is (= "2026-12-01T" (fmt "yyyy-MM-dd['T'[HH:mm]]" ld)))
    (is (= "" (fmt "[yyyy HH]" ld)))
    ;; quoted brackets are text; a section of literals prints; an unclosed one runs to the end
    (is (= "[2026]" (fmt "'['yyyy']'" ld)))
    (is (= "2026-12" (fmt "yyyy[-]MM" ld)))
    (is (= "2026-12" (fmt "yyyy[-MM" ld)))
    ;; what it prints, it parses back
    (let [f (DateTimeFormatter/ofPattern "yyyy-MM-dd HH:mm:ss[.SSSSSS]")]
      (is (= ldt (LocalDateTime/parse (.format f ldt) f))))))


;; --- the port-study findings (JVM-certified values) --------------------------
(deftest pattern-proleptic-year-u
  (let [f (fn [p v] (.format (DateTimeFormatter/ofPattern p) v))]
    (is (= "20260307" (f "uuuuMMdd" (LocalDate/of 2026 3 7))))
    (is (= "2026-03-07" (f "uuuu-MM-dd" (LocalDate/of 2026 3 7))))
    (is (= "March 7, 2026" (f "MMMM d, uuuu" (LocalDate/of 2026 3 7))))
    (is (= "16-Dec-2026" (f "dd-MMM-uuuu" (LocalDate/of 2026 12 16))))
    (is (= "-0001" (f "uuuu" (LocalDate/of -1 3 7))))
    (is (= "0001" (f "yyyy" (LocalDate/of 0 3 7))))
    (is (= "+12345" (f "uuuu" (LocalDate/of 12345 3 7))))
    (is (= "12345" (f "uuuuu" (LocalDate/of 12345 3 7))))
    (is (= (LocalDate/of 2026 3 7)
           (LocalDate/parse "20260307" (DateTimeFormatter/ofPattern "uuuuMMdd"))))
    (is (= (LocalDate/of -1 3 7)
           (LocalDate/parse "-0001-03-07" (DateTimeFormatter/ofPattern "uuuu-MM-dd"))))
    (is (= (LocalDate/of 2026 3 7)
           (LocalDate/parse "26-03-07" (DateTimeFormatter/ofPattern "uu-MM-dd"))))))

(deftest month-name-parsing
  (let [p (fn [s] (DateTimeFormatter/ofPattern s))
        en (fn [s] (DateTimeFormatter/ofPattern s java.util.Locale/ENGLISH))]
    (is (= (LocalDate/of 2026 12 16)
           (LocalDate/parse "16-Dec-2026" (en "dd-MMM-yyyy"))))
    (is (= (LocalDate/of 2026 3 7)
           (LocalDate/parse "March 7, 2026" (p "MMMM d, yyyy"))))
    (is (= (LocalDate/of 2026 3 7)
           (LocalDate/parse "07Mar2026" (p "ddMMMyyyy"))))
    (is (= (LocalDate/of 2026 3 7)
           (LocalDate/parse "7Mar26" (p "dMMMyy"))))
    (is (= (YearMonth/of 2026 3)
           (YearMonth/parse "Mar26" (en "MMMyy"))))
    ;; month names in another locale, and a bad one throws rather than rolling
    (is (= (LocalDate/of 2026 3 7)
           (LocalDate/parse "7 mars 2026" (DateTimeFormatter/ofPattern "d MMMM yyyy" java.util.Locale/FRENCH))))
    (is (thrown? java.time.format.DateTimeParseException
                 (LocalDate/parse "7 Nope 2026" (DateTimeFormatter/ofPattern "d MMMM yyyy"))))))

(deftest year-month-format-and-field-checks
  (let [f (fn [p v] (.format (DateTimeFormatter/ofPattern p) v))]
    (is (= "03" (f "MM" (YearMonth/of 2026 3))))
    (is (= "03 26" (f "MM yy" (YearMonth/of 2026 3))))
    (is (= "Mar26" (.format (DateTimeFormatter/ofPattern "MMMyy" java.util.Locale/ENGLISH)
                            (YearMonth/of 2026 3))))
    (is (thrown? java.time.temporal.UnsupportedTemporalTypeException
                 (f "yyyyMMdd" (YearMonth/of 2026 3))))
    (is (thrown? java.time.temporal.UnsupportedTemporalTypeException
                 (f "yyyyMMdd" (LocalTime/of 9 5 3 123456789))))
    (is (thrown? java.time.temporal.UnsupportedTemporalTypeException
                 (f "yyyyMMdd" (Instant/parse "2026-03-07T09:05:03.123456789Z"))))
    ;; optional sections still skip fields the value lacks
    (is (= "2026-03" (f "yyyy-MM[dd]" (YearMonth/of 2026 3))))
    (is (= "03" (f "MM[dd]" (YearMonth/of 2026 3))))))

(deftest parse-requires-the-targets-fields
  (let [p (fn [s] (DateTimeFormatter/ofPattern s))]
    (is (= (LocalDate/of 2026 3 7) (LocalDate/parse "20260307" (p "uuuuMMdd"))))
    (is (thrown? java.time.format.DateTimeParseException
                 (LocalDateTime/parse "20260307" (p "uuuuMMdd"))))
    (is (thrown? java.time.format.DateTimeParseException
                 (LocalTime/parse "20260307" (p "uuuuMMdd"))))
    (is (thrown? java.time.format.DateTimeParseException
                 (java.time.ZonedDateTime/parse "20260307" (p "uuuuMMdd"))))
    (is (thrown? java.time.format.DateTimeParseException
                 (LocalDate/parse "2026-03" (p "uuuu-MM"))))
    (is (= (LocalDateTime/of 2026 3 7 7 0) (LocalDateTime/parse "2026-03-07T07" (p "uuuu-MM-dd'T'HH"))))))

(deftest resolver-style
  (let [strict (fn [p] (.withResolverStyle (DateTimeFormatter/ofPattern p) ResolverStyle/STRICT))
        smart (fn [p] (.withResolverStyle (DateTimeFormatter/ofPattern p) ResolverStyle/SMART))
        lenient (fn [p] (.withResolverStyle (DateTimeFormatter/ofPattern p) ResolverStyle/LENIENT))]
    (is (= (LocalDate/of 2026 2 28) (LocalDate/parse "2026-02-28" (strict "uuuu-MM-dd"))))
    (is (thrown? java.time.format.DateTimeParseException
                 (LocalDate/parse "2026-02-30" (strict "uuuu-MM-dd"))))
    ;; strict mode needs the proleptic year u, not year-of-era y
    (is (thrown? java.time.format.DateTimeParseException
                 (LocalDate/parse "2026-02-28" (strict "yyyy-MM-dd"))))
    (is (= (LocalDate/of 2026 2 28) (LocalDate/parse "2026-02-30" (smart "uuuu-MM-dd"))))
    (is (= (LocalDate/of 2026 3 2) (LocalDate/parse "2026-02-30" (lenient "uuuu-MM-dd"))))
    (is (= (LocalDate/of 2027 1 1) (LocalDate/parse "2026-13-01" (lenient "uuuu-MM-dd"))))
    (is (thrown? java.time.format.DateTimeParseException
                 (LocalDate/parse "2026-13-01" (strict "uuuu-MM-dd"))))
    ;; the strictness reaches the .parse TemporalAccessor path too
    (let [q (reify java.time.temporal.TemporalQuery (queryFrom [_ t] (LocalDate/from t)))]
      (is (thrown? java.time.format.DateTimeParseException
                   (.parse (strict "uuuu-MM-dd") "2026-02-30" q)))
      (is (= (LocalDate/of 2026 2 28) (.parse (smart "uuuu-MM-dd") "2026-02-30" q))))
    (is (= "STRICT" (str ResolverStyle/STRICT)))
    (is (= ["STRICT" "SMART" "LENIENT"] (mapv str (ResolverStyle/values))))
    (is (= ResolverStyle/STRICT (.getResolverStyle (strict "uuuu-MM-dd"))))
    (is (= ResolverStyle/SMART (.getResolverStyle (DateTimeFormatter/ofPattern "uuuu-MM-dd"))))
    (is (instance? java.time.format.ResolverStyle ResolverStyle/STRICT))))

;; deps.edn claims TimeZone members as "Class#member", so a program that only
;; names core's TimeZone still loads this library on the first such call
;; (jolt#2421). Each claimed member has to be one the library registers.
(deftest timezone-members-deps-claims
  (let [provides (:jolt/provides (clojure.edn/read-string (slurp "deps.edn")))
        claims (filter #(clojure.string/starts-with? % "java.util.TimeZone#")
                       (get provides 'jolt.time.fmt))
        tz (java.util.TimeZone/getTimeZone "America/New_York")]
    (is (= ["java.util.TimeZone#getDisplayName" "java.util.TimeZone#SHORT" "java.util.TimeZone#LONG"]
           (vec claims)))
    (is (= ["java.time.ZoneOffset"] (vec (get provides 'jolt.time.zone-offset))))
    (is (some #{"java.time.ZoneId"} (get provides 'jolt.time.zones)))
    (is (some #{"java.time.ZonedDateTime"} (get provides 'jolt.time.zoned)))
    (is (some #{"java.time.LocalDate#atStartOfDay"} (get provides 'jolt.time.zoned)))
    (is (some #{"java.util.Locale"} (get provides 'jolt.time.locale)))
    (is (= [0 1] [java.util.TimeZone/SHORT java.util.TimeZone/LONG]))
    (is (= ["Eastern Standard Time" "Eastern Standard Time" "EDT" "Nordamerikanische Ostküsten-Normalzeit"]
           [(.getDisplayName tz) (.getDisplayName tz java.util.Locale/US)
            (.getDisplayName tz true java.util.TimeZone/SHORT)
            (.getDisplayName tz false java.util.TimeZone/LONG java.util.Locale/GERMAN)]))))

;; Year.parse reads one to nine digits with an optional sign, where a uuuu pattern
;; wants four or a sign. JVM-certified on JDK 21.
(deftest year-parse-any-width
  (let [parse #(try (.getValue (java.time.Year/parse %))
                    (catch java.time.format.DateTimeParseException e (.getMessage e)))]
    (is (= [0 0 1 12 123 2024 12345 999999999 -1 -123 0 -999999999 2024 123 0]
           (mapv parse ["0" "0000" "0001" "12" "123" "2024" "12345" "999999999" "-1" "-123" "-0" "-999999999"
                        "+2024" "+123" "+0"])))
    (is (= ["Text '1234567890' could not be parsed, unparsed text found at index 9"
            "Text '+1000000000' could not be parsed, unparsed text found at index 10"
            "Text '20a4' could not be parsed, unparsed text found at index 2"
            "Text '' could not be parsed at index 0"
            "Text '+-1' could not be parsed at index 1"]
           (mapv parse ["1234567890" "+1000000000" "20a4" "" "+-1"])))))

(deftest month-day-parse-checks-the-day
  (let [parse #(try (str (%)) (catch java.time.DateTimeException e (.getMessage e)))
        md (java.time.format.DateTimeFormatter/ofPattern "MM-dd")]
    (is (= ["--02-29" "--12-31" "--02-29"]
           [(parse #(java.time.MonthDay/parse "--02-29")) (parse #(java.time.MonthDay/parse "--12-31"))
            (parse #(java.time.MonthDay/parse "02-29" md))]))
    (is (= [true true true]
           (mapv #(clojure.string/includes? (parse %) "Unable to obtain MonthDay from TemporalAccessor: {")
                 [#(java.time.MonthDay/parse "--02-30") #(java.time.MonthDay/parse "--04-31")
                  #(java.time.MonthDay/parse "02-30" md)])))))
