(ns jolt.time.zoned-test
  "Stage 5b gate: ZonedDateTime, OffsetDateTime, OffsetTime, Clock, atZone/atOffset.
  JVM-certified values. Run under JOLT_NO_JAVA_TIME=1."
  (:require [clojure.test :refer [deftest is]]
            [jolt.time.zones]
            [jolt.time.zoned])
  (:import [java.time ZonedDateTime OffsetDateTime OffsetTime LocalDateTime LocalTime LocalDate Instant ZoneId ZoneOffset Clock]
           [java.time.format DateTimeFormatter]))

(deftest zoned-date-time
  (let [ldt (LocalDateTime/of 2020 1 15 12 0 0)
        z (.atZone ldt (ZoneId/of "America/New_York"))]
    (is (= "2020-01-15T12:00-05:00[America/New_York]" (str z)))
    (is (= -18000 (.getTotalSeconds (.getOffset z))))
    (is (= "America/New_York" (.getId (.getZone z))))
    (is (= "2020-01-15T17:00:00Z" (str (.toInstant z))))
    (is (= "2020-01-15T12:00" (str (.toLocalDateTime z)))))
  ;; withZoneSameInstant keeps the instant, changes wall time
  (let [z (.atZone (LocalDateTime/of 2020 7 1 12 0) (ZoneId/of "America/New_York"))
        paris (.withZoneSameInstant z (ZoneId/of "Europe/Paris"))]
    (is (= "2020-07-01T18:00+02:00[Europe/Paris]" (str paris))))
  (is (= "2020-07-06T10:59:13.417Z"
         (str (ZonedDateTime/parse "2020-07-06T10:59:13.417Z"))))
  (let [z (.atStartOfDay (LocalDate/of 2006 3 24) (ZoneId/of "America/New_York"))]
    (is (instance? ZonedDateTime z))
    (is (= "2006-03-24T00:00-05:00[America/New_York]" (str z)))))

(deftest offset-date-time
  (let [o (.atOffset (LocalDateTime/of 2020 1 15 12 0) (ZoneOffset/ofHours -5))]
    (is (= "2020-01-15T12:00-05:00" (str o)))
    (is (= "2020-01-15T17:00:00Z" (str (.toInstant o)))))
  (is (= "2020-07-06T10:59:13.417Z" (str (OffsetDateTime/parse "2020-07-06T10:59:13.417Z")))))

(defn- ex-class-name [f]
  (try (f) nil (catch Throwable e (.getName (class e)))))

;; OffsetDateTime/parse with one argument is ISO_OFFSET_DATE_TIME: the offset is
;; Z, +hh, +hh:mm or +hh:mm:ss and is required; anything else throws
;; DateTimeParseException. Expected values are the JDK's.
(deftest offset-date-time-parse-iso-shape
  (doseq [[s expected] [["2026-11-16T10:12:33.123+11:00" "2026-11-16T10:12:33.123+11:00"]
                        ["2026-11-16T10:12:33+11" "2026-11-16T10:12:33+11:00"]
                        ["2026-11-16T10:12:33+11:00:30" "2026-11-16T10:12:33+11:00:30"]
                        ["2026-11-16T10:12:33-05:30" "2026-11-16T10:12:33-05:30"]
                        ["2026-11-16T10:12:33z" "2026-11-16T10:12:33Z"]
                        ["2026-11-16t10:12:33Z" "2026-11-16T10:12:33Z"]
                        ["2026-11-16T10:12Z" "2026-11-16T10:12Z"]
                        ["2026-11-16T10:12:33.+11:00" "2026-11-16T10:12:33+11:00"]
                        ["+12026-11-16T10:12:33+11:00" "+12026-11-16T10:12:33+11:00"]
                        ["2024-02-29T23:59:59.999999999-18:00" "2024-02-29T23:59:59.999999999-18:00"]
                        ["-2026-11-16T10:12:33Z" "-2026-11-16T10:12:33Z"]
                        ["+002026-11-16T10:12:33Z" "2026-11-16T10:12:33Z"]
                        ["2026-11-16T10:12:33+17:59:59" "2026-11-16T10:12:33+17:59:59"]]]
    (is (= expected (str (OffsetDateTime/parse s))) s))
  (doseq [s ["2026-11-16T10:12:33.123+1100" "2026-11-16T10:12:33+110030" "2026-11-16T10:12:33-0530"
             "2026-11-16T10:12:33" "2026-11-16" "garbage" "" "2026-11-16T10:12:33+1:00"
             "2026-11-16T10:12:33+19:00" "2026-11-16T10:12:33+11:00[Australia/Sydney]"
             "2026-11-16T10:12:33.1234567891+11:00" "2026-11-16T10:12:33 +11:00"
             "2026-02-30T10:12:33Z" "2026-11-16T24:00:00Z" "2026-13-01T00:00Z" "2026-11-16T10:60Z"
             "2026-11-16T10:12:60Z" "2025-02-29T00:00Z"
             "2026-11-16T10:12:33+00:60" "2026-11-16T10:12:33+00:00:60" "2026-11-16T10:12:33+17:60"
             "12026-11-16T10:12:33Z" "+2026-11-16T10:12:33Z" "02026-11-16T10:12:33Z"]]
    (is (= "java.time.format.DateTimeParseException" (ex-class-name #(OffsetDateTime/parse s))) s)))

;; ZonedDateTime/parse with one argument is ISO_ZONED_DATE_TIME: an
;; ISO_OFFSET_DATE_TIME, then an optional [zone]. The offset is required, the
;; zone must exist, and the instant is read in the zone (or at the offset when
;; there is none). Expected values are the JDK's.
(deftest zoned-date-time-parse-iso-shape
  (doseq [[s expected] [["2020-01-01T00:00+01:00" "2020-01-01T00:00+01:00"]
                        ["2020-01-01T00:00Z" "2020-01-01T00:00Z"]
                        ["2020-01-01T00:00:00.5-05:30" "2020-01-01T00:00:00.500-05:30"]
                        ["2020-01-15T10:30:00+02:00[Europe/Paris]" "2020-01-15T09:30+01:00[Europe/Paris]"]
                        ["2020-07-15T10:30:00+02:00[Europe/Paris]" "2020-07-15T10:30+02:00[Europe/Paris]"]
                        ["2020-01-01T00:00Z[UTC]" "2020-01-01T00:00Z[UTC]"]
                        ["2020-01-01T00:00+01:00[UTC+01:00]" "2020-01-01T00:00+01:00[UTC+01:00]"]
                        ["2020-01-01T00:00+01:00[+01:00]" "2020-01-01T00:00+01:00"]]]
    (is (= expected (str (ZonedDateTime/parse s))) s))
  (doseq [s ["2020-01-01T00:00Z[Nope/Zone]" "2020-01-01T00:00[Europe/Paris]" "2020-01-01T00:00"
             "2020-01-01T00:00+0100" "2020-01-01" "garbage" "" "2020-01-01T00:00Z[Europe/Paris"
             "2020-01-01T00:00Z[]" "2020-01-01T00:00Z[EST]" "2020-01-01T00:00Z[Europe/Paris]x"
             "2020-02-30T00:00Z[UTC]"]]
    (is (= "java.time.format.DateTimeParseException" (ex-class-name #(ZonedDateTime/parse s))) s)))

(deftest instant-atzone
  (let [i (Instant/parse "2020-07-06T10:59:13Z")]
    (is (= 1594033153 (.toEpochSecond (.atZone i (ZoneId/of "Europe/Paris")))))
    (is (= "2020-07-06T12:59:13+02:00[Europe/Paris]" (str (.atZone i (ZoneId/of "Europe/Paris")))))))

(deftest clock
  (let [c (java.time.Clock/fixed (Instant/ofEpochMilli 0) (ZoneId/of "UTC"))]
    (is (= 0 (.millis c)))
    (is (= "1970-01-01T00:00:00Z" (str (.instant c))))))

;; --- `now` answers in a zone --------------------------------------------------
;; The value types live in core, which has no zone layer, so core's `now` split
;; epoch millis into fields with no offset applied: LocalDate/now answered the
;; UTC date on every machine and ignored a zone even when handed one. Fixed
;; clocks make this machine-independent — the same instant read in three zones.

(def ^:private fixed-instant (Instant/parse "2026-08-23T21:30:00Z"))

(deftest local-now-honours-its-zone
  (let [syd (Clock/fixed fixed-instant (ZoneId/of "Australia/Sydney"))   ; +10:00
        nyc (Clock/fixed fixed-instant (ZoneId/of "America/New_York"))   ; -04:00
        utc (Clock/fixed fixed-instant (ZoneId/of "UTC"))]
    (is (= "2026-08-24" (str (LocalDate/now syd))))
    (is (= "2026-08-23" (str (LocalDate/now nyc))))
    (is (= "2026-08-23" (str (LocalDate/now utc))))
    (is (= "07:30" (str (LocalTime/now syd))))
    (is (= "17:30" (str (LocalTime/now nyc))))
    (is (= "21:30" (str (LocalTime/now utc))))
    (is (= "2026-08-24T07:30" (str (LocalDateTime/now syd))))
    (is (= "2026-08-23T17:30" (str (LocalDateTime/now nyc))))))

(deftest offset-now-carries-the-zones-offset
  ;; OffsetDateTime/now hardcoded a +00:00 offset, so it read as UTC-labelled
  ;; wall clock whatever zone it was asked about
  (is (= "2026-08-24T07:30+10:00"
         (str (OffsetDateTime/now (Clock/fixed fixed-instant (ZoneId/of "Australia/Sydney"))))))
  (is (= "2026-08-23T17:30-04:00"
         (str (OffsetDateTime/now (Clock/fixed fixed-instant (ZoneId/of "America/New_York")))))))

(deftest now-family-agrees-with-zoned
  ;; every member of the family must describe the same moment as ZonedDateTime/now,
  ;; which was the only one that already honoured a zone
  (let [clk (Clock/fixed fixed-instant (ZoneId/of "Australia/Sydney"))
        zdt (ZonedDateTime/now clk)]
    (is (= (str (.toLocalDate zdt)) (str (LocalDate/now clk))))
    (is (= (str (.toLocalTime zdt)) (str (LocalTime/now clk))))
    (is (= (str (.toLocalDateTime zdt)) (str (LocalDateTime/now clk))))))

(deftest now-accepts-a-bare-zone-argument
  ;; LocalDate.now(ZoneId) is a real JVM arity, and it used to be silently
  ;; ignored rather than rejected
  (is (some? (LocalDate/now (ZoneId/of "Australia/Sydney"))))
  (is (some? (LocalTime/now (ZoneId/of "Australia/Sydney"))))
  (is (some? (LocalDateTime/now (ZoneId/of "Australia/Sydney"))))
  (is (some? (OffsetDateTime/now (ZoneId/of "Australia/Sydney")))))

(deftest now-reads-a-programs-own-clock
  ;; a proxy of Clock, and an offset or a tick over one, read the proxy's instant
  ;; and zone; they read the wall clock
  (let [syd (ZoneId/of "Australia/Sydney")
        c   (proxy [Clock] [] (getZone [] syd) (instant [] (Instant/ofEpochSecond 0 5)))
        hour (java.time.Duration/ofHours 1)
        sec  (java.time.Duration/ofSeconds 1)]
    (is (= ["1970-01-01T00:00:00.000000005Z" "1970-01-01" "10:00:00.000000005"
            "1970-01-01T10:00:00.000000005"
            "1970-01-01T10:00:00.000000005+10:00[Australia/Sydney]"
            "1970-01-01T10:00:00.000000005+10:00" "10:00:00.000000005+10:00"]
           (mapv str [(Instant/now c) (LocalDate/now c) (LocalTime/now c) (LocalDateTime/now c)
                      (ZonedDateTime/now c) (OffsetDateTime/now c) (OffsetTime/now c)])))
    (is (= "1970-01-01T01:00:00.000000005Z" (str (.instant (Clock/offset c hour)))))
    (is (= "1970-01-01T11:00:00.000000005" (str (LocalDateTime/now (Clock/offset c hour)))))
    (is (= "1970-01-01T00:00:00Z" (str (.instant (Clock/tick c sec)))))
    (is (= syd (.getZone (Clock/offset c hour)))))
  ;; withZone on a derived clock asks its base for one
  (let [c (proxy [Clock] []
            (getZone [] ZoneOffset/UTC)
            (instant [] (Instant/ofEpochSecond 0))
            (withZone [z] (Clock/fixed (Instant/ofEpochSecond 7) z)))
        later (.withZone (Clock/offset c (java.time.Duration/ofSeconds 1)) (ZoneId/of "Asia/Kolkata"))]
    (is (= "1970-01-01T00:00:08Z" (str (.instant later))))
    (is (= "1970-01-01T05:30:08" (str (LocalDateTime/now later))))))

(deftest now-refuses-what-is-no-clock-or-zone
  (let [t (fn [f x] (try (f x) :answered
                         (catch Exception e [(.getSimpleName (class e)) (ex-message e)])))
        no-overload ["IllegalArgumentException" "No matching method now found taking 1 args"]
        nows [#(ZonedDateTime/now %) #(OffsetDateTime/now %) #(OffsetTime/now %)
              #(LocalDate/now %) #(LocalTime/now %) #(LocalDateTime/now %)]]
    (doseq [f nows]
      ;; the message is "clock" or "zone", by the overload reflection finds first
      (is (= "NullPointerException" (first (t f nil))))
      (is (= no-overload (t f "UTC")))
      (is (= no-overload (t f 5))))
    (is (= ["NullPointerException" "clock"] (t #(Instant/now %) nil)))
    (is (= "ClassCastException" (first (t #(Instant/now %) 5))))
    (is (= "ClassCastException" (first (t #(Instant/now %) (ZoneId/of "UTC")))))
    (doseq [f [#(Clock/offset % (java.time.Duration/ofSeconds 1)) #(Clock/tick % (java.time.Duration/ofSeconds 1))]]
      (is (= ["NullPointerException" "baseClock"] (t f nil)))
      (is (= "ClassCastException" (first (t f 5)))))))

(deftest offset-date-time-now-zone-args
  ;; Bare ZoneOffset and ZoneId arguments to OffsetDateTime/now take separate
  ;; fast-path branches in now-arg-odt and compute local date/time via
  ;; odt-from-ms-off; verify offset, instant proximity, local date, and
  ;; pre-epoch floor division rather than mere non-nil return values.
  (let [check-now (fn [zone expected-off-secs]
                    (let [d0 (LocalDate/now zone)
                          t0 (.toEpochMilli (Instant/now))
                          o  (OffsetDateTime/now zone)
                          t1 (.toEpochMilli (Instant/now))
                          d1 (LocalDate/now zone)
                          ms (.toEpochMilli (.toInstant o))]
                      (is (= expected-off-secs (.getTotalSeconds (.getOffset o))) (str zone))
                      (is (<= (- t0 5000) ms (+ t1 5000)) (str zone))
                      (is (or (= d0 (.toLocalDate o)) (= d1 (.toLocalDate o))) (str zone))))]
    ;; Bare ZoneOffset args (:jolt.time/zone-offset branch)
    (check-now (ZoneOffset/ofHoursMinutes 5 30) 19800)
    (check-now (ZoneOffset/ofHours -18) -64800)
    (check-now (ZoneOffset/ofHours 18) 64800)
    (check-now ZoneOffset/UTC 0)
    (check-now (ZoneOffset/ofHoursMinutesSeconds -3 -30 -15) -12615)
    (check-now (ZoneId/of "+05:30") 19800)
    ;; Bare fixed ZoneId args (:jolt.time/zone-id branch)
    (check-now (ZoneId/of "Asia/Kolkata") 19800)
    (check-now (ZoneId/of "UTC") 0)
    (check-now (ZoneId/of "UTC+05:30") 19800)
    (check-now (ZoneId/of "GMT-04:00") -14400)
    ;; Bare DST ZoneId args (:jolt.time/zone-id branch)
    (doseq [[id valid-offs] [["Australia/Sydney" #{36000 39600}]
                             ["America/New_York" #{-18000 -14400}]]]
      (let [z  (ZoneId/of id)
            d0 (LocalDate/now z)
            t0 (.toEpochMilli (Instant/now))
            o  (OffsetDateTime/now z)
            t1 (.toEpochMilli (Instant/now))
            d1 (LocalDate/now z)
            ms (.toEpochMilli (.toInstant o))
            off (.getOffset o)]
        (is (= (.getOffset (.getRules z) (.toInstant o)) off) id)
        (is (contains? valid-offs (.getTotalSeconds off)) id)
        (is (<= (- t0 5000) ms (+ t1 5000)) id)
        (is (or (= d0 (.toLocalDate o)) (= d1 (.toLocalDate o))) id)))
    ;; Pre-epoch / negative local-secs floor division in odt-from-ms-off
    (is (= "1969-12-31T19:00:00.500-05:00"
           (str (OffsetDateTime/now (Clock/fixed (Instant/parse "1970-01-01T00:00:00.500Z")
                                                 (ZoneOffset/ofHours -5))))))
    (is (= "1969-12-31T18:59:59.250-05:00"
           (str (OffsetDateTime/now (Clock/fixed (Instant/parse "1969-12-31T23:59:59.250Z")
                                                 (ZoneOffset/ofHours -5))))))
    (is (= "1970-01-01T01:59:59.250+02:00"
           (str (OffsetDateTime/now (Clock/fixed (Instant/parse "1969-12-31T23:59:59.250Z")
                                                 (ZoneOffset/ofHours 2))))))))

;; LocalDateTime/ofInstant and ofEpochSecond read a zone or an offset, so they
;; live here rather than in core's LocalDateTime (jolt-lang/jolt#1197). Values
;; certified against the JVM.
(deftest local-date-time-of-instant
  (let [i (Instant/parse "2026-09-29T12:34:56.123456789Z")]
    (is (= "2026-09-29T12:34:56.123456789" (str (LocalDateTime/ofInstant i ZoneOffset/UTC))))
    (is (= "2026-09-29T14:34:56.123456789" (str (LocalDateTime/ofInstant i (ZoneOffset/ofHours 2)))))
    ;; a named zone, on both sides of its DST change
    (is (= "2026-09-29T08:34:56.123456789" (str (LocalDateTime/ofInstant i (ZoneId/of "America/New_York")))))
    (is (= "2026-01-15T07:00"
           (str (LocalDateTime/ofInstant (Instant/parse "2026-01-15T12:00:00Z") (ZoneId/of "America/New_York")))))
    (is (= "2026-09-29T18:04:56.123456789" (str (LocalDateTime/ofInstant i (ZoneId/of "Asia/Kolkata")))))
    ;; the same answer as the atZone chain it is defined by
    (doseq [z [ZoneOffset/UTC (ZoneOffset/ofHours -7) (ZoneId/of "Europe/Paris")]]
      (is (= (.toLocalDateTime (.atZone i z)) (LocalDateTime/ofInstant i z))))))

;; LocalDate/ofInstant and LocalTime/ofInstant: the date and the time of the
;; same wall time. Values certified against JDK 25.
(deftest local-date-and-time-of-instant
  (let [i (Instant/parse "2026-09-29T23:34:56.123456789Z")
        neg (Instant/parse "1969-12-31T23:59:59.5Z")]
    (is (= "2026-09-29" (str (LocalDate/ofInstant i ZoneOffset/UTC))))
    (is (= "23:34:56.123456789" (str (LocalTime/ofInstant i ZoneOffset/UTC))))
    ;; an offset that moves the date forward, a zone that keeps it
    (is (= "2026-09-30" (str (LocalDate/ofInstant i (ZoneOffset/ofHours 2)))))
    (is (= "01:34:56.123456789" (str (LocalTime/ofInstant i (ZoneOffset/ofHours 2)))))
    (is (= "2026-09-29" (str (LocalDate/ofInstant i (ZoneId/of "America/New_York")))))
    (is (= "19:34:56.123456789" (str (LocalTime/ofInstant i (ZoneId/of "America/New_York")))))
    ;; an instant before the epoch
    (is (= "1969-12-31" (str (LocalDate/ofInstant neg ZoneOffset/UTC))))
    (is (= "23:59:59.500" (str (LocalTime/ofInstant neg ZoneOffset/UTC))))
    (doseq [z [ZoneOffset/UTC (ZoneOffset/ofHours -7) (ZoneId/of "Asia/Kolkata")]]
      (is (= (.toLocalDate (.atZone i z)) (LocalDate/ofInstant i z)))
      (is (= (.toLocalTime (.atZone i z)) (LocalTime/ofInstant i z))))))

(deftest local-date-time-of-epoch-second
  (is (= "2026-09-29T14:34:56" (str (LocalDateTime/ofEpochSecond 1790685296 0 (ZoneOffset/ofHours 2)))))
  (is (= "2026-09-29T12:34:56" (str (LocalDateTime/ofEpochSecond 1790685296 0 ZoneOffset/UTC))))
  (is (= "1969-12-31T20:30:00.000000005"
         (str (LocalDateTime/ofEpochSecond 0 5 (ZoneOffset/ofHoursMinutes -3 -30)))))
  (is (= "1970-01-01T13:59:59.999999999"
         (str (LocalDateTime/ofEpochSecond -1 999999999 (ZoneOffset/ofHours 14)))))
  ;; the JVM's parameter is a ZoneOffset, not a ZoneId
  (is (thrown? ClassCastException (LocalDateTime/ofEpochSecond 0 0 (ZoneId/of "Europe/Paris"))))
  (is (thrown-with-msg? java.time.DateTimeException #"NanoOfSecond"
        (LocalDateTime/ofEpochSecond 0 1000000000 ZoneOffset/UTC))))

;; compareTo answers what the JDK's does, magnitude included, and casts its
;; argument: ZoneOffset orders by DESCENDING total seconds; ZonedDateTime and
;; OffsetDateTime by epoch second, then the nano difference, then the local
;; date-time (whose date part is a field difference), then the zone id.
;; JVM-certified on JDK 20.
(deftest compare-to-jdk-order
  (let [utc ZoneOffset/UTC
        cce (fn [f] (try (f) (catch ClassCastException _ :cce)))]
    (is (= [10800 -10800 ["+05:00" "+02:00" "-01:00"] -895 -1 -1 26 -3 1 -1 -1 1
            [:cce :cce :cce :cce :cce]]
           [(compare (ZoneOffset/ofHours 2) (ZoneOffset/ofHours 5))
            (.compareTo (ZoneOffset/ofHours 5) (ZoneOffset/ofHours 2))
            (mapv str (sort [(ZoneOffset/ofHours 2) (ZoneOffset/ofHours 5) (ZoneOffset/ofHours -1)]))
            (compare (ZonedDateTime/of 2020 1 1 0 0 0 5 utc) (ZonedDateTime/of 2020 1 1 0 0 0 900 utc))
            (compare (ZonedDateTime/of 2020 1 1 0 0 0 0 utc) (ZonedDateTime/of 2020 1 1 0 0 1 0 utc))
            (compare (ZonedDateTime/of 2020 1 1 12 0 0 0 utc) (ZonedDateTime/of 2020 1 1 14 0 0 0 (ZoneOffset/ofHours 2)))
            (compare (ZonedDateTime/of 2020 1 1 12 0 0 0 (ZoneId/of "Europe/Paris")) (ZonedDateTime/of 2020 1 1 12 0 0 0 (ZoneOffset/ofHours 1)))
            (compare (OffsetDateTime/of 2020 1 1 0 0 0 0 utc) (OffsetDateTime/of 2023 5 1 0 0 0 0 utc))
            (compare (OffsetDateTime/of 2020 1 1 0 0 0 5 utc) (OffsetDateTime/of 2020 1 1 0 0 0 900 (ZoneOffset/ofHours 1)))
            (compare (OffsetDateTime/of 2020 1 1 12 0 0 0 utc) (OffsetDateTime/of 2020 1 1 14 0 0 0 (ZoneOffset/ofHours 2)))
            (compare (OffsetTime/of 10 0 0 0 utc) (OffsetTime/of 12 0 0 0 (ZoneOffset/ofHours 2)))
            (compare (OffsetTime/of 10 0 0 0 utc) (OffsetTime/of 9 0 0 0 utc))
            (mapv cce [#(.compareTo (ZoneOffset/ofHours 2) 1)
                       #(.compareTo (ZonedDateTime/of 2020 1 1 0 0 0 0 utc) 1)
                       #(.compareTo (OffsetDateTime/of 2020 1 1 0 0 0 0 utc) 1)
                       #(.compareTo (OffsetTime/of 10 0 0 0 utc) 1)
                       #(.compareTo (ZonedDateTime/of 2020 1 1 0 0 0 0 utc) (OffsetDateTime/of 2020 1 1 0 0 0 0 utc))])]))))

;; OffsetTime is a TemporalAccessor: the time-of-day fields and OFFSET_SECONDS
;; answer get/getLong/isSupported, date fields and units are unsupported.
;; Values as on JDK 21.
(deftest offset-time-temporal-accessor
  (let [t (OffsetTime/of 10 30 15 0 (ZoneOffset/ofHours 2))]
    (is (= [true true true false]
           [(.isSupported t java.time.temporal.ChronoField/HOUR_OF_DAY)
            (.isSupported t java.time.temporal.ChronoField/OFFSET_SECONDS)
            (.isSupported t java.time.temporal.ChronoUnit/HOURS)
            (.isSupported t java.time.temporal.ChronoField/MONTH_OF_YEAR)]))
    (is (= false (.isSupported t java.time.temporal.ChronoUnit/DAYS)))
    (is (= 30 (.get t java.time.temporal.ChronoField/MINUTE_OF_HOUR)))
    (is (= 7200 (.get t java.time.temporal.ChronoField/OFFSET_SECONDS)))
    (is (= 37815000000000 (.getLong t java.time.temporal.ChronoField/NANO_OF_DAY)))
    (is (thrown? Exception (.get t java.time.temporal.ChronoField/MONTH_OF_YEAR)))))

;; --- OffsetDateTime fast-path edge cases -------------------------------------

(deftest offset-date-time-parse-and-to-string-edge-cases
  ;; Fractional seconds (3/6/9 digit grouping), proleptic/extended years, and
  ;; Z / ±HH / ±HH:MM / ±HH:MM:SS offset formatting + round-trip.
  (doseq [[input expected]
          [["0000-02-29T00:00Z"                   "0000-02-29T00:00Z"]
           ["0005-01-02T03:04:05Z"                "0005-01-02T03:04:05Z"]
           ["-0001-12-31T23:59:59.5Z"             "-0001-12-31T23:59:59.500Z"]
           ["-0004-02-29T12:00+00:00:01"          "-0004-02-29T12:00+00:00:01"]
           ["-0400-02-29T12:00-00:00:01"          "-0400-02-29T12:00-00:00:01"]
           ["-999999999-01-01T00:00+18:00"        "-999999999-01-01T00:00+18:00"]
           ["+999999999-12-31T23:59:59.999999999-18:00" "+999999999-12-31T23:59:59.999999999-18:00"]
           ["2026-07-06T10:59:00.5Z"              "2026-07-06T10:59:00.500Z"]
           ["2026-07-06T10:59:00.05Z"             "2026-07-06T10:59:00.050Z"]
           ["2026-07-06T10:59:00.005Z"            "2026-07-06T10:59:00.005Z"]
           ["2026-07-06T10:59:00.0001Z"           "2026-07-06T10:59:00.000100Z"]
           ["2026-07-06T10:59:00.000001Z"         "2026-07-06T10:59:00.000001Z"]
           ["2026-07-06T10:59:00.0000001Z"        "2026-07-06T10:59:00.000000100Z"]
           ["2026-07-06T10:59:00.000000001Z"      "2026-07-06T10:59:00.000000001Z"]
           ["2026-07-06T10:59:13.417234+05:30"    "2026-07-06T10:59:13.417234+05:30"]
           ["2026-07-06T10:59:13.123456789+12:45" "2026-07-06T10:59:13.123456789+12:45"]
           ["2026-07-06T10:59:13-00:00"           "2026-07-06T10:59:13Z"]
           ["2026-07-06T10:59:13+00"              "2026-07-06T10:59:13Z"]
           ["2026-07-06T10:59:13+18:00:00"        "2026-07-06T10:59:13+18:00"]
           ["2026-07-06T10:59:13-18:00:00"        "2026-07-06T10:59:13-18:00"]
           ["2026-07-06T10:59:13-17:59:59"        "2026-07-06T10:59:13-17:59:59"]
           ["2026-07-06T10:59:13+01:23"           "2026-07-06T10:59:13+01:23"]]]
    (let [o (OffsetDateTime/parse input)]
      (is (= expected (.toString o)) input)
      (is (= expected (str o)) input)
      (is (= o (OffsetDateTime/parse expected)) input)))
  ;; MIN / MAX constants render and round-trip identically
  (is (= "-999999999-01-01T00:00+18:00" (.toString OffsetDateTime/MIN)))
  (is (= "+999999999-12-31T23:59:59.999999999-18:00" (.toString OffsetDateTime/MAX)))
  ;; CharSequence (non-String) input still works
  (is (= "2026-07-06T10:59:13.417Z"
         (.toString (OffsetDateTime/parse (StringBuilder. "2026-07-06T10:59:13.417Z")))))
  ;; Additional invalid shapes
  (doseq [bad ["-001-01-01T00:00Z"
               "-1000000000-01-01T00:00Z"
               "+1000000000-01-01T00:00Z"
               "1900-02-29T00:00Z"
               "-0100-02-29T00:00Z"
               "2026-04-31T00:00Z"
               "2026-00-01T00:00Z"
               "2026-01-00T00:00Z"
               "2026-07-06T10:59.5Z"
               "2026-07-06T10:59:13+18:00:01"
               "2026-07-06T10:59:13-18:00:01"
               "2026-07-06T10:59:13+18:01"
               "2026-07-06T10:59:13Z "
               "2026-07-06T10:59:13+05:00x"]]
    (is (= "java.time.format.DateTimeParseException" (ex-class-name #(OffsetDateTime/parse bad))) bad)))

(deftest cached-zone-offset-tracks-dst-transitions-and-default-changes
  ;; America/New_York 2026 DST transitions:
  ;;   Spring forward: 2026-03-08T07:00:00Z (EST -05:00 -> EDT -04:00)
  ;;   Fall back:      2026-11-01T06:00:00Z (EDT -04:00 -> EST -05:00)
  (let [spring (.getEpochSecond (Instant/parse "2026-03-08T07:00:00Z"))
        fall   (.getEpochSecond (Instant/parse "2026-11-01T06:00:00Z"))
        ny     (ZoneId/of "America/New_York")
        off-at (fn [sec] (.getTotalSeconds (.getOffset (OffsetDateTime/now (Clock/fixed (Instant/ofEpochSecond sec) ny)))))]
    ;; Forward across spring transition (warms window before transition, must flip at exact second)
    (is (= [-18000 -18000 -18000 -14400 -14400 -14400]
           (mapv off-at [(- spring 7200) (- spring 3500) (dec spring) spring (inc spring) (+ spring 3600)])))
    ;; Backward across spring transition
    (is (= [-14400 -14400 -18000 -18000]
           (mapv off-at [(+ spring 10) spring (dec spring) (- spring 3600)])))
    ;; Forward across fall transition
    (is (= [-14400 -14400 -14400 -18000 -18000 -18000]
           (mapv off-at [(- fall 7200) (- fall 3500) (dec fall) fall (inc fall) (+ fall 3600)])))
    ;; Backward across fall transition
    (is (= [-18000 -18000 -14400 -14400]
           (mapv off-at [(+ fall 10) fall (dec fall) (- fall 3600)])))
    ;; Default-zone offset cache follows TimeZone/setDefault AND tracks DST
    (when (try (java.util.TimeZone/setDefault (java.util.TimeZone/getTimeZone "America/New_York")) true
               (catch Throwable _ false))
      (try
        (is (= [-18000 -18000 -18000 -14400 -14400]
               (mapv jolt.time.zones/default-zone-offset-at-sec
                     [(- spring 7200) (- spring 3500) (dec spring) spring (inc spring)])))
        (is (= [-14400 -14400 -14400 -18000 -18000]
               (mapv jolt.time.zones/default-zone-offset-at-sec
                     [(- fall 7200) (- fall 3500) (dec fall) fall (inc fall)])))
        ;; Switching TimeZone/setDefault invalidates OffsetDateTime/now immediately
        (java.util.TimeZone/setDefault (java.util.TimeZone/getTimeZone "Asia/Kolkata"))
        (is (= 19800 (.getTotalSeconds (.getOffset (OffsetDateTime/now)))))
        (java.util.TimeZone/setDefault (java.util.TimeZone/getTimeZone "UTC"))
        (is (= 0 (.getTotalSeconds (.getOffset (OffsetDateTime/now)))))
        (java.util.TimeZone/setDefault (java.util.TimeZone/getTimeZone "America/New_York"))
        (is (contains? #{-18000 -14400} (.getTotalSeconds (.getOffset (OffsetDateTime/now)))))
        (finally (java.util.TimeZone/setDefault nil))))))


;; --- local times at DST transitions (JVM-certified) ---------------------------
(deftest dst-gap-and-overlap-resolution
  (let [ny (ZoneId/of "America/New_York")
        london (ZoneId/of "Europe/London")
        paris (ZoneId/of "Europe/Paris")]
    ;; gap: New York 2026-03-08 02:30 does not exist; java.time moves it
    ;; forward by the gap (03:30 EDT)
    (is (= "2026-03-08T03:30-04:00[America/New_York]"
           (str (.atZone (LocalDateTime/parse "2026-03-08T02:30:00") ny))))
    (is (= "2026-03-08T07:30:00Z"
           (str (.toInstant (.atZone (LocalDateTime/parse "2026-03-08T02:30:00") ny)))))
    ;; overlap: the earlier/pre-transition offset wins
    (is (= "2026-11-01T01:30-04:00[America/New_York]"
           (str (.atZone (LocalDateTime/parse "2026-11-01T01:30:00") ny))))
    (is (= "2026-10-25T01:30+01:00[Europe/London]"
           (str (.atZone (LocalDateTime/parse "2026-10-25T01:30:00") london))))
    (is (= "2026-10-25T02:30+02:00[Europe/Paris]"
           (str (.atZone (LocalDateTime/parse "2026-10-25T02:30:00") paris))))
    ;; ZoneRules.getOffset(LocalDateTime) returns the before-transition offset
    ;; in both a gap and an overlap, as the JDK does
    (is (= -18000 (.getTotalSeconds (.getOffset (.getRules ny)
                                                (LocalDateTime/parse "2026-03-08T02:30:00")))))
    (is (= 3600 (.getTotalSeconds (.getOffset (.getRules london)
                                              (LocalDateTime/parse "2026-10-25T01:30:00")))))))

;; isBefore, isAfter and isEqual take their own class only: another is a
;; ClassCastException, even one that names an instant, and nil a
;; NullPointerException. JVM-certified on JDK 21.
(deftest comparisons-refuse-other-classes
  (let [off (ZoneOffset/ofHours 1)
        zdt (ZonedDateTime/of 2024 1 2 3 4 0 0 off)
        odt (OffsetDateTime/of 2024 1 2 3 4 0 0 off)
        ot (OffsetTime/of 3 4 0 0 off)
        values [zdt odt ot (.toInstant odt) (.toLocalDateTime odt) (.toLocalTime odt) "2024" 1 nil]
        answer (fn [f] (try (f) (catch ClassCastException _ :cce) (catch NullPointerException _ :npe)))
        answers (fn [x] (mapv (fn [o] [(answer #(.isBefore x o)) (answer #(.isAfter x o)) (answer #(.isEqual x o))])
                              values))
        same [false false true]
        cce [:cce :cce :cce]
        npe [:npe :npe :npe]]
    (is (= [same cce cce cce cce cce cce cce npe] (answers zdt)))
    (is (= [cce same cce cce cce cce cce cce npe] (answers odt)))
    (is (= [cce cce same cce cce cce cce cce npe] (answers ot)))
    (is (= [true false false]
           [(.isBefore zdt (.plusNanos zdt 1)) (.isAfter zdt (.plusNanos zdt 1)) (.isEqual zdt (.plusNanos zdt 1))]))
    (is (= [true false false]
           [(.isBefore odt (.plusNanos odt 1)) (.isAfter odt (.plusNanos odt 1)) (.isEqual odt (.plusNanos odt 1))]))
    (is (= [true false false]
           [(.isBefore ot (.plusNanos ot 1)) (.isAfter ot (.plusNanos ot 1)) (.isEqual ot (.plusNanos ot 1))]))
    ;; 02:04Z is the same instant of the day as 03:04+01:00
    (let [utc (OffsetTime/of 2 4 0 0 ZoneOffset/UTC)]
      (is (= [true false [true false] [false true]]
             [(.isEqual ot utc) (.isBefore ot utc)
              [(.isBefore ot (.plusNanos utc 1)) (.isAfter ot (.plusNanos utc 1))]
              [(.isBefore ot (.minusNanos utc 1)) (.isAfter ot (.minusNanos utc 1))]])))))
