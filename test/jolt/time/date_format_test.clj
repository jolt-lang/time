(ns jolt.time.date-format-test
  "java.text.SimpleDateFormat is core's, and reads this library's names through
  core's extension points. Core before 0.8.36 has no :zone-names point, so these
  have nothing to test there. Expectations read off JDK 21."
  (:require [clojure.test :refer [deftest is]]
            [jolt.host :as host]
            [jolt.time])
  (:import [java.text ParseException SimpleDateFormat]
           [java.util Date Locale TimeZone]))

(def ^:private names-zones?
  (try (some? (:name (host/extension-value :zone-names "zh")))
       (catch Exception _ false)))

(defn- sdf [pattern tag zone]
  (doto (SimpleDateFormat. pattern (Locale/forLanguageTag tag))
    (.setTimeZone (TimeZone/getTimeZone zone))))
(def ^:private winter (Date. 1767225600000))
(def ^:private summer (Date. 1782907506007))

(when names-zones?
  (deftest zone-names-print-in-the-locale
    (doseq [[tag zone expected]
            [["en" "America/New_York" ["EST|Eastern Standard Time" "EDT|Eastern Daylight Time"]]
             ["en" "PST" ["PST|Pacific Standard Time" "PDT|Pacific Daylight Time"]]
             ["en" "UTC" ["UTC|Coordinated Universal Time" "UTC|Coordinated Universal Time"]]
             ["en" "GMT+05:00" ["GMT+05:00|GMT+05:00" "GMT+05:00|GMT+05:00"]]
             ["en-GB" "America/New_York" ["GMT-05:00|Eastern Standard Time" "GMT-04:00|Eastern Daylight Time"]]
             ["zh" "America/New_York" ["EST|北美东部标准时间" "EDT|北美东部夏令时间"]]
             ["zh-CN" "Asia/Shanghai" ["CST|中国标准时间" "CST|中国标准时间"]]
             ["zh-SG" "Europe/London" ["GMT|格林尼治标准时间" "BST|英国夏令时间"]]
             ["zh-Hans-HK" "Asia/Dubai" ["GST|海湾标准时间" "GST|海湾标准时间"]]
             ["zh-Hans-MO" "Pacific/Honolulu" ["HAST|夏威夷-阿留申标准时间" "HAST|夏威夷-阿留申标准时间"]]
             ["zh-TW" "America/New_York" ["EST|東部標準時間" "EDT|東部夏令時間"]]
             ["zh-HK" "America/New_York" ["EST|北美東部標準時間" "EDT|北美東部夏令時間"]]]]
      (is (= expected (mapv #(.format (sdf "z|zzzz" tag zone) %) [winter summer])) (str tag " " zone))))

  (deftest zone-names-parse-in-the-locale
    (doseq [[tag text ms zone]
            [["en" "Pacific Standard Time" 1767254400000 "America/Los_Angeles"]
             ["en" "pacific daylight time" 1767250800000 "America/Los_Angeles"]
             ["en" "WET" 1767225600000 "Africa/Casablanca"]
             ["zh" "北美太平洋标准时间" 1767254400000 "America/Los_Angeles"]
             ["zh" "中国标准时间" 1767196800000 "Asia/Shanghai"]
             ["zh-TW" "台北標準時間" 1767196800000 "Asia/Taipei"]]]
      (let [f (sdf "yyyy-MM-dd zzzz" tag "Asia/Tokyo")]
        (is (= [ms zone] [(.getTime (.parse f (str "2026-01-01 " text))) (.getID (.getTimeZone f))]) text)))
    (is (thrown? ParseException (.parse (sdf "yyyy z" "en" "UTC") "2026 北美东部标准时间"))))

  (deftest the-other-text-is-the-locales-too
    (is (= "公元 上午 七月 周三 27" (.format (sdf "G a MMMM EEE w" "zh" "America/New_York") summer)))
    (is (= "d. C. a.\u00a0m. julio" (.format (sdf "G a MMMM" "es" "America/New_York") summer)))
    (is (= "AD am 53 2026" (.format (sdf "G a w YYYY" "en-GB" "America/New_York") (Date. 1798632000000))))
    (is (= 65100000 (.getTime (.parse (sdf "ah:mm" "zh" "America/New_York") "下午1:05"))))
    (is (= 1770267600000 (.getTime (.parse (sdf "d MMMM yyyy" "fr" "America/New_York") "5 février 2026"))))))
