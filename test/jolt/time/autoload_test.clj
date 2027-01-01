(ns jolt.time.autoload-test
  "What a program gets that requires nothing and only names java.time classes, so
  :jolt/provides loads the library a part at a time. Each case is a process of its
  own: this one has the whole library loaded."
  (:require [clojure.java.shell :as shell]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]))

(defn- jolt-command
  "The jolt running this suite, or the one on the PATH."
  []
  (let [c (.orElse (.command (.info (java.lang.ProcessHandle/current))) "jolt")]
    (if (= "jolt" (last (str/split c #"/"))) c "jolt")))

(defn- run [expr]
  (let [{:keys [out err]} (shell/sh (jolt-command) "-e" (str "(println (str " expr "))"))]
    (if (str/blank? out) err (str/trim out))))

(deftest zone-argument-of-a-core-method
  (testing "atStartOfDay keeps its zone from the first call on"
    (is (= "2020-01-15T00:00+09:00[Asia/Tokyo]"
           (run "(.atStartOfDay (java.time.LocalDate/of 2020 1 15) (java.time.ZoneId/of \"Asia/Tokyo\"))")))
    (is (= "2020-01-15T00:00+09:00"
           (run "(.atStartOfDay (java.time.LocalDate/of 2020 1 15) (java.time.ZoneOffset/ofHours 9))")))
    (is (= "2020-01-14T15:00:00Z"
           (run "(.toInstant (.atStartOfDay (java.time.LocalDate/of 2020 1 15) (java.time.ZoneId/of \"Asia/Tokyo\")))")))
    (is (= "[2020-01-15T00:00 2020-01-15T00:00]"
           (run "(let [z (java.time.ZoneId/of \"Asia/Tokyo\") d (java.time.LocalDate/of 2020 1 15)] [(symbol (str (.atStartOfDay d))) (do (.atStartOfDay d z) (symbol (str (.atStartOfDay d))))])")))
    (testing "a day whose midnight the zone skips starts later"
      (is (= "2018-11-04T01:00-02:00[America/Sao_Paulo]"
             (run "(.atStartOfDay (java.time.LocalDate/of 2018 11 4) (java.time.ZoneId/of \"America/Sao_Paulo\"))")))))
  (testing "now of a zone is that zone's time, not UTC's"
    ;; the two zones are 25 hours apart, so their dates always differ
    (is (= "true"
           (run "(let [d (fn [id] (java.time.LocalDate/now (java.time.ZoneId/of id)))] (.isBefore (d \"Pacific/Pago_Pago\") (d \"Pacific/Kiritimati\")))")))
    (doseq [zone ["(java.time.ZoneId/of \"Asia/Tokyo\")" "(java.time.ZoneOffset/ofHours 9)"]]
      (is (= "9" (run (str "(let [s (fn [t] (.toEpochSecond t java.time.ZoneOffset/UTC)) t (java.time.LocalDateTime/now " zone ")]"
                           " (Math/round (/ (- (s t) (quot (System/currentTimeMillis) 1000)) 3600.0)))"))))
      (is (= "9" (run (str "(let [t (java.time.LocalTime/now " zone ") u (java.time.LocalTime/now java.time.ZoneOffset/UTC)]"
                           " (mod (Math/round (/ (- (.toSecondOfDay t) (.toSecondOfDay u)) 3600.0)) 24))"))))))
  (testing "what is no zone is refused"
    (doseq [call ["(java.time.LocalDate/now z)" "(.atStartOfDay (java.time.LocalDate/of 2020 1 15) z)"]
            :let [z "(do java.time.ZoneOffset/UTC nil)"]]
      (is (= "java.lang.NullPointerException"
             (run (str "(let [z " z "] (try " call " (catch Throwable e (.getName (class e)))))")))))
    (is (= "java.lang.ClassCastException"
           (run "(do java.time.ZoneOffset/UTC (try (.atStartOfDay (java.time.LocalDate/of 2020 1 15) 5) (catch Throwable e (.getName (class e)))))")))))
