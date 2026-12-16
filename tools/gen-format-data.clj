;; Regenerates src/jolt/time/format_data.clj, the text a DateTimeFormatter prints and
;; parses besides month and day names, and src/jolt/time/zone_names.clj, the time-zone
;; names, both read off the JDK it runs on.
;;
;;   JAVA_CMD=/opt/homebrew/opt/openjdk@21/bin/java clojure -M tools/gen-format-data.clj
;;
;; Run it on the JDK the conformance oracle is pinned to (JDK 21).
(import '[java.time LocalDate LocalTime ZoneId ZonedDateTime LocalDateTime]
        '[java.time.format DateTimeFormatter]
        '[java.time.temporal WeekFields]
        '[java.util Locale])
(require '[clojure.string :as str])

;; the locales jolt.time.locale-data carries
(def ids ["" "de" "en" "en-GB" "en-US" "es" "fr" "it" "ja" "ko" "nl" "pt" "ru" "zh" "zh-TW" "zh-HK"])
(defn loc [id] (Locale/forLanguageTag (if (= id "") "und" id)))
(defn fmt [p l v] (.format (DateTimeFormatter/ofPattern p l) v))
(defn parses? [p l s] (try (.parse (DateTimeFormatter/ofPattern p l) s) (catch Exception _ nil)))

;; the day periods as [from to full short narrow] over the minutes of the day, TO
;; exclusive; a period that is one minute long (noon, midnight) is [m m ...]
(defn day-periods [l]
  (let [at (fn [m] (mapv #(fmt % l (LocalTime/ofSecondOfDay (* 60 m))) ["BBBB" "B" "BBBBB"]))
        all (mapv at (range 1440))
        exact (filter #(not= (all %) (all (inc %))) [0 720])
        body (reduce (fn [m e] (assoc m e (all (inc e)))) all exact)
        runs (loop [m 0 out []]
               (if (>= m 1440) out
                   (let [e (loop [k m] (if (and (< k 1440) (= (body k) (body m))) (recur (inc k)) k))]
                     (recur e (conj out (into [m e] (body m)))))))
        ;; a period over midnight is one period
        runs (if (and (> (count runs) 1) (= (subvec (first runs) 2) (subvec (peek runs) 2)))
               (conj (subvec runs 1 (dec (count runs)))
                     (assoc (peek runs) 1 (second (first runs))))
               runs)]
    (into (mapv #(into [% %] (all %)) exact) runs)))

(defn text [id]
  (let [l (loc id)
        era (fn [p] (mapv #(fmt p l (LocalDate/of % 1 1)) [0 1]))
        q (fn [p] (mapv #(fmt p l (LocalDate/of 2026 % 1)) [1 4 7 10]))]
    {:am-pm (mapv #(fmt "a" l (LocalTime/of % 0)) [1 13])
     :eras (mapv era ["GGGG" "G" "GGGGG"])
     :quarters (mapv q ["QQQQ" "QQQ" "qqqq" "qqq"])
     :day-periods (day-periods l)
     :gmt (let [s (fmt "O" l (ZonedDateTime/of 2026 1 1 0 0 0 0 (ZoneId/of "UTC")))] s)}))

;; the week: the first day (1 is Monday) and the days its first week needs, per
;; country; the rest are the JDK's for a locale with no country
(defn week [l] (let [w (WeekFields/of l)] [(.getValue (.getFirstDayOfWeek w)) (.getMinimalDaysInFirstWeek w)]))
(def week-default (week (Locale. "en")))
(def weeks
  (into (sorted-map)
        (for [[k cs] (group-by #(week (Locale. "" %)) (sort (Locale/getISOCountries)))
              :when (not= k week-default)]
          [k (str/join " " cs)])))

;; zone names in the locale L: full and short, standard / daylight / generic
(def winter (LocalDateTime/of 2026 1 15 12 0))
(def summer (LocalDateTime/of 2026 7 15 12 0))
;; ids java.util.TimeZone names and ZoneId/of refuses
(def ids-only #{"EST" "HST" "MST"})
(defn zone-names [^Locale l id]
  (let [z (ZoneId/of id ZoneId/SHORT_IDS) rules (.getRules z)
        f (fn [p t] (fmt p l (ZonedDateTime/of t z)))
        dst? (fn [t] (.isDaylightSavings rules (.toInstant (ZonedDateTime/of t z))))
        std (if (dst? winter) summer winter)
        ;; a zone with no daylight time now still has a name for it
        tz (java.util.TimeZone/getTimeZone ^String id)]
    [(.getDisplayName tz false 1 l) (.getDisplayName tz true 1 l)
     (if (ids-only id) (.getDisplayName tz false 1 l) (f "vvvv" std))
     (.getDisplayName tz false 0 l) (.getDisplayName tz true 0 l) (if (ids-only id) id (f "v" std))]))
(def zone-ids (remove #(re-find #"^SystemV/" %) (sort (ZoneId/getAvailableZoneIds))))
;; zone -> the names that parse to it, by type: [standard daylight generic]
(defn parse-names [l names]
  (reduce (fn [m [n z type]] (update-in m [z (parse-long type)] (fnil conj (sorted-set)) n))
          (sorted-map)
          (for [n names
                :let [z (some (fn [p] (some->> (parses? p l n) str (re-find #",ISO,(.*),(-?\d)") rest)) ["z" "zzzz"])]
                :when z]
            [n (first z) (second z)])))
(defn zone-data
  "[names parse]: \"standard|daylight|generic|std|dst|gen=zone zone ...\" and
  \"zone=name,name|name|name\", each joined by \";\"."
  [id]
  (let [l (loc id) by-names (group-by #(zone-names l %) (concat zone-ids (sort ids-only)))]
    [(str/join ";" (for [[ns ids] (sort-by (comp first val) by-names)] (str (str/join "|" ns) "=" (str/join " " ids))))
     (str/join ";" (for [[z types] (parse-names l (distinct (mapcat identity (keys by-names))))]
                     (str z "=" (str/join "|" (map #(str/join "," (types %)) (range 3))))))]))

(defn wrapped [s]
  (str "(str\n"
       (str/join "\n" (map #(str "    " (pr-str (apply str %))) (partition-all 88 s)))
       ")"))
(def out
  (str
    ";; Generated by tools/gen-format-data.clj from JDK 21. Do not edit by hand.\n"
    "(ns jolt.time.format-data\n"
    "  \"The text a DateTimeFormatter prints and parses besides month and day names:\n"
    "  AM/PM, eras, quarters and day periods per locale, and the week rules per\n"
    "  country. Measured from the reference JVM.\"\n"
    "  (:require [clojure.string :as str]\n"
    "            [jolt.time.locale-data :as ld]))\n\n"
    ";; per locale id: :am-pm; :eras and :quarters as [full short narrow] and [full\n"
    ";; short full-standalone short-standalone]; :day-periods as [from to full short\n"
    ";; narrow] over the minutes of the day; :gmt, the localized offset's prefix\n"
    "(def texts\n  {" (str/join "\n   " (for [id ids] (str (pr-str id) "\n   {"
                         (str/join "\n    " (for [[k v] (text id)] (str k " " (pr-str v)))) "}"))) "})\n"
    "(defn text [locale k] (get-in texts [(ld/resolve-id locale) k]))\n\n"
    ";; [first-day-of-week minimal-days] -> the countries that have it\n"
    "(def ^:private week-default " (pr-str week-default) ")\n"
    "(def ^:private week-countries\n  {" (str/join "\n   " (for [[k v] weeks] (str (pr-str k) "\n   " (wrapped v)))) "})\n"
    "(def ^:private country-week\n"
    "  (delay (into {} (for [[w cs] week-countries c (str/split cs #\" \")] [c w]))))\n"
    "(defn week\n  \"[first-day-of-week minimal-days-in-first-week] for a country code.\"\n"
    "  [country] (get @country-week country week-default))\n\n"))
(spit "src/jolt/time/format_data.clj" out)

;; English, and Chinese in mainland China's, Taiwan's and Hong Kong's
(def zone-locales ["en-US" "zh" "zh-TW" "zh-HK"])
(def zone-out
  (str
    ";; Generated by tools/gen-format-data.clj from JDK 21. Do not edit by hand.\n"
    "(ns jolt.time.zone-names\n"
    "  \"Time-zone names in English and Chinese, as a DateTimeFormatter prints and parses\n"
    "  them. Measured from the reference JVM.\"\n"
    "  (:require [clojure.string :as str]\n            [jolt.time.locale-data :as ld]))\n\n"
    ";; locale -> [names parse]: names is \"standard|daylight|generic|std|dst|gen=zone zone ...\"\n"
    ";; and parse \"zone=standard,...|daylight,...|generic,...\", the names that read as the\n"
    ";; zone, each joined by \";\"\n"
    "(def ^:private data\n  {"
    (str/join "\n   " (for [id zone-locales :let [[ns ps] (zone-data id)]]
                        (str (pr-str id) "\n   [" (wrapped ns) "\n    " (wrapped ps) "]")))
    "})\n\n"
    "(defn- names-by-zone [locale]\n"
    "  (into {} (for [e (str/split (nth (data locale) 0) #\";\")\n"
    "                 :let [[ns ids] (str/split e #\"=\") ns (str/split ns #\"[|]\")]\n"
    "                 id (str/split ids #\" \")]\n"
    "             [id ns])))\n"
    "(defn- zones-by-name [locale]\n"
    "  (into {} (for [e (str/split (nth (data locale) 1) #\";\")\n"
    "                 :let [[zone types] (str/split e #\"=\")]\n"
    "                 [type ns] (map-indexed vector (str/split types #\"[|]\"))\n"
    "                 n (str/split ns #\",\") :when (not= n \"\")]\n"
    "             [n [zone type]])))\n"
    ";; locale -> its tables, each read from the text above when first asked for\n"
    "(def ^:private tables\n"
    "  (into {} (map (fn [l] [l {:names (delay (names-by-zone l)) :zones (delay (zones-by-name l))}])) (keys data)))\n\n"
    "(defn locale-of\n"
    "  \"The locale whose names a locale id reads: English for every language but\n"
    "  Chinese.\"\n"
    "  [id]\n"
    "  (let [id (ld/resolve-id id)] (if (contains? tables id) id \"en-US\")))\n"
    "(defn zone-name\n  \"The name of zone ID in LOCALE, one of locale-of's: FULL? or short, KIND\n"
    "  :standard, :daylight or :generic. nil for a zone with none.\"\n"
    "  [locale id full? kind]\n"
    "  (when-let [ns (get @(:names (tables locale)) id)]\n"
    "    (nth ns (+ (if full? 0 3) (case kind :standard 0 :daylight 1 2)))))\n"
    "(defn name->zone\n"
    "  \"LOCALE's FULL? or short names, each with [zone type]: type 0 for the zone's\n"
    "  standard name, 1 for its daylight one, 2 for its generic one.\"\n"
    "  [locale full?]\n"
    "  (let [{:keys [names zones]} (tables locale)\n"
    "        of-style (into #{} (mapcat #(if full? (take 3 %) (drop 3 %))) (vals @names))]\n"
    "    (into {} (filter #(of-style (key %))) @zones)))\n"))
(spit "src/jolt/time/zone_names.clj" zone-out)
(println (count out) "and" (count zone-out) "chars")
