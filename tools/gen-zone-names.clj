;; Regenerates src/jolt/time/zone_names.clj, the time-zone names a DateTimeFormatter
;; and a SimpleDateFormat print and parse, read off the JDK it runs on.
;;
;;   JAVA_CMD=/opt/homebrew/opt/openjdk@21/bin/java clojure -M tools/gen-zone-names.clj
;;
;; Run it on the JDK the conformance oracle is pinned to (JDK 21); it takes about eight
;; minutes. The JDK fills a locale's missing names from whatever it read before, so what
;; it answers depends on what it was asked first. Each locale's names, its parsing and
;; its DateFormatSymbols are each read in a JVM of their own, as the first question.
(import '[java.time Instant ZoneId]
        '[java.time.format DateTimeFormatter]
        '[java.util Locale TimeZone])
(require '[clojure.string :as str] '[clojure.edn :as edn] '[clojure.java.io :as io])

(def languages ["en" "de" "fr" "es" "it" "ja" "ko" "nl" "pt" "ru" "zh"])

;; --- one locale, in its own process -----------------------------------------

;; the ids java.util.TimeZone knows and ZoneId does not
(def ids-only (remove (set (ZoneId/getAvailableZoneIds)) (TimeZone/getAvailableIDs)))
(def ids-only? (set ids-only))
(def zone-ids (concat (sort (ZoneId/getAvailableZoneIds)) ids-only))

;; [standard daylight generic], full and then short
(defn zone-names [^Locale l ^String id]
  (let [zone (ZoneId/of id ZoneId/SHORT_IDS)
        [winter summer] (map #(.atZone (Instant/ofEpochSecond %) zone) [1767225600 1782907506])
        dst? #(.isDaylightSavings (.getRules zone) (.toInstant ^java.time.ZonedDateTime %))
        std (if (dst? winter) summer winter)
        generic #(.format (DateTimeFormatter/ofPattern % l) std)
        ;; a zone with no daylight time now still has a name for it
        tz (TimeZone/getTimeZone id)]
    [(.getDisplayName tz false 1 l) (.getDisplayName tz true 1 l)
     (if (ids-only? id) (.getDisplayName tz false 1 l) (generic "vvvv"))
     (.getDisplayName tz false 0 l) (.getDisplayName tz true 0 l) (if (ids-only? id) id (generic "v"))]))
;; name -> [zone type], type 0 for standard, 1 for daylight, 2 for generic. A name that
;; reads as an offset (GMT+04:00) has no type and is left out.
(defn parse-names [^Locale l names]
  (into {} (for [n (distinct (mapcat val names))
                 :let [parsed (fn [p] (try (str (.parse (DateTimeFormatter/ofPattern p l) ^String n)) (catch Exception _ "")))
                       [_ zone type] (some #(re-find #",ISO,(.*),(\d)$" (parsed %)) ["z" "zzzz"])]
                 :when zone]
             [n [zone (parse-long type)]])))
;; A SimpleDateFormat reads a name as the first zone that has it, in the order
;; DateFormatSymbols lists them: :order is the zones that bring a name none before
;; them has, and :strings the names of all, [standard std daylight dst].
(defn zone-strings [^Locale l]
  (let [all (mapv #(vec (take 5 %)) (.getZoneStrings (java.text.DateFormatSymbols/getInstance l)))]
    {:strings (into {} (map (fn [[id & ns]] [id (vec ns)])) all)
     :order (first (reduce (fn [[out seen] [id & ns]]
                             (let [ns (map str/lower-case ns)]
                               (if (every? seen ns) [out seen] [(conj out id) (into seen ns)])))
                           [[] #{}] all))}))
(defn read-part [part ^String tag names-file]
  (let [l (Locale/forLanguageTag tag)]
    (case part
      "names" (let [names (into {} (map (fn [z] [z (zone-names l z)])) zone-ids)]
                (assert (not-any? #(re-find #"[|=;]" %) (mapcat val names)))
                names)
      "parse" (parse-names l (edn/read-string (slurp names-file)))
      "strings" (zone-strings l))))

;; --- every locale -------------------------------------------------------------

(defn own-jvm [part tag names-file]
  (let [p (.start (doto (ProcessBuilder. ^java.util.List
                          [(str (System/getProperty "java.home") "/bin/java") "-Dfile.encoding=UTF-8" "-Dstdout.encoding=UTF-8"
                           "-Duser.language=en" "-Duser.country=US" "-cp" (System/getProperty "java.class.path")
                           "clojure.main" "tools/gen-zone-names.clj" part tag names-file])
                    (.redirectError java.lang.ProcessBuilder$Redirect/INHERIT)))
        out (slurp (io/reader (.getInputStream p) :encoding "UTF-8"))]
    (when-not (zero? (.waitFor p)) (throw (ex-info "no names" {:part part :tag tag})))
    (edn/read-string out)))
(defn read-locale [tag]
  (let [file (doto (java.io.File/createTempFile "zone-names" ".edn") .deleteOnExit)
        names (own-jvm "names" tag "-")]
    (spit file (pr-str names))
    (merge {:names names :parse (own-jvm "parse" tag (str file))} (own-jvm "strings" tag "-"))))
;; the languages and every country's locale of theirs
(defn tags []
  (concat languages
          (sort (distinct (for [^Locale l (Locale/getAvailableLocales)
                                :when (and (some #{(.getLanguage l)} languages) (not= "" (.getCountry l))
                                           (= "" (.getVariant l)) (empty? (.getExtensionKeys l)))]
                            (.toLanguageTag l))))))
(defn read-all []
  (let [pool (java.util.concurrent.Executors/newFixedThreadPool 6)]
    (try (let [ts (tags)]
           (zipmap ts (map #(.get ^java.util.concurrent.Future %)
                           (doall (for [t ts] (.submit pool ^Callable (fn [] (read-locale t))))))))
         (finally (.shutdown pool)))))

;; --- the tables ----------------------------------------------------------------

(defn code [zone]
  (let [i (.indexOf ^java.util.List zone-ids zone)] (assert (<= 0 i) zone) (Long/toString i 36)))
(defn language [tag] (first (str/split tag #"-")))
;; The names of a table, in groups of the zones that share them. A name reads as the
;; first zone of the first group that has it, so that zone is put first; the names that
;; read as anything else are listed.
(defn groups [names parse]
  (let [by-names (group-by names (filter names zone-ids))
        target (fn [ns zones] (some (fn [n] (let [[z] (parse n)] (when (some #{z} zones) z))) ns))]
    (vec (sort-by (fn [[ns zones]] [(if (target ns zones) 0 1) (.indexOf ^java.util.List zone-ids (first zones))])
                  (for [[ns zones] by-names]
                    (let [t (target ns zones)] [ns (if t (cons t (remove #{t} zones)) zones)]))))))
(defn default-parse [groups]
  (reduce (fn [m [ns zones]] (reduce (fn [m [i n]] (if (m n) m (assoc m n [(first zones) (mod i 3)]))) m (map-indexed vector ns)))
          {} groups))
(defn table [{:keys [names parse order]} parent]
  (let [own (if parent (into {} (remove (fn [[z ns]] (= ns (get-in parent [:names z])))) names) names)
        gs (groups own parse)
        inherited (merge (:parse parent) (default-parse gs))
        wrong (into (sorted-map) (for [n (distinct (mapcat val names)) :when (not= (parse n) (inherited n))] [n (parse n)]))]
    [(str/join ";" (for [[ns zones] gs] (str (str/join "|" ns) "=" (str/join " " (map code zones)))))
     (str/join ";" (for [[n [zone type]] wrong] (str n "=" (when zone (str (code zone) " " type)))))
     (if (= order (:order parent)) "" (str/join " " (map code order)))]))
(defn check-strings
  "The names a SimpleDateFormat looks for are the ones getDisplayName gives."
  [tag {:keys [names strings order]}]
  (doseq [id order :let [[std dst _ std-short dst-short] (names id)]]
    (when (not= (strings id) [std std-short dst dst-short]) (println "DIFFERS" tag id (strings id) (names id)))))
(defn size [t] (reduce + (map count t)))

;; One table for every distinct set of names: the language's, and for a country that
;; differs one made of its differences from the nearest table there is.
(defn build [read]
  (reduce (fn [{:keys [tables same] :as acc} tag]
            (let [data (dissoc (read tag) :strings) lang (language tag)]
              (if-let [t (some (fn [{:keys [id data']}] (when (and (= lang (language id)) (= data' data)) id)) tables)]
                (assoc acc :same (conj same [tag t]))
                (let [near (first (sort-by (comp size second)
                                           (for [{:keys [id data']} tables :when (= lang (language id))] [id (table data data')])))
                      [parent t] (or near [nil (table data nil)])]
                  (assoc acc :tables (conj tables {:id tag :data' data :parent parent :table t}))))))
          {:tables [] :same []}
          (sort-by (fn [t] [(count (re-seq #"-" t)) t]) (keys read))))

(defn wrapped [s]
  (str "(str\n" (str/join "\n" (map #(str "    " (pr-str (apply str %))) (partition-all 88 s))) ")"))

(defn source [{:keys [tables same]}]
  (str
    ";; Generated by tools/gen-zone-names.clj from JDK 21. Do not edit by hand.\n"
    (str/replace (slurp "tools/zone_names.template.clj") #";; DATA (\w+)\n *"
      (fn [[_ what]]
        (case what
            "zones" (wrapped (str/join " " zone-ids))
            "tables" (str/join "\n   " (for [{:keys [id parent table]} tables]
                                         (str (pr-str id) "\n   [" (pr-str parent) (apply str (map #(str "\n    " (wrapped %)) table)) "]")))
            "same" (str/join "\n   " (for [[t tags] (sort (group-by second same))
                                           :let [tags (remove #(= (language %) t) (map first tags))] :when (seq tags)]
                                       (str (pr-str t) "\n   " (wrapped (str/join " " tags))))))))))

(if-let [[part tag names-file] *command-line-args*]
  (do (prn (read-part part tag names-file)) (flush) (shutdown-agents) (System/exit 0))
  (let [read (read-all) built (build read) out (source built)]
    (doseq [[tag data] read] (check-strings tag data))
    (spit "src/jolt/time/zone_names.clj" out)
    (println (count (:tables built)) "tables," (count out) "chars")
    (doseq [{:keys [id parent table]} (:tables built)] (println id parent (map count table)))
    (shutdown-agents)))
