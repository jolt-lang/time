(ns jolt.time.zone-names
  "Time-zone names in the languages this library has text for, as a
  DateTimeFormatter prints and parses them. Measured from the reference JVM."
  (:require [clojure.string :as str]
            [jolt.time.locale-data :as ld]))

;; every zone id; the tables below write one as its place here, in base 36
(def ^:private zone-ids
  ;; DATA zones
  )

;; locale -> [parent names parse order]. names is
;; "standard|daylight|generic|std|dst|gen=zone zone ...;...", and a name reads as the
;; first zone of the first group it is in, with parse the names that read as another,
;; "name=zone type;...", or as none, "name=". Order is the zones a SimpleDateFormat
;; looks for a name in, first to last. A table with a parent has what differs from it,
;; and no order where that is its parent's.
(def ^:private data
  {;; DATA tables
   })

;; a country's locale whose names are another's -> that one; a locale in neither is
;; named as its language is
(def ^:private same
  {;; DATA same
   })
(def ^:private table-of
  (into (zipmap (keys data) (keys data))
        (for [[id tags] same, tag (str/split tags #" ")] [tag id])))

(def ^:private zone-at (delay (str/split zone-ids #" ")))
(defn- zones [codes] (map #(nth @zone-at (Long/parseLong % 36)) (str/split codes #" ")))
(defn- entries-of [text] (if (= text "") [] (map #(str/split % #"=" 2) (str/split text #";"))))
(defn- groups [locale]
  (for [[names codes] (entries-of (nth (data locale) 1))] [(str/split names #"[|]") (zones codes)]))
(defn- names-by-zone [locale]
  (let [[parent] (data locale)]
    (into (if parent (names-by-zone parent) {})
          (for [[names zs] (groups locale), z zs] [z names]))))
(defn- zones-by-name [locale]
  (let [[parent _ others] (data locale)
        firsts (reduce (fn [m [i name zone]] (if (m name) m (assoc m name [zone (str (mod i 3))])))
                       {}
                       (for [[names zs] (groups locale), [i n] (map-indexed vector names)] [i n (first zs)]))]
    (reduce (fn [m [name reads-as]]
              (if (= reads-as "")
                (dissoc m name)
                (let [[code type] (str/split reads-as #" ")] (assoc m name [(first (zones code)) type]))))
            (into (if parent (zones-by-name parent) {}) firsts)
            (entries-of others))))
(defn- zone-order [locale]
  (let [[parent _ _ codes] (data locale)] (if (= codes "") (zone-order parent) (zones codes))))
;; the names a SimpleDateFormat looks for, by their first letter, each as
;; [name zone kind], in the order it tries them
(defn- entries [id [std dst _ std-short dst-short]]
  (let [kind (fn [a b k] (if (= (str/lower-case a) (str/lower-case b)) :either k))]
    [[std id (kind std dst :standard)] [std-short id (kind std-short dst-short :standard)]
     [dst id (kind std dst :daylight)] [dst-short id (kind std-short dst-short :daylight)]]))
(defn- initial [s i] (str/lower-case (subs s i (inc i))))
(defn- search-order [locale names]
  (group-by #(initial (nth % 0) 0) (mapcat #(entries % (names %)) (zone-order locale))))
;; locale -> its tables, each read from the text above when first asked for
(def ^:private tables
  (into {} (map (fn [l]
                  (let [names (delay (names-by-zone l))]
                    [l {:names names :zones (delay (zones-by-name l)) :order (delay (search-order l @names))}])))
        (keys data)))

(defn locale-of
  "The locale whose names a locale id reads: English for a language this library
  has no text for."
  [id]
  (let [id (ld/table-id table-of id)] (get table-of id "en")))
(def locale-ids
  "Every locale id that has names of its own or another country's."
  (keys table-of))
(defn zone-name
  "The name of zone ID in LOCALE, one of locale-of's: FULL? or short, KIND
  :standard, :daylight or :generic. nil for a zone with none."
  [locale id full? kind]
  (when-let [ns (get @(:names (tables locale)) id)]
    (nth ns (+ (if full? 0 3) (case kind :standard 0 :daylight 1 2)))))
(defn name->zone
  "LOCALE's FULL? or short names, each with [zone type]: type 0 for the zone's
  standard name, 1 for its daylight one, 2 for its generic one. A zone with only
  its offset for a name (UTC-03:00 in French) has no full one to read."
  [locale full?]
  (let [{:keys [names zones]} (tables locale)
        of-style (into #{} (mapcat #(cond (not full?) (drop 3 %) (apply = %) nil :else (take 3 %))) (vals @names))]
    (into {} (filter #(of-style (key %))) @zones)))
(defn match-name
  "The zone name S has at I, as a SimpleDateFormat reads it: [end zone kind], kind
  :either when the zone calls standard and daylight time the same. The names of the
  zones in PREFER are tried first. nil when there is none."
  [locale s i prefer]
  (when (< i (count s))
    (let [{:keys [names order]} (tables locale)
          here (fn [[n zone kind]]
                 (let [end (+ i (count n))]
                   (when (and (< i end) (<= end (count s)) (= (str/lower-case n) (str/lower-case (subs s i end))))
                     [end zone kind])))]
      (or (some here (mapcat #(some->> (get @names %) (entries %)) prefer))
          (some here (get @order (initial s i)))))))
