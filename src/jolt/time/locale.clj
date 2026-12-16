(ns jolt.time.locale
  "java.util.Locale and the java.time.format enums a formatter takes (TextStyle,
  FormatStyle, ResolverStyle, SignStyle), plus the locale data this library hands
  to jolt core's extension points."
  (:require [clojure.string :as str]
            [jolt.host :as host]
            [jolt.time.impl :as impl]
            [jolt.time.format-data :as fd]
            [jolt.time.locale-data :as ld]
            [jolt.time.locale-names :as ln]
            [jolt.time.number-data :as nd]
            [jolt.time.zone-names :as zn]
            [jolt.time.zones :as z]))

(defn- statics! [names members] (doseq [n names] (__register-class-statics! n members)))

;; --- java.util.Locale ---------------------------------------------------------
;; java.util.Locale lives here, not in jolt core: it is only meaningful for
;; formatting, which is this library (RFC 0008). Carry the constants and
;; getDefault/setDefault the surface needs (tick asks for Locale/getDefault); the
;; base default is English.
;;
;; A Locale is its language, script, country and variant. Its :id, the key its
;; data is registered under, is the BCP-47-style join of the first three
;; ("en-US", "zh-Hant-TW", "" for ROOT); jolt core narrows a missed id to its
;; language. It prints as the JDK's toString does: language_COUNTRY_VARIANT, then
;; _#Script ("zh_TW_#Hant", "sr__#Latn").
(defn- mk-locale [lang script country variant]
  (impl/value :jolt.time/locale
              {:id (str/join "-" (remove empty? [lang script country]))
               :lang lang :script script :country country :variant variant}))
(defn- lf [l k] (or (impl/field l k) ""))
(defn- locale-of
  ([lang] (locale-of lang "" ""))
  ([lang country] (locale-of lang country ""))
  ([lang country variant]
   (mk-locale (str/lower-case (str lang)) "" (str/upper-case (str country)) (str variant))))
(defn- bcp-variant? [v] (boolean (re-matches #"(?i)[0-9a-z]{5,8}|[0-9][0-9a-z]{3}" v)))
(defn- parse-tag [tag]
  (let [[lang & more] (str/split (str tag) #"-")
        lang (str/lower-case (or lang ""))
        lang (if (= lang "und") "" lang)]
    (loop [xs more script "" country "" variants []]
      (let [x (first xs)]
        (cond
          (nil? x) (mk-locale lang script country (str/join "_" variants))
          (and (= "x" (str/lower-case x)) (= "lvariant" (some-> (second xs) str/lower-case)))
          (mk-locale lang script country (str/join "_" (concat variants (drop 2 xs))))
          (and (empty? script) (empty? country) (empty? variants) (re-matches #"(?i)[a-z]{4}" x))
          (recur (rest xs) (str (str/upper-case (subs x 0 1)) (str/lower-case (subs x 1))) country variants)
          (and (empty? country) (empty? variants) (re-matches #"(?i)[a-z]{2}|[0-9]{3}" x))
          (recur (rest xs) script (str/upper-case x) variants)
          (bcp-variant? x) (recur (rest xs) script country (conj variants x))
          ;; an extension or private-use section: not modeled, ends the parse
          :else (mk-locale lang script country (str/join "_" variants)))))))
(defn- locale-string [l]
  (let [lang (lf l :lang) script (lf l :script) country (lf l :country) variant (lf l :variant)]
    (str lang
         (when (or (seq country) (seq variant) (seq script)) (str "_" country))
         (when (seq variant) (str "_" variant))
         (when (seq script) (str "_#" script)))))
(defn- locale-tag [l]
  (let [lang (lf l :lang) variant (lf l :variant)
        base (str/join "-" (remove empty? [(if (empty? lang) "und" lang) (lf l :script) (lf l :country)]))]
    (cond (empty? variant) base
          (every? bcp-variant? (str/split variant #"_")) (str base "-" (str/replace variant "_" "-"))
          :else (str base "-x-lvariant-" (str/replace variant "_" "-")))))
;; The default locale: English until setDefault names another.
(defonce ^:private default (atom (locale-of "en")))
(defn default-locale [] @default)
(defn locale? [x] (and (impl/jt? x) (= :jolt.time/locale (impl/type-of x))))
(defn locale-id "The id a Locale's data is kept under: \"en-US\"." [l] (impl/field l :id))
(defn country [l] (lf l :country))

(statics! ["Locale" "java.util.Locale"]
  {"getDefault" (fn [& _] @default)
   "setDefault" (fn [& args] (reset! default (last args)) nil)
   "forLanguageTag" parse-tag
   "of" locale-of
   "ENGLISH" (locale-of "en") "US" (locale-of "en" "US")
   "FRENCH" (locale-of "fr") "FRANCE" (locale-of "fr" "FR")
   "GERMAN" (locale-of "de") "GERMANY" (locale-of "de" "DE")
   "ITALIAN" (locale-of "it") "ITALY" (locale-of "it" "IT")
   "JAPANESE" (locale-of "ja") "JAPAN" (locale-of "ja" "JP")
   "KOREAN" (locale-of "ko") "KOREA" (locale-of "ko" "KR")
   "CHINESE" (locale-of "zh") "CHINA" (locale-of "zh" "CN")
   "SIMPLIFIED_CHINESE" (locale-of "zh" "CN") "TRADITIONAL_CHINESE" (locale-of "zh" "TW")
   "PRC" (locale-of "zh" "CN") "TAIWAN" (locale-of "zh" "TW")
   "UK" (locale-of "en" "GB") "CANADA" (locale-of "en" "CA")
   "CANADA_FRENCH" (locale-of "fr" "CA") "ROOT" (locale-of "")})
;; (Locale. lang), (Locale. lang country), (Locale. lang country variant). The
;; one-arg ctor's argument is a *language* subtag, so "en_US" stays malformed
;; and resolves to ROOT at lookup time
(__register-class-ctor! "Locale" locale-of)
(__register-class-ctor! "java.util.Locale" locale-of)
(impl/register-type! :jolt.time/locale
  {:eq (fn [a b] (and (= (impl/field a :id) (impl/field b :id)) (= (lf a :variant) (lf b :variant))))
   :hash (fn [l] (hash [(impl/field l :id) (lf l :variant)]))
   :str locale-string :cmp nil :classes #{"java.util.Locale" "Locale"}})
;; Display names, in a display locale (the default's, en, when none is given):
;; each part's name from that locale's table, or the code itself when it has
;; none, and getDisplayName the language followed by the script, country and
;; variants in parentheses, joined the way that locale joins a list.
(defn- display-in [args] (locale-id (if (seq args) (first args) (default-locale))))
(defn- dn-part [names kind code] (if (empty? code) "" (get-in names [kind code] code)))
(defn- dn-variants [names v]
  (str/join (:separator names) (map #(dn-part names :variants %) (remove empty? (str/split v #"_")))))
(defn- display-name [l in]
  (let [names (ln/names in)
        lang (dn-part names :languages (lf l :lang))
        quals (remove empty? [(dn-part names :scripts (lf l :script))
                              (dn-part names :countries (lf l :country))
                              (dn-variants names (lf l :variant))])]
    ;; with no language the first qualifier stands in front (und-Latn-US is
    ;; "Latin (United States)")
    (let [[head & more] (if (empty? lang) quals (cons lang quals))]
      (if (seq more) (str head " (" (str/join (:separator names) more) ")") (or head "")))))
(__register-class-methods! :jolt.time/locale
  {"toString" locale-string
   "toLanguageTag" locale-tag
   "getLanguage" (fn [l] (lf l :lang))
   "getScript" (fn [l] (lf l :script))
   "getCountry" (fn [l] (lf l :country))
   "getVariant" (fn [l] (lf l :variant))
   "getDisplayLanguage" (fn [l & in] (dn-part (ln/names (display-in in)) :languages (lf l :lang)))
   "getDisplayCountry" (fn [l & in] (dn-part (ln/names (display-in in)) :countries (lf l :country)))
   "getDisplayScript" (fn [l & in] (dn-part (ln/names (display-in in)) :scripts (lf l :script)))
   "getDisplayVariant" (fn [l & in] (dn-variants (ln/names (display-in in)) (lf l :variant)))
   "getDisplayName" (fn [l & in] (display-name l (display-in in)))})

;; jolt core's java.text.SimpleDateFormat renders MMM/MMMM/EEE/EEEE/a/G through a
;; :date-names extension point and carries ROOT alone, because core has no locale
;; data of its own. Hand it the bundled tables so an explicit locale renders in its
;; own language there too, not only through this library's DateTimeFormatter.
;;
;; Guarded on the POINT existing, so a jolt that declares fewer points still loads
;; this library and simply keeps ROOT names in SimpleDateFormat. The guard is
;; deliberately narrow: it swallows the one "not declared" case and rethrows
;; anything else, so a genuine error in a provider still surfaces. The registering
;; fn itself, jolt.host/register-extension!, is referenced statically: it has been
;; part of core since extension points arrived (v0.5.13), and looking it up with
;; `resolve` at load time made every app that requires this namespace resolve a
;; var by name — which is the one thing `jolt build --tree-shake` cannot follow,
;; so it kept every def and the compiler image for all of them.
;; The same applies to the other locale-sensitive surfaces core declares:
;; :zone-names (SimpleDateFormat's z and zzzz), :number-symbols (String/format's
;; decimal and grouping separators) and :currency-data
;; (NumberFormat/getCurrencyInstance). All are fed from the bundled tables here,
;; because core carries ROOT alone for each.
;;
;; A point core does not declare is skipped rather than failing the load, so this
;; library keeps working against a jolt that has only some of them.
(defn- register-point! [reg point entries]
  (try
    ;; under the id and, for language-COUNTRY, under the Locale's printed form
    ;; too ("en_US"): a jolt before 0.9 looks the data up by that
    (doseq [[id data] entries :when (not= id "")
            k (distinct [id (str/replace id "-" "_")])]
      (reg point k data))
    true
    (catch Exception e
      ;; an undeclared point, or a field an older jolt's point does not declare
      ;; (the caller falls back to the fields it has)
      (if (re-find #"no extension point|has unknown field" (or (ex-message e) ""))
        false
        (throw e)))))

;; core narrows a locale id by dropping its last subtag, so an id that reads
;; another's table is registered under its own name too
(defn- with-aliases [m]
  (into m (for [[id target] ld/aliases :when (contains? m target)] [id (get m target)])))
;; A locale's week as java.util.Calendar counts it, 1 for Sunday.
(defn- calendar-week [id]
  (let [[first-day minimal] (fd/week (or (re-find #"(?<=-)[A-Z]{2}$" id) ""))]
    [(inc (mod first-day 7)) minimal]))
;; the week is the country's, so a locale that only adds one to a table's id is
;; registered too
(defn- date-names-ids []
  (distinct (concat (keys (with-aliases ld/locales))
                    (for [id (keys nd/currency) :when (not= "" (ld/resolve-id id))] id))))
(defn- date-names [id]
  (let [spec (get ld/locales (ld/resolve-id id))]
    {:months (:months spec) :months-short (:months-short spec)
     :days (:days spec) :days-short (:days-short spec)}))
(defn- zone-names [id]
  (let [names (zn/locale-of id)]
    {:name (fn [zone secs full?]
             (zn/zone-name names zone full?
                           (if (z/daylight? (get z/short-ids zone zone) secs) :daylight :standard)))
     :match (fn [text i prefer] (zn/match-name names text i prefer))}))
(defn- register-locale-points! []
  (let [reg host/register-extension!
        names (for [id (date-names-ids)]
                [id (date-names id)
                 (get-in ld/display-names [(ld/table-id ld/display-names id) :text])
                 {:am-pm (fd/text id :am-pm) :eras (fd/text id :date-format-eras) :week (calendar-week id)}])]
    ;; the fields after the first four ride on :date-names: a jolt whose point
    ;; does not declare them refuses the entry, so it falls back to those it has
    (or (register-point! reg :date-names (for [[id a b c] names] [id (merge a b c)]))
        (register-point! reg :date-names (for [[id a b] names] [id (merge a b)]))
        (register-point! reg :date-names (for [[id a] names] [id a])))
    (register-point! reg :zone-names
      (for [id ["en" "en-GB" "zh" "zh-TW" "zh-HK" "zh-Hant" "zh-Hant-TW" "zh-MO" "zh-Hant-HK" "zh-Hant-MO"
                "zh-Hans-HK" "zh-Hans-MO"]]
        [id (zone-names id)]))
    (register-point! reg :field-names
      (for [[id spec] (with-aliases ld/display-names)] [id {:names (:field-names spec)}]))
    (register-point! reg :number-symbols nd/number-symbols)
    (register-point! reg :currency-data nd/currency)
    true))

;; register-point! already tolerates an undeclared point per point, so this only
;; has to run once.
(defonce ^:private locale-points-registered (boolean (register-locale-points!)))

;; TextStyle: the six styles a text field renders in, in JDK declaration order,
;; declared through jolt.host/register-enum! as FormatStyle is below. Month,
;; DayOfWeek and ChronoField's getDisplayName take one (core java.time), and read
;; this library's names through the :date-names and :field-names points.
(def ^:private text-style-names ["FULL" "FULL_STANDALONE" "SHORT" "SHORT_STANDALONE" "NARROW" "NARROW_STANDALONE"])
(def ^:private text-style-ordinal (zipmap text-style-names (range)))
(def ^:private text-styles
  (mapv (fn [s] (impl/value :jolt.time/text-style {:style s})) text-style-names))
(defn- text-style [n] (nth text-styles (text-style-ordinal n)))
(defn text-style-name [s] (impl/field s :style))
(defn- standalone? [s] (str/ends-with? (text-style-name s) "_STANDALONE"))
(impl/register-type! :jolt.time/text-style
  {:eq (fn [a b] (= (text-style-name a) (text-style-name b))) :hash (fn [s] (hash (text-style-name s)))
   :str text-style-name
   :class "java.time.format.TextStyle"
   :enum? true
   :cmp (fn [a b] (- (text-style-ordinal (text-style-name a)) (text-style-ordinal (text-style-name b))))
   :classes #{"java.time.format.TextStyle" "TextStyle"
              "java.lang.Comparable" "Comparable" "java.lang.Enum" "Enum"}})
(__register-class-methods! :jolt.time/text-style
  {"isStandalone" (fn [s] (standalone? s))
   "asStandalone" (fn [s] (if (standalone? s) s (text-style (str (text-style-name s) "_STANDALONE"))))
   "asNormal" (fn [s] (if (standalone? s) (text-style (subs (text-style-name s) 0 (- (count (text-style-name s)) 11))) s))})
(host/register-enum! "java.time.format.TextStyle" (mapv vector text-style-names text-styles))

;; FormatStyle is an enum: its constants in JDK declaration order, declared
;; through jolt.host/register-enum! (values, valueOf, ordinal, compareTo,
;; EnumSet, the #object print form).
(def ^:private style-names ["FULL" "LONG" "MEDIUM" "SHORT"])
(def ^:private style-key {"SHORT" :short "MEDIUM" :medium "LONG" :long "FULL" :full})
(def ^:private style-ordinal (zipmap style-names (range)))
(def ^:private format-styles
  (mapv (fn [s] (impl/value :jolt.time/format-style {:style s})) style-names))
(impl/register-type! :jolt.time/format-style
  {:eq (fn [a b] (= (impl/field a :style) (impl/field b :style))) :hash (fn [s] (hash (impl/field s :style)))
   :str (fn [s] (impl/field s :style))
   :enum? true
   ;; Enum.compareTo: the ordinal difference
   :cmp (fn [a b] (- (style-ordinal (impl/field a :style)) (style-ordinal (impl/field b :style))))
   :classes #{"java.time.format.FormatStyle" "FormatStyle"
              "java.lang.Comparable" "Comparable" "java.lang.Enum" "Enum"}})
(host/register-enum! "java.time.format.FormatStyle" (mapv vector style-names format-styles))

;; ResolverStyle: how parsed fields are resolved (STRICT rejects 2026-02-30,
;; SMART clamps the day to the month length, LENIENT rolls over). Same enum
;; model as FormatStyle.
(def ^:private rs-names ["STRICT" "SMART" "LENIENT"])
(def ^:private rs-ordinal (zipmap rs-names (range)))
(def ^:private rs-values (mapv (fn [s] (impl/value :jolt.time/resolver-style {:style s})) rs-names))
(defn resolver-style [n] (nth rs-values (rs-ordinal n)))
(defn resolver-style-name [r] (impl/field r :style))
(impl/register-type! :jolt.time/resolver-style
  {:eq (fn [a b] (= (resolver-style-name a) (resolver-style-name b))) :hash (fn [s] (hash (resolver-style-name s)))
   :str resolver-style-name :enum? true :class "java.time.format.ResolverStyle"
   :cmp (fn [a b] (- (rs-ordinal (resolver-style-name a)) (rs-ordinal (resolver-style-name b))))
   :classes #{"java.time.format.ResolverStyle" "ResolverStyle"
              "java.lang.Comparable" "Comparable" "java.lang.Enum" "Enum"}})
(host/register-enum! "java.time.format.ResolverStyle" (mapv vector rs-names rs-values))

(defn format-style "A FormatStyle as :short, :medium, :long or :full." [s]
  (style-key (impl/field s :style)))

;; SignStyle: how a number's sign prints and parses.
(def ^:private sign-names ["NORMAL" "ALWAYS" "NEVER" "NOT_NEGATIVE" "EXCEEDS_PAD"])
(def ^:private sign-ordinal (zipmap sign-names (range)))
(def ^:private sign-keys {"NORMAL" :normal "ALWAYS" :always "NEVER" :never
                          "NOT_NEGATIVE" :not-negative "EXCEEDS_PAD" :exceeds-pad})
(defn- sign-name [s] (impl/field s :style))
(defn sign-style [s] (sign-keys (sign-name s)))
(impl/register-type! :jolt.time/sign-style
  {:eq (fn [a b] (= (sign-name a) (sign-name b))) :hash (fn [s] (hash (sign-name s)))
   :str sign-name :enum? true :class "java.time.format.SignStyle"
   :cmp (fn [a b] (- (sign-ordinal (sign-name a)) (sign-ordinal (sign-name b))))
   :classes #{"java.time.format.SignStyle" "SignStyle"
              "java.lang.Comparable" "Comparable" "java.lang.Enum" "Enum"}})
(host/register-enum! "java.time.format.SignStyle"
                     (mapv (fn [n] [n (impl/value :jolt.time/sign-style {:style n})]) sign-names))
