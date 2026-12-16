(ns jolt.time.pattern
  "The elements a DateTimeFormatter is made of: what ofPattern and
  DateTimeFormatterBuilder build, and how each one prints, parses and describes
  itself, as java.time.format.DateTimeFormatterBuilder does it.

  An element is a map with its kind under :k. A builder is a stack of frames, one
  per open optional section; `compile-items` turns the finished items into a
  printer (fn [view sb optional?]) -> printed? and a parser (fn [state text pos])
  -> the next state, or, when the text does not match, the index it failed at as
  (- -1 index)."
  (:require [clojure.string :as str]
            [jolt.host :as host]
            [jolt.time.impl :as impl :refer [civil-from-days days-from-civil]]
            [jolt.time.util :as u]
            [jolt.time.format-data :as fd]
            [jolt.time.locale-data :as ld]
            [jolt.time.parsed :as p]
            [jolt.time.zone-names :as zn]
            [jolt.time.zones :as z]))

(defn- illegal! [& msg] (throw (host/throwable "java.lang.IllegalArgumentException" (apply str msg))))
(defn- letter? [c] (let [x (int c)] (or (and (>= x 65) (<= x 90)) (and (>= x 97) (<= x 122)))))
(defn- digit-at [s i] (let [x (- (int (nth s i)) 48)] (when (and (>= x 0) (<= x 9)) x)))

;; --- building -----------------------------------------------------------------
;; :vp is the index of the number an adjacent one may take digits from.
(def empty-builder [{:items [] :vp nil :pad nil}])

(defn add [b el]
  (let [{:keys [items pad] :as frame} (peek b)
        el (if pad {:k :pad :el el :width (nth pad 0) :char (nth pad 1)} el)]
    (conj (pop b) (assoc frame :items (conj items el) :vp nil :pad nil))))

(defn- adjacent? [el] (and (= (:min el) (:max el)) (= :not-negative (:sign el))))
(defn- item-in [frame i] (get-in frame [:items i]))
(defn add-number
  "Adds a number; one that follows another directly is told apart from it by
  width, as the JDK's adjacent value parsing does (yyyyMMdd)."
  [b el]
  (let [vp (:vp (peek b))]
    (if-not vp
      (let [b (add b el)] (conj (pop b) (assoc (peek b) :vp (dec (count (:items (peek b)))))))
      (let [base (item-in (peek b) vp)
            fixed (adjacent? el)
            base (if fixed (update base :later + (:max el)) (assoc base :later -1))
            b (add b (if fixed (assoc el :later -1) el))
            frame (assoc-in (peek b) [:items vp] base)]
        (conj (pop b) (assoc frame :vp (if fixed vp (dec (count (:items frame))))))))))

(defn- check-widths [mn mx]
  (when-not (<= 1 mn 19) (illegal! "The minimum width must be from 1 to 19 inclusive but was " mn))
  (when-not (<= 1 mx 19) (illegal! "The maximum width must be from 1 to 19 inclusive but was " mx))
  (when (< mx mn) (illegal! "The maximum width must exceed or equal the minimum width but " mx " < " mn)))
(defn value
  ([b f] (add-number b {:k :number :f f :min 1 :max 19 :sign :normal :later 0}))
  ([b f width]
   (when-not (<= 1 width 19) (illegal! "The width must be from 1 to 19 inclusive but was " width))
   (add-number b {:k :number :f f :min width :max width :sign :not-negative :later 0}))
  ([b f mn mx sign]
   (check-widths mn mx)
   (add-number b {:k :number :f f :min mn :max mx :sign sign :later 0})))
(defn reduced-value [b f mn mx base shown]
  (when-not (<= 1 mn 10) (illegal! "The minWidth must be from 1 to 10 inclusive but was " mn))
  (when-not (<= 1 mx 10) (illegal! "The maxWidth must be from 1 to 10 inclusive but was " mn))
  (when (< mx mn) (illegal! "Maximum width must exceed or equal the minimum width but " mx " < " mn))
  (add-number b {:k :reduced :f f :min mn :max mx :sign :not-negative :base base :shown shown :later 0}))
(defn fraction [b f mn mx point]
  (when-not (<= 0 mn 9) (illegal! "Minimum width must be from 0 to 9 inclusive but was " mn))
  (when-not (<= 1 mx 9) (illegal! "Maximum width must be from 1 to 9 inclusive but was " mx))
  (when (< mx mn) (illegal! "Maximum width must exceed or equal the minimum width but " mx " < " mn))
  (let [[_ a b*] (p/field-range f)]
    (when-not (= a b*) (illegal! "Field must have a fixed set of values: " (p/field-label f))))
  (let [el {:k :fraction :f f :min mn :max mx :sign :not-negative :point point :later 0}]
    (if (and (= mn mx) (not point)) (add-number b el) (add b el))))
(defn literal [b s] (if (= "" s) b (add b {:k :literal :s s})))
(defn text [b f style] (add b {:k :text :f f :style style}))
(defn text-map [b f m] (add b {:k :text :f f :style "FULL" :map m}))

(def offset-patterns
  ["+HH" "+HHmm" "+HH:mm" "+HHMM" "+HH:MM" "+HHMMss" "+HH:MM:ss" "+HHMMSS" "+HH:MM:SS" "+HHmmss" "+HH:mm:ss"
   "+H" "+Hmm" "+H:mm" "+HMM" "+H:MM" "+HMMss" "+H:MM:ss" "+HMMSS" "+H:MM:SS" "+Hmmss" "+H:mm:ss"])
(defn offset [b pattern none]
  (let [type (first (keep-indexed (fn [i x] (when (= x pattern) i)) offset-patterns))]
    (when-not type (illegal! "Invalid zone offset pattern: " pattern))
    (add b {:k :offset :type type :none none})))

(defn open-optional [b] (conj (conj (pop b) (assoc (peek b) :vp nil)) {:items [] :vp nil :pad nil}))
(defn close-optional [b]
  (when (= 1 (count b))
    (throw (host/throwable "java.lang.IllegalStateException"
                           "Cannot call optionalEnd() as there was no previous call to optionalStart()")))
  (let [items (:items (peek b)) b (pop b)]
    (if (seq items) (add b {:k :group :optional? true :items items}) b)))
(defn items [b] (if (= 1 (count b)) (:items (peek b)) (recur (close-optional b))))

;; --- pattern letters ----------------------------------------------------------
(def ^:private letter-fields
  {\G "ERA" \y "YEAR_OF_ERA" \u "YEAR" \Q "QUARTER_OF_YEAR" \q "QUARTER_OF_YEAR"
   \M "MONTH_OF_YEAR" \L "MONTH_OF_YEAR" \D "DAY_OF_YEAR" \d "DAY_OF_MONTH"
   \F "ALIGNED_WEEK_OF_MONTH" \E "DAY_OF_WEEK" \c "DAY_OF_WEEK" \e "DAY_OF_WEEK" \a "AMPM_OF_DAY"
   \H "HOUR_OF_DAY" \k "CLOCK_HOUR_OF_DAY" \K "HOUR_OF_AMPM" \h "CLOCK_HOUR_OF_AMPM"
   \m "MINUTE_OF_HOUR" \s "SECOND_OF_MINUTE" \S "NANO_OF_SECOND" \A "MILLI_OF_DAY"
   \n "NANO_OF_SECOND" \N "NANO_OF_DAY" \g "MODIFIED_JULIAN_DAY"})
(defn- too-many! [c] (illegal! "Too many pattern letters: " c))
(defn- week-value [b c n mx] (add-number b {:k :week :letter c :min n :max mx :sign :not-negative :later 0}))
(defn- text-styled [b c n f suffix]
  (text b f (str (case n 3 "SHORT" 4 "FULL" 5 "NARROW" (too-many! c)) suffix)))

(defn- named-letter
  "A letter whose count picks between a number and a name."
  [b c n f]
  (let [suffix (if (#{\L \q \c} c) "_STANDALONE" "")]
    (cond
      (and (= c \c) (= n 2)) (illegal! "Invalid pattern \"cc\"")
      (> n 2) (text-styled b c n f suffix)
      (#{\c \e} c) (week-value b c n n)
      (= c \E) (text b f "SHORT")
      (= n 1) (value b f)
      :else (value b f 2))))

(defn- field-letter [b c n f]
  (case c
    (\y \u) (cond (= n 2) (reduced-value b f 2 2 2000 "2000-01-01")
                  (< n 4) (value b f n 19 :normal)
                  :else (value b f n 19 :exceeds-pad))
    (\M \L \Q \q \E \e \c) (named-letter b c n f)
    \G (if (< n 4) (text b f "SHORT") (text-styled b c n f ""))
    \a (if (= n 1) (text b f "SHORT") (too-many! c))
    \S (fraction b f n n false)
    \F (if (= n 1) (value b f) (too-many! c))
    \D (case n 1 (value b f) (2 3) (value b f n 3 :not-negative) (too-many! c))
    \g (value b f n 19 :normal)
    (\A \n \N) (value b f n 19 :not-negative)
    (case n 1 (value b f) 2 (value b f 2) (too-many! c))))

(defn- zone-letter [b c n]
  (case c
    \V (if (= n 2) (add b {:k :zone-id :shown "ZoneId()"}) (illegal! "Pattern letter count must be 2: V"))
    \z (if (> n 4) (too-many! c) (add b {:k :zone-text :full? (= n 4)}))
    \v (case n
         (1 4) (add b {:k :zone-text :full? (= n 4) :generic? true})
         (illegal! "Wrong number of pattern letters: v"))
    \Z (cond (< n 4) (offset b "+HHMM" "+0000")
             (= n 4) (add b {:k :localized-offset :full? true})
             (= n 5) (offset b "+HH:MM:ss" "Z")
             :else (too-many! c))
    \O (case n
         (1 4) (add b {:k :localized-offset :full? (= n 4)})
         (illegal! "Pattern letter count must be 1 or 4: O"))
    \X (if (> n 5) (too-many! c) (offset b (nth offset-patterns (if (= n 1) 1 (inc n))) "Z"))
    \x (if (> n 5) (too-many! c)
           (offset b (nth offset-patterns (if (= n 1) 1 (inc n)))
                   (cond (= n 1) "+00" (even? n) "+0000" :else "+00:00")))
    nil))

(defn- add-letter [b c n]
  (if-let [f (letter-fields c)]
    (field-letter b c n f)
    (case c
      (\V \z \v \Z \O \X \x) (zone-letter b c n)
      \W (if (> n 1) (too-many! c) (week-value b c n n))
      \w (if (> n 2) (too-many! c) (week-value b c n 2))
      \Y (week-value b c n (if (= n 2) 2 19))
      \B (add b {:k :day-period
                 :style (case n 1 "SHORT" 4 "FULL" 5 "NARROW" (illegal! "Wrong number of pattern letters: B"))})
      (illegal! "Unknown pattern letter: " c))))

(defn- quoted
  "[literal next-index] of the quoted text opening at I."
  [pattern i n]
  (loop [j (inc i) out ""]
    (cond (>= j n) (illegal! "Pattern ends with an incomplete string literal: " pattern)
          (not= \' (nth pattern j)) (recur (inc j) (str out (nth pattern j)))
          (and (< (inc j) n) (= \' (nth pattern (inc j)))) (recur (+ j 2) (str out "'"))
          :else [(if (= "" out) "'" out) (inc j)])))
(defn- run-end [pattern i n]
  (let [c (nth pattern i)] (loop [j (inc i)] (if (and (< j n) (= c (nth pattern j))) (recur (inc j)) j))))
(defn pad-next [b width c]
  (when (< width 1) (illegal! "The pad width must be at least one but was " width))
  (conj (pop b) (assoc (peek b) :pad [width c] :vp nil)))

(defn add-pattern [b pattern]
  (let [n (count pattern)]
    (loop [i 0 b b]
      (if (>= i n)
        b
        (let [c (nth pattern i)]
          (cond
            (= c \p) (let [j (run-end pattern i n)]
                       (when-not (and (< j n) (letter? (nth pattern j)))
                         (illegal! "Pad letter 'p' must be followed by valid pad pattern: " pattern))
                       (let [e (run-end pattern j n)]
                         (recur e (add-letter (pad-next b (- j i) \space) (nth pattern j) (- e j)))))
            (letter? c) (let [j (run-end pattern i n)] (recur j (add-letter b c (- j i))))
            (= c \') (let [[s j] (quoted pattern i n)] (recur j (literal b s)))
            (= c \[) (recur (inc i) (open-optional b))
            (= c \]) (do (when (= 1 (count b))
                           (illegal! "Pattern invalid as it contains ] without previous ["))
                         (recur (inc i) (close-optional b)))
            (#{\{ \} \#} c) (illegal! "Pattern includes reserved character: '" c "'")
            :else (recur (inc i) (literal b (str c)))))))))

;; --- toString -----------------------------------------------------------------
(def ^:private sign-names
  {:normal "NORMAL" :always "ALWAYS" :never "NEVER" :not-negative "NOT_NEGATIVE" :exceeds-pad "EXCEEDS_PAD"})
(defn- quote-text [s] (str "'" (str/replace s "'" "''") "'"))
(defn- week-label [{:keys [letter min]}]
  (str "Localized("
       (case letter
         \Y (case min
              1 "WeekBasedYear"
              2 "ReducedValue(WeekBasedYear,2,2,2000-01-01)"
              (str "WeekBasedYear," min ",19," (if (< min 4) "NORMAL" "EXCEEDS_PAD")))
         \w (str "WeekOfWeekBasedYear," min)
         \W (str "WeekOfMonth," min)
         (str "DayOfWeek," min))
       ")"))
(declare describe)
(defn describe-all [els] (apply str (map describe els)))
(defn describe [{:keys [k f min max sign] :as el}]
  (let [style (if (:full? el) "FULL" "SHORT")]
    (case k
      :number (str "Value(" (p/field-label f)
                   (cond (and (= min 1) (= max 19) (= sign :normal)) ""
                         (adjacent? el) (str "," min)
                         :else (str "," min "," max "," (sign-names sign))) ")")
      :reduced (str "ReducedValue(" (p/field-label f) "," min "," max "," (:shown el) ")")
      :fraction (str "Fraction(" (p/field-label f) "," min "," max (if (:point el) ",DecimalPoint" "") ")")
      :week (week-label el)
      :literal (quote-text (:s el))
      :text (str "Text(" (p/field-label f) (if (= "FULL" (:style el)) "" (str "," (:style el))) ")")
      :group (str (if (:optional? el) "[" "(") (describe-all (:items el)) (if (:optional? el) "]" ")"))
      :case (str "ParseCaseSensitive(" (:on? el) ")")
      :strict (str "ParseStrict(" (:on? el) ")")
      :default (str "DefaultValue(" (p/field-label f) "," (:value el) ")")
      :offset (str "Offset(" (nth offset-patterns (:type el)) "," (quote-text (:none el)) ")")
      :localized-offset (str "LocalizedOffset(" style ")")
      :zone-id (:shown el)
      :zone-text (str "ZoneText(" (or (:style el) style) ")")
      :day-period (str "DayPeriod(" (:style el) ")")
      :instant "Instant()"
      :localized (let [[kind st] (:style el) st (str/upper-case (name st))]
                   (str "Localized(" (if (= kind :time) "" st) "," (if (= kind :date) "" st) ")"))
      :pad (str "Pad(" (describe (:el el)) "," (:width el) (if (= \space (:char el)) ")" (str ",'" (:char el) "')"))))))

;; --- what is printed ----------------------------------------------------------
;; A view of the value being printed: its epoch day and nano of day, offset and
;; zone, each nil when it has none. :fields holds what only some types have
;; (a YearMonth's month, an Instant's second, a parse's leftovers), :source the
;; value itself, for messages.
(defrecord View [source ed nod off zone fields])

(defn view-field [w f]
  (let [fs (:fields w)]
    (or (when fs (get fs f))
        (when-let [ed (:ed w)] (p/date-field f ed))
        (when (string? f)
          (or (when-let [nod (:nod w)] (p/time-field f nod))
              (when (= f "OFFSET_SECONDS") (:off w))
              (when (and (= f "INSTANT_SECONDS") (:ed w) (:nod w) (:off w))
                (- (+ (* 86400 (:ed w)) (quot (:nod w) u/nanos-per-sec)) (:off w))))))))
(defn- missing-label
  "The field the JDK names when a view lacks F: the one F is computed from."
  [f]
  (cond (not (string? f)) "DAY_OF_WEEK"
        (#{"JULIAN_DAY" "MODIFIED_JULIAN_DAY" "RATA_DIE"} f) "EPOCH_DAY"
        :else f))
(defn- read-field
  "F of view W; nil when it has none and OPT, else a throw."
  [w f opt]
  (or (view-field w f) (when-not opt (p/unsupported! (missing-label f)))))
(defn- no-zone [w opt]
  (when-not opt (p/date-time-error! (str "Unable to extract ZoneId from temporal " (:source w)))))

(def ^:private zeros "0000000000000000000")
(def ^:private pow10 (vec (take 20 (iterate #(*' 10 %) 1))))
(defn- append-padded [sb n width]
  (if (and (= width 2) (< n 100))
    (do (when (< n 10) (.append sb "0")) (.append sb n))
    (let [s (str n) k (- width (count s))]
      (when (pos? k) (.append sb (subs zeros 0 k)))
      (.append sb s))))

;; --- numbers ------------------------------------------------------------------
(defn- print-number [{:keys [f min max sign]}]
  (let [fixed? (= sign :not-negative)
        limit (nth pow10 max)
        sign-limit (when (= sign :exceeds-pad) (if (< min 19) (nth pow10 min) nil))
        cannot! (fn [v why] (p/date-time-error! (str "Field " (p/field-label f)
                                                     " cannot be printed as the value " v why)))]
    (fn [w sb opt]
      (if-let [v (read-field w f opt)]
        (let [a (if (neg? v) (- v) v)]
          (when (>= a limit) (cannot! v (str " exceeds the maximum print width of " max)))
          (if (neg? v)
            (do (when fixed? (cannot! v " cannot be negative according to the SignStyle"))
                (when-not (= sign :never) (.append sb "-")))
            (when (or (= sign :always) (and sign-limit (>= v sign-limit))) (.append sb "+")))
          (append-padded sb a min)
          true)
        false))))

;; what a parse has read so far; :zone-name says which of its names the zone was given by
(defrecord State [pos fields zone zone-name period case strict])
(def start-state (->State 0 {} nil nil nil true true))

(defn- sign-ok? [sign positive? strict? fixed?]
  (case sign
    :normal (or (not positive?) (not strict?))
    (:always :exceeds-pad) true
    (and (not strict?) (not fixed?))))

(defn- put-parsed
  "Sets F, read from TEXT between POS and END."
  [st f v pos end]
  (let [fields (:fields st) old (get fields f)]
    (if (and old (not= old v))
      (- -1 pos)
      (->State end (assoc fields f v) (:zone st) (:zone-name st) (:period st) (:case st) (:strict st)))))
(defn- moved "ST, read up to END." [st end]
  (->State end (:fields st) (:zone st) (:zone-name st) (:period st) (:case st) (:strict st)))

(defn- scan-digits
  "[value end] of up to MAX digits from I."
  [s len i max]
  (let [stop (clojure.core/min len (+ i max))]
    (loop [j i acc 0]
      (let [d (when (< j stop) (digit-at s j))]
        (if d (recur (inc j) (+ (* acc 10) d)) [acc j])))))

(defn- fixed-width? [{:keys [k min max sign later point]} strict?]
  (case k
    :fraction (and strict? (= min max) (not point))
    :reduced (and strict? (or (= later -1) (and (pos? later) (= min max))))
    (or (= later -1) (and (pos? later) (= min max) (= sign :not-negative)))))

(defn- in-century [{:keys [min base]} v width]
  (if (and (= width min) (>= v 0))
    (let [range (nth pow10 min) y (+ (- base (rem base range)) v)] (if (< y base) (+ y range) y))
    v))

(defn- parse-fixed-number
  "The parser of a number of exactly N digits with no sign, the usual element of a
  strict pattern; LENIENT is the full one, for a lenient parse."
  [f n lenient]
  (fn [st s pos]
    (if-not (:strict st)
      (lenient st s pos)
      (let [end (+ pos n) len (count s)]
        (loop [i pos acc 0]
          (if (= i end)
            (put-parsed st f acc pos end)
            (let [d (when (< i len) (digit-at s i))]
              (if d (recur (inc i) (+ (* acc 10) d)) (- -1 pos)))))))))
(defn- parse-any-number [{:keys [k f min max sign later] :as el}]
  (let [extra (if (pos? later) later 0)
        fixed-strict (fixed-width? el true) fixed-lenient (fixed-width? el false)]
    (fn [st s pos]
      (let [len (count s) strict? (:strict st)
            c (when (< pos len) (nth s pos))
            signed (when (or (= c \+) (= c \-)) c)
            fail (- -1 pos)]
        (cond
          (nil? c) fail
          (and signed (not (sign-ok? sign (= signed \+) strict? (= min max)))) fail
          (and (nil? signed) strict? (= sign :always)) fail
          :else
          (let [start (if signed (inc pos) pos)
                narrow? (or strict? (if strict? fixed-strict fixed-lenient))
                least (if narrow? min 1)
                most (+ (if narrow? max 9) extra)
                [v end] (scan-digits s len start most)
                [v end] (if (pos? extra)
                          (scan-digits s len start (clojure.core/max least (- end start extra)))
                          [v end])
                width (- end start)]
            (cond
              (< width least) (- -1 start)
              (and (= signed \-) strict? (zero? v)) fail
              (and (= sign :exceeds-pad) strict? (= signed \+) (<= width min)) fail
              (and (= sign :exceeds-pad) strict? (nil? signed) (> width min)) (- -1 start)
              (= k :reduced) (put-parsed st f (in-century el v width) start end)
              :else (put-parsed st f (if (= signed \-) (- v) v) start end))))))))

(defn- print-reduced [{:keys [f min max base]}]
  (let [short-range (nth pow10 min) long-range (nth pow10 max)]
    (fn [w sb opt]
      (if-let [v (read-field w f opt)]
        (do (append-padded sb (rem (abs v) (if (and (>= v base) (< v (+ base short-range))) short-range long-range)) min)
            true)
        false))))

(defn- parse-number [{:keys [k f min max sign later] :as el}]
  (let [parse (parse-any-number el)]
    (if (and (= k :number) (= min max) (= sign :not-negative) (<= later 0)) (parse-fixed-number f min parse) parse)))

;; a fraction is its field's share of the field's range, to nine digits
(defn- field-size [f] (let [[lo _ hi] (p/field-range f)] [lo (inc (- hi lo))]))
(defn- print-fraction [{:keys [f min max point]}]
  (let [[lo size] (field-size f)]
    (fn [w sb opt]
      (if-let [v (read-field w f opt)]
        (let [nine (u/pad-left (str (quot (* (- (p/check f v) lo) 1000000000) size)) 9)
              used (loop [i 9] (if (and (pos? i) (= \0 (nth nine (dec i)))) (recur (dec i)) i))
              width (clojure.core/max min (clojure.core/min used max))]
          (when (pos? width)
            (when point (.append sb "."))
            (.append sb (subs nine 0 width)))
          true)
        false))))
(defn- parse-fraction [{:keys [f min max point later] :as el}]
  (let [[lo size] (field-size f) fixed? (fixed-width? el true)]
    (fn [st s pos]
      (let [len (count s)
            narrow? (or (:strict st) (and (:strict st) fixed?))
            least (if narrow? min 0) most (if narrow? max 9)
            none (if (pos? least) (- -1 pos) (assoc st :pos pos))]
        (if (or (>= pos len) (and point (not= \. (nth s pos))))
          none
          (let [start (if point (inc pos) pos)
                [v end] (scan-digits s len start most)
                width (- end start)]
            (if (< width least)
              (- -1 start)
              (put-parsed st f (+ lo (quot (* v size) (nth pow10 width))) start end))))))))

;; --- text ---------------------------------------------------------------------
(defn- same-text?
  "Is TEXT at POS of S, by the state's case rule?"
  [st s pos text]
  (let [n (count text) end (+ pos n)]
    (and (<= end (count s))
         (loop [i 0]
           (or (= i n)
               (let [a (nth s (+ pos i)) b (nth text i)]
                 (and (or (= a b)
                          (and (not (:case st)) (= (str/lower-case (str a)) (str/lower-case (str b)))))
                      (recur (inc i)))))))))

(defn- names-from [k locale] (get-in ld/display-names [(ld/table-id ld/display-names locale) :text k]))
(defn- month-or-day-names [f style locale]
  (let [month? (= f "MONTH_OF_YEAR")
        alone? (str/ends-with? style "_STANDALONE")
        base (if month? "months" "days")
        normal (fn [full?] (if month? (ld/months locale full?) (ld/days locale full?)))]
    (case (first (str/split style #"_"))
      "FULL" (or (when alone? (names-from (keyword (str base "-standalone")) locale)) (normal true))
      "SHORT" (or (when alone? (names-from (keyword (str base "-short-standalone")) locale)) (normal false))
      (or (names-from (keyword (str base "-narrow")) locale)
          (when-not month? ["M" "T" "W" "T" "F" "S" "S"])))))
(defn- field-names
  "The names of F's values in STYLE as a vector from the field's first value, or
  nil for a field (or style) the locale writes as a number."
  [f style locale]
  (case f
    ("MONTH_OF_YEAR" "DAY_OF_WEEK") (month-or-day-names f style locale)
    "AMPM_OF_DAY" (fd/text locale :am-pm)
    "ERA" (nth (fd/text locale :eras) (case (first (str/split style #"_")) "FULL" 0 "SHORT" 1 2))
    "QUARTER_OF_YEAR" (case style
                        "FULL" (nth (fd/text locale :quarters) 0) "SHORT" (nth (fd/text locale :quarters) 1)
                        "FULL_STANDALONE" (nth (fd/text locale :quarters) 2)
                        "SHORT_STANDALONE" (nth (fd/text locale :quarters) 3)
                        nil)
    nil))
(def ^:private all-styles ["FULL" "FULL_STANDALONE" "SHORT" "SHORT_STANDALONE" "NARROW" "NARROW_STANDALONE"])
(defn- by-length [entries] (sort-by #(- (count (nth % 0))) entries))
(defn- name-values
  "[text value] pairs, longest first; a text two values share reads as the later."
  [names lo]
  (into {} (map-indexed (fn [i s] [s (+ lo i)])) names))

(defn- print-text [{:keys [f style] :as el} locale]
  (let [lo (nth (p/field-range f) 0)
        m (:map el)
        names (when-not m (field-names f style locale))
        number (print-number {:f f :min 1 :max 19 :sign :normal})]
    (fn [w sb opt]
      (if-let [v (read-field w f opt)]
        (if-let [s (if m (get m v) (get names (- v lo)))]
          (do (.append sb s) true)
          (number w sb opt))
        false))))
(defn- parse-text [{:keys [f style] :as el} locale]
  (let [lo (nth (p/field-range f) 0)
        entries (fn [style] (if-let [m (:map el)]
                              (map (fn [[v s]] [s v]) m)
                              (name-values (field-names f style locale) lo)))
        strict (by-length (entries style))
        lenient (if (:map el) strict (by-length (into {} (mapcat entries) (reverse all-styles))))
        number (parse-number {:k :number :f f :min 1 :max 19 :sign :normal :later 0})]
    (fn [st s pos]
      (let [strict? (:strict st)]
        (if-let [[text v] (some (fn [e] (when (same-text? st s pos (nth e 0)) e)) (if strict? strict lenient))]
          (put-parsed st f v pos (+ pos (count text)))
          (if (and strict? (seq strict)) (- -1 pos) (number st s pos)))))))

(defn- period-name [style] (case style "FULL" 2 "SHORT" 3 4))
(defn- print-period [{:keys [style]} locale]
  (let [periods (fd/text locale :day-periods) col (period-name style)]
    (fn [w sb opt]
      (if-let [h (read-field w "HOUR_OF_DAY" opt)]
        (let [m (+ (* 60 h) (or (view-field w "MINUTE_OF_HOUR") 0))]
          (.append sb (nth (some (fn [[from to :as pd]]
                                   (when (cond (= from to) (= m from)
                                               (< from to) (and (<= from m) (< m to))
                                               :else (or (<= from m) (< m to)))
                                     pd))
                                 periods)
                           col))
          true)
        false))))
(defn- parse-period [{:keys [style]} locale]
  (let [cols (fn [cs] (by-length (into {} (for [pd (reverse (fd/text locale :day-periods)) c cs] [(nth pd c) pd]))))
        strict (cols [(period-name style)]) lenient (cols [2 3 4])]
    (fn [st s pos]
      (if-let [[text pd] (some (fn [e] (when (same-text? st s pos (nth e 0)) e)) (if (:strict st) strict lenient))]
        (assoc st :pos (+ pos (count text)) :period (subvec pd 0 2))
        (- -1 pos)))))

;; --- offsets ------------------------------------------------------------------
(defn- offset-parts [secs] (let [a (abs secs)] [(quot a 3600) (rem (quot a 60) 60) (rem a 60)]))
(defn- print-offset [{:keys [type none]}]
  (let [two-hours? (< type 11) t (rem type 11) colon (if (and (pos? t) (even? t)) ":" "")]
    (fn [w sb opt]
      (if-let [secs (read-field w "OFFSET_SECONDS" opt)]
        (let [[h m s] (offset-parts secs)
              minutes? (or (<= 3 t 8) (and (>= t 9) (pos? s)) (and (>= t 1) (pos? m)))
              seconds? (and minutes? (or (= t 7) (= t 8) (and (>= t 5) (pos? s))))]
          (if (zero? (+ h (if minutes? m 0) (if seconds? s 0)))
            (.append sb none)
            (do (.append sb (if (neg? secs) "-" "+"))
                (append-padded sb h (if two-hours? 2 1))
                (when minutes? (.append sb colon) (append-padded sb m 2))
                (when seconds? (.append sb colon) (append-padded sb s 2))))
          true)
        false))))

(defn- two-digits
  "[value end] of two digits 00-59 at I, after a colon when COLON; nil without them."
  [s i colon]
  (let [i (if colon (when (and (< i (count s)) (= \: (nth s i))) (inc i)) i)]
    (when (and i (<= (+ i 2) (count s)))
      (let [a (digit-at s i) b (digit-at s (inc i))]
        (when (and a b (<= (+ (* 10 a) b) 59)) [(+ (* 10 a) b) (+ i 2)])))))
(defn- scan-hour [s i two?]
  (or (two-digits s i false)
      (when-not two? (when-let [d (and (< i (count s)) (digit-at s i))] [d (inc i)]))))
(defn- scan-offset
  "[seconds end] of the offset after a sign at I, for offset type T, or nil."
  [s i type]
  (let [two? (< type 11) t (rem type 11) colon (and (pos? t) (even? t))]
    (when-let [[h e1] (scan-hour s i two?)]
      (let [mins (when (pos? t) (two-digits s e1 colon))
            [m e2] (or mins [0 e1])
            secs (when (and mins (>= t 5)) (two-digits s e2 colon))
            [sec e3] (or secs [0 e2])]
        (when-not (or (and (<= 3 t 8) (nil? mins)) (and (<= 7 t 8) (nil? secs)))
          (when (> h 23)
            (p/date-time-error! "Value out of range: Hour[0-23], Minute[0-59], Second[0-59]"))
          [(+ (* 3600 h) (* 60 m) sec) e3])))))
(defn- lenient-offset-type [s pos type]
  (let [two? (< type 11) t (rem type 11)
        colon (or (and (pos? t) (even? t))
                  (and (zero? t) (< (+ pos 3) (count s)) (= \: (nth s (+ pos (if two? 3 2))))))]
    (+ (if colon 10 9) (if two? 0 11))))
(defn- parse-offset [{:keys [type none]}]
  (fn [st s pos]
    (let [c (when (< pos (count s)) (nth s pos)) empty-none? (= "" none)]
      (if (and (not empty-none?) (same-text? st s pos none))
        (put-parsed st "OFFSET_SECONDS" 0 pos (+ pos (count none)))
        (if-let [[secs end] (when (or (= c \+) (= c \-))
                              (scan-offset s (inc pos) (if (:strict st) type (lenient-offset-type s pos type))))]
          (put-parsed st "OFFSET_SECONDS" (if (= c \-) (- secs) secs) pos end)
          (if empty-none? (put-parsed st "OFFSET_SECONDS" 0 pos pos) (- -1 pos)))))))

(defn- print-localized-offset [{:keys [full?]} locale]
  (let [gmt (fd/text locale :gmt)]
    (fn [w sb opt]
      (if-let [secs (read-field w "OFFSET_SECONDS" opt)]
        (let [[h m s] (offset-parts secs)]
          (.append sb gmt)
          (when-not (zero? secs)
            (.append sb (if (neg? secs) "-" "+"))
            (append-padded sb h (if full? 2 1))
            (when (or full? (pos? m) (pos? s)) (.append sb ":") (append-padded sb m 2))
            (when (pos? s) (.append sb ":") (append-padded sb s 2)))
          true)
        false))))
(defn- parse-localized-offset [{:keys [full?]} locale]
  (let [gmt (fd/text locale :gmt)]
    (fn [st s pos]
      (let [i (+ pos (count gmt)) c (when (< i (count s)) (nth s i))]
        (cond
          (not (same-text? st s pos gmt)) (- -1 pos)
          (not (or (= c \+) (= c \-))) (put-parsed st "OFFSET_SECONDS" 0 pos i)
          :else
          (if-let [[h e1] (scan-hour s (inc i) full?)]
            (let [mins (two-digits s e1 true)
                  [m e2] (or mins [0 e1])
                  [sec e3] (or (when mins (two-digits s e2 true)) [0 e2])
                  secs (+ (* 3600 h) (* 60 m) sec)]
              (if (and full? (nil? mins))
                (- -1 pos)
                (put-parsed st "OFFSET_SECONDS" (if (= c \-) (- secs) secs) pos e3)))
            (- -1 pos)))))))

;; --- zones --------------------------------------------------------------------
(defn- zone-id-string [zone] (if (z/zo? zone) (z/zo-id (z/zo-secs zone)) (z/zid-id zone)))
(defn- offset-zone? [zone] (or (z/zo? zone) (= "Z" (z/zid-id zone)) (z/fixed-offset-zone? (z/zid-id zone))))
(defn- print-zone-id [{:keys [shown]}]
  (fn [w sb opt]
    (let [zone (:zone w)
          zone (case shown
                 "ZoneRegionId()" (when (and zone (not (offset-zone? zone))) zone)
                 "ZoneOrOffsetId()" (or zone (some-> (:off w) z/zone-offset))
                 zone)]
      (if zone (do (.append sb (zone-id-string zone)) true) (do (no-zone w opt) false)))))

(defn- zone-kind
  "Which of a zone's names a view takes: :standard or :daylight when it names an
  instant or a local time, else :generic."
  [w id]
  (let [{:keys [ed nod off]} w
        secs (cond (and ed nod off) (view-field w "INSTANT_SECONDS")
                   (and ed nod) (let [local (+ (* 86400 ed) (quot nod u/nanos-per-sec))]
                                  (- local (z/zone-offset-at-local id 0 local)))
                   :else nil)]
    (cond (nil? secs) :generic (z/daylight? id secs) :daylight :else :standard)))
(defn- print-zone-text [{:keys [full? generic? style]} locale]
  (let [names (zn/locale-of locale)]
    (fn [w sb opt]
      (if-let [zone (:zone w)]
        (let [id (zone-id-string zone)]
          (.append sb (or (when-not (or (= style "NARROW") (offset-zone? zone))
                            (zn/zone-name names id full? (if generic? :generic (zone-kind w id))))
                          id))
          true)
        (do (no-zone w opt) false)))))

(defn- zone-chars-end [s i] ; past the characters a region id is made of
  (loop [j i]
    (if (and (< j (count s)) (let [c (nth s j)] (or (letter? c) (digit-at s j) (#{\/ \_ \- \+ \~ \.} c))))
      (recur (inc j)) j)))
(def ^:private lower-ids (delay (into {} (map (fn [id] [(str/lower-case id) id])) (z/known-zone-ids))))
;; the full or short names a locale reads as a zone: {:names m :lower m :longest n}
(def ^:private names-read
  (memoize (fn [locale full?]
             (let [names (zn/name->zone locale full?)]
               {:names names :lower (into {} (map (fn [[n id]] [(str/lower-case n) id])) names)
                :longest (apply max (map count (keys names)))}))))
(defn- longest-in
  "[value end] of the longest prefix of S from I, up to END, that FIND knows."
  [find s i end]
  (loop [e end] (when (> e i) (if-let [v (find (subs s i e))] [v e] (recur (dec e))))))
(defn- region-at [st s i names]
  (let [exact? (:case st)
        ids (if exact? (let [known (z/known-zone-ids)] #(when (contains? known %) %))
                #(get @lower-ids (str/lower-case %)))
        named #(if exact? (get (:names names) %) (get (:lower names) (str/lower-case %)))
        a (longest-in ids s i (zone-chars-end s i))
        b (when names (longest-in named s i (min (count s) (+ i (:longest names)))))]
    ;; a name that is an id too, as CET is, reads as the name
    (if (and b (or (nil? a) (>= (nth b 1) (nth a 1)))) b a)))

(defn- put-zone [st zone end] (assoc st :pos end :zone zone))
(defn- prefixed-zone [prefix secs]
  (cond (= "" prefix) (z/zone-offset secs)
        (zero? secs) (z/zone-id-of-strict prefix)
        :else (z/zone-id-of-strict (str prefix (z/zo-id secs)))))
(defn- parse-prefixed
  "An offset after PREFIX (\"\", UT, UTC or GMT), which may stand alone."
  [st s pos i prefix]
  (let [c (when (< i (count s)) (nth s i))
        alone #(put-zone st (z/zone-id-of-strict prefix) i)
        found (when (or (= c \+) (= c \-)) (scan-offset s (inc i) 6))]
    (cond found (put-zone st (prefixed-zone prefix (if (= c \-) (- (nth found 0)) (nth found 0))) (nth found 1))
          (= "" prefix) (- -1 pos)
          :else (alone))))
(defn- parse-zone
  "The parser of a zone id, or, with NAMES the locale and style to read, a name too."
  [names]
  (let [table (delay (when names (names-read (:locale names) (:full? names))))]
    (fn [st s pos]
      (let [len (count s) c (when (< pos len) (nth s pos))
            has? (fn [t] (same-text? st s pos t))]
        (cond
          (nil? c) (- -1 pos)
          (or (= c \+) (= c \-)) (parse-prefixed st s pos pos "")
          (has? "GMT0") (put-zone st (z/zone-id-of-strict "GMT0") (+ pos 4))
          ;; French has names that start so, with a minus sign of their own (UTC−03:00)
          (and (has? "UTC") (or (nil? names) (= len (+ pos 3)) (#{\+ \-} (nth s (+ pos 3)))))
          (parse-prefixed st s pos (+ pos 3) "UTC")
          (has? "GMT") (parse-prefixed st s pos (+ pos 3) "GMT")
          (and (has? "UT") (not (has? "UTC"))) (parse-prefixed st s pos (+ pos 2) "UT")
          :else
          (if-let [[id end] (region-at st s pos @table)]
            (if (string? id)
              (put-zone st (z/zone-id-of-strict id) end)
              (assoc (put-zone st (z/zone-id-of-strict (nth id 0)) end) :zone-name (nth id 1)))
            (if (has? "Z") (put-zone st (z/zone-offset 0) (inc pos)) (- -1 pos))))))))

;; --- ISO instants -------------------------------------------------------------
(defn- print-instant [{:keys [digits]}]
  (fn [w sb opt]
    (if-let [secs (read-field w "INSTANT_SECONDS" opt)]
      (let [nano (or (view-field w "NANO_OF_SECOND") 0)
            ed (u/floor-div secs 86400) sod (u/floor-mod secs 86400)
            [y m d] (civil-from-days ed)
            nine (u/pad-left (str nano) 9)
            used (loop [i 9] (if (and (pos? i) (= \0 (nth nine (dec i)))) (recur (dec i)) i))
            width (cond (= digits -2) (* 3 (quot (+ used 2) 3)) (= digits -1) used :else digits)]
        (.append sb (u/pad4 y))
        (doseq [[sep v] [["-" m] ["-" d] ["T" (quot sod 3600)] [":" (rem (quot sod 60) 60)] [":" (rem sod 60)]]]
          (.append sb sep) (append-padded sb v 2))
        (when (pos? width) (.append sb ".") (.append sb (subs nine 0 width)))
        (.append sb "Z")
        true)
      false)))

(declare compile-items)
(defn- parse-instant [{:keys [digits]} env]
  (let [mn (clojure.core/max digits 0) mx (if (neg? digits) 9 digits)
        b (-> empty-builder
              (value "YEAR" 4 10 :exceeds-pad) (literal "-") (value "MONTH_OF_YEAR" 2) (literal "-")
              (value "DAY_OF_MONTH" 2) (literal "T") (value "HOUR_OF_DAY" 2) (literal ":")
              (value "MINUTE_OF_HOUR" 2) (literal ":") (value "SECOND_OF_MINUTE" 2))
        b (if (zero? mx) b (fraction b "NANO_OF_SECOND" mn mx true))
        parse (:parse (compile-items (items (offset b "+HH:MM:ss" "Z")) env))]
    (fn [st s pos]
      (let [r (parse (assoc st :fields {}) s pos)]
        (if (integer? r)
          r
          (let [g (fn [f] (get (:fields r) f 0))
                h (g "HOUR_OF_DAY") mi (g "MINUTE_OF_HOUR") sec (g "SECOND_OF_MINUTE") nano (g "NANO_OF_SECOND")
                midnight? (and (= h 24) (zero? mi) (zero? sec) (zero? nano))
                leap? (and (= h 23) (= mi 59) (= sec 60))
                h (if midnight? 0 h) sec (if leap? 59 sec)
                ok? (try (u/check-date (g "YEAR") (g "MONTH_OF_YEAR") (g "DAY_OF_MONTH"))
                         (u/check-time h mi sec nano) true
                         (catch RuntimeException _ false))]
            (if-not ok?
              (- -1 pos)
              (let [ed (+ (days-from-civil (g "YEAR") (g "MONTH_OF_YEAR") (g "DAY_OF_MONTH")) (if midnight? 1 0))
                    r2 (put-parsed st "INSTANT_SECONDS"
                                   (- (+ (* 86400 ed) (* 3600 h) (* 60 mi) sec) (g "OFFSET_SECONDS")) pos (:pos r))]
                (if (integer? r2) r2 (put-parsed r2 "NANO_OF_SECOND" nano pos (:pos r)))))))))))

;; --- compiling ----------------------------------------------------------------
;; ENV is {:locale id :week [first-day minimal-days]}; a compiled element is
;; {:print f :parse f}, and everything that depends on the locale is settled here.
(defn- week-element [{:keys [letter min max later]} [fd* md]]
  (let [field (fn [kind] [kind fd* md])
        num {:k :number :min min :max max :sign :not-negative :later later}]
    (case letter
      \Y (let [f (field :week-based-year)]
           (if (= min 2)
             (assoc num :k :reduced :f f :base 2000)
             (assoc num :f f :sign (if (< min 4) :normal :exceeds-pad))))
      \w (assoc num :f (field :week-of-year))
      \W (assoc num :f (field :week-of-month))
      (assoc num :f (field :dow)))))

(defn- setting [k] (fn [v] {:print (fn [_ _ _] true) :parse (fn [st _ pos] (assoc st k v :pos pos))}))

(defn- compile-pad [{:keys [el width char]} env compile-el]
  (let [{:keys [print parse]} (compile-el el env)]
    {:print (fn [w sb opt]
              (let [start (.length sb)]
                (if-not (print w sb opt)
                  false
                  (let [n (- (.length sb) start)]
                    (when (> n width)
                      (p/date-time-error! (str "Cannot print as output of " n " characters exceeds pad width of " width)))
                    (.insert sb start (apply str (repeat (- width n) char)))
                    true))))
     :parse (fn [st s pos]
              (let [strict? (:strict st) end (+ pos width)]
                (cond
                  (>= pos (count s)) (- -1 pos)
                  (and strict? (> end (count s))) (- -1 pos)
                  :else
                  (let [end (min end (count s))
                        start (loop [i pos] (if (and (< i end) (same-text? st s i (str char))) (recur (inc i)) i))
                        r (parse st (subs s 0 end) start)]
                    (cond (integer? r) r
                          (and strict? (not= (:pos r) end)) (- -1 (+ pos start))
                          :else r)))))}))

(defn- compile-group [{:keys [items optional?]} env]
  (let [{:keys [print parse]} (compile-items items env)]
    (if-not optional?
      {:print print :parse parse}
      {:print (fn [w sb _]
                (let [start (.length sb)]
                  (when-not (print w sb true) (.setLength sb start))
                  true))
       :parse (fn [st s pos]
                (let [r (parse st s pos)]
                  (if (integer? r) (moved st pos) r)))})))

(defn- compile-element [{:keys [k f] :as el} env]
  (let [locale (:locale env)]
    (case k
      :number {:print (print-number el) :parse (parse-number el)}
      :reduced {:print (print-reduced el) :parse (parse-number el)}
      :fraction {:print (print-fraction el) :parse (parse-fraction el)}
      :week (recur (week-element el (:week env)) env)
      :literal (let [s (:s el) n (count s)]
                 {:print (fn [_ sb _] (.append sb s) true)
                  :parse (fn [st t pos] (if (same-text? st t pos s) (moved st (+ pos n)) (- -1 pos)))})
      :text {:print (print-text el locale) :parse (parse-text el locale)}
      :group (compile-group el env)
      :case ((setting :case) (:on? el))
      :strict ((setting :strict) (:on? el))
      :default {:print (fn [_ _ _] true)
                :parse (fn [st _ pos]
                         (if (contains? (:fields st) f)
                           (assoc st :pos pos)
                           (put-parsed st f (:value el) pos pos)))}
      :offset {:print (print-offset el) :parse (parse-offset el)}
      :localized-offset {:print (print-localized-offset el locale) :parse (parse-localized-offset el locale)}
      :zone-id {:print (print-zone-id el) :parse (parse-zone nil)}
      :zone-text {:print (print-zone-text el locale) :parse (parse-zone {:locale (zn/locale-of locale) :full? (:full? el)})}
      :day-period {:print (print-period el locale) :parse (parse-period el locale)}
      :instant {:print (print-instant el) :parse (parse-instant el env)}
      :localized (let [[kind style] (:style el)]
                   (compile-items (items (add-pattern empty-builder (ld/pattern locale kind style))) env))
      :pad (compile-pad el env compile-element))))

;; --- fixed layouts --------------------------------------------------------------
;; Most patterns parsed are numbers at fixed places (yyyy-MM-dd HH:mm:ss), which
;; need none of the machinery above when the text is as long as the pattern.
(def ^:private slots
  {"YEAR" 0 "YEAR_OF_ERA" 0 "MONTH_OF_YEAR" 1 "DAY_OF_MONTH" 2 "HOUR_OF_DAY" 3 "MINUTE_OF_HOUR" 4
   "SECOND_OF_MINUTE" 5})
(defn- flat-items [els] (mapcat #(if (and (= :group (:k %)) (not (:optional? %))) (flat-items (:items %)) [%]) els))
(defn- layout
  "{:length n :chars [[index char]] :numbers {slot [index width]} :era? used-year-of-era}
  of ELS, or nil when one of them can be of more than one width, is asked for twice,
  or is no date or time number."
  [els]
  (reduce (fn [{:keys [length chars numbers digits?] :as acc} {:keys [k f min s] :as el}]
            (let [slot (slots f) year? (= slot 0)]
              (cond
                (= k :case) acc
                (= k :literal) (if (and digits? (digit-at s 0))
                                 (reduced nil)
                                 (assoc acc :length (+ length (count s)) :digits? false
                                        :chars (into chars (map-indexed (fn [i c] [(+ length i) c])) s)))
                (and (= k :number) slot (not (contains? numbers slot))
                     (if year? (and (= min 4) (= (:sign el) :exceeds-pad)) (adjacent? el)))
                (assoc acc :length (+ length min) :digits? (or year? digits?)
                       :numbers (assoc numbers slot [length min]) :era? (or (:era? acc) (= f "YEAR_OF_ERA")))
                :else (reduced nil))))
          {:length 0 :chars [] :numbers {} :digits? false :era? false} (flat-items els)))
(defn- digits-at [s [i n]]
  (loop [j i acc 0]
    (if (= j (+ i n)) acc (when-let [d (digit-at s j)] (recur (inc j) (+ (* acc 10) d))))))
(defn- quick-parser
  "(fn [text style k]) answering (K epoch-day nano-of-day nil) for a text laid out as
  ELS with all of it in range, and nil for any other, which takes the full parse;
  nil when ELS has no fixed layout."
  [els]
  (when-let [{:keys [length chars numbers era?]} (layout els)]
    (let [[y m d h mi s] (map numbers (range 6))
          date? (boolean (or y m d)) time? (boolean (or h mi s))]
      (when (and (or date? time?) (or (not date?) (and y m d)) (or (not time?) (and h (or mi (not s)))))
        (fn [text style k]
          (when (and (= length (count text)) (if era? (= style :smart) (not= style :lenient))
                     (every? (fn [e] (= (nth e 1) (nth text (nth e 0)))) chars))
            (let [ed (when date?
                       (let [yr (digits-at text y)]
                         (when-not (and era? (= yr 0)) (p/simple-date yr (digits-at text m) (digits-at text d)))))
                  nod (when time?
                        (let [hr (digits-at text h) mn (if mi (digits-at text mi) 0) sec (if s (digits-at text s) 0)]
                          (when (and mn sec) (p/simple-time hr mn sec nil))))]
              (when (and (or ed (not date?)) (or nod (not time?))) (k ed nod nil)))))))))

(defn compile-items [els env]
  (let [quick (quick-parser els)
        els (mapv #(compile-element % env) els)
        printers (mapv :print els) parsers (mapv :parse els) n (count els)]
    {:quick quick
     :print (fn [w sb opt]
              (loop [i 0] (or (= i n) (and ((nth printers i) w sb opt) (recur (inc i))))))
     :parse (fn [st s pos]
              (loop [i 0 st st pos pos]
                (if (= i n)
                  (if (= n 0) (assoc st :pos pos) st)
                  (let [r ((nth parsers i) st s pos)] (if (integer? r) r (recur (inc i) r (:pos r)))))))}))

