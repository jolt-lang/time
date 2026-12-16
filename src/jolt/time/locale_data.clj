(ns jolt.time.locale-data
  "Localized date/time format data measured from the reference JVM's CLDR, plus
  the lookups over it. Per locale id: :patterns keyed by [kind style] with kind
  :date/:time/:date-time and style :short/:medium/:long/:full, and :months,
  :months-short, :days, :days-short name tables (months January-first, days
  Monday-first). Ids are BCP-47-ish \"lang-COUNTRY\"; \"\" is ROOT. Every value is
  as the reference JVM renders it, including ROOT's wide month/day names, which
  CLDR abbreviates (\"Mar\", \"Sat\") rather than spelling out.")

(def ^:private measured
  {""
 {:patterns
  {[:date-time :full] "y MMMM d, EEEE HH:mm:ss zzzz",
   [:date-time :long] "y MMMM d HH:mm:ss z",
   [:date :full] "y MMMM d, EEEE",
   [:time :medium] "HH:mm:ss",
   [:date :short] "y-MM-dd",
   [:time :full] "HH:mm:ss zzzz",
   [:time :long] "HH:mm:ss z",
   [:date :medium] "y MMM d",
   [:date :long] "y MMMM d",
   [:date-time :short] "y-MM-dd HH:mm",
   [:time :short] "HH:mm",
   [:date-time :medium] "y MMM d HH:mm:ss"},
  :months
  ["Jan"
   "Feb"
   "Mar"
   "Apr"
   "May"
   "Jun"
   "Jul"
   "Aug"
   "Sep"
   "Oct"
   "Nov"
   "Dec"],
  :months-short
  ["Jan"
   "Feb"
   "Mar"
   "Apr"
   "May"
   "Jun"
   "Jul"
   "Aug"
   "Sep"
   "Oct"
   "Nov"
   "Dec"],
  :days ["Mon" "Tue" "Wed" "Thu" "Fri" "Sat" "Sun"],
  :days-short ["Mon" "Tue" "Wed" "Thu" "Fri" "Sat" "Sun"]},
 "nl"
 {:patterns
  {[:date-time :full] "EEEE d MMMM y, HH:mm:ss zzzz",
   [:date-time :long] "d MMMM y, HH:mm:ss z",
   [:date :full] "EEEE d MMMM y",
   [:time :medium] "HH:mm:ss",
   [:date :short] "dd-MM-y",
   [:time :full] "HH:mm:ss zzzz",
   [:time :long] "HH:mm:ss z",
   [:date :medium] "d MMM y",
   [:date :long] "d MMMM y",
   [:date-time :short] "dd-MM-y, HH:mm",
   [:time :short] "HH:mm",
   [:date-time :medium] "d MMM y, HH:mm:ss"},
  :months
  ["januari"
   "februari"
   "maart"
   "april"
   "mei"
   "juni"
   "juli"
   "augustus"
   "september"
   "oktober"
   "november"
   "december"],
  :months-short
  ["jan"
   "feb"
   "mrt"
   "apr"
   "mei"
   "jun"
   "jul"
   "aug"
   "sep"
   "okt"
   "nov"
   "dec"],
  :days
  ["maandag"
   "dinsdag"
   "woensdag"
   "donderdag"
   "vrijdag"
   "zaterdag"
   "zondag"],
  :days-short ["ma" "di" "wo" "do" "vr" "za" "zo"]},
 "pt"
 {:patterns
  {[:date-time :full] "EEEE, d 'de' MMMM 'de' y HH:mm:ss zzzz",
   [:date-time :long] "d 'de' MMMM 'de' y HH:mm:ss z",
   [:date :full] "EEEE, d 'de' MMMM 'de' y",
   [:time :medium] "HH:mm:ss",
   [:date :short] "dd/MM/y",
   [:time :full] "HH:mm:ss zzzz",
   [:time :long] "HH:mm:ss z",
   [:date :medium] "d 'de' MMM 'de' y",
   [:date :long] "d 'de' MMMM 'de' y",
   [:date-time :short] "dd/MM/y HH:mm",
   [:time :short] "HH:mm",
   [:date-time :medium] "d 'de' MMM 'de' y HH:mm:ss"},
  :months
  ["janeiro"
   "fevereiro"
   "março"
   "abril"
   "maio"
   "junho"
   "julho"
   "agosto"
   "setembro"
   "outubro"
   "novembro"
   "dezembro"],
  :months-short
  ["jan."
   "fev."
   "mar."
   "abr."
   "mai."
   "jun."
   "jul."
   "ago."
   "set."
   "out."
   "nov."
   "dez."],
  :days
  ["segunda-feira"
   "terça-feira"
   "quarta-feira"
   "quinta-feira"
   "sexta-feira"
   "sábado"
   "domingo"],
  :days-short ["seg." "ter." "qua." "qui." "sex." "sáb." "dom."]},
 "en"
 {:patterns
  {[:date-time :full] "EEEE, MMMM d, y, h:mm:ss a zzzz",
   [:date-time :long] "MMMM d, y, h:mm:ss a z",
   [:date :full] "EEEE, MMMM d, y",
   [:time :medium] "h:mm:ss a",
   [:date :short] "M/d/yy",
   [:time :full] "h:mm:ss a zzzz",
   [:time :long] "h:mm:ss a z",
   [:date :medium] "MMM d, y",
   [:date :long] "MMMM d, y",
   [:date-time :short] "M/d/yy, h:mm a",
   [:time :short] "h:mm a",
   [:date-time :medium] "MMM d, y, h:mm:ss a"},
  :months
  ["January"
   "February"
   "March"
   "April"
   "May"
   "June"
   "July"
   "August"
   "September"
   "October"
   "November"
   "December"],
  :months-short
  ["Jan"
   "Feb"
   "Mar"
   "Apr"
   "May"
   "Jun"
   "Jul"
   "Aug"
   "Sep"
   "Oct"
   "Nov"
   "Dec"],
  :days
  ["Monday"
   "Tuesday"
   "Wednesday"
   "Thursday"
   "Friday"
   "Saturday"
   "Sunday"],
  :days-short ["Mon" "Tue" "Wed" "Thu" "Fri" "Sat" "Sun"]},
 "zh"
 {:patterns
  {[:date-time :full] "y年M月d日EEEE zzzz HH:mm:ss",
   [:date-time :long] "y年M月d日 z HH:mm:ss",
   [:date :full] "y年M月d日EEEE",
   [:time :medium] "HH:mm:ss",
   [:date :short] "y/M/d",
   [:time :full] "zzzz HH:mm:ss",
   [:time :long] "z HH:mm:ss",
   [:date :medium] "y年M月d日",
   [:date :long] "y年M月d日",
   [:date-time :short] "y/M/d HH:mm",
   [:time :short] "HH:mm",
   [:date-time :medium] "y年M月d日 HH:mm:ss"},
  :months
  ["一月" "二月" "三月" "四月" "五月" "六月" "七月" "八月" "九月" "十月" "十一月" "十二月"],
  :months-short
  ["1月" "2月" "3月" "4月" "5月" "6月" "7月" "8月" "9月" "10月" "11月" "12月"],
  :days ["星期一" "星期二" "星期三" "星期四" "星期五" "星期六" "星期日"],
  :days-short ["周一" "周二" "周三" "周四" "周五" "周六" "周日"]},
 "zh-TW"
 {:patterns
  {[:date :short] "y/M/d",
   [:date :medium] "y年M月d日",
   [:date :long] "y年M月d日",
   [:date :full] "y年M月d日 EEEE",
   [:time :short] "Bh:mm",
   [:time :medium] "Bh:mm:ss",
   [:time :long] "Bh:mm:ss [z]",
   [:time :full] "Bh:mm:ss [zzzz]",
   [:date-time :short] "y/M/d Bh:mm",
   [:date-time :medium] "y年M月d日 Bh:mm:ss",
   [:date-time :long] "y年M月d日 Bh:mm:ss [z]",
   [:date-time :full] "y年M月d日 EEEE Bh:mm:ss [zzzz]"},
  :months
  ["1月" "2月" "3月" "4月" "5月" "6月" "7月" "8月" "9月" "10月" "11月" "12月"],
  :months-short
  ["1月" "2月" "3月" "4月" "5月" "6月" "7月" "8月" "9月" "10月" "11月" "12月"],
  :days ["星期一" "星期二" "星期三" "星期四" "星期五" "星期六" "星期日"],
  :days-short ["週一" "週二" "週三" "週四" "週五" "週六" "週日"]},
 "zh-HK"
 {:patterns
  {[:date :short] "d/M/y",
   [:date :medium] "y年M月d日",
   [:date :long] "y年M月d日",
   [:date :full] "y年M月d日EEEE",
   [:time :short] "Bh:mm",
   [:time :medium] "Bh:mm:ss",
   [:time :long] "Bh:mm:ss [z]",
   [:time :full] "Bh:mm:ss [zzzz]",
   [:date-time :short] "d/M/y Bh:mm",
   [:date-time :medium] "y年M月d日 Bh:mm:ss",
   [:date-time :long] "y年M月d日 Bh:mm:ss [z]",
   [:date-time :full] "y年M月d日EEEE Bh:mm:ss [zzzz]"},
  :months
  ["1月" "2月" "3月" "4月" "5月" "6月" "7月" "8月" "9月" "10月" "11月" "12月"],
  :months-short
  ["1月" "2月" "3月" "4月" "5月" "6月" "7月" "8月" "9月" "10月" "11月" "12月"],
  :days ["星期一" "星期二" "星期三" "星期四" "星期五" "星期六" "星期日"],
  :days-short ["週一" "週二" "週三" "週四" "週五" "週六" "週日"]},
 "it"
 {:patterns
  {[:date-time :full] "EEEE d MMMM y HH:mm:ss zzzz",
   [:date-time :long] "d MMMM y HH:mm:ss z",
   [:date :full] "EEEE d MMMM y",
   [:time :medium] "HH:mm:ss",
   [:date :short] "dd/MM/yy",
   [:time :full] "HH:mm:ss zzzz",
   [:time :long] "HH:mm:ss z",
   [:date :medium] "d MMM y",
   [:date :long] "d MMMM y",
   [:date-time :short] "dd/MM/yy, HH:mm",
   [:time :short] "HH:mm",
   [:date-time :medium] "d MMM y, HH:mm:ss"},
  :months
  ["gennaio"
   "febbraio"
   "marzo"
   "aprile"
   "maggio"
   "giugno"
   "luglio"
   "agosto"
   "settembre"
   "ottobre"
   "novembre"
   "dicembre"],
  :months-short
  ["gen"
   "feb"
   "mar"
   "apr"
   "mag"
   "giu"
   "lug"
   "ago"
   "set"
   "ott"
   "nov"
   "dic"],
  :days
  ["lunedì"
   "martedì"
   "mercoledì"
   "giovedì"
   "venerdì"
   "sabato"
   "domenica"],
  :days-short ["lun" "mar" "mer" "gio" "ven" "sab" "dom"]},
 "fr"
 {:patterns
  {[:date-time :full] "EEEE d MMMM y, HH:mm:ss zzzz",
   [:date-time :long] "d MMMM y, HH:mm:ss z",
   [:date :full] "EEEE d MMMM y",
   [:time :medium] "HH:mm:ss",
   [:date :short] "dd/MM/y",
   [:time :full] "HH:mm:ss zzzz",
   [:time :long] "HH:mm:ss z",
   [:date :medium] "d MMM y",
   [:date :long] "d MMMM y",
   [:date-time :short] "dd/MM/y HH:mm",
   [:time :short] "HH:mm",
   [:date-time :medium] "d MMM y, HH:mm:ss"},
  :months
  ["janvier"
   "février"
   "mars"
   "avril"
   "mai"
   "juin"
   "juillet"
   "août"
   "septembre"
   "octobre"
   "novembre"
   "décembre"],
  :months-short
  ["janv."
   "févr."
   "mars"
   "avr."
   "mai"
   "juin"
   "juil."
   "août"
   "sept."
   "oct."
   "nov."
   "déc."],
  :days
  ["lundi" "mardi" "mercredi" "jeudi" "vendredi" "samedi" "dimanche"],
  :days-short ["lun." "mar." "mer." "jeu." "ven." "sam." "dim."]},
 "de"
 {:patterns
  {[:date-time :full] "EEEE, d. MMMM y, HH:mm:ss zzzz",
   [:date-time :long] "d. MMMM y, HH:mm:ss z",
   [:date :full] "EEEE, d. MMMM y",
   [:time :medium] "HH:mm:ss",
   [:date :short] "dd.MM.yy",
   [:time :full] "HH:mm:ss zzzz",
   [:time :long] "HH:mm:ss z",
   [:date :medium] "dd.MM.y",
   [:date :long] "d. MMMM y",
   [:date-time :short] "dd.MM.yy, HH:mm",
   [:time :short] "HH:mm",
   [:date-time :medium] "dd.MM.y, HH:mm:ss"},
  :months
  ["Januar"
   "Februar"
   "März"
   "April"
   "Mai"
   "Juni"
   "Juli"
   "August"
   "September"
   "Oktober"
   "November"
   "Dezember"],
  :months-short
  ["Jan."
   "Feb."
   "März"
   "Apr."
   "Mai"
   "Juni"
   "Juli"
   "Aug."
   "Sept."
   "Okt."
   "Nov."
   "Dez."],
  :days
  ["Montag"
   "Dienstag"
   "Mittwoch"
   "Donnerstag"
   "Freitag"
   "Samstag"
   "Sonntag"],
  :days-short ["Mo." "Di." "Mi." "Do." "Fr." "Sa." "So."]},
 "ru"
 {:patterns
  {[:date-time :full] "EEEE, d MMMM y 'г'., HH:mm:ss zzzz",
   [:date-time :long] "d MMMM y 'г'., HH:mm:ss z",
   [:date :full] "EEEE, d MMMM y 'г'.",
   [:time :medium] "HH:mm:ss",
   [:date :short] "dd.MM.y",
   [:time :full] "HH:mm:ss zzzz",
   [:time :long] "HH:mm:ss z",
   [:date :medium] "d MMM y 'г'.",
   [:date :long] "d MMMM y 'г'.",
   [:date-time :short] "dd.MM.y, HH:mm",
   [:time :short] "HH:mm",
   [:date-time :medium] "d MMM y 'г'., HH:mm:ss"},
  :months
  ["января"
   "февраля"
   "марта"
   "апреля"
   "мая"
   "июня"
   "июля"
   "августа"
   "сентября"
   "октября"
   "ноября"
   "декабря"],
  :months-short
  ["янв."
   "февр."
   "мар."
   "апр."
   "мая"
   "июн."
   "июл."
   "авг."
   "сент."
   "окт."
   "нояб."
   "дек."],
  :days
  ["понедельник"
   "вторник"
   "среда"
   "четверг"
   "пятница"
   "суббота"
   "воскресенье"],
  :days-short ["пн" "вт" "ср" "чт" "пт" "сб" "вс"]},
 "es"
 {:patterns
  {[:date-time :full] "EEEE, d 'de' MMMM 'de' y, H:mm:ss (zzzz)",
   [:date-time :long] "d 'de' MMMM 'de' y, H:mm:ss z",
   [:date :full] "EEEE, d 'de' MMMM 'de' y",
   [:time :medium] "H:mm:ss",
   [:date :short] "d/M/yy",
   [:time :full] "H:mm:ss (zzzz)",
   [:time :long] "H:mm:ss z",
   [:date :medium] "d MMM y",
   [:date :long] "d 'de' MMMM 'de' y",
   [:date-time :short] "d/M/yy, H:mm",
   [:time :short] "H:mm",
   [:date-time :medium] "d MMM y, H:mm:ss"},
  :months
  ["enero"
   "febrero"
   "marzo"
   "abril"
   "mayo"
   "junio"
   "julio"
   "agosto"
   "septiembre"
   "octubre"
   "noviembre"
   "diciembre"],
  :months-short
  ["ene"
   "feb"
   "mar"
   "abr"
   "may"
   "jun"
   "jul"
   "ago"
   "sept"
   "oct"
   "nov"
   "dic"],
  :days
  ["lunes" "martes" "miércoles" "jueves" "viernes" "sábado" "domingo"],
  :days-short ["lun" "mar" "mié" "jue" "vie" "sáb" "dom"]},
 "en-US"
 {:patterns
  {[:date-time :full] "EEEE, MMMM d, y, h:mm:ss a zzzz",
   [:date-time :long] "MMMM d, y, h:mm:ss a z",
   [:date :full] "EEEE, MMMM d, y",
   [:time :medium] "h:mm:ss a",
   [:date :short] "M/d/yy",
   [:time :full] "h:mm:ss a zzzz",
   [:time :long] "h:mm:ss a z",
   [:date :medium] "MMM d, y",
   [:date :long] "MMMM d, y",
   [:date-time :short] "M/d/yy, h:mm a",
   [:time :short] "h:mm a",
   [:date-time :medium] "MMM d, y, h:mm:ss a"},
  :months
  ["January"
   "February"
   "March"
   "April"
   "May"
   "June"
   "July"
   "August"
   "September"
   "October"
   "November"
   "December"],
  :months-short
  ["Jan"
   "Feb"
   "Mar"
   "Apr"
   "May"
   "Jun"
   "Jul"
   "Aug"
   "Sep"
   "Oct"
   "Nov"
   "Dec"],
  :days
  ["Monday"
   "Tuesday"
   "Wednesday"
   "Thursday"
   "Friday"
   "Saturday"
   "Sunday"],
  :days-short ["Mon" "Tue" "Wed" "Thu" "Fri" "Sat" "Sun"]},
 "ja"
 {:patterns
  {[:date-time :full] "y年M月d日EEEE H時mm分ss秒 zzzz",
   [:date-time :long] "y年M月d日 H:mm:ss z",
   [:date :full] "y年M月d日EEEE",
   [:time :medium] "H:mm:ss",
   [:date :short] "y/MM/dd",
   [:time :full] "H時mm分ss秒 zzzz",
   [:time :long] "H:mm:ss z",
   [:date :medium] "y/MM/dd",
   [:date :long] "y年M月d日",
   [:date-time :short] "y/MM/dd H:mm",
   [:time :short] "H:mm",
   [:date-time :medium] "y/MM/dd H:mm:ss"},
  :months
  ["1月" "2月" "3月" "4月" "5月" "6月" "7月" "8月" "9月" "10月" "11月" "12月"],
  :months-short
  ["1月" "2月" "3月" "4月" "5月" "6月" "7月" "8月" "9月" "10月" "11月" "12月"],
  :days ["月曜日" "火曜日" "水曜日" "木曜日" "金曜日" "土曜日" "日曜日"],
  :days-short ["月" "火" "水" "木" "金" "土" "日"]},
 "en-GB"
 {:patterns
  {[:date-time :full] "EEEE, d MMMM y, HH:mm:ss zzzz",
   [:date-time :long] "d MMMM y, HH:mm:ss z",
   [:date :full] "EEEE, d MMMM y",
   [:time :medium] "HH:mm:ss",
   [:date :short] "dd/MM/y",
   [:time :full] "HH:mm:ss zzzz",
   [:time :long] "HH:mm:ss z",
   [:date :medium] "d MMM y",
   [:date :long] "d MMMM y",
   [:date-time :short] "dd/MM/y, HH:mm",
   [:time :short] "HH:mm",
   [:date-time :medium] "d MMM y, HH:mm:ss"},
  :months
  ["January"
   "February"
   "March"
   "April"
   "May"
   "June"
   "July"
   "August"
   "September"
   "October"
   "November"
   "December"],
  :months-short
  ["Jan"
   "Feb"
   "Mar"
   "Apr"
   "May"
   "Jun"
   "Jul"
   "Aug"
   "Sept"
   "Oct"
   "Nov"
   "Dec"],
  :days
  ["Monday"
   "Tuesday"
   "Wednesday"
   "Thursday"
   "Friday"
   "Saturday"
   "Sunday"],
  :days-short ["Mon" "Tue" "Wed" "Thu" "Fri" "Sat" "Sun"]},
 "ko"
 {:patterns
  {[:date-time :full] "y년 MMMM d일 EEEE a h시 m분 s초 zzzz",
   [:date-time :long] "y년 MMMM d일 a h시 m분 s초 z",
   [:date :full] "y년 MMMM d일 EEEE",
   [:time :medium] "a h:mm:ss",
   [:date :short] "yy. M. d.",
   [:time :full] "a h시 m분 s초 zzzz",
   [:time :long] "a h시 m분 s초 z",
   [:date :medium] "y. M. d.",
   [:date :long] "y년 MMMM d일",
   [:date-time :short] "yy. M. d. a h:mm",
   [:time :short] "a h:mm",
   [:date-time :medium] "y. M. d. a h:mm:ss"},
  :months
  ["1월" "2월" "3월" "4월" "5월" "6월" "7월" "8월" "9월" "10월" "11월" "12월"],
  :months-short
  ["1월" "2월" "3월" "4월" "5월" "6월" "7월" "8월" "9월" "10월" "11월" "12월"],
  :days ["월요일" "화요일" "수요일" "목요일" "금요일" "토요일" "일요일"],
  :days-short ["월" "화" "수" "목" "금" "토" "일"]}}
)

(defn- last-hyphen [s]
  (loop [i (dec (count s))]
    (cond (neg? i) nil
          (= \- (nth s i)) i
          :else (recur (dec i)))))

(defn- has-underscore? [s]
  (loop [i 0]
    (cond (>= i (count s)) false
          (= \_ (nth s i)) true
          :else (recur (inc i)))))

;; Simplified Chinese outside the mainland writes the mainland's words with a
;; twelve-hour clock and its own short date
(defn- simplified [short-date]
  (assoc-in (get measured "zh") [:patterns]
    {[:date-time :full] "y年M月d日EEEE zzzz ah:mm:ss",
     [:date-time :long] "y年M月d日 z ah:mm:ss",
     [:date-time :medium] "y年M月d日 ah:mm:ss",
     [:date-time :short] (str short-date " ah:mm"),
     [:date :full] "y年M月d日EEEE",
     [:date :long] "y年M月d日",
     [:date :medium] "y年M月d日",
     [:date :short] short-date,
     [:time :full] "zzzz ah:mm:ss",
     [:time :long] "z ah:mm:ss",
     [:time :medium] "ah:mm:ss",
     [:time :short] "ah:mm"}))
(def locales
  (assoc measured "zh-SG" (simplified "dd/MM/yy") "zh-Hans-HK" (simplified "d/M/yy")))

;; Traditional Chinese is kept as Taiwan and Hong Kong write it; the ids that
;; name the script, and Macao's, read one of the two (CLDR's parent locales).
;; Macao's Simplified Chinese is Hong Kong's.
(def aliases
  {"zh-Hant" "zh-TW" "zh-Hant-TW" "zh-TW"
   "zh-MO" "zh-HK" "zh-Hant-HK" "zh-HK" "zh-Hant-MO" "zh-HK"
   "zh-Hans-SG" "zh-SG" "zh-Hans-MO" "zh-Hans-HK"})

(defn table-id
  "Narrow a locale id to the most specific id TABLE carries: \"zh-CN\" ->
  \"zh\" -> \"\". An id containing an underscore is a malformed language subtag
  (e.g. (Locale. \"en_US\")) and lands on ROOT, matching the JVM."
  [table id]
  (loop [s (or id "")]
    (let [a (get aliases s)]
      (cond (contains? table s) s
            (and a (contains? table a)) a
            (has-underscore? s) ""
            :else (if-let [i (last-hyphen s)] (recur (subs s 0 i)) "")))))
(defn resolve-id "The id of the pattern and month tables a locale id reads." [id] (table-id locales id))

(defn pattern
  "Localized pattern for [kind style]; kind :date/:time/:date-time, style
  :short/:medium/:long/:full. Always non-nil: ROOT carries all twelve."
  [id kind style]
  (get-in locales [(resolve-id id) :patterns [kind style]]))

(defn months [id full?] (get-in locales [(resolve-id id) (if full? :months :months-short)]))
(defn days [id full?] (get-in locales [(resolve-id id) (if full? :days :days-short)]))

;; TextStyle's other forms and ChronoField's names, per locale id, measured from
;; the reference JVM (JDK 21 CLDR): :text holds the NARROW forms and those
;; *_STANDALONE forms that differ from the format ones (months January-first,
;; days Monday-first); :field-names the ChronoField display names that differ
;; from the field's toString. ROOT's are core's own.
(def display-names
{"de"
 {:text
  {:months-narrow ["J" "F" "M" "A" "M" "J" "J" "A" "S" "O" "N" "D"],
   :days-narrow ["M" "D" "M" "D" "F" "S" "S"],
   :months-short-standalone
   ["Jan"
    "Feb"
    "Mär"
    "Apr"
    "Mai"
    "Jun"
    "Jul"
    "Aug"
    "Sep"
    "Okt"
    "Nov"
    "Dez"],
   :days-short-standalone ["Mo" "Di" "Mi" "Do" "Fr" "Sa" "So"]},
  :field-names
  {"AMPM_OF_DAY" "Tageshälfte",
   "DAY_OF_WEEK" "Wochentag",
   "ERA" "Epoche",
   "HOUR_OF_DAY" "Stunde",
   "MINUTE_OF_HOUR" "Minute",
   "MONTH_OF_YEAR" "Monat",
   "SECOND_OF_MINUTE" "Sekunde",
   "YEAR" "Jahr"}},
 "en"
 {:text
  {:months-narrow ["J" "F" "M" "A" "M" "J" "J" "A" "S" "O" "N" "D"],
   :days-narrow ["M" "T" "W" "T" "F" "S" "S"]},
  :field-names
  {"AMPM_OF_DAY" "AM/PM",
   "DAY_OF_WEEK" "day of the week",
   "ERA" "era",
   "HOUR_OF_DAY" "hour",
   "MINUTE_OF_HOUR" "minute",
   "MONTH_OF_YEAR" "month",
   "SECOND_OF_MINUTE" "second",
   "YEAR" "year"}},
 "en-GB"
 {:text
  {:months-narrow ["J" "F" "M" "A" "M" "J" "J" "A" "S" "O" "N" "D"],
   :days-narrow ["M" "T" "W" "T" "F" "S" "S"]},
  :field-names
  {"AMPM_OF_DAY" "am/pm",
   "DAY_OF_WEEK" "day of the week",
   "ERA" "era",
   "HOUR_OF_DAY" "hour",
   "MINUTE_OF_HOUR" "minute",
   "MONTH_OF_YEAR" "month",
   "SECOND_OF_MINUTE" "second",
   "YEAR" "year"}},
 "en-US"
 {:text
  {:months-narrow ["J" "F" "M" "A" "M" "J" "J" "A" "S" "O" "N" "D"],
   :days-narrow ["M" "T" "W" "T" "F" "S" "S"]},
  :field-names
  {"AMPM_OF_DAY" "AM/PM",
   "DAY_OF_WEEK" "day of the week",
   "ERA" "era",
   "HOUR_OF_DAY" "hour",
   "MINUTE_OF_HOUR" "minute",
   "MONTH_OF_YEAR" "month",
   "SECOND_OF_MINUTE" "second",
   "YEAR" "year"}},
 "es"
 {:text
  {:months-narrow ["E" "F" "M" "A" "M" "J" "J" "A" "S" "O" "N" "D"],
   :days-narrow ["L" "M" "X" "J" "V" "S" "D"]},
  :field-names
  {"AMPM_OF_DAY" "a. m./p. m.",
   "DAY_OF_WEEK" "día de la semana",
   "ERA" "era",
   "HOUR_OF_DAY" "hora",
   "MINUTE_OF_HOUR" "minuto",
   "MONTH_OF_YEAR" "mes",
   "SECOND_OF_MINUTE" "segundo",
   "YEAR" "año"}},
 "fr"
 {:text
  {:months-narrow ["J" "F" "M" "A" "M" "J" "J" "A" "S" "O" "N" "D"],
   :days-narrow ["L" "M" "M" "J" "V" "S" "D"]},
  :field-names
  {"AMPM_OF_DAY" "cadran",
   "DAY_OF_WEEK" "jour de la semaine",
   "ERA" "ère",
   "HOUR_OF_DAY" "heure",
   "MINUTE_OF_HOUR" "minute",
   "MONTH_OF_YEAR" "mois",
   "SECOND_OF_MINUTE" "seconde",
   "YEAR" "année"}},
 "it"
 {:text
  {:months-narrow ["G" "F" "M" "A" "M" "G" "L" "A" "S" "O" "N" "D"],
   :days-narrow ["L" "M" "M" "G" "V" "S" "D"]},
  :field-names
  {"AMPM_OF_DAY" "AM/PM",
   "DAY_OF_WEEK" "giorno della settimana",
   "ERA" "era",
   "HOUR_OF_DAY" "ora",
   "MINUTE_OF_HOUR" "minuto",
   "MONTH_OF_YEAR" "mese",
   "SECOND_OF_MINUTE" "secondo",
   "YEAR" "anno"}},
 "ja"
 {:text
  {:months-narrow ["1" "2" "3" "4" "5" "6" "7" "8" "9" "10" "11" "12"],
   :days-narrow ["月" "火" "水" "木" "金" "土" "日"]},
  :field-names
  {"AMPM_OF_DAY" "午前/午後",
   "DAY_OF_WEEK" "曜日",
   "ERA" "時代",
   "HOUR_OF_DAY" "時",
   "MINUTE_OF_HOUR" "分",
   "MONTH_OF_YEAR" "月",
   "SECOND_OF_MINUTE" "秒",
   "YEAR" "年"}},
 "ko"
 {:text
  {:months-narrow
   ["1월" "2월" "3월" "4월" "5월" "6월" "7월" "8월" "9월" "10월" "11월" "12월"],
   :days-narrow ["월" "화" "수" "목" "금" "토" "일"]},
  :field-names
  {"AMPM_OF_DAY" "오전/오후",
   "DAY_OF_WEEK" "요일",
   "ERA" "연호",
   "HOUR_OF_DAY" "시",
   "MINUTE_OF_HOUR" "분",
   "MONTH_OF_YEAR" "월",
   "SECOND_OF_MINUTE" "초",
   "YEAR" "년"}},
 "nl"
 {:text
  {:months-narrow ["J" "F" "M" "A" "M" "J" "J" "A" "S" "O" "N" "D"],
   :days-narrow ["M" "D" "W" "D" "V" "Z" "Z"]},
  :field-names
  {"AMPM_OF_DAY" "a.m./p.m.",
   "DAY_OF_WEEK" "dag van de week",
   "ERA" "tijdperk",
   "HOUR_OF_DAY" "uur",
   "MINUTE_OF_HOUR" "minuut",
   "MONTH_OF_YEAR" "maand",
   "SECOND_OF_MINUTE" "seconde",
   "YEAR" "jaar"}},
 "pt"
 {:text
  {:months-narrow ["J" "F" "M" "A" "M" "J" "J" "A" "S" "O" "N" "D"],
   :days-narrow ["S" "T" "Q" "Q" "S" "S" "D"]},
  :field-names
  {"AMPM_OF_DAY" "AM/PM",
   "DAY_OF_WEEK" "dia da semana",
   "ERA" "era",
   "HOUR_OF_DAY" "hora",
   "MINUTE_OF_HOUR" "minuto",
   "MONTH_OF_YEAR" "mês",
   "SECOND_OF_MINUTE" "segundo",
   "YEAR" "ano"}},
 "ru"
 {:text
  {:months-narrow ["Я" "Ф" "М" "А" "М" "И" "И" "А" "С" "О" "Н" "Д"],
   :days-narrow ["П" "В" "С" "Ч" "П" "С" "В"],
   :months-standalone
   ["январь"
    "февраль"
    "март"
    "апрель"
    "май"
    "июнь"
    "июль"
    "август"
    "сентябрь"
    "октябрь"
    "ноябрь"
    "декабрь"],
   :months-short-standalone
   ["янв."
    "февр."
    "март"
    "апр."
    "май"
    "июнь"
    "июль"
    "авг."
    "сент."
    "окт."
    "нояб."
    "дек."]},
  :field-names
  {"AMPM_OF_DAY" "AM/PM",
   "DAY_OF_WEEK" "день недели",
   "ERA" "эра",
   "HOUR_OF_DAY" "час",
   "MINUTE_OF_HOUR" "минута",
   "MONTH_OF_YEAR" "месяц",
   "SECOND_OF_MINUTE" "секунда",
   "YEAR" "год"}},
 "zh"
 {:text
  {:months-narrow ["1" "2" "3" "4" "5" "6" "7" "8" "9" "10" "11" "12"],
   :days-narrow ["一" "二" "三" "四" "五" "六" "日"]},
  :field-names
  {"AMPM_OF_DAY" "上午/下午",
   "DAY_OF_WEEK" "工作日",
   "ERA" "纪元",
   "HOUR_OF_DAY" "小时",
   "MINUTE_OF_HOUR" "分钟",
   "MONTH_OF_YEAR" "月",
   "SECOND_OF_MINUTE" "秒",
   "YEAR" "年"}},
 "zh-TW"
 {:text
  {:months-narrow ["1" "2" "3" "4" "5" "6" "7" "8" "9" "10" "11" "12"],
   :days-narrow ["一" "二" "三" "四" "五" "六" "日"]},
  :field-names
  {"AMPM_OF_DAY" "上午/下午",
   "DAY_OF_WEEK" "週天",
   "ERA" "年代",
   "HOUR_OF_DAY" "小時",
   "MINUTE_OF_HOUR" "分鐘",
   "MONTH_OF_YEAR" "月",
   "SECOND_OF_MINUTE" "秒",
   "YEAR" "年"}},
 "zh-HK"
 {:text
  {:months-narrow ["1" "2" "3" "4" "5" "6" "7" "8" "9" "10" "11" "12"],
   :days-narrow ["一" "二" "三" "四" "五" "六" "日"]},
  :field-names
  {"AMPM_OF_DAY" "上午/下午",
   "DAY_OF_WEEK" "星期幾",
   "ERA" "年代",
   "HOUR_OF_DAY" "小時",
   "MINUTE_OF_HOUR" "分鐘",
   "MONTH_OF_YEAR" "月",
   "SECOND_OF_MINUTE" "秒",
   "YEAR" "年"}}})
