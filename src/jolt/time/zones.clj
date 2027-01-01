(ns jolt.time.zones
  "ZoneOffset, ZoneId, and ZoneRules, plus offset resolution. A named IANA zone's
  offset comes from the core jolt.host/tz-offset-seconds primitive (libc); when
  that is unavailable it degrades to a built-in DST rule table (US/EU/AU/NZ)."
  (:require [jolt.host :as host]
            [clojure.string :as str]
            [jolt.time.impl :as impl :refer [civil-from-days days-from-civil]]
            [jolt.time.util :as u]
            [jolt.time.instant :as inst]
            [jolt.time.local :as l]
            [jolt.time.zone-ids :as zone-ids]
            [jolt.time.zone-offset :as zo]))

(defn- statics! [names members] (doseq [n names] (__register-class-statics! n members)))
(def ^:private nps u/nanos-per-sec)

;; --- ZoneOffset (re-exported from jolt.time.zone-offset for compatibility) ---
(def zone-offset zo/zone-offset)
(def zo-secs zo/zo-secs)
(def zo? zo/zo?)
(def checked-zone-offset-seconds zo/checked-zone-offset-seconds)
(def zo-id zo/zo-id)
(def parse-zone-offset zo/parse-zone-offset)
(def ^:private bad-zone-id! zo/bad-zone-id!)
(def ^:private zone-offset-of-strict zo/zone-offset-of-strict)
(declare zone-rules)
(__register-class-methods! :jolt.time/zone-offset
  {"getRules" (fn [z] (zone-rules (zo-id (zo-secs z)) (zo-secs z)))})

;; --- offset resolution (pure fallback + core libc primitive) -----------------
(def ^:private zone-offset-table
  {"UTC" 0 "GMT" 0 "Z" 0 "Etc/UTC" 0 "Etc/GMT" 0
   "America/New_York" -18000 "America/Chicago" -21600 "America/Denver" -25200
   "America/Los_Angeles" -28800 "America/Toronto" -18000 "America/Sao_Paulo" -10800
   "America/Mexico_City" -21600 "America/Argentina/Buenos_Aires" -10800
   "Europe/London" 0 "Europe/Paris" 3600 "Europe/Berlin" 3600 "Europe/Madrid" 3600
   "Europe/Rome" 3600 "Europe/Amsterdam" 3600 "Europe/Stockholm" 3600 "Europe/Zurich" 3600
   "Europe/Moscow" 10800 "Asia/Tokyo" 32400 "Asia/Shanghai" 28800 "Asia/Kolkata" 19800
   "Asia/Singapore" 28800 "Asia/Dubai" 14400 "Asia/Hong_Kong" 28800
   "Australia/Sydney" 36000 "Australia/Melbourne" 36000 "Australia/Brisbane" 36000
   "Australia/Perth" 28800 "Australia/Adelaide" 34200 "Pacific/Auckland" 43200
   "Pacific/Fiji" 43200 "Africa/Johannesburg" 7200 "Africa/Cairo" 7200 "Africa/Lagos" 3600})

;; id -> [standard-offset rule-family]
(def ^:private dst-zone-table
  {"America/New_York" [-18000 :us] "America/Toronto" [-18000 :us]
   "America/Chicago" [-21600 :us] "America/Denver" [-25200 :us] "America/Los_Angeles" [-28800 :us]
   "Europe/London" [0 :eu] "Europe/Paris" [3600 :eu] "Europe/Berlin" [3600 :eu] "Europe/Madrid" [3600 :eu]
   "Europe/Rome" [3600 :eu] "Europe/Amsterdam" [3600 :eu] "Europe/Stockholm" [3600 :eu] "Europe/Zurich" [3600 :eu]
   "Australia/Sydney" [36000 :au] "Australia/Melbourne" [36000 :au] "Australia/Adelaide" [34200 :au]
   "Pacific/Auckland" [43200 :nz]})

(def short-ids
  {"ACT" "Australia/Darwin" "AET" "Australia/Sydney" "AGT" "America/Argentina/Buenos_Aires"
   "ART" "Africa/Cairo" "AST" "America/Anchorage" "BET" "America/Sao_Paulo" "BST" "Asia/Dhaka"
   "CAT" "Africa/Harare" "CNT" "America/St_Johns" "CST" "America/Chicago" "CTT" "Asia/Shanghai"
   "EAT" "Africa/Addis_Ababa" "ECT" "Europe/Paris" "IET" "America/Indiana/Indianapolis"
   "IST" "Asia/Kolkata" "JST" "Asia/Tokyo" "MIT" "Pacific/Apia" "NET" "Asia/Yerevan"
   "NST" "Pacific/Auckland" "PLT" "Asia/Karachi" "PNT" "America/Phoenix" "PRT" "America/Puerto_Rico"
   "PST" "America/Los_Angeles" "SST" "Pacific/Guadalcanal" "VST" "Asia/Ho_Chi_Minh"
   "EST" "-05:00" "MST" "-07:00" "HST" "-10:00"})

(def ^:private dst-saving 3600)
(defn- epoch-day-dow [ed] (mod (+ ed 4) 7))
(defn- nth-dow-epoch-day [year month dow n]
  (if (pos? n)
    (let [first-ed (days-from-civil year month 1) shift (mod (- dow (epoch-day-dow first-ed)) 7)]
      (+ first-ed shift (* (dec n) 7)))
    (let [last-ed (dec (days-from-civil year (inc month) 1)) shift (mod (- (epoch-day-dow last-ed) dow) 7)]
      (- last-ed shift (* (dec (- n)) 7)))))
(defn- secs->year [secs] (first (civil-from-days (u/floor-div secs 86400))))

(defn- dst-offset [std rule secs]
  (let [year (secs->year secs)]
    (case rule
      :us (let [spring (- (+ (* (nth-dow-epoch-day year 3 0 2) 86400) (* 2 3600)) std)
                fall   (- (+ (* (nth-dow-epoch-day year 11 0 1) 86400) (* 2 3600)) (+ std dst-saving))]
            (if (and (<= spring secs) (< secs fall)) (+ std dst-saving) std))
      :eu (let [spring (+ (* (nth-dow-epoch-day year 3 0 -1) 86400) 3600)
                fall   (+ (* (nth-dow-epoch-day year 10 0 -1) 86400) 3600)]
            (if (and (<= spring secs) (< secs fall)) (+ std dst-saving) std))
      :au (let [spring (- (+ (* (nth-dow-epoch-day year 10 0 1) 86400) (* 2 3600)) std)
                fall   (- (+ (* (nth-dow-epoch-day year 4 0 1) 86400) (* 3 3600)) (+ std dst-saving))]
            (if (or (>= secs spring) (< secs fall)) (+ std dst-saving) std))
      :nz (let [spring (- (+ (* (nth-dow-epoch-day year 9 0 -1) 86400) (* 2 3600)) std)
                fall   (- (+ (* (nth-dow-epoch-day year 4 0 1) 86400) (* 3 3600)) (+ std dst-saving))]
            (if (or (>= secs spring) (< secs fall)) (+ std dst-saving) std))
      std)))

(defn fixed-offset-zone? [id]
  (and (pos? (count id)) (let [c (nth id 0)] (or (= c \+) (= c \-)))))
(defn- slash? [id] (boolean (str/index-of id \/)))
(def ^:private available-zone-ids (delay (set zone-ids/ids)))
(defn known-zone-ids [] @available-zone-ids)
;; a tz region libc can answer for: CET, NZ and Japan have no slash
(defn- region? [id] (or (slash? id) (contains? @available-zone-ids id)))
;; the canonical zone a backward link (CET, NZ, US/Pacific) names, for libc
(defn- tz-name [id] (get zone-ids/links id id))
;; UTC+01:00, GMT-5, UT+11 -> [normalized id, offset]. JDK ids drop a zero offset.
(defn- prefixed-offset [id]
  (when (and (> (count id) 2) (let [c (nth id 0)] (or (= c \U) (= c \G))))
    (when-let [[_ pfx sfx] (re-matches #"(UTC|GMT|UT)([+-].+)" id)]
      (let [secs (parse-zone-offset sfx)]
        [(if (zero? secs) pfx (str pfx (zo-id secs))) secs]))))

;; ZoneRules.isFixedOffset: an offset id, a UTC/GMT/UT id with or without an
;; offset, or a tz zone in Etc/ (directly or through a backward link like GMT0)
(defn- fixed-zone-id? [id]
  (boolean
   (or (= id "Z") (fixed-offset-zone? id)
       (and (>= (count id) 2)
            (let [c (nth id 0)] (or (= c \U) (= c \G)))
            (re-matches #"(UTC|GMT|UT)([+-].+)?" id))
       (str/starts-with? (tz-name id) "Etc/"))))

(def ^:private tz-period-reach 3600)

(defn- fixed-utc-id? [id]
  (or (= id "Z") (= id "UTC") (= id "GMT") (= id "UT")
      (= id "Etc/UTC") (= id "Etc/GMT")))

(defn- zone-offset-at-instant-raw [id std secs]
  (cond
    (fixed-utc-id? id) 0
    (fixed-offset-zone? id) (parse-zone-offset id)
    (region? id) (let [libc (host/tz-offset-seconds (tz-name id) secs)]
                   (if (some? libc) libc
                     (if-let [[std2 rule] (dst-zone-table id)]
                       (dst-offset std2 rule secs)
                       (get zone-offset-table id std))))
    :else std))

;; Last-queried region offset validity window: [id from-sec to-sec offset].
;; Same 1-hour sliding-window invariant as core's inst-time.ss: no IANA zone
;; transitions twice within an hour, so matching probes <= 3600s apart cover
;; the interval between them without missing a DST transition.
(def ^:private last-zone-period (volatile! nil))

(defn zone-offset-at-instant [id std secs]
  (cond
    (fixed-utc-id? id) 0
    (fixed-offset-zone? id) (parse-zone-offset id)
    :else
    (let [p @last-zone-period]
      (if (and p (= id (nth p 0)) (<= (nth p 1) secs) (<= secs (nth p 2)))
        (nth p 3)
        (let [off (zone-offset-at-instant-raw id std secs)]
          (when (region? id)
            (let [np (cond
                       (and p (= id (nth p 0)) (= off (nth p 3))
                            (> secs (nth p 2)) (<= (- secs (nth p 2)) tz-period-reach))
                       (let [ahead (+ secs tz-period-reach)]
                         [id (nth p 1)
                          (if (= off (zone-offset-at-instant-raw id std ahead)) ahead secs)
                          off])

                       (and p (= id (nth p 0)) (= off (nth p 3))
                            (< secs (nth p 1)) (<= (- (nth p 1) secs) tz-period-reach))
                       (let [behind (- secs tz-period-reach)]
                         [id
                          (if (= off (zone-offset-at-instant-raw id std behind)) behind secs)
                          (nth p 2)
                          off])

                       :else [id secs secs off])]
              (vreset! last-zone-period np)))
          off)))))
;; [id from to info]: the last stretch of local time a zone was found to keep one
;; offset over, and the {:kind :normal} that answers for all of it.
(def ^:private last-local-period (volatile! nil))
(defn- keep-local-period! [id from to off]
  (let [p @last-local-period
        info {:kind :normal :offset off}]
    (vreset! last-local-period
             (if (and p (= id (nth p 0)) (= off (:offset (nth p 3))) (<= (nth p 1) to) (<= from (nth p 2)))
               [id (min from (nth p 1)) (max to (nth p 2)) info]
               [id from to info]))
    info))
(defn zone-info-at-local
  "The offsets of a local time, given in seconds since the epoch as if UTC:
  {:kind :normal :offset o}, {:kind :overlap :old o1 :new o2} when the clocks went
  back over it, or {:kind :gap :old o1 :new o2} when they skipped it.

  No zone changes twice within two days, and no offset is past 18 hours, so the
  offsets a day either side are the only ones the local time can have."
  [id std lsecs]
  (let [from (- lsecs 86400) to (+ lsecs 86400) p @last-local-period]
    (if (and p (<= (nth p 1) from) (<= to (nth p 2)) (= id (nth p 0)))
      (nth p 3)
      (let [old (zone-offset-at-instant id std from)
            new (zone-offset-at-instant id std to)]
        (if (= old new)
          (if (region? id) (keep-local-period! id from to old) {:kind :normal :offset old})
          (let [old? (= old (zone-offset-at-instant id std (- lsecs old)))
                new? (= new (zone-offset-at-instant id std (- lsecs new)))]
            (cond (and old? new?) {:kind :overlap :old old :new new}
                  old? {:kind :normal :offset old}
                  new? {:kind :normal :offset new}
                  :else {:kind :gap :old old :new new})))))))

(defn zone-offset-at-local [id std lsecs]
  ;; ZoneRules.getOffset(LocalDateTime): the offset before the transition in an
  ;; overlap or gap, and the ordinary offset otherwise.
  (let [info (zone-info-at-local id std lsecs)]
    (case (:kind info)
      :overlap (:old info)
      :gap (:old info)
      (:offset info))))

;; Morocco, Western Sahara and Namibia sit on what the JDK's data calls daylight time
;; all year (Morocco drops back for Ramadan), so their January and July are both it.
(def ^:private permanent-daylight
  {"Africa/Casablanca" 0 "Africa/El_Aaiun" 0 "Africa/Windhoek" 3600})
(defn standard-offset
  "The zone's standard offset in the year of SECS: the smaller of its January and
  July ones, since a zone's daylight time is ahead of its standard time. In a year
  where the zone changed its standard offset this can answer the other one."
  [id secs]
  (let [year (secs->year secs)
        at (fn [m] (zone-offset-at-instant id 0 (* 86400 (days-from-civil year m 1))))]
    (or (when (>= year 2018) (permanent-daylight id))
        (min (at 1) (at 7)))))
(defn daylight? [id secs] (> (zone-offset-at-instant id 0 secs) (standard-offset id secs)))

;; --- ZoneId ------------------------------------------------------------------
(defn zone-id [id off] (impl/value :jolt.time/zone-id {:id id :off off}))
(defn zid-id [z] (impl/field z :id))
(defn zid-off [z] (impl/field z :off))
(defn zid? [z] (= :jolt.time/zone-id (impl/type-of z)))

(defn resolve-zone
  "Any zone designator (string / ZoneId / ZoneOffset) -> [id offset]."
  [z]
  (cond
    (and (impl/jt? z) (zo? z)) [(zo-id (zo-secs z)) (zo-secs z)]
    (and (impl/jt? z) (zid? z)) [(zid-id z) (zid-off z)]
    :else (let [id (str z)]
            (cond
              (contains? #{"Z" "system"} id) ["Z" 0]
              (contains? #{"UTC" "GMT" "UT" "Etc/UTC" "Etc/GMT"} id) [id 0]
              (fixed-offset-zone? id) (let [s (parse-zone-offset id)] [(zo-id s) s])
              :else (if-let [p (prefixed-offset id)]
                      p
                      (let [rid (get short-ids id id)]
                        (if (region? rid) [rid (or (host/tz-offset-seconds (tz-name rid) 0) (get zone-offset-table rid 0))]
                            [id 0])))))))
(defn zone-id-of [z] (let [[id off] (resolve-zone z)] (zone-id id off)))

(impl/register-type! :jolt.time/zone-id
  {:eq (fn [a b] (= (zid-id a) (zid-id b))) :hash (fn [z] (hash (zid-id z))) :str zid-id :cmp nil
   :class "java.time.ZoneRegion"
   :classes #{"java.time.ZoneId" "ZoneId" "java.io.Serializable" "Serializable"}})

(__register-class-methods! :jolt.time/zone-id
  {"getId" zid-id
   "getRules" (fn [z] (zone-rules (zid-id z) (zid-off z)))
   "normalized" (fn [z] (if (fixed-zone-id? (zid-id z)) (zone-offset (zid-off z)) z))
   "equals" (fn [z o] (boolean (and (impl/jt? o) (zid? o) (= (zid-id z) (zid-id o)))))
   "hashCode" (fn [z] (hash (zid-id z))) "toString" zid-id})

;; ZoneId/of validates the ID shape like the JVM: a one-char id other than Z,
;; an invalid offset form, or a region with an illegal character (malli probes
;; "UTC'") throws DateTimeException. A region missing from the tz database
;; throws ZoneRulesException.
(def ^:private region-id-re #"[A-Za-z][A-Za-z0-9~/._+-]*")
(defn zone-id-of-strict [z]
  (if (and (impl/jt? z) (or (zo? z) (zid? z)))
    (zone-id-of z)
    (let [id (str z)]
      (cond
        ;; an offset id is a ZoneOffset, as the JDK's ZoneId.of answers
        (or (<= (count id) 1) (#{\+ \-} (nth id 0))) (zone-offset-of-strict id)
        :else (if-let [[_ suffix] (re-matches #"(?:UTC|GMT|UT)([+-].*)?" id)]
                (do (when suffix
                      (try (zone-offset-of-strict suffix)
                           (catch java.time.DateTimeException _
                             (bad-zone-id! "offset-based ZoneId: " id))))
                    (zone-id-of id))
                (cond
                  (not (re-matches region-id-re id))
                  (bad-zone-id! "region-based ZoneId, invalid format: " id)
                  (contains? @available-zone-ids id) (zone-id-of id)
                  :else (throw (jolt.host/throwable
                                "java.time.zone.ZoneRulesException"
                                (str "Unknown time-zone ID: " id)))))))))

;; --- the machine's own zone ---------------------------------------------------
;; systemDefault used to answer "Z" unconditionally, which is less "UTC is the
;; default" than "this never asked". There is no host primitive for "which zone
;; is this machine in" — jolt.host/tz-offset-seconds answers a NAMED zone's
;; offset, a different question — so this reads the places libc reads, in libc's
;; order, and still answers "Z" when none of them says.
;;
;; Nothing here throws. A zone is looked up on ordinary paths like
;; ZonedDateTime/now, and a container with no /etc/localtime is not worth an
;; exception.
(defn- quietly [f] (try (f) (catch Exception _ nil)))

(def ^:private zoneinfo-marker "/zoneinfo/")

(defn- zoneinfo-name
  "The IANA name inside a tzdata path, or nil. Splits on the LAST /zoneinfo/
  rather than a fixed prefix: macOS interposes a version directory, as in
  /private/var/db/timezone/tz/2026c.1.0/zoneinfo/Australia/Sydney, and the name
  itself may contain a slash (America/Argentina/Buenos_Aires)."
  [path]
  (when (string? path)
    (when-let [i (str/last-index-of path zoneinfo-marker)]
      (let [n (subs path (+ i (count zoneinfo-marker)))]
        (when (seq n) n)))))

(defn- as-zone-id
  "`s` as a zone id this library can resolve to a real offset, or nil.

  Answers the SHORT_IDS expansion rather than the abbreviation: EST maps to the
  fixed -05:00, and resolve-zone reads a bare \"EST\" as a 0-offset stub, so
  handing one back unexpanded would quietly place the machine on UTC.

  Checked against the real id set rather than by shape. A POSIX rule string
  (TZ=AEST-10AEDT,M10.1.0,M4.1.0/3) is legal in TZ and is not a zone id, and
  testing for a slash would accept it — M4.1.0/3 has one."
  [s]
  (when (and (string? s) (seq s))
    (let [id (get short-ids s s)]
      (when (or (contains? #{"Z" "UTC" "GMT" "Etc/UTC" "Etc/GMT"} id)
                (fixed-offset-zone? id)
                (contains? @available-zone-ids id))
        id))))

(defn- tz-env-zone []
  (let [raw (System/getenv "TZ")
        ;; POSIX allows a leading ':' and ignores it. TZ=:Australia/Sydney and
        ;; TZ=:/usr/share/zoneinfo/Australia/Sydney are both ordinary spellings.
        tz (when (seq raw) (if (= \: (nth raw 0)) (subs raw 1) raw))]
    (if (and (some? raw) (empty? raw))
      ;; Set but empty is not unset: libc reads it as UTC rather than as "use the
      ;; system zone", which is why the host probe restores an unset TZ with
      ;; unsetenv rather than an empty string. Answering the machine's zone here
      ;; would leave systemDefault disagreeing with localtime() in one process.
      "Z"
      (or (zoneinfo-name tz) (as-zone-id tz)))))

(defn- localtime-link-zone []
  ;; One readlink(2). /etc/localtime is a symlink into the tzdata tree on every
  ;; mainstream Linux and on macOS.
  (quietly #(zoneinfo-name (str (java.nio.file.Files/readSymbolicLink
                                 (java.nio.file.Paths/get "/etc/localtime" (into-array String [])))))))

(defn- localtime-canonical-zone []
  ;; Costlier, and follows a chain of links that the single readlink above stops
  ;; short of resolving.
  (quietly #(zoneinfo-name (.getCanonicalPath (java.io.File. "/etc/localtime")))))

(defn- etc-timezone-zone []
  ;; Debian derivatives, where /etc/localtime may be a copy rather than a link.
  (quietly #(let [f (java.io.File. "/etc/timezone")]
              (when (.isFile f)
                (as-zone-id (str/trim (slurp f)))))))

(defn system-zone-id
  "The IANA id of the machine's own zone, or \"Z\" when nothing says.

  Not cached: it is asked on the way into a `now`, not in a loop, and caching it
  would bake a build machine's zone into a dumped image. One getenv plus, at
  most, one readlink."
  []
  (or (tz-env-zone)
      (localtime-link-zone)
      (localtime-canonical-zone)
      (etc-timezone-zone)
      "Z"))

;; Core's own default zone (TimeZone/getDefault, a zone-less SimpleDateFormat or
;; Calendar, the deprecated Date getters) is TZ or UTC: it reads no system file.
;; This library knows the machine's zone, so it registers that lookup as core's
;; provider; core then names one zone with java.time, and a date formatted
;; either way agrees. Core asks the provider only with TZ unset, and reads its
;; answer as a TimeZone id, so "Z" goes over as "UTC".
;;
;; Referenced statically rather than looked up with `resolve`. The seam has been
;; in core since v0.8.2, and a var resolved by name at load is the one thing
;; `jolt build --tree-shake` cannot follow, so guarding on it would keep every
;; def and the compiler image in each app that requires this library (the same
;; reason register-locale-points! in fmt references its seam statically).
(host/set-default-zone-provider!
  (fn [] (let [z (system-zone-id)] (if (= z "Z") "UTC" z))))

;; The default zone, as java.time reads it: ZoneId/systemDefault is
;; TimeZone.getDefault().toZoneId() on the JVM, so a TimeZone/setDefault moves
;; it too. Core's TimeZone/getDefault answers that override, else TZ, else the
;; provider registered above (system-zone-id itself, so this cannot recurse).
;; An id this library cannot resolve (a POSIX rule string in TZ, which core
;; passes through) falls back to its own lookup. A jolt that has no default
;; of its own still answers TZ or the provider here, so nothing changes there.
;; The last id checked and what it resolved to: the default changes rarely, and
;; checking it against the id set is most of this call's cost.
(def ^:private has-core-default-tz?
  (try (string? (.getID (java.util.TimeZone/getDefault)))
       (catch Throwable _ false)))

(def ^:private last-default (volatile! nil))
(defn default-zone-id []
  (let [id (when has-core-default-tz? (.getID (java.util.TimeZone/getDefault)))
        [lid lz] @last-default]
    (if (and id (= id lid))
        lz
        (let [z (as-zone-id id)]
          (when z (vreset! last-default [id z]))
          (or z (system-zone-id))))))

(def ^:private min-epoch-sec -31557014167219200)
(def ^:private max-epoch-sec  31556889864403199)

;; Cached default-zone offset window: [raw-tz-id zone-id from-sec to-sec offset].
;; Checked against (.getID (TimeZone/getDefault)) on every call so
;; TimeZone/setDefault and TZ changes take effect immediately, and bounded to a
;; DST-safe validity window so DST transitions never return a stale offset.
(def ^:private last-default-offset (volatile! nil))

(defn- default-zone-offset-slow [raw-id secs]
  (let [z-from-raw (when raw-id (as-zone-id raw-id))
        z (or z-from-raw (system-zone-id))]
    (cond
      (fixed-utc-id? z)
      (do (when z-from-raw
            (vreset! last-default-offset [raw-id z min-epoch-sec max-epoch-sec 0]))
          0)

      (fixed-offset-zone? z)
      (let [off (parse-zone-offset z)]
        (when z-from-raw
          (vreset! last-default-offset [raw-id z min-epoch-sec max-epoch-sec off]))
        off)

      :else
      (let [[rid off0] (resolve-zone z)
            fixed? (fixed-zone-id? rid)
            off (if fixed? off0 (zone-offset-at-instant-raw rid off0 secs))]
        (when z-from-raw
          (let [to (if fixed?
                     max-epoch-sec
                     (let [ahead (+ secs tz-period-reach)]
                       (if (= off (zone-offset-at-instant-raw rid off0 ahead))
                         ahead
                         secs)))
                from (if fixed? min-epoch-sec secs)]
            (vreset! last-default-offset [raw-id rid from to off])))
        off))))

(defn default-zone-offset-at-sec
  "Offset in seconds for the current default zone at epoch second `secs`.
  Honours TimeZone/setDefault and TZ changes immediately and stays accurate
  across DST transitions."
  [secs]
  (let [raw-id (when has-core-default-tz? (.getID (java.util.TimeZone/getDefault)))
        c @last-default-offset]
    (if (and c raw-id (= raw-id (nth c 0))
             (<= (nth c 2) secs) (<= secs (nth c 3)))
      (nth c 4)
      (default-zone-offset-slow raw-id secs))))

(statics! ["ZoneId" "java.time.ZoneId"]
  {"of" (fn ([id] (zone-id-of-strict id))
            ([id aliases] (zone-id-of-strict (get aliases id id))))
   ;; zone-id-of, not the strict of: default-zone-id has already checked what
   ;; it found against the id set, and a zone lookup on the way into a `now` is
   ;; not a place to raise.
   "systemDefault" (fn [] (zone-id-of (default-zone-id)))
   "getAvailableZoneIds" (fn [] @available-zone-ids)
   "SHORT_IDS" short-ids})

;; --- ZoneRules ---------------------------------------------------------------
(defn zone-rules [id std] (impl/value :jolt.time/zone-rules {:id id :std std}))
(defn- zr-id [r] (impl/field r :id))
(defn- zr-std [r] (impl/field r :std))

(defn- zr->string [r]
  (str "ZoneRules[currentStandardOffset="
       (zo-id (if (fixed-zone-id? (zr-id r))
                (zr-std r)
                (standard-offset (zr-id r) (quot (System/currentTimeMillis) 1000)))) "]"))
(impl/register-type! :jolt.time/zone-rules
  {:eq (fn [a b] (= (zr-id a) (zr-id b))) :hash (fn [r] (hash (zr-id r))) :str zr->string :cmp nil
   :classes #{"java.time.zone.ZoneRules" "ZoneRules"}})

(defn- valid-offsets [r ldt]
  (let [info (zone-info-at-local (zr-id r) (zr-std r)
                                 (+ (* (l/ldt-epoch-day ldt) 86400) (u/floor-div (l/ldt-nod ldt) nps)))]
    (case (:kind info)
      :gap []
      :overlap [(:old info) (:new info)]
      [(:offset info)])))

(defn- offset-at [r i] (zone-offset-at-instant (zr-id r) (zr-std r) (u/floor-div (inst/inst-nanos i) nps)))
(defn- standard-at [r i]
  (if (fixed-zone-id? (zr-id r)) (zr-std r) (standard-offset (zr-id r) (u/floor-div (inst/inst-nanos i) nps))))
(defn- daylight-at [r i] (not= (offset-at r i) (standard-at r i)))

(__register-class-methods! :jolt.time/zone-rules
  {"getOffset" (fn [r & args]
                 (if (empty? args) (zone-offset (zr-std r))
                   (let [a (first args)]
                     (cond
                       (and (impl/jt? a) (inst/inst? a))
                       (zone-offset (zone-offset-at-instant (zr-id r) (zr-std r) (u/floor-div (inst/inst-nanos a) nps)))
                       (and (impl/jt? a) (= :jolt.time/local-date-time (impl/type-of a)))
                       (zone-offset (zone-offset-at-local (zr-id r) (zr-std r)
                                     (+ (* (l/ldt-epoch-day a) 86400) (u/floor-div (l/ldt-nod a) nps))))
                       :else (zone-offset (zr-std r))))))
   ;; the offsets a local time can have: none in a gap, two in an overlap
   "getValidOffsets" (fn [r ldt] (java.util.ArrayList. (mapv zone-offset (valid-offsets r ldt))))
   "isValidOffset" (fn [r ldt off] (boolean (some #(= % (zo-secs off)) (valid-offsets r ldt))))
   "isDaylightSavings" (fn [r i] (daylight-at r i))
   "getStandardOffset" (fn [r i] (zone-offset (standard-at r i)))
   "getDaylightSavings" (fn [r i] (java.time.Duration/ofSeconds (- (offset-at r i) (standard-at r i))))
   "isFixedOffset" (fn [r] (fixed-zone-id? (zr-id r)))
   "toString" zr->string})

;; Core's LocalDate.atStartOfDay accepts (& _) and ignores any zone argument,
;; so a :jolt/provides member claim alone cannot intercept a 1-arg call when
;; jolt.time.zones is loaded without jolt.time.zoned. Bridge it here (after
;; jolt.time.local has loaded) so 0-arg stays light and 1-arg autoloads
;; jolt.time.zoned on demand.
(when-not (find-ns 'jolt.time.zoned)
  (__register-class-methods! :jolt.time/local-date
    {"atStartOfDay" (fn ([d] (l/local-dt (l/ld-epoch-day d) 0))
                        ([d zone]
                         (if (and (impl/jt? zone) (not (find-ns 'jolt.time.zoned)))
                           (do (require 'jolt.time.zoned)
                               (.atStartOfDay d zone))
                           (l/local-dt (l/ld-epoch-day d) 0))))}))
