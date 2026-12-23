#!/usr/bin/env bb

;; Copyright (c) Bastien Guerry
;; SPDX-License-Identifier: EPL-2.0
;; License-Filename: LICENSES/EPL-2.0.txt

;; Launched as a script from outside its project (bb /path/to/icx.clj),
;; nothing reads bb.edn: fetch the dependency here.  Keep the version in
;; step with bb.edn.
(when-not (clojure.java.io/resource "dk/simongray/ical.cljc")
  ((requiring-resolve 'babashka.deps/add-deps)
   '{:deps {dk.simongray/ical-clj {:mvn/version "0.2.0"}}}))

(ns bzg.icx
  (:require [clojure.string :as str]
            [dk.simongray.ical :as ical])
  (:import [java.time LocalDate LocalDateTime LocalTime Duration DayOfWeek ZoneId]
           [java.time.format DateTimeFormatter]
           [java.time.temporal TemporalAdjusters]))

(defn- env [k d] (or (System/getenv k) d))

;; Display time zone: UTC times (Z suffix) are converted into it.
;; TZ is the standard POSIX variable — left unprefixed.
(def ^:private display-zone
  (if-let [tz (System/getenv "TZ")] (ZoneId/of tz) (ZoneId/systemDefault)))

;; Availability computation settings (equivalents of compute_availability.py),
;; prefixed with ICX_ to avoid clashes in the environment.
(defn- parse-hm [s] (let [[h m] (str/split s #":")] (LocalTime/of (parse-long h) (parse-long m))))
(def ^:private work-start (parse-hm   (env "ICX_WORK_START" "13:30")))
(def ^:private work-end   (parse-hm   (env "ICX_WORK_END" "17:00")))
(def ^:private lead-days  (parse-long (env "ICX_LEAD_DAYS" "3")))
(def ^:private buffer-min (parse-long (env "ICX_BUFFER_MINUTES" "10")))
(def ^:private min-slot   (parse-long (env "ICX_MIN_SLOT_MINUTES" "44")))
;; Recurring events are expanded at least that many days ahead.
(def ^:private horizon    (parse-long (env "ICX_HORIZON_DAYS" "60")))

;; ---------------------------------------------------------------------------
;; Hard-coded names (no locale data, unavailable in the bb native image)
;; ---------------------------------------------------------------------------
(def ^:private months
  ["January" "February" "March" "April" "May" "June"
   "July" "August" "September" "October" "November" "December"])
(def ^:private weekdays
  ["Monday" "Tuesday" "Wednesday" "Thursday" "Friday" "Saturday" "Sunday"])

(def ^:private gen-fmt  (DateTimeFormatter/ofPattern "yyyy-MM-dd 'at' HH:mm"))

;; Absolute instant for a display-zone LocalDateTime, as ISO-8601 with offset
;; (e.g. "2026-07-06T13:30:00+02:00"). Embedded in the HTML so the browser can
;; re-project each slot into any time zone with Intl.DateTimeFormat.
(defn- iso-instant [^LocalDateTime t]
  (.format (.atZone t display-zone) DateTimeFormatter/ISO_OFFSET_DATE_TIME))

;; Human label for the display zone, e.g. "Europe/Paris (UTC+02:00)". The offset
;; is taken at the reference date so the label stays reproducible (tests).
(defn- zone-label [^LocalDate ref-date]
  (let [off (-> ref-date (.atTime 12 0) (.atZone display-zone) .getOffset .getId)]
    (format "%s (%s)" (.getId display-zone) (if (= off "Z") "UTC" (str "UTC" off)))))

(defn- month-day-year [^LocalDate d]
  (format "%s %02d, %d" (nth months (dec (.getValue (.getMonth d))))
          (.getDayOfMonth d) (.getYear d)))

(defn- weekday-month-day [^LocalDate d]
  (format "%s, %s %02d" (nth weekdays (dec (.getValue (.getDayOfWeek d))))
          (nth months (dec (.getValue (.getMonth d)))) (.getDayOfMonth d)))

(defn- hhmm [^LocalDateTime t] (format "%02d:%02d" (.getHour t) (.getMinute t)))
(defn- time-range [{:keys [start end]}] (str (hhmm start) " - " (hhmm end)))

(defn- duration-label [^LocalDateTime start ^LocalDateTime end]
  (let [mins (.toMinutes (Duration/between start end))
        h    (quot mins 60)
        m    (mod mins 60)]
    (cond
      (and (pos? h) (pos? m)) (format "%dh%02dm" h m)
      (pos? h)                (format "%dh" h)
      :else                   (format "%dmin" m))))

;; Reference date: ICX_TODAY (ISO yyyy-MM-dd) if set, otherwise today.
;; This seam allows producing reproducible outputs (tests, "as of a given
;; date" report).
(defn- today []
  (if-let [t (System/getenv "ICX_TODAY")]
    (LocalDate/parse t)
    (LocalDate/now display-zone)))

;; ---------------------------------------------------------------------------
;; ICS reading (ical-clj): VEVENTs only, recurrences expanded
;; ---------------------------------------------------------------------------
(defn- calendars
  "The calendars of an ICS text.  VEVENTs found outside any VCALENDAR
  are gathered into one more."
  [text]
  (let [top  (ical/parse-all text)
        bare (filterv #(= :vevent (:name %)) top)]
    (cond-> (filterv #(= :vcalendar (:name %)) top)
      (seq bare) (conj {:name :vcalendar :components bare}))))

;; A floating time and a date are read in the display zone; a UTC time
;; and a time with a TZID are converted into it.
(def ^:private ical-opts {:floating (.getId display-zone)})

(defn- start-inst [cal event]
  (some->> (ical/property event :dtstart) (#(ical/instant cal % ical-opts))))

(defn- end-inst [cal event]
  (some->> (ical/end cal event ical-opts) (#(ical/instant cal % ical-opts))))

(defn- local [^java.util.Date inst]
  (LocalDateTime/ofInstant (.toInstant inst) display-zone))

(defn- start-of-day [^LocalDate d]
  (java.util.Date/from (.toInstant (.atStartOfDay d display-zone))))

(defn- occurrences
  "List of {:start :end :summary} for the VEVENTs of the calendar, from
   today on, in the display zone.  A recurring event gives one entry per
   occurrence, up to the last end written in the calendar and at least
   ICX_HORIZON_DAYS ahead.  An event that lasts no time is left out."
  [cal]
  (let [from (start-of-day (today))
        far  (start-of-day (.plusDays (today) (inc horizon)))
        ends (keep #(end-inst cal %) (ical/components cal :vevent))
        to   (reduce (fn [^java.util.Date a ^java.util.Date b] (if (.after b a) b a))
                     far ends)
        ;; one second more: an event ending at `to` is in range
        to   (java.util.Date. (+ 1000 (.getTime ^java.util.Date to)))]
    (vec
     (for [event (ical/components (ical/expand cal from to ical-opts) :vevent)
           :let  [start (start-inst cal event)
                  end   (end-inst cal event)]
           :when (and start end (.before ^java.util.Date start end))]
       {:start   (local start)
        :end     (local end)
        :summary (ical/value event :summary)}))))

(defn parse-events
  "The busy time of the ICS: the occurrences of its VEVENTs."
  [text]
  (vec (mapcat occurrences (calendars text))))

(defn parse-availability
  "The availability the ICS declares with VAVAILABILITY components (RFC
   7953), or nil when it has none: {:since date :windows [{:start :end}]}.
   From the day of the earliest VAVAILABILITY DTSTART on (always, when one
   has none), one is free only within the windows, the occurrences of the
   AVAILABLE components.  The end, BUSYTYPE and PRIORITY of a
   VAVAILABILITY are not read."
  [text]
  (let [found (for [cal (calendars text)
                    va  (ical/components cal :vavailability)]
                {:since   (some-> (start-inst cal va) local .toLocalDate)
                 ;; AVAILABLE components recur as events do: read them
                 ;; as the events of a calendar with the same time zones
                 :windows (occurrences
                           {:name :vcalendar
                            :components
                            (into (vec (ical/components cal :vtimezone))
                                  (map #(assoc % :name :vevent))
                                  (ical/components va :available))})})]
    (when (seq found)
      {:since   (if (every? :since found)
                  (reduce (fn [^LocalDate a ^LocalDate b] (if (.isBefore b a) b a))
                          (map :since found))
                  LocalDate/MIN)
       :windows (vec (mapcat :windows found))})))

;; ---------------------------------------------------------------------------
;; Computing free slots from busy time
;; ---------------------------------------------------------------------------
(defn- add-working-days
  "Advance d by n working days (weekends skipped)."
  [^LocalDate d n]
  (loop [cur d, added 0]
    (if (>= added n)
      cur
      (let [nx (.plusDays cur 1)]
        (recur nx (if (< (.getValue (.getDayOfWeek nx)) 6) (inc added) added))))))

(defn- merge-intervals
  "Merge the [start end] intervals that overlap or touch."
  [ivs]
  (reduce (fn [acc [s e]]
            (if (and (seq acc) (not (.isAfter ^LocalDateTime s (second (peek acc)))))
              (conj (pop acc) [(first (peek acc))
                               (if (.isAfter ^LocalDateTime e (second (peek acc))) e (second (peek acc)))])
              (conj acc [s e])))
          []
          (sort-by first ivs)))

(defn- working-blocks
  "The [start end] blocks one may be free in, for each day within
   [start,end].  From the day the availability starts, they are its
   windows that begin that day, whatever the day of the week; before it,
   and without availability, the working hours of each working day."
  [^LocalDate start ^LocalDate end {:keys [since windows]}]
  (let [by-day (group-by #(.toLocalDate ^LocalDateTime (first %))
                         (merge-intervals (map (juxt :start :end) windows)))]
    (loop [d start, acc []]
      (if (.isAfter d end)
        acc
        (recur (.plusDays d 1)
               (cond
                 (and since (not (.isBefore d ^LocalDate since)))
                 (into acc (by-day d))
                 (< (.getValue (.getDayOfWeek d)) 6)
                 (conj acc [(.atTime d work-start) (.atTime d work-end)])
                 :else acc))))))

(defn- longer? [dur mins] (pos? (.compareTo dur (Duration/ofMinutes mins))))

(defn- merge-busy
  "Widen busy intervals by the buffer, then merge overlaps."
  [busy]
  (merge-intervals
   (map (fn [[s e]] [(.minusMinutes ^LocalDateTime s buffer-min) (.plusMinutes ^LocalDateTime e buffer-min)])
        busy)))

(defn- available-slots
  "Subtract busy time from working blocks; keep gaps > min-slot."
  [blocks busy]
  (let [merged (merge-busy busy)]
    (mapcat
     (fn [[ws we]]
       (let [here (filter (fn [[bs be]] (and (.isBefore ^LocalDateTime bs we) (.isAfter ^LocalDateTime be ws))) merged)]
         (loop [cursor ws, bs here, acc []]
           (if (empty? bs)
             (if (and (.isBefore ^LocalDateTime cursor we) (longer? (Duration/between cursor we) min-slot))
               (conj acc {:start cursor :end we}) acc)
             (let [[b-s b-e] (first bs)
                   gap-end (if (.isBefore ^LocalDateTime b-s we) b-s we)
                   acc (if (and (.isBefore ^LocalDateTime cursor gap-end) (longer? (Duration/between cursor gap-end) min-slot))
                         (conj acc {:start cursor :end gap-end}) acc)]
               (recur (if (.isAfter ^LocalDateTime b-e cursor) b-e cursor) (rest bs) acc))))))
     blocks)))

(defn available
  "Free slots {:start :end} derived from the busy events of the ICS and
   from the availability it declares, if any (see parse-availability).
   The window runs from (today + lead-days working days) to the last day
   known, busy or available."
  ([busy-events] (available busy-events nil))
  ([busy-events availability]
   (let [known (concat busy-events (:windows availability))]
     (if (empty? known)
       []
       (let [start    (add-working-days (today) lead-days)
             end-date (->> known
                           (map #(.toLocalDate ^LocalDateTime (:end %)))
                           (reduce (fn [a b] (if (.isAfter ^LocalDate b a) b a))))]
         (available-slots (working-blocks start end-date availability)
                          (map (juxt :start :end) busy-events)))))))

;; ---------------------------------------------------------------------------
;; Grouping: ISO week (Monday) -> day -> events (sorted)
;; ---------------------------------------------------------------------------
(defn- week-monday [^LocalDate d]
  (.with d (TemporalAdjusters/previousOrSame DayOfWeek/MONDAY)))

(defn- group-by-week [events]
  (->> events
       (sort-by :start)
       (group-by #(week-monday (.toLocalDate ^LocalDateTime (:start %))))
       (sort)
       (map (fn [[monday evs]]
              [monday (->> evs
                           (group-by #(.toLocalDate ^LocalDateTime (:start %)))
                           (sort)
                           (map (fn [[date day-evs]] [date (sort-by :start day-evs)])))]))))

;; ---------------------------------------------------------------------------
;; Text rendering
;; ---------------------------------------------------------------------------
(defn- center [s w]
  (let [len (count s)]
    (if (>= len w)
      s
      (let [pad (- w len), left (quot pad 2)]
        (str (apply str (repeat left " ")) s (apply str (repeat (- pad left) " ")))))))

(defn render-text [events title]
  (if (empty? events)
    "No available time slots found.\n"
    (let [rule (apply str (repeat 70 "="))
          thin (apply str (repeat 70 "-"))
          body (reduce
                (fn [lines [idx [monday days]]]
                  (let [lines (cond-> lines (pos? idx) (conj ""))
                        lines (conj lines (str "WEEK OF " (str/upper-case (month-day-year monday))) thin)]
                    (reduce (fn [ls [date day-evs]]
                              (reduce (fn [l ev]
                                        (conj l (str "    " (time-range ev)
                                                     " (" (duration-label (:start ev) (:end ev)) ")")))
                                      (conj ls (str "\n  " (weekday-month-day date)))
                                      day-evs))
                            lines days)))
                [rule (center title 70)
                 (center (str "All times in " (zone-label (today))) 70) rule ""]
                (map-indexed vector (group-by-week events)))
          footer ["" rule (str "Generated on " (.format (LocalDateTime/now) gen-fmt)) ""]]
      (str/join "\n" (concat body footer)))))

;; ---------------------------------------------------------------------------
;; HTML rendering
;; ---------------------------------------------------------------------------
(defn- esc [s]
  (str/escape (str s) {\& "&amp;" \< "&lt;" \> "&gt;" \" "&quot;"}))

(def ^:private css
"    * { margin: 0; padding: 0; box-sizing: border-box; }
    body {
        font-family: -apple-system, BlinkMacSystemFont, 'Segoe UI', Roboto,
                     'Helvetica Neue', Arial, sans-serif;
        line-height: 1.6; color: #333; background: #f5f5f5; padding: 20px;
    }
    .container {
        max-width: 900px; margin: 0 auto; background: white;
        border-radius: 12px; box-shadow: 0 2px 8px rgba(0,0,0,0.1);
        overflow: hidden;
    }
    header {
        background: linear-gradient(135deg, #667eea 0%, #764ba2 100%);
        color: white; padding: 30px; text-align: center;
    }
    header h1 { font-size: 28px; font-weight: 600; margin-bottom: 8px; }
    header p  { opacity: 0.9; font-size: 14px; }
    header a  { color: white; }
    .events   { padding: 20px; }
    .week-group  { margin-bottom: 30px; }
    .week-header {
        font-size: 14px; font-weight: 600; color: #666;
        text-transform: uppercase; letter-spacing: 0.5px;
        margin-bottom: 12px; padding-bottom: 8px;
        border-bottom: 2px solid #e0e0e0;
    }
    .event {
        background: white; border-left: 4px solid #667eea; padding: 16px;
        margin-bottom: 12px; border-radius: 6px; transition: all 0.2s;
        border: 1px solid #e0e0e0;
    }
    .event:hover {
        border-left-color: #764ba2;
        box-shadow: 0 2px 8px rgba(0,0,0,0.1);
        transform: translateX(4px);
    }
    .event-date {
        font-weight: 600; color: #333; font-size: 16px;
        margin-bottom: 12px; padding-bottom: 8px;
        border-bottom: 1px solid #f0f0f0;
    }
    .event-time {
        color: #666; font-size: 14px; padding: 8px 0;
        display: flex; align-items: center; justify-content: space-between;
    }
    .event-time:not(:last-child) { border-bottom: 1px dashed #e8e8e8; }
    .time-range { flex: 1; }
    .event-duration {
        display: inline-block; background: #e8eaf6; color: #667eea;
        padding: 2px 8px; border-radius: 4px; font-size: 12px;
        font-weight: 600; margin-left: 8px;
    }
    .no-events {
        text-align: center; padding: 60px 20px; color: #999;
    }
    footer {
        text-align: center; padding: 20px; color: #999;
        font-size: 12px; border-top: 1px solid #e0e0e0;
    }
    .tz-control { margin-top: 14px; font-size: 13px; }
    .tz-control select {
        padding: 4px 8px; border-radius: 6px; border: none;
        font-size: 13px; max-width: 100%;
    }
    #tz-note { opacity: 0.9; font-size: 13px; margin-top: 6px; }
    @media (max-width: 600px) { header h1 { font-size: 24px; } }
")

(defn- events-html [events]
  (if (empty? events)
    "        <div class=\"no-events\">\n            <p>No available time slots found.</p>\n        </div>"
    (str/join "\n"
              (concat
               ["        <div class=\"events\">"]
               (mapcat
                (fn [[monday days]]
                  (concat
                   ;; data-day carries the first slot's instant so the browser can
                   ;; re-derive the week/day label in the viewer's chosen zone.
                   [(str "            <div class=\"week-group\">\n"
                         "                <div class=\"week-header\" data-day=\""
                         (esc (iso-instant (:start (first (second (first days)))))) "\">Week of "
                         (esc (month-day-year monday)) "</div>")]
                   (mapcat
                    (fn [[date day-evs]]
                      (concat
                       [(str "                <div class=\"event\">\n"
                             "                    <div class=\"event-date\" data-day=\""
                             (esc (iso-instant (:start (first day-evs)))) "\">"
                             (esc (weekday-month-day date)) "</div>")]
                       (map (fn [ev]
                              (str "                    <div class=\"event-time\" data-start=\""
                                   (esc (iso-instant (:start ev))) "\" data-end=\""
                                   (esc (iso-instant (:end ev))) "\">\n"
                                   "                        <span class=\"time-range\">"
                                   (esc (time-range ev)) "</span>\n"
                                   "                        <span class=\"event-duration\">"
                                   (esc (duration-label (:start ev) (:end ev))) "</span>\n"
                                   "                    </div>"))
                            day-evs)
                       ["                </div>"]))
                    days)
                   ["            </div>"]))
                (group-by-week events))
               ["        </div>"]))))

;; Progressive enhancement: the page is fully readable without JavaScript (times
;; already rendered in the source zone). This script only *re-projects* the
;; embedded instants into the viewer's chosen zone via the built-in Intl API —
;; no external dependency. On load it defaults to the viewer's local zone, so a
;; reader abroad immediately sees the slots in their own time.
(def ^:private tz-script
"    <script>
    (function () {
      var sel = document.getElementById('tz');
      if (!sel || typeof Intl === 'undefined') return;
      var source = sel.getAttribute('data-source');
      var zones;
      try { zones = Intl.supportedValuesOf('timeZone'); }
      catch (e) { zones = ['UTC', 'Europe/London', 'Europe/Paris', 'America/New_York',
                           'America/Chicago', 'America/Denver', 'America/Los_Angeles',
                           'Asia/Tokyo', 'Australia/Sydney']; }
      if (zones.indexOf(source) === -1) zones.unshift(source);
      var local;
      try { local = Intl.DateTimeFormat().resolvedOptions().timeZone; } catch (e) {}
      zones.forEach(function (z) {
        var o = document.createElement('option');
        o.value = z; o.textContent = z; sel.appendChild(o);
      });
      sel.value = (local && zones.indexOf(local) !== -1) ? local : source;
      function render() {
        var tz = sel.value;
        var ft = new Intl.DateTimeFormat('en-GB', {timeZone: tz, hour: '2-digit', minute: '2-digit', hour12: false});
        var fd = new Intl.DateTimeFormat('en-US', {timeZone: tz, weekday: 'long', month: 'long', day: '2-digit'});
        var fw = new Intl.DateTimeFormat('en-US', {timeZone: tz, month: 'long', day: '2-digit', year: 'numeric'});
        document.querySelectorAll('.event-time[data-start]').forEach(function (el) {
          var s = new Date(el.getAttribute('data-start')), e = new Date(el.getAttribute('data-end'));
          el.querySelector('.time-range').textContent = ft.format(s) + ' - ' + ft.format(e);
        });
        document.querySelectorAll('.event-date[data-day]').forEach(function (el) {
          el.textContent = fd.format(new Date(el.getAttribute('data-day')));
        });
        document.querySelectorAll('.week-header[data-day]').forEach(function (el) {
          el.textContent = 'Week of ' + fw.format(new Date(el.getAttribute('data-day')));
        });
        var note = document.getElementById('tz-note');
        if (note) note.textContent = 'Times shown in ' + tz +
          (tz === source ? '' : ' (calendar source: ' + source + ')');
      }
      sel.addEventListener('change', render);
      render();
    })();
    </script>
")

(defn render-html [events title]
  (let [ical  (env "ICX_ICAL_URL" "https://bzg.fr/agenda.ics")
        visio (env "ICX_VISIO_URL" "https://rendez-vous.renater.fr/swh-partnerships")
        zone  (.getId display-zone)
        gen   (.format (LocalDateTime/now) gen-fmt)]
    (str "<!DOCTYPE html>\n<html lang=\"en\">\n<head>\n"
         "    <meta charset=\"UTF-8\">\n"
         "    <meta name=\"viewport\" content=\"width=device-width, initial-scale=1.0\">\n"
         "    <title>" (esc title) "</title>\n"
         "    <style>\n" css "    </style>\n"
         "</head>\n<body>\n"
         "    <div class=\"container\">\n"
         "        <header>\n"
         "            <h1>" (esc title) "</h1>\n"
         "            <p><strong><a href=\"" (esc ical) "\">iCal file</a> - "
         "<a href=\"" (esc visio) "\">Visio link</a></strong></p>\n"
         "            <p id=\"tz-note\">Times shown in " (esc zone) "</p>\n"
         "            <div class=\"tz-control\">\n"
         "                <label for=\"tz\">Time zone: </label>\n"
         "                <select id=\"tz\" data-source=\"" (esc zone) "\"></select>\n"
         "            </div>\n"
         "        </header>\n"
         (events-html events) "\n"
         "        <footer>\n            Generated on " gen "\n        </footer>\n"
         "    </div>\n"
         tz-script
         "</body>\n</html>\n")))

;; ---------------------------------------------------------------------------
;; CLI
;; ---------------------------------------------------------------------------
(defn- log* [& xs] (binding [*out* *err*] (apply println xs)))

(def ^:private usage
  "icx - render an ICS busy feed as free time slots (HTML or text)

Usage: icx [OPTIONS] [INPUT] [OUTPUT]

  INPUT and OUTPUT default to - (stdin/stdout).

Options:
  -f, --format FORMAT   html (default) or text (aliases: txt, ascii)
  -t, --title TITLE     page title
  -h, --help            show this help and exit

Tuning is done through environment variables (ICX_ prefix, plus TZ);
see the README for the full list.")

(defn- parse-args [args]
  (loop [a args, opts {:format "html"}, pos []]
    (if (empty? a)
      (assoc opts :input (or (first pos) "-") :output (or (second pos) "-"))
      (let [x (first a)]
        (case x
          ("-h" "--help")   (assoc opts :help true)
          ("-f" "--format") (recur (drop 2 a)
                                   (assoc opts :format
                                          (let [f (str/lower-case (second a))]
                                            (get {"text" "text" "txt" "text" "ascii" "text"} f f)))
                                   pos)
          ("-t" "--title")  (recur (drop 2 a) (assoc opts :title (second a)) pos)
          (recur (rest a) opts (conj pos x)))))))

(defn -main [& args]
  (let [{:keys [input output title help] fmt :format} (parse-args args)]
   (cond
     help
     (println usage)
     ;; No INPUT given and stdin is an interactive terminal (no pipe/redirect):
     ;; there is nothing to read, so bail out instead of blocking on (slurp *in*).
     (and (= input "-") (System/console))
     (binding [*out* *err*]
       (println "icx: no input. Pass an ICS file, or pipe one on stdin.")
       (println "Try 'icx --help' for usage.")
       (System/exit 2))
     :else
     (let [text   (if (= input "-") (slurp *in*) (slurp input))
           busy   (parse-events text)
           avail  (parse-availability text)
           slots  (available busy avail)
           title  (or title (env "ICX_TITLE" "Available Time Slots"))
           out    (if (= fmt "text") (render-text slots title) (render-html slots title))]
       (log* (format "%d busy event(s)%s read -> %d free slot(s)" (count busy)
                     (if avail (format ", %d availability window(s)" (count (:windows avail))) "")
                     (count slots)))
       (if (= output "-")
         (print out)
         (do (spit output out) (log* (str "✓ Written to " output))))))))

;; Runs when the file is launched as a script (bb src/bzg/icx.clj …),
;; not when it is loaded as a namespace (-m bzg.icx, require in tests).
(when (= *file* (System/getProperty "babashka.file"))
  (apply -main *command-line-args*))
