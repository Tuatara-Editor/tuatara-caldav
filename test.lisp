;;;; test.lisp --- The caldav package: calendar files read and written, their rules of recurrence,
;;;; time zones and occurrences.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.

(in-package #:tuatara.tests)

(define-test caldav
  :description "Calendar files read and written back whole, their values, rules of recurrence against RFC 5545's own examples, VTIMEZONE components against the system's zones, the occurrences of events and tasks, and the bounds an untrusted file meets.")

(defun cs-ical-lines (&rest lines)
  "LINES as a calendar file's text, each ending CR LF."
  (format nil "~{~a~c~c~}" (loop for line in lines nconc (list line #\Return #\Newline))))

(defun cs-ical-local (text)
  "TEXT, a date and time as a calendar file writes it, as a local time."
  (let ((time (caldav::read-ical-time text)))
    (+ (* 86400 (caldav::ical-time-day time)) (or (caldav::ical-time-second time) 0))))

(defun cs-ical-written (local)
  "LOCAL, a local time, as a calendar file writes it."
  (caldav::ical-time-text (caldav::make-ical-time (floor local 86400) (mod local 86400))))

(defun cs-recur-times (rule start &key (to "21000101T000000") (from start) (most 200))
  "The occurrences of RULE, as written, from START, written: those from FROM
before TO, local times all, the first MOST of them."
  (let ((caldav::*icalendar-most-occurrences* most))
    (mapcar #'cs-ical-written
            (caldav::recur-expand (caldav::read-ical-recur rule)
                                  (cs-ical-local start)
                                  (cs-ical-local from)
                                  (cs-ical-local to)))))

(define-test (caldav lines-and-components)
  (let* ((text (cs-ical-lines "BEGIN:VCALENDAR" "VERSION:2.0" "BEGIN:VEVENT" "UID:one@example.org"
                           "SUMMARY:A meeting about the ha"
                           " rbour, the wh" ; folded within a word
                           "	arf and the café"
                           "ATTENDEE;CN=\"Hemi Taupō, Rotorua\";ROLE=REQ-PARTICIPANT:mailto:hemi@example.org"
                           "X-NOTE;X-SAYS=line^nbreak ^'quoted^' ^^:value"
                           "END:VEVENT" "END:VCALENDAR"))
         (calendars (caldav::icalendar-read text))
         (event (first (caldav::ical-components-of (first calendars) "VEVENT")))
         (attendee (caldav::ical-property-of event "attendee")))
    (is = 1 (length calendars))
    (is string= "VCALENDAR" (caldav::ical-component-name (first calendars)))
    (is string= "A meeting about the harbour, the wharf and the café" (caldav::ical-value-of event "SUMMARY"))
    (is string= "Hemi Taupō, Rotorua" (caldav::ical-parameter-of attendee "CN"))
    (is string= "mailto:hemi@example.org" (caldav::ical-property-value attendee))
    (is string= (format nil "line~%break \"quoted\" ^")
        (caldav::ical-parameter-of (caldav::ical-property-of event "X-NOTE") "X-SAYS"))
    ;; written back and read again: the same tree; no line past 75 octets, none split inside a character
    (let* ((written (caldav::icalendar-write calendars))
           (again (caldav::icalendar-read written)))
      (is string= written (caldav::icalendar-write again))
      (is equal '() (loop for line in (uiop:split-string written :separator (string #\Newline))
                          when (> (length (sb-ext:string-to-octets line :external-format :utf-8)) 76) collect line))
      (true (search "CN=\"Hemi Taupō, Rotorua\"" written))
      (true (search "X-SAYS=line^nbreak ^'quoted^' ^^:" written)))
    (let* ((long (make-string 200 :initial-element #\ō))
           (written (caldav::icalendar-write
                     (caldav::make-ical-component "VEVENT" (list (caldav::make-ical-property "SUMMARY" long))))))
      (true (every (lambda (line)
                     (<= (length (sb-ext:string-to-octets (string-right-trim '(#\Return) line) :external-format :utf-8)) 75))
                   (uiop:split-string written :separator (string #\Newline))))
      (is string= long (caldav::ical-value-of (first (caldav::icalendar-read written)) "SUMMARY")))
    ;; LF alone ends lines too, and a byte order mark is passed over
    (is string= "x" (caldav::ical-value-of
                     (first (caldav::icalendar-read (format nil
                                                            "~cBEGIN:VTODO~%SUMMARY:x~%END:VTODO~%"
                                                            (code-char #xFEFF))))
                     "SUMMARY"))))

(define-test (caldav not-calendar-files)
  (flet ((refused (text)
           (handler-case (progn (caldav::icalendar-read text) nil)
             (caldav::icalendar-error (e) (or (caldav::icalendar-error-line e) t)))))
    (is = 3 (refused (cs-ical-lines "BEGIN:VCALENDAR" "BEGIN:VEVENT" "END:VCALENDAR")))
    (is = 1 (refused (cs-ical-lines "SUMMARY:outside")))
    (is = 2 (refused (cs-ical-lines "BEGIN:VEVENT" "no colon here")))
    (is = 2 (refused (cs-ical-lines "BEGIN:VEVENT" "ATTENDEE;CN=\"never closed:x")))
    (true (refused (cs-ical-lines "BEGIN:VCALENDAR")))
    (let ((caldav::*icalendar-deepest* 3))
      (is = 4 (refused (cs-ical-lines "BEGIN:A" "BEGIN:B" "BEGIN:C" "BEGIN:D"))))
    (let ((caldav::*icalendar-largest* 100))
      (true (refused (format nil "~{~a~}" (loop repeat 10 collect (cs-ical-lines "SUMMARY:twenty characters"))))))))

(define-test (caldav values)
  (is string= (format nil "a, b; c\\ d~%e") (caldav::ical-text "a\\, b\\; c\\\\ d\\ne"))
  (is string= "a\\, b\\; c\\\\ d\\ne" (tuatara:content-text-escaped (format nil "a, b; c\\ d~%e")))
  (is equal '("work" "a, b" "home") (caldav::ical-texts "work,a\\, b,home"))
  (is string= "work,a\\, b" (caldav::ical-texts-escaped '("work" "a, b")))
  ;; dates and times
  (let ((time (caldav::read-ical-time "20261102T090000" "Europe/Stockholm")))
    (is = (tuatara.dates:day-number 2026 11 2) (caldav::ical-time-day time))
    (is = 32400 (caldav::ical-time-second time))
    (is string= "Europe/Stockholm" (caldav::ical-time-zone time)))
  (is eq :utc (caldav::ical-time-zone (caldav::read-ical-time "20261102T090000Z" "Europe/Stockholm")))
  (true (caldav::ical-time-date-p (caldav::read-ical-time "20261102")))
  (dolist (bad '("20260230" "20261102T250000" "2026110" "20261102 090000" "20261102T090000X" "x"))
    (false (caldav::read-ical-time bad) "~a is no time" bad))
  (dolist (text '("20261102" "20261102T090000" "20261102T235959Z"))
    (is string= text (caldav::ical-time-text (caldav::read-ical-time text))))
  (let ((property (caldav::make-ical-property "EXDATE" "20261102T090000,20261109T090000" '(("TZID" "Europe/Stockholm")))))
    (is equal '("20261102T090000" "20261109T090000")
        (mapcar #'caldav::ical-time-text (caldav::ical-property-times property))))
  ;; durations and offsets
  (is equal '(1 0) (multiple-value-list (caldav::read-ical-duration "P1D")))
  (is equal '(0 5400) (multiple-value-list (caldav::read-ical-duration "PT1H30M")))
  (is equal '(-14 -7200) (multiple-value-list (caldav::read-ical-duration "-P2WT2H")))
  (is equal '(0 15) (multiple-value-list (caldav::read-ical-duration "PT15S")))
  (dolist (bad (list "P" "1D" "P1DT" "P1WT" "PT1D" "P1H" "PTT1H" "P1.5D" "P1234567890123D"
                    ;; digits of other scripts: Arabic-Indic one, full-width three
                    (format nil "P~cD" (code-char #x661)) (format nil "PT~cH" (code-char #xFF13))))
    (false (caldav::read-ical-duration bad) "~a is no duration" bad))
  (is string= "P1D" (caldav::ical-duration-text 1 0))
  (is string= "PT1H30M" (caldav::ical-duration-text 0 5400))
  (is string= "-P1DT2H" (caldav::ical-duration-text -1 -7200))
  (is string= "P0D" (caldav::ical-duration-text 0 0))
  (is = 3600 (caldav::read-utc-offset "+0100"))
  (is = -19800 (caldav::read-utc-offset "-0530"))
  (is = 3610 (caldav::read-utc-offset "+010010"))
  (false (caldav::read-utc-offset "0100"))
  (is string= "+1300" (caldav::utc-offset-text 46800))
  (is string= "-0530" (caldav::utc-offset-text -19800))
  ;; rules read and written
  (dolist (text '("FREQ=WEEKLY;INTERVAL=2;UNTIL=19971224T000000Z;BYDAY=MO,WE,FR;WKST=SU"
                  "FREQ=MONTHLY;COUNT=10;BYDAY=1SU,-1SU"
                  "FREQ=YEARLY;BYMONTH=11;BYMONTHDAY=2,3,4,5,6,7,8;BYDAY=TU"
                  "FREQ=MONTHLY;BYDAY=MO,TU,WE,TH,FR;BYSETPOS=-2"))
    (is string= text (caldav::ical-recur-text (caldav::read-ical-recur text))))
  (let ((recur (caldav::read-ical-recur "freq=yearly;byday=20mo;x-name=kept-out")))
    (is eq :yearly (caldav::ical-recur-freq recur))
    (is equal '((20 . 1)) (caldav::ical-recur-by-day recur)))
  (dolist (bad '("INTERVAL=2" "FREQ=FORTNIGHTLY" "FREQ=DAILY;INTERVAL=0" "FREQ=DAILY;BYHOUR=24"
                 "FREQ=MONTHLY;BYMONTHDAY=32" "FREQ=MONTHLY;BYDAY=1XX" "FREQ=DAILY;UNTIL=soon" "FREQ=YEARLY;BYMONTH=0"))
    (false (caldav::read-ical-recur bad) "~a is no rule" bad)))

(define-test (caldav rules-of-recurrence)
  ;; RFC 5545, section 3.8.5.3, its examples and the times it lists, in local time
  (flet ((check (rule start expected &key (to "21000101T000000"))
           (is equal
               expected
               (subseq (cs-recur-times rule start :to to)
                       0
                       (min (length expected) (length (cs-recur-times rule start :to to))))
               "~a from ~a" rule start)))
    (check "FREQ=DAILY;COUNT=10" "19970902T090000"
           '("19970902T090000" "19970903T090000" "19970904T090000" "19970905T090000" "19970906T090000"
             "19970907T090000" "19970908T090000" "19970909T090000" "19970910T090000" "19970911T090000"))
    (is = 10 (length (cs-recur-times "FREQ=DAILY;COUNT=10" "19970902T090000")))
    (is = 113 (length (cs-recur-times "FREQ=DAILY;UNTIL=19971224T000000" "19970902T090000")))
    (check "FREQ=DAILY;INTERVAL=10;COUNT=5" "19970902T090000"
           '("19970902T090000" "19970912T090000" "19970922T090000" "19971002T090000" "19971012T090000"))
    (is =
        93
        (length (cs-recur-times "FREQ=YEARLY;UNTIL=20000131T140000;BYMONTH=1;BYDAY=SU,MO,TU,WE,TH,FR,SA"
                                "19980101T090000")))
    (is = 93 (length (cs-recur-times "FREQ=DAILY;UNTIL=20000131T140000;BYMONTH=1" "19980101T090000")))
    (check "FREQ=WEEKLY;UNTIL=19971007T000000;WKST=SU;BYDAY=TU,TH" "19970902T090000"
           '("19970902T090000" "19970904T090000" "19970909T090000" "19970911T090000" "19970916T090000"
             "19970918T090000" "19970923T090000" "19970925T090000" "19970930T090000" "19971002T090000"))
    (is = 10 (length (cs-recur-times "FREQ=WEEKLY;UNTIL=19971007T000000;WKST=SU;BYDAY=TU,TH" "19970902T090000")))
    (check "FREQ=WEEKLY;INTERVAL=2;UNTIL=19971224T000000;WKST=SU;BYDAY=MO,WE,FR" "19970901T090000"
           '("19970901T090000" "19970903T090000" "19970905T090000" "19970915T090000" "19970917T090000"
             "19970919T090000" "19970929T090000" "19971001T090000" "19971003T090000" "19971013T090000"))
    (is =
        25
        (length (cs-recur-times "FREQ=WEEKLY;INTERVAL=2;UNTIL=19971224T000000;WKST=SU;BYDAY=MO,WE,FR" "19970901T090000")))
    (check "FREQ=MONTHLY;COUNT=10;BYDAY=1FR" "19970905T090000"
           '("19970905T090000" "19971003T090000" "19971107T090000" "19971205T090000" "19980102T090000"
             "19980206T090000" "19980306T090000" "19980403T090000" "19980501T090000" "19980605T090000"))
    (check "FREQ=MONTHLY;INTERVAL=2;COUNT=10;BYDAY=1SU,-1SU" "19970907T090000"
           '("19970907T090000" "19970928T090000" "19971102T090000" "19971130T090000" "19980104T090000"
             "19980125T090000" "19980301T090000" "19980329T090000" "19980503T090000" "19980531T090000"))
    (check "FREQ=MONTHLY;COUNT=6;BYDAY=-2MO" "19970922T090000"
           '("19970922T090000"
             "19971020T090000"
             "19971117T090000"
             "19971222T090000"
             "19980119T090000"
             "19980216T090000"))
    (check "FREQ=MONTHLY;BYMONTHDAY=-3" "19970928T090000"
           '("19970928T090000"
             "19971029T090000"
             "19971128T090000"
             "19971229T090000"
             "19980129T090000"
             "19980226T090000"))
    (check "FREQ=MONTHLY;COUNT=10;BYMONTHDAY=1,-1" "19970930T090000"
           '("19970930T090000" "19971001T090000" "19971031T090000" "19971101T090000" "19971130T090000"
             "19971201T090000" "19971231T090000" "19980101T090000" "19980131T090000" "19980201T090000"))
    (check "FREQ=MONTHLY;INTERVAL=18;COUNT=10;BYMONTHDAY=10,11,12,13,14,15" "19970910T090000"
           '("19970910T090000" "19970911T090000" "19970912T090000" "19970913T090000" "19970914T090000"
             "19970915T090000" "19990310T090000" "19990311T090000" "19990312T090000" "19990313T090000"))
    (check "FREQ=MONTHLY;INTERVAL=2;BYDAY=TU" "19970902T090000"
           '("19970902T090000" "19970909T090000" "19970916T090000" "19970923T090000" "19970930T090000"
             "19971104T090000" "19971111T090000" "19971118T090000" "19971125T090000" "19980106T090000"))
    (check "FREQ=YEARLY;COUNT=10;BYMONTH=6,7" "19970610T090000"
           '("19970610T090000" "19970710T090000" "19980610T090000" "19980710T090000" "19990610T090000"
             "19990710T090000" "20000610T090000" "20000710T090000" "20010610T090000" "20010710T090000"))
    (check "FREQ=YEARLY;INTERVAL=2;COUNT=10;BYMONTH=1,2,3" "19970310T090000"
           '("19970310T090000" "19990110T090000" "19990210T090000" "19990310T090000" "20010110T090000"
             "20010210T090000" "20010310T090000" "20030110T090000" "20030210T090000" "20030310T090000"))
    (check "FREQ=YEARLY;INTERVAL=3;COUNT=10;BYYEARDAY=1,100,200" "19970101T090000"
           '("19970101T090000" "19970410T090000" "19970719T090000" "20000101T090000" "20000409T090000"
             "20000718T090000" "20030101T090000" "20030410T090000" "20030719T090000" "20060101T090000"))
    (check "FREQ=YEARLY;BYDAY=20MO" "19970519T090000" '("19970519T090000" "19980518T090000" "19990517T090000"))
    (check "FREQ=YEARLY;BYWEEKNO=20;BYDAY=MO"
           "19970512T090000"
           '("19970512T090000" "19980511T090000" "19990517T090000"))
    (check "FREQ=YEARLY;BYMONTH=3;BYDAY=TH" "19970313T090000"
           '("19970313T090000" "19970320T090000" "19970327T090000" "19980305T090000" "19980312T090000"
             "19980319T090000"
             "19980326T090000"
             "19990304T090000"
             "19990311T090000"
             "19990318T090000"
             "19990325T090000"))
    ;; Friday the 13th: the first time, not one, is counted all the same
    (check "FREQ=MONTHLY;BYDAY=FR;BYMONTHDAY=13" "19970902T090000"
           '("19970902T090000"
             "19980213T090000"
             "19980313T090000"
             "19981113T090000"
             "19990813T090000"
             "20001013T090000"))
    (check "FREQ=MONTHLY;BYDAY=SA;BYMONTHDAY=7,8,9,10,11,12,13" "19970913T090000"
           '("19970913T090000" "19971011T090000" "19971108T090000" "19971213T090000" "19980110T090000"
             "19980207T090000" "19980307T090000" "19980411T090000" "19980509T090000" "19980613T090000"))
    (check "FREQ=YEARLY;INTERVAL=4;BYMONTH=11;BYDAY=TU;BYMONTHDAY=2,3,4,5,6,7,8" "19961105T090000"
           '("19961105T090000" "20001107T090000" "20041102T090000"))
    (check "FREQ=MONTHLY;COUNT=3;BYDAY=TU,WE,TH;BYSETPOS=3" "19970904T090000"
           '("19970904T090000" "19971007T090000" "19971106T090000"))
    (check "FREQ=MONTHLY;BYDAY=MO,TU,WE,TH,FR;BYSETPOS=-2" "19970929T090000"
           '("19970929T090000" "19971030T090000" "19971127T090000" "19971230T090000" "19980129T090000"
             "19980226T090000" "19980330T090000"))
    (check "FREQ=MINUTELY;INTERVAL=15;COUNT=6" "19970902T090000"
           '("19970902T090000"
             "19970902T091500"
             "19970902T093000"
             "19970902T094500"
             "19970902T100000"
             "19970902T101500"))
    (check "FREQ=MINUTELY;INTERVAL=90;COUNT=4" "19970902T090000"
           '("19970902T090000" "19970902T103000" "19970902T120000" "19970902T133000"))
    (let ((daily (cs-recur-times "FREQ=DAILY;BYHOUR=9,10,11,12,13,14,15,16;BYMINUTE=0,20,40"
                                 "19970902T090000"
                                 :to "19970904T000000"))
          (minutely (cs-recur-times "FREQ=MINUTELY;INTERVAL=20;BYHOUR=9,10,11,12,13,14,15,16"
                                    "19970902T090000"
                                    :to "19970904T000000")))
      (is = 48 (length daily))
      (is equal daily minutely)
      (is string= "19970902T164000" (nth 23 daily))
      (is string= "19970903T090000" (nth 24 daily)))
    ;; the week's first day changes which weeks are every other one
    (check "FREQ=WEEKLY;INTERVAL=2;COUNT=4;BYDAY=TU,SU;WKST=MO" "19970805T090000"
           '("19970805T090000" "19970810T090000" "19970819T090000" "19970824T090000"))
    (check "FREQ=WEEKLY;INTERVAL=2;COUNT=4;BYDAY=TU,SU;WKST=SU" "19970805T090000"
           '("19970805T090000" "19970817T090000" "19970819T090000" "19970831T090000"))
    ;; a day the month has not is no occurrence
    (check "FREQ=MONTHLY;BYMONTHDAY=15,30;COUNT=5" "20070115T090000"
           '("20070115T090000" "20070130T090000" "20070215T090000" "20070315T090000" "20070330T090000")))
  ;; only those within the times asked for, the ones before skipped over quickly
  (is equal '("20261102T090000" "20261109T090000")
      (cs-recur-times "FREQ=WEEKLY" "19970901T090000" :from "20261101T000000" :to "20261110T000000"))
  (is equal '("20261102T090000" "20261102T090010")
      (cs-recur-times "FREQ=SECONDLY;INTERVAL=10" "20200101T090000" :from "20261102T090000" :to "20261102T090020"))
  ;; COUNT counts from the first time even when the times asked for begin later
  (is equal '("19970904T090000") (cs-recur-times "FREQ=DAILY;COUNT=3" "19970902T090000" :from "19970904T000000"))
  ;; bounded: a rule of no end gives no more than it may, one that gives nothing stops
  (is = 7 (length (cs-recur-times "FREQ=SECONDLY" "20260101T000000" :most 7)))
  (is equal '("20260101T000000") (cs-recur-times "FREQ=YEARLY;BYMONTH=2;BYMONTHDAY=30" "20260101T000000")))

(define-test (caldav vtimezone-components)
  (let* ((text (cs-ical-lines "BEGIN:VCALENDAR"
                           "BEGIN:VTIMEZONE" "TZID:Eastern"
                           ;; the way some programs write it: from 1601, by rule
                           "BEGIN:STANDARD" "DTSTART:16011104T020000" "RRULE:FREQ=YEARLY;BYDAY=1SU;BYMONTH=11"
                           "TZOFFSETFROM:-0400" "TZOFFSETTO:-0500" "TZNAME:EST" "END:STANDARD"
                           "BEGIN:DAYLIGHT" "DTSTART:16010311T020000" "RRULE:FREQ=YEARLY;BYDAY=2SU;BYMONTH=3"
                           "TZOFFSETFROM:-0500" "TZOFFSETTO:-0400" "TZNAME:EDT" "END:DAYLIGHT"
                           "END:VTIMEZONE"
                           "BEGIN:VTIMEZONE" "TZID:Old rules"
                           "BEGIN:STANDARD"
                              "DTSTART:19701025T030000"
                              "RRULE:FREQ=YEARLY;BYDAY=-1SU;BYMONTH=10;UNTIL=19961027T010000Z"
                           "TZOFFSETFROM:+0200" "TZOFFSETTO:+0100" "END:STANDARD"
                           "BEGIN:DAYLIGHT" "DTSTART:19700329T020000" "RRULE:FREQ=YEARLY;BYDAY=-1SU;BYMONTH=3"
                           "TZOFFSETFROM:+0100" "TZOFFSETTO:+0200" "END:DAYLIGHT"
                           "BEGIN:STANDARD" "DTSTART:19961027T030000" "RRULE:FREQ=YEARLY;BYDAY=-1SU;BYMONTH=10"
                           "TZOFFSETFROM:+0200" "TZOFFSETTO:+0100" "END:STANDARD"
                           "END:VTIMEZONE"
                           "END:VCALENDAR"))
         (calendar (first (caldav::icalendar-read text)))
         (zones (caldav::calendar-zones calendar))
         (eastern (funcall zones "Eastern"))
         (new-york (tuatara.dates:time-zone-named "America/New_York"))
         (stockholm (tuatara.dates:time-zone-named "Europe/Stockholm"))
         (from (* 86400 (tuatara.dates:day-number 2008 1 1)))
         (to (* 86400 (tuatara.dates:day-number 2040 1 1))))
    (true new-york)
    (true (tuatara.dates:time-zone-rule eastern) "a rule the system's zones can say too")
    (is equal '() (loop for time from from below to by 86399
                        unless (= (tuatara.dates:zone-offset eastern time) (tuatara.dates:zone-offset new-york time)) collect time))
    (let ((old (funcall zones "Old rules")))
      (is equal '() (loop for time from (* 86400 (tuatara.dates:day-number 1997 1 1)) below to by 86399
                          unless (= (tuatara.dates:zone-offset old time) (tuatara.dates:zone-offset stockholm time)) collect time)))
    ;; names of no VTIMEZONE: the system's, or the end of a longer name
    (is eq stockholm (funcall zones "Europe/Stockholm"))
    (is eq stockholm (funcall zones "/mozilla.org/20050126_1/Europe/Stockholm"))
    (false (funcall zones "Nowhere/Particular"))
    (false (funcall zones "../../etc/passwd"))
    ;; written for a zone and read back: the same offsets
    (dolist (name '("Europe/Stockholm"
                    "Pacific/Auckland"
                    "America/New_York"
                    "Asia/Kolkata"
                    "Australia/Lord_Howe"
                    "America/Santiago"))
      (let* ((zone (tuatara.dates:time-zone-named name))
             (component (caldav::zone-vtimezone zone))
             (read (caldav::vtimezone-zone
                    (first (caldav::icalendar-read (caldav::icalendar-write component))))))
        (is string= name (caldav::ical-value-of component "TZID"))
        (is equal '() (loop for time from (* 86400 (tuatara.dates:day-number 2026 1 1)) below to by 3599
                            unless (= (tuatara.dates:zone-offset zone time) (tuatara.dates:zone-offset read time)) collect time)
            "~a written and read" name)))))

(define-test (caldav occurrences)
  (let* ((text (cs-ical-lines "BEGIN:VCALENDAR"
                           "BEGIN:VEVENT"
                              "UID:weekly"
                              "SUMMARY:Stand-up"
                              "DTSTART;TZID=Europe/Stockholm:20261019T090000"
                           "DTEND;TZID=Europe/Stockholm:20261019T091500" "RRULE:FREQ=WEEKLY;BYDAY=MO;COUNT=6"
                           "EXDATE;TZID=Europe/Stockholm:20261102T090000"
                              "RDATE;TZID=Europe/Stockholm:20261104T130000"
                              "END:VEVENT"
                           ;; one occurrence moved to the Tuesday, another moved into the days asked for
                          ;; from outside them
                           "BEGIN:VEVENT" "UID:weekly" "RECURRENCE-ID;TZID=Europe/Stockholm:20261109T090000"
                           "DTSTART;TZID=Europe/Stockholm:20261110T100000" "DTEND;TZID=Europe/Stockholm:20261110T103000"
                           "SUMMARY:Stand-up, moved" "END:VEVENT"
                           "BEGIN:VEVENT" "UID:weekly" "RECURRENCE-ID;TZID=Europe/Stockholm:20261123T090000"
                           "DTSTART;TZID=Europe/Stockholm:20261106T090000"
                              "DURATION:PT15M"
                              "SUMMARY:Stand-up, early"
                              "END:VEVENT"
                           "BEGIN:VEVENT"
                              "UID:away"
                              "SUMMARY:Away"
                              "DTSTART;VALUE=DATE:20261105"
                              "DTEND;VALUE=DATE:20261108"
                              "END:VEVENT"
                           "BEGIN:VEVENT"
                              "UID:call"
                              "SUMMARY:Call"
                              "DTSTART:20261103T150000Z"
                              "DURATION:PT1H"
                              "END:VEVENT"
                           "BEGIN:VEVENT" "UID:floating" "SUMMARY:Lunch" "DTSTART:20261103T120000" "END:VEVENT"
                           "BEGIN:VTODO" "UID:task" "SUMMARY:Report" "DUE;VALUE=DATE:20261106" "END:VTODO"
                           "BEGIN:VEVENT" "UID:later" "SUMMARY:Later" "DTSTART:20261201T090000Z" "END:VEVENT"
                           "END:VCALENDAR"))
         (calendar (first (caldav::icalendar-read text)))
         (stockholm (tuatara.dates:time-zone-named "Europe/Stockholm"))
         (from (tuatara.dates:zone-universal-time stockholm (* 86400 (tuatara.dates:day-number 2026 11 2))))
         (to (tuatara.dates:zone-universal-time stockholm (* 86400 (tuatara.dates:day-number 2026 11 16))))
         (found (caldav::icalendar-occurrences calendar from to :zone stockholm)))
    (flet ((shown (o)
             (let ((summary (caldav::ical-value-of (caldav::ical-occurrence-component o) "SUMMARY")))
               (if (caldav::ical-occurrence-whole-day o)
                   (list summary (cs-ical-written (* 86400 (caldav::ical-occurrence-start o)))
                         (cs-ical-written (* 86400 (caldav::ical-occurrence-end o))))
                   (list summary
                         (cs-ical-written (tuatara.dates:zone-local-time stockholm (caldav::ical-occurrence-start o)))
                         (cs-ical-written (tuatara.dates:zone-local-time stockholm (caldav::ical-occurrence-end o))))))))
      ;; the Monday of 16 November begins as the times asked for end: not in them
      (is equal '(("Lunch" "20261103T120000" "20261103T120000")
                  ("Call" "20261103T160000" "20261103T170000")
                  ("Stand-up" "20261104T130000" "20261104T131500")
                  ("Away" "20261105T000000" "20261108T000000")
                  ("Report" "20261106T000000" "20261107T000000")
                  ("Stand-up, early" "20261106T090000" "20261106T091500")
                  ("Stand-up, moved" "20261110T100000" "20261110T103000"))
          (mapcar #'shown found)))
    (is string= "20261109T090000"
        (caldav::ical-time-text
         (caldav::ical-occurrence-recurrence-id
          (find "Stand-up, moved"
                found
                :key (lambda (o) (caldav::ical-value-of (caldav::ical-occurrence-component o) "SUMMARY"))
                :test #'string=))))
    ;; an event that does not recur has no recurrence id
    (false (caldav::ical-occurrence-recurrence-id
            (find "Call" found :key (lambda (o) (caldav::ical-value-of (caldav::ical-occurrence-component o) "SUMMARY"))
                  :test #'string=)))))

;;; Events and entries

(defun cs-calendar (&rest lines)
  "The VCALENDAR of LINES, the lines between its BEGIN and END."
  (first (caldav::icalendar-read
          (apply #'cs-ical-lines (append '("BEGIN:VCALENDAR" "VERSION:2.0") lines '("END:VCALENDAR"))))))

(defun cs-now ()
  "The time the tests of entries take as now: 2026-10-28 12:00 UTC."
  (+ (* 86400 (tuatara:day-number 2026 10 28)) (* 12 3600)))

(defun cs-zone ()
  "The clock the tests of entries are on."
  (tuatara:time-zone-named "Europe/Stockholm"))

(defun cs-entries (calendar &rest arguments)
  "CALENDAR's entries as the package writes them, and as the agenda reads them back: two values."
  (let ((text (apply #'caldav::calendar-entries calendar :zone (cs-zone) :now (cs-now) arguments)))
    (values text (tuatara:org-agenda-file-entries "/x/agenda_caldav.org" (format nil "* Calendar~%~a" text)))))

(defun cs-titled (title entries)
  "The entry of ENTRIES whose title is TITLE."
  (find title entries :key (lambda (entry) (tuatara:agenda-entry-get entry :title)) :test #'string=))

(defun cs-sent (entry &rest arguments)
  "What ENTRY says as events, on the tests' clock and at their now."
  (apply #'caldav::entry-components entry :zone (cs-zone) :now (cs-now) arguments))

(defparameter *cs-description*
  (format nil
          "Agenda:~%* not a heading~%#+end_example~%- State \"CANCELLED\" for [2026-11-10 Tue 09:00]~%- [ ] not a task~%Bring <2026-11-04 Wed> and <%%(diary-float t 1 1)>~%CLOCK: [2026-11-03 Tue 09:00]")
  "A description holding what Org would read as markup: a heading, a block's
end, a note, a checkbox, timestamps and a clock.")

(define-test (caldav events-as-entries)
  (let ((calendar (cs-calendar "BEGIN:VEVENT" "UID:meet@example.org" "SUMMARY:Harbour board"
                               "LOCATION:Wharf office\\, Nelson" "CATEGORIES:Work,Public Holiday"
                               "DTSTART;TZID=Europe/Stockholm:20261103T090000"
                               "DTEND;TZID=Europe/Stockholm:20261103T100000"
                               "END:VEVENT"
                               ;; in UTC, shown on the system's clock
                               "BEGIN:VEVENT"
                               "UID:utc@example.org"
                               "SUMMARY:Call"
                               "DTSTART:20261103T130000Z"
                               "END:VEVENT"
                               ;; whole days, the end the day after the last
                               "BEGIN:VEVENT" "UID:days@example.org" "SUMMARY:Christmas" "DTSTART;VALUE=DATE:20261224"
                               "DTEND;VALUE=DATE:20261226" "STATUS:CANCELLED" "END:VEVENT"
                               "BEGIN:VTODO"
                               "UID:task@example.org"
                               "SUMMARY:Pay the rates"
                               "DUE;VALUE=DATE:20261120"
                               "END:VTODO")))
    (is string=
        (format nil
                "** Harbour board :Work:Public_Holiday:~%:PROPERTIES:~%:UID: meet@example.org~%:LOCATION: Wharf office, Nelson~%:END:~%<2026-11-03 Tue 09:00-10:00>~%~
                             ** Call~%:PROPERTIES:~%:UID: utc@example.org~%:END:~%<2026-11-03 Tue 14:00>~%~
                             ** Christmas :cancelled:~%:PROPERTIES:~%:UID: days@example.org~%:END:~%<2026-12-24 Thu>--<2026-12-25 Fri>~%~
                             ** TODO Pay the rates~%DEADLINE: <2026-11-20 Fri>~%:PROPERTIES:~%:UID: task@example.org~%:END:~%")
        (values (cs-entries calendar)))))

(define-test (caldav repeats-as-entries)
  (let ((calendar (cs-calendar
                   ;; weekly, one time left out and one moved: Org's repeater and two notes
                   "BEGIN:VEVENT" "UID:weekly@example.org" "SUMMARY:Stand-up"
                   "DTSTART;TZID=Europe/Stockholm:20261103T090000" "DTEND;TZID=Europe/Stockholm:20261103T093000"
                   "RRULE:FREQ=WEEKLY" "EXDATE;TZID=Europe/Stockholm:20261110T090000" "END:VEVENT"
                   "BEGIN:VEVENT" "UID:weekly@example.org" "RECURRENCE-ID;TZID=Europe/Stockholm:20261117T090000"
                   "SUMMARY:Stand-up"
                   "DTSTART;TZID=Europe/Stockholm:20261118T140000"
                   "DTEND;TZID=Europe/Stockholm:20261118T143000"
                   "END:VEVENT"
                   ;; the second Tuesday three times: a date by rule from its first day to its last
                   "BEGIN:VEVENT" "UID:board@example.org" "SUMMARY:Board"
                   "DTSTART;TZID=Europe/Stockholm:20261110T180000" "DTEND;TZID=Europe/Stockholm:20261110T200000"
                   "RRULE:FREQ=MONTHLY;BYDAY=2TU;COUNT=3" "END:VEVENT"
                   ;; weekdays with no end: a date by rule from its first day on
                   "BEGIN:VEVENT" "UID:walk@example.org" "SUMMARY:Walk"
                   "DTSTART;VALUE=DATE:20261102" "RRULE:FREQ=WEEKLY;BYDAY=MO,WE,FR" "END:VEVENT"
                   ;; every other week: Org's repeater; three times only: a cycle of days to its last
                   "BEGIN:VEVENT" "UID:bins@example.org" "SUMMARY:Bins"
                   "DTSTART;VALUE=DATE:20261104" "RRULE:FREQ=WEEKLY;INTERVAL=2" "END:VEVENT"
                   "BEGIN:VEVENT" "UID:glass@example.org" "SUMMARY:Glass"
                   "DTSTART;VALUE=DATE:20261104" "RRULE:FREQ=WEEKLY;INTERVAL=2;COUNT=3" "END:VEVENT"
                   ;; every other week on two days: a cycle for each
                   "BEGIN:VEVENT" "UID:choir@example.org" "SUMMARY:Choir"
                   "DTSTART;TZID=Europe/Stockholm:20261103T190000"
                   "RRULE:FREQ=WEEKLY;INTERVAL=2;BYDAY=TU,TH"
                   "END:VEVENT"
                   ;; the last weekday of the month: no Org words for it, so its times written out
                   "BEGIN:VEVENT" "UID:pay@example.org" "SUMMARY:Payday"
                   "DTSTART;VALUE=DATE:20261030" "RRULE:FREQ=MONTHLY;BYDAY=MO,TU,WE,TH,FR;BYSETPOS=-1" "END:VEVENT")))
    (multiple-value-bind (text entries)
        (cs-entries calendar :to (+ (cs-now) (* 86400 70)))
      (is string= (format nil "** Stand-up~%:PROPERTIES:~%:UID: weekly@example.org~%:END:~%:LOGBOOK:~%~
                               - State \"CANCELLED\"  for [2026-11-10 Tue 09:00] [2026-10-28 Wed 13:00]~%~
                               - State \"MOVED\"      for [2026-11-17 Tue 09:00] to [2026-11-18 Wed 14:00] [2026-10-28 Wed 13:00]~%~
                               :END:~%<2026-11-03 Tue 09:00-09:30 +1w>~%~
                               ** Board~%:PROPERTIES:~%:UID: board@example.org~%:END:~%~
                               <%%(and (diary-block 11 10 2026 1 12 2027) (diary-float t 2 2)) 18:00-20:00>~%~
                               ** Walk~%:PROPERTIES:~%:UID: walk@example.org~%:END:~%~
                               <%%(and (diary-block 11 2 2026 1 1 2126) (memq (calendar-day-of-week date) '(1 3 5)))>~%~
                               ** Bins~%:PROPERTIES:~%:UID: bins@example.org~%:END:~%~
                               <2026-11-04 Wed +2w>~%~
                               ** Glass~%:PROPERTIES:~%:UID: glass@example.org~%:END:~%~
                               <%%(and (diary-block 11 4 2026 12 2 2026) (diary-cyclic 14 11 4 2026))>~%~
                               ** Choir~%:PROPERTIES:~%:UID: choir@example.org~%:END:~%~
                               <%%(or (diary-cyclic 14 11 3 2026) (diary-cyclic 14 11 5 2026)) 19:00>~%~
                               ** Payday~%:PROPERTIES:~%:UID: pay@example.org~%:RRULE: FREQ=MONTHLY;BYDAY=MO,TU,WE,TH,FR;BYSETPOS=-1~%:WRITTEN-UNTIL: [2027-01-05 Tue]~%:END:~%~
                               <2026-10-30 Fri>~%<2026-11-30 Mon>~%<2026-12-31 Thu>~%")
          text)
      ;; as the agenda reads them: the times cancelled and moved, and each rule the days the calendar says
      (let ((weekly (cs-titled "Stand-up" entries)))
        (multiple-value-bind (cancelled moved)
            (tuatara:org-occurrence-notes (tuatara:agenda-entry-get weekly :text)
                                          (tuatara:agenda-entry-get weekly :position)
                                          (tuatara:agenda-entry-get weekly :end))
          (is equal (list (cons (tuatara:day-number 2026 11 10) 900)) cancelled)
          (is equal
              (list (cons (cons (tuatara:day-number 2026 11 17) 900) (cons (tuatara:day-number 2026 11 18) 1400)))
              moved)))
      (flet ((days (title from count)
               (let ((rule (tuatara:org-read-rule (first (tuatara:agenda-entry-get (cs-titled title entries) :stamps)))))
                 (loop repeat count
                       for day = (tuatara:org-rule-next rule from) then (tuatara:org-rule-next rule (1+ day))
                       while day collect (multiple-value-list (tuatara:day-date day))))))
        (is equal '((2026 11 10) (2026 12 8) (2027 1 12)) (days "Board" (tuatara:day-number 2026 10 1) 5))
        (is equal '((2026 11 2) (2026 11 4) (2026 11 6) (2026 11 9)) (days "Walk" (tuatara:day-number 2026 10 1) 4))
        (is equal '((2026 11 4) (2026 11 18) (2026 12 2)) (days "Glass" (tuatara:day-number 2026 10 1) 5))
        (is equal '((2026 11 3) (2026 11 5) (2026 11 17) (2026 11 19)) (days "Choir" (tuatara:day-number 2026 10 1) 4))))))

(define-test (caldav untrusted-words-stay-words)
  (let ((calendar (cs-calendar "BEGIN:VEVENT" "UID:odd@example.org"
                               "SUMMARY:TODO [[file:/etc/passwd]] costs $5 \\\\input{x} <2026-11-05 Thu> :x:"
                               (format nil "DESCRIPTION:~a" (tuatara:content-text-escaped *cs-description*))
                               "LOCATION:Room <2026-11-06 Fri>"
                               "DTSTART;VALUE=DATE:20261103" "END:VEVENT")))
    (multiple-value-bind (text entries) (cs-entries calendar)
      (let ((entry (find "odd@example.org"
                         entries
                         :key (lambda (e) (cdr (assoc "UID" (tuatara:agenda-entry-get e :properties) :test #'string=)))
                         :test #'equal)))
        (true entry "the heading is one: ~a" text)
        ;; nothing in it the agenda reads but its own day: no keyword, tags, other times, notes, clocks or tasks
        (is = 2 (length entries))
        (false (tuatara:agenda-entry-get entry :todo))
        (is equal '() (tuatara:agenda-entry-get entry :local-tags))
        (is equal '("<2026-11-03 Tue>") (tuatara:agenda-entry-get entry :stamps))
        (false (tuatara:agenda-entry-get entry :logs))
        (is equal
            '(nil nil)
            (multiple-value-list (tuatara:org-occurrence-notes (tuatara:agenda-entry-get entry :text)
                                                               (tuatara:agenda-entry-get entry :position)
                                                               (tuatara:agenda-entry-get entry :end))))
        (false (search "[[" (tuatara:agenda-entry-get entry :title)))
        ;; and each read back as the calendar said it
        (let ((event (first (cs-sent entry))))
          (is string= "TODO [[file:/etc/passwd]] costs $5 \\input{x} <2026-11-05 Thu> :x:"
              (caldav::ical-text (caldav::ical-value-of event "SUMMARY")))
          (is string= *cs-description* (caldav::ical-text (caldav::ical-value-of event "DESCRIPTION")))
          (is string= "Room <2026-11-06 Fri>" (caldav::ical-text (caldav::ical-value-of event "LOCATION"))))))))

(define-test (caldav zero-width-spaces-of-the-calendar-kept)
  ;; the calendar's own zero-width spaces, the character marks are made of, read back as it wrote them: at the
  ;; ends of a title, after a < before a digit, after a backslash, an @ or a [, two together
  (let* ((z (code-char #x200B))
         (summary (format nil "~cTODO <~c2026 \\~cx @~cy [~c[ a~c~cb :x:~c" z z z z z z z z))
         (location (format nil "Hall <~c2026-11-06 Fri>~c" z z))
         (description (format nil "~cA <~c1 and~%-~c State x~c" z z z z))
         (calendar (cs-calendar "BEGIN:VEVENT" "UID:zw@example.org"
                                (format nil "SUMMARY:~a" (tuatara:content-text-escaped summary))
                                (format nil "LOCATION:~a" (tuatara:content-text-escaped location))
                                (format nil "DESCRIPTION:~a" (tuatara:content-text-escaped description))
                                "DTSTART;VALUE=DATE:20261103" "END:VEVENT"))
         (event (first (cs-sent (second (nth-value 1 (cs-entries calendar)))))))
    (is string= summary (caldav::ical-text (caldav::ical-value-of event "SUMMARY")))
    (is string= location (caldav::ical-text (caldav::ical-value-of event "LOCATION")))
    (is string= description (caldav::ical-text (caldav::ical-value-of event "DESCRIPTION")))))

(defun cs-entry (text)
  "The agenda entry of TEXT, one entry, as the agenda reads it."
  (first (tuatara:org-agenda-file-entries "/x/agenda_caldav.org" text)))

(defun cs-property-line (component name)
  "COMPONENT's property NAME as one line, or NIL."
  (let ((p (caldav::ical-property-of component name)))
    (and p (caldav::property-line p))))

(define-test (caldav entries-as-events)
  ;; written in Org: times on the system's clock, a repeater, tags, a place and a description
  (let* ((entry (cs-entry (format nil
                                  "* Dentist :health:~%:PROPERTIES:~%:LOCATION: Nelson~%:END:~%<2026-11-05 Thu 14:00-15:00 +2w>~%~a"
                                  (caldav::description-block "Bring the card"))))
         (events (cs-sent entry))
         (event (first events)))
    (is = 1 (length events))
    (is string= "VEVENT" (caldav::ical-component-name event))
    (true (cl-ppcre:scan "@tuatara$" (caldav::ical-value-of event "UID")))
    (is string= "SUMMARY:Dentist" (cs-property-line event "SUMMARY"))
    (is string= "DTSTART;TZID=Europe/Stockholm:20261105T140000" (cs-property-line event "DTSTART"))
    (is string= "DTEND;TZID=Europe/Stockholm:20261105T150000" (cs-property-line event "DTEND"))
    (is string= "RRULE:FREQ=WEEKLY;INTERVAL=2" (cs-property-line event "RRULE"))
    (is string= "LOCATION:Nelson" (cs-property-line event "LOCATION"))
    (is string= "CATEGORIES:health" (cs-property-line event "CATEGORIES"))
    (is string= "DESCRIPTION:Bring the card" (cs-property-line event "DESCRIPTION"))
    (is string= "DTSTAMP:20261028T120000Z" (cs-property-line event "DTSTAMP")))
  ;; a form's fields left blank, as the capture template in the README leaves them: none sent
  (let ((event (first (cs-sent (cs-entry (format nil
                                                 "* Swim~%:PROPERTIES:~%:LOCATION:~%:END:~%<2026-11-05 Thu 07:00-08:00>~%#+name: description~%#+begin_example~%~%#+end_example~%"))))))
    (is string= "SUMMARY:Swim" (cs-property-line event "SUMMARY"))
    (false (cs-property-line event "LOCATION"))
    (false (cs-property-line event "DESCRIPTION")))
  ;; a task with a deadline alone, done
  (let ((task (first (cs-sent (cs-entry (format nil
                                                "* DONE Pay the rates~%CLOSED: [2026-11-19 Thu 10:00] DEADLINE: <2026-11-20 Fri>~%:PROPERTIES:~%:UID: task@example.org~%:END:~%"))))))
    (is string= "VTODO" (caldav::ical-component-name task))
    (is string= "DUE;VALUE=DATE:20261120" (cs-property-line task "DUE"))
    (is string= "STATUS:COMPLETED" (cs-property-line task "STATUS"))
    (is string= "COMPLETED:20261119T090000Z" (cs-property-line task "COMPLETED")))
  ;; a time cancelled and one moved: left out, and a change of that one time
  (let* ((events (cs-sent (cs-entry (format nil
                                            "* Stand-up :cancelled:~%:PROPERTIES:~%:UID: weekly@example.org~%:END:~%:LOGBOOK:~%~a~%~a~%:END:~%<2026-11-03 Tue 09:00-09:30 +1w>~%"
                                            (tuatara:org-occurrence-note :cancelled (cons (tuatara:day-number 2026 11 10) 900)
                                                                         nil
                                                                         (cs-now))
                                            (tuatara:org-occurrence-note :moved (cons (tuatara:day-number 2026 11 17) 900)
                                                                         (cons (tuatara:day-number 2026 11 18) 1400)
                                                                         (cs-now))))))
         (master (first events)) (change (second events)))
    (is = 2 (length events))
    (is string= "STATUS:CANCELLED" (cs-property-line master "STATUS"))
    (is string= "EXDATE;TZID=Europe/Stockholm:20261110T090000" (cs-property-line master "EXDATE"))
    (is string= "RECURRENCE-ID;TZID=Europe/Stockholm:20261117T090000" (cs-property-line change "RECURRENCE-ID"))
    (is string= "DTSTART;TZID=Europe/Stockholm:20261118T140000" (cs-property-line change "DTSTART"))
    (is string= "DTEND;TZID=Europe/Stockholm:20261118T143000" (cs-property-line change "DTEND"))
    (is string= "UID:weekly@example.org" (cs-property-line change "UID")))
  ;; a date by rule of no first day: from the first day it takes from today
  (let ((event (first (cs-sent (cs-entry (format nil "* Club~%<%%(diary-float t 1 1) 19:00>~%"))))))
    (is string= "DTSTART;TZID=Europe/Stockholm:20261102T190000" (cs-property-line event "DTSTART"))
    (is string= "RRULE:FREQ=MONTHLY;BYDAY=1MO" (cs-property-line event "RRULE")))
  ;; dates by rule as the repeat menu of the date prompt writes them
  (flet ((rule-of (stamp)
           (let ((event (first (cs-sent (cs-entry (format nil "* Rule~%~a~%" stamp))))))
             (list (cs-property-line event "DTSTART") (cs-property-line event "RRULE")))))
    (is equal
        '("DTSTART;TZID=Europe/Stockholm:20261103T100000"
          "RRULE:FREQ=MONTHLY;INTERVAL=2;UNTIL=20261231T090000Z;BYDAY=1TU")
        (rule-of "<%%(and (diary-block 11 3 2026 12 31 2026) (diary-float '(1 3 5 7 9 11) 2 1)) 10:00>"))
    (is equal '("DTSTART;TZID=Europe/Stockholm:20261103T090000" "RRULE:FREQ=WEEKLY;INTERVAL=2;BYDAY=TU,TH")
        (rule-of "<%%(or (diary-cyclic 14 11 3 2026) (diary-cyclic 14 11 5 2026)) 09:00>"))
    (is equal '("DTSTART;VALUE=DATE:20261102" "RRULE:FREQ=DAILY;INTERVAL=2;BYDAY=MO,TU,WE,TH,FR")
        (rule-of "<%%(and (diary-block 11 2 2026 1 1 2126) (diary-cyclic 2 11 2 2026) (memq (calendar-day-of-week date) '(1 2 3 4 5)))>")))
  ;; two ranges of days: one event, the second range an added date; a range of days and a time besides: none
  (let ((events (cs-sent (cs-entry (format nil "* Trip~%:PROPERTIES:~%:UID: trip@example.org~%:END:~%~
                                                <2026-12-01 Tue>--<2026-12-03 Thu>~%~
                                                <2026-12-10 Thu>--<2026-12-12 Sat>~%")))))
    (is = 1 (length events))
    (is equal '("DTSTART;VALUE=DATE:20261201" "DTEND;VALUE=DATE:20261204" "RDATE;VALUE=DATE:20261210")
        (mapcar (lambda (name) (cs-property-line (first events) name)) '("DTSTART" "DTEND" "RDATE"))))
  (true (handler-case (cs-sent (cs-entry (format nil "* Trip~%<2026-12-01 Tue>--<2026-12-03 Thu>~%~
                                                      <2026-12-10 Thu 08:00>~%")))
          (caldav::entry-error () t))))

(define-test (caldav overnight-times-as-events)
  ;; a time range that ends before it starts ends on the next day: written by timestamp, by its other times
  ;; and by rule alike
  (let ((event (first (cs-sent (cs-entry (format nil "* Night shift~%<2026-11-05 Thu 22:00-06:00>~%~
                                                      <2026-11-12 Thu 22:00-06:00>~%<2026-11-19 Thu 21:00-07:00>~%"))))))
    (is equal '("DTSTART;TZID=Europe/Stockholm:20261105T220000" "DTEND;TZID=Europe/Stockholm:20261106T060000")
        (list (cs-property-line event "DTSTART") (cs-property-line event "DTEND")))
    (is equal '("RDATE;TZID=Europe/Stockholm:20261112T220000"
                "RDATE;VALUE=PERIOD;TZID=Europe/Stockholm:20261119T210000/20261120T070000")
        (mapcar #'caldav::property-line (caldav::ical-properties-of event "RDATE"))))
  (let ((event (first (cs-sent (cs-entry (format nil "* Night shift~%~
                                                      <%%(and (diary-block 11 10 2026 1 12 2027) (diary-float t 2 2)) 22:00-06:00>~%"))))))
    (is equal '("DTSTART;TZID=Europe/Stockholm:20261110T220000" "DTEND;TZID=Europe/Stockholm:20261111T060000")
        (list (cs-property-line event "DTSTART") (cs-property-line event "DTEND")))))

(define-test (caldav entries-keep-what-calendars-said)
  ;; read from the calendar and sent back unchanged: its times as the calendar wrote them, its other properties kept
  (let* ((calendar (cs-calendar "BEGIN:VEVENT" "UID:weekly@example.org" "SUMMARY:Stand-up" "CATEGORIES:Public Holiday"
                                "DTSTART;TZID=Europe/Stockholm:20261103T090000" "DURATION:PT30M"
                                "RRULE:FREQ=WEEKLY;BYDAY=TU" "EXDATE;TZID=Europe/Stockholm:20261110T090000"
                                "SEQUENCE:4" "X-CLIENT-THING:kept" "END:VEVENT"
                                "BEGIN:VEVENT" "UID:pay@example.org" "SUMMARY:Payday" "DTSTART;VALUE=DATE:20261030"
                                "RRULE:FREQ=MONTHLY;BYDAY=MO,TU,WE,TH,FR;BYSETPOS=-1" "END:VEVENT"))
         (entries (nth-value 1 (cs-entries calendar)))
         (weekly (first (cs-sent (cs-titled "Stand-up" entries) :agreed calendar)))
         (pay (first (cs-sent (cs-titled "Payday" entries) :agreed calendar))))
    (is equal '("DTSTART;TZID=Europe/Stockholm:20261103T090000" "DURATION:PT30M" "RRULE:FREQ=WEEKLY;BYDAY=TU"
                "EXDATE;TZID=Europe/Stockholm:20261110T090000"
                "SEQUENCE:4"
                "X-CLIENT-THING:kept"
                "CATEGORIES:Public Holiday")
        (mapcar (lambda (name) (cs-property-line weekly name))
                '("DTSTART" "DURATION" "RRULE" "EXDATE" "SEQUENCE" "X-CLIENT-THING" "CATEGORIES")))
    (false (cs-property-line weekly "DTEND"))
    ;; times written out: the calendar's stand
    (is equal '("DTSTART;VALUE=DATE:20261030" "RRULE:FREQ=MONTHLY;BYDAY=MO,TU,WE,TH,FR;BYSETPOS=-1")
        (list (cs-property-line pay "DTSTART") (cs-property-line pay "RRULE"))))
  ;; its time changed in Org: the entry's time, and the next SEQUENCE
  (let* ((calendar (cs-calendar "BEGIN:VEVENT" "UID:one@example.org" "SUMMARY:Lunch" "SEQUENCE:2"
                                "DTSTART;TZID=Europe/Stockholm:20261103T120000"
                                "DTEND;TZID=Europe/Stockholm:20261103T130000"
                                "END:VEVENT"))
         (event (first (cs-sent (cs-entry (format nil
                                                  "* Lunch~%:PROPERTIES:~%:UID: one@example.org~%:END:~%<2026-11-04 Wed 12:30-13:30>~%"))
                                :agreed calendar))))
    (is string= "DTSTART;TZID=Europe/Stockholm:20261104T123000" (cs-property-line event "DTSTART"))
    (is string= "SEQUENCE:3" (cs-property-line event "SEQUENCE")))
  ;; lines of its own after its RRULE, read and sent back unchanged: each line once, and the
  ;; same event as the calendar has, so that nothing is sent
  (let* ((calendar (cs-calendar "BEGIN:VEVENT" "UID:birthday@example.org" "DTSTART;VALUE=DATE:20260702"
                                "DTEND;VALUE=DATE:20260703" "CREATED:20260615T125119Z" "RRULE:FREQ=YEARLY"
                                "SEQUENCE:1" "SUMMARY:Birthday" "TRANSP:TRANSPARENT" "X-MOZ-GENERATION:1" "END:VEVENT"))
         (entry (cs-titled "Birthday" (nth-value 1 (cs-entries calendar))))
         (sent (cs-sent entry :agreed calendar))
         (names (mapcar #'caldav::ical-property-name (caldav::ical-component-properties (first sent)))))
    (is equal (remove-duplicates names :test #'string-equal :from-end t) names)
    (true (caldav::same-events-p sent (caldav::calendar-events calendar)))))

;;; Syncing with a server: a CalDAV server of the tests' own, in memory

(defstruct (cs-server (:constructor make-cs-server ()))
  "A CalDAV server in memory: EVENTS by path, each (ETAG . TEXT); CHANGES,
each (TOKEN PATH), the newest first; TOKEN, the count of them; REQUESTS, each
\(METHOD PATH), the newest first; with EMPTY-TOKENS, a sync answered with
every event and an empty token, as etesync-dav answers."
  (events (make-hash-table :test 'equal)) (changes '()) (token 0) (requests '()) (refuse-puts nil) (empty-tokens nil))

(defun cs-server-put (server path text)
  "Keep TEXT at PATH on SERVER, as a client's PUT would; its new ETAG."
  (let ((etag (format nil "\"~d\"" (incf (cs-server-token server)))))
    (setf (gethash path (cs-server-events server)) (cons etag text))
    (push (list (cs-server-token server) path) (cs-server-changes server))
    etag))

(defun cs-server-delete (server path)
  "Delete the event at PATH on SERVER."
  (remhash path (cs-server-events server))
  (push (list (incf (cs-server-token server)) path) (cs-server-changes server)))

(defun cs-multistatus (&rest responses)
  "A multistatus answer of RESPONSES, each the XML inside a response."
  (format nil
          "<?xml version=\"1.0\"?><d:multistatus xmlns:d=\"DAV:\" xmlns:c=\"urn:ietf:params:xml:ns:caldav\">~{<d:response>~a</d:response>~}</d:multistatus>"
          responses))

(defun cs-ok (href props)
  "A response for HREF of PROPS, found."
  (format nil
          "<d:href>~a</d:href><d:propstat><d:prop>~a</d:prop><d:status>HTTP/1.1 200 OK</d:status></d:propstat>"
          href
          props))

(defun cs-transport (server)
  "A transport (CALENDAR-SYNC::*TRANSPORT*) answering as SERVER does, for the
user kiwi with the password p\"w: one calendar, /kiwi/home/."
  (lambda (method url &key headers body user password)
    (let ((path (caldav::url-path url))
          (header (lambda (name) (cdr (assoc name headers :test #'string-equal)))))
      (push (list method path) (cs-server-requests server))
      (cond
        ((not (and (equal user "kiwi") (equal password "p\"w"))) (values 401 '() ""))
        ((string= method "PROPFIND")
         (values 207 '()
                 (cond ((search "current-user-principal" body)
                        (cs-multistatus (cs-ok path
                                               "<d:current-user-principal><d:href>/kiwi/</d:href></d:current-user-principal>")))
                       ((search "calendar-home-set" body)
                        (cs-multistatus (cs-ok path
                                               "<c:calendar-home-set><d:href>/kiwi/</d:href></c:calendar-home-set>")))
                       ((search "resourcetype/><d:displayname" body)
                        (cs-multistatus (cs-ok "/kiwi/" "<d:resourcetype><d:collection/></d:resourcetype>")
                                        (cs-ok "/kiwi/home/"
                                               "<d:resourcetype><d:collection/><c:calendar/></d:resourcetype><d:displayname>Home &amp; garden</d:displayname><c:supported-calendar-component-set><c:comp name=\"VEVENT\"/></c:supported-calendar-component-set>")))
                       (t (apply #'cs-multistatus
                                 (cs-ok path "<d:resourcetype><d:collection/></d:resourcetype>")
                                 (loop for p being the hash-keys of (cs-server-events server) using (hash-value v)
                                                        collect (cs-ok p
                                                                       (format nil "<d:getetag>~a</d:getetag>" (car v)))))))))
        ((and (string= method "REPORT") (search "sync-collection" body))
         (let* ((since (let ((m (nth-value 1 (cl-ppcre:scan-to-strings "token/(\\d+)<" body))))
                         (if m (parse-integer (aref m 0)) 0)))
                (paths (if (cs-server-empty-tokens server)
                           (loop for p being the hash-keys of (cs-server-events server) collect p)
                           (remove-duplicates (loop for (n p) in (cs-server-changes server) when (> n since) collect p)
                                              :test #'string=))))
           (values 207 '()
                   (format nil
                           "<?xml version=\"1.0\"?><d:multistatus xmlns:d=\"DAV:\">~{<d:response>~a</d:response>~}<d:sync-token>~@[token/~d~]</d:sync-token></d:multistatus>"
                           (loop for p in paths
                                 for v = (gethash p (cs-server-events server))
                                 collect (if v
                                             (cs-ok p (format nil "<d:getetag>~a</d:getetag>" (car v)))
                                             (format nil
                                                     "<d:href>~a</d:href><d:status>HTTP/1.1 404 Not Found</d:status>"
                                                     p)))
                           (and (not (cs-server-empty-tokens server)) (cs-server-token server))))))
        ((string= method "REPORT")
         (values 207 '()
                 (apply #'cs-multistatus
                        (loop for p in (let ((paths '()))
                                         (cl-ppcre:do-register-groups (p)
                                                                      ("<d:href>([^<]*)</d:href>" body)
                                                                      (push p paths))
                                         (nreverse paths))
                              for v = (gethash p (cs-server-events server))
                              when v
                                collect (cs-ok p
                                               (format nil
                                                       "<d:getetag>~a</d:getetag><c:calendar-data>~a</c:calendar-data>"
                                                       (car v)
                                                       (tuatara:xml-escape (cdr v))))))))
        ((string= method "PUT")
         (let ((was (gethash path (cs-server-events server))))
           (cond ((cs-server-refuse-puts server) (values 403 '() ""))
                 ((and (funcall header "If-Match") (not (and was (string= (car was) (funcall header "If-Match")))))
                  (values 412 '() ""))
                 ((and (funcall header "If-None-Match") was) (values 412 '() ""))
                 (t (values 201 (list (cons "etag" (cs-server-put server path body))) "")))))
        ((string= method "DELETE")
         (let ((was (gethash path (cs-server-events server))))
           (cond ((null was) (values 404 '() ""))
                 ((and (funcall header "If-Match") (string/= (car was) (funcall header "If-Match")))
                  (values 412 '() ""))
                 (t (cs-server-delete server path) (values 204 '() "")))))
        ((string= method "GET")
         (let ((v (gethash path (cs-server-events server)))) (if v (values 200 '() (cdr v)) (values 404 '() ""))))
        (t (values 405 '() ""))))))

(defun cs-event-text (&rest lines)
  "A calendar file of one event of LINES."
  (apply #'cs-ical-lines
         (append '("BEGIN:VCALENDAR" "VERSION:2.0" "BEGIN:VEVENT") lines '("END:VEVENT" "END:VCALENDAR"))))

(defmacro with-cs-state (() &body body)
  "Run BODY with the state and cache directories in a directory of its own, deleted after."
  `(let ((home (merge-pathnames (format nil "tuatara-cs-~d/" (sb-posix:getpid)) (uiop:temporary-directory)))
         (state (uiop:getenv "XDG_STATE_HOME")) (cache (uiop:getenv "XDG_CACHE_HOME")))
     (unwind-protect
          (progn (sb-posix:setenv "XDG_STATE_HOME" (namestring (merge-pathnames "state/" home)) 1)
                 (sb-posix:setenv "XDG_CACHE_HOME" (namestring (merge-pathnames "cache/" home)) 1)
                 ,@body)
       (if state (sb-posix:setenv "XDG_STATE_HOME" state 1) (sb-posix:unsetenv "XDG_STATE_HOME"))
       (if cache (sb-posix:setenv "XDG_CACHE_HOME" cache 1) (sb-posix:unsetenv "XDG_CACHE_HOME"))
       (uiop:delete-directory-tree home :validate t :if-does-not-exist :ignore))))

(defun cs-taken-in (text passes)
  "TEXT, the calendars' file, with what PASSES fetched written in, then what each calendar agrees with its server
kept, as a sync takes in its work."
  (prog1 (caldav::merged-text text passes) (mapc #'caldav::keep-calendar-state passes)))

(defun cs-sync (server text)
  "TEXT, the calendars' file, synced with SERVER, as the command syncs it: its new text."
  (let* ((caldav::*transport* (cs-transport server))
         (account '(:name "Home" :url "https://cal.example.org/" :user "kiwi" :password "p\"w"))
         (sections (caldav::calendar-sections text (caldav::file-entries text)))
         (passes (loop for c in (caldav::account-calendars account)
                       collect (caldav::sync-calendar account c (caldav::section-of sections (getf c :url))
                                                             :zone (cs-zone) :now (cs-now)))))
    (cs-taken-in text passes)))

(defun cs-puts (server)
  "How many events SERVER was sent, and forget them."
  (prog1 (count "PUT" (cs-server-requests server) :key #'first :test #'string=)
    (setf (cs-server-requests server) '())))

(define-test (caldav addresses-and-requests)
  ;; https anywhere, http to this machine alone
  (true (caldav::url-allowed-p "https://cal.example.org/dav/"))
  (true (caldav::url-allowed-p "http://localhost:37358/"))
  (true (caldav::url-allowed-p "http://127.0.0.1:5232/kiwi/"))
  (true (caldav::url-allowed-p "http://[::1]:5232/"))
  (false (caldav::url-allowed-p "http://cal.example.org/"))
  (false (caldav::url-allowed-p "http://localhost.example.org/"))
  (false (caldav::url-allowed-p "file:///etc/passwd"))
  (is string= "https://h.example/a/b.ics" (caldav::url-joined "https://h.example/a/" "b.ics"))
  (is string= "https://h.example/x/" (caldav::url-joined "https://h.example/a/b" "/x/"))
  ;; the password goes to curl quoted, never on its command line
  (is string= (format nil "user = \"kiwi:p\\\"w\\\\\"~%") (caldav::curl-user-line "kiwi" "p\"w\\"))
  ;; the headers of the last answer, after a redirect's
  (is equal '(("etag" . "\"7\"") ("content-type" . "text/calendar"))
      (caldav::curl-headers (format nil
                                    "HTTP/1.1 301 Moved~c~%Location: /x~c~%~c~%HTTP/1.1 200 OK~c~%ETag: \"7\"~c~%Content-Type: text/calendar~c~%~c~%"
                                           #\Return #\Return #\Return #\Return #\Return #\Return #\Return)))
  ;; a redirect to an address that may not be reached is not followed
  (let ((caldav::*transport* (lambda (method url &rest r) (declare (ignore method r))
                                      (if (search "example.org" url)
                                          (values 301 '(("location" . "http://elsewhere.example/")) "")
                                          (values 200 '() "")))))
    (fail (caldav::request '() "GET" "https://cal.example.org/") 'caldav::caldav-error)
    ;; nor is an account's password sent to another host, whatever an answer names
    (fail (caldav::request '(:name "Home" :url "https://cal.example.org/" :user "kiwi" :password "x")
                           "GET"
                           "https://other.example.net/kiwi/")
          'caldav::caldav-error))
  ;; a server elsewhere cannot send a request on to this machine, nor from https to http; this machine to
  ;; itself, and one server to another by https, are followed
  (let* ((asked '())
         (caldav::*transport* (lambda (method url &rest r) (declare (ignore method r))
                                (push url asked)
                                (cond ((search "cal.example.org" url)
                                       (values 302 '(("location" . "http://localhost:8080/admin")) ""))
                                      ((search "moved.example.org" url)
                                       (values 302 '(("location" . "https://new.example.org/cal")) ""))
                                      ((search "localhost:5232" url)
                                       (values 302 '(("location" . "http://127.0.0.1:5233/cal")) ""))
                                      (t (values 200 '() ""))))))
    (fail (caldav::request '() "GET" "https://cal.example.org/") 'caldav::caldav-error)
    (false (member "http://localhost:8080/admin" asked :test #'string=))
    (is string= "https://new.example.org/cal" (nth-value 3 (caldav::request '() "GET" "https://moved.example.org/")))
    (is string= "http://127.0.0.1:5233/cal" (nth-value 3 (caldav::request '() "GET" "http://localhost:5232/")))
    (false (caldav::redirect-allowed-p "https://localhost/" "http://localhost/"))))

(define-test (caldav account-server-with-its-port-said-or-not)
  ;; a port said or left to the scheme is one server; another port, or another host, is not
  (let ((account '(:name "Home" :url "https://Cal.Example.org/dav/")))
    (true (caldav::on-account-server-p account "https://cal.example.org:443/dav/a.ics"))
    (true (caldav::on-account-server-p account "https://cal.example.org/x"))
    (false (caldav::on-account-server-p account "https://cal.example.org:8443/x"))
    (false (caldav::on-account-server-p account "https://cal.example.org.evil.example/x")))
  (let ((account '(:name "Here" :url "http://[::1]:80/")))
    (true (caldav::on-account-server-p account "http://[::1]/a"))
    (false (caldav::on-account-server-p account "http://[::1]:5232/a"))))

;; an address a server's answer names is held to the rule of a redirect from the account's own address
(define-test (caldav named-addresses-held-as-redirects)
  (let* ((asked '())
         (caldav::*transport* (lambda (method url &rest r) (declare (ignore method r))
                                (push url asked)
                                (values 200 '() "")))
         (open '(:name "Open" :url "https://cal.example.org/dav/"))
         (here '(:name "Here" :url "http://localhost:37358/")))
    ;; a server elsewhere names a service on this machine: never asked, with or without a user
    (fail (caldav::request open "GET" "http://127.0.0.1:8080/admin/x") 'caldav::caldav-error)
    (fail (caldav::request open "DELETE" "http://localhost:8080/admin/x") 'caldav::caldav-error)
    (fail (caldav::request open "PUT" "https://localhost/admin/x") 'caldav::caldav-error)
    (fail (caldav::request (list* :user "kiwi" open) "GET" "https://[::1]/x") 'caldav::caldav-error)
    ;; a bridge on this machine names a server elsewhere: not asked either
    (fail (caldav::request here "GET" "https://cal.example.org/x") 'caldav::caldav-error)
    (false asked)
    ;; the account's own server, another https server, and this machine from this machine are asked
    (caldav::request open "GET" "https://cal.example.org/dav/a.ics")
    (caldav::request open "GET" "https://other.example.net/a.ics")
    (caldav::request here "GET" "http://127.0.0.1:37358/a.ics")
    (is = 3 (length asked)))
  ;; an address on this machine in the list of events is not fetched
  (let* ((asked '())
         (caldav::*transport*
           (lambda (method url &key body &allow-other-keys)
             (push (list method url) asked)
             ;; a server that will not fetch several at once, so that each is asked for alone
             (if (and body (search "calendar-multiget" body))
                 (values 403 '() "")
                 (values 207 '()
                         (cs-multistatus (cs-ok "http://127.0.0.1:8080/admin/x" "<d:getetag>\"1\"</d:getetag>"))))))
         (account '(:name "Open" :url "https://cal.example.org/"))
         (calendar '(:url "https://cal.example.org/home/")))
    (let ((changed (caldav::calendar-etags account calendar)))
      (fail (caldav::fetch-events account calendar (mapcar #'car changed)) 'caldav::caldav-error))
    (false (find "http://127.0.0.1:8080/admin/x" asked :key #'second :test #'string=))))

(define-test (caldav calendars-synced-both-ways)
  (with-cs-state ()
    (let ((server (make-cs-server)))
      (cs-server-put server "/kiwi/home/dentist.ics"
                     (cs-event-text "UID:dentist@example.org" "SUMMARY:Dentist" "LOCATION:Nelson" "X-THEIRS:kept"
                                    "DTSTART;TZID=Europe/Stockholm:20261105T140000"
                                    "DTEND;TZID=Europe/Stockholm:20261105T150000"))
      (cs-server-put server
                     "/kiwi/home/board.ics"
                     (cs-event-text "UID:board@example.org" "SUMMARY:Board" "DTSTART;VALUE=DATE:20261120"))
      ;; a rule Org cannot say, all of its times before the days written out: an entry with none
      (cs-server-put server "/kiwi/home/ended.ics"
                     (cs-event-text "UID:ended@example.org" "SUMMARY:Upgrade" "DTSTART;VALUE=DATE:20250601"
                                    "RRULE:FREQ=MONTHLY;BYDAY=SU;BYSETPOS=1;UNTIL=20250705"))
      ;; fetched: a heading for the calendar, an entry each
      (let ((text (cs-sync server (format nil "#+title: Calendars~%"))))
        (is = 0 (cs-puts server))
        (true (search (format nil "* Home & garden~%:PROPERTIES:~%:CALENDAR: https://cal.example.org/kiwi/home/~%:END:~%") text))
        (true (search (format nil "** Dentist~%:PROPERTIES:~%:UID: dentist@example.org~%:LOCATION: Nelson~%:END:~%<2026-11-05 Thu 14:00-15:00>~%") text))
        ;; again: nothing sent, nothing changed; the entry with no times keeps the calendar's
        (is string= text (cs-sync server text))
        (is = 0 (cs-puts server))
        ;; changed here: the title, a line of your own, a new entry, and a heading of no time, which is not sent
        (let* ((edited (concatenate 'string (cl-ppcre:regex-replace "\\*\\* Dentist" text "** Dentist, the check-up")
                                    (format nil
                                            "Bring the card.~%** Lunch with Aroha~%<2026-11-06 Fri 12:00-13:00>~%** Some day~%")))
               (synced (cs-sync server edited))
               (dentist (cdr (gethash "/kiwi/home/dentist.ics" (cs-server-events server)))))
          (is = 2 (cs-puts server))
          (true (search "SUMMARY:Dentist\\, the check-up" dentist))
          (true (search "X-THEIRS:kept" dentist) "what the calendar keeps of its own is sent back")
          ;; the new entry is an event of the server's, its UID written into it
          (let ((uid (nth-value 1
                                (cl-ppcre:scan-to-strings "\\*\\* Lunch with Aroha\\n:PROPERTIES:\\n:UID: (\\S+@tuatara)\\n" synced))))
            (true uid "the new entry has its UID: ~a" synced)
            (true (find-if (lambda (v) (search (aref uid 0) (cdr v)))
                           (loop for v being the hash-values of (cs-server-events server) collect v))))
          (true (search "Bring the card." synced))
          ;; changed there: a time; deleted there: the board; changed on both sides: the dentist
          (cs-server-put server "/kiwi/home/dentist.ics"
                         (cs-event-text "UID:dentist@example.org" "SUMMARY:Dentist" "LOCATION:Nelson"
                                        "DTSTART;TZID=Europe/Stockholm:20261105T160000"
                                        "DTEND;TZID=Europe/Stockholm:20261105T170000"))
          (cs-server-delete server "/kiwi/home/board.ics")
          (let ((both (cs-sync server (cl-ppcre:regex-replace "the check-up" synced "the check-up, early"))))
            (is = 0 (cs-puts server) "a change made on both sides is not sent")
            ;; the server's stands, your lines in it kept, your copy beside it, tagged
            (true (search (format nil "** Dentist~%:PROPERTIES:~%:UID: dentist@example.org~%:LOCATION: Nelson~%:END:~%<2026-11-05 Thu 16:00-17:00>~%Bring the card.~%") both)
                  "the server's version: ~a" both)
            (true (search (format nil "** Dentist, the check-up, early :conflict:~%:PROPERTIES:~%:LOCATION: Nelson~%:END:~%<2026-11-05 Thu 14:00-15:00>~%Bring the card.~%") both)
                  "your copy, no UID: ~a" both)
            (false (search "** Board" both) "the board, deleted there and nothing of yours in it, is gone")
            ;; and once more: nothing sent, the copy and the removed entry left alone
            (is string= both (cs-sync server both))
            (is = 0 (cs-puts server))))))))

(define-test (caldav deleted-where-tokens-are-empty)
  ;; a server answering a sync with every event and an empty token: an event deleted there is seen gone
  (with-cs-state ()
    (let ((server (make-cs-server)))
      (setf (cs-server-empty-tokens server) t)
      (cs-server-put server
                     "/kiwi/home/walk.ics"
                     (cs-event-text "UID:walk@example.org" "SUMMARY:Walk" "DTSTART;VALUE=DATE:20261121"))
      (cs-server-put server
                     "/kiwi/home/swim.ics"
                     (cs-event-text "UID:swim@example.org" "SUMMARY:Swim" "DTSTART;VALUE=DATE:20261122"))
      (cs-server-put server
                     "/kiwi/home/run.ics"
                     (cs-event-text "UID:run@example.org" "SUMMARY:Run" "DTSTART;VALUE=DATE:20261123"))
      (let ((text (cl-ppcre:regex-replace "(<2026-11-23 Mon>\\n)" (cs-sync server (format nil "#+title: Calendars~%"))
                                          (format nil "\\1Bring water.~%"))))
        (true (search "** Walk" text))
        (true (search "Bring water." text))
        (cs-server-delete server "/kiwi/home/walk.ics")
        (cs-server-delete server "/kiwi/home/run.ics")
        (let ((synced (cs-sync server text)))
          ;; nothing of yours in it: gone
          (false (search "** Walk" synced) "the walk deleted there: ~a" synced)
          ;; a line of yours: kept, tagged, its time inactive, so that the agenda shows it no more
          (true (search (format nil "** Run :removed:~%:PROPERTIES:~%:UID: run@example.org~%:END:~%[2026-11-23 Mon]~%Bring water.~%") synced)
                "the run kept: ~a" synced)
          (true (search "<2026-11-22 Sun>" synced))
          (false (search "** Swim :removed:" synced))
          (is = 0 (cs-puts server)))))))

(define-test (caldav cancelled-here-deleted-there)
  ;; an entry cancelled here: its event deleted on the server, the entry kept, tagged, its time still shown
  (with-cs-state ()
    (let ((server (make-cs-server)))
      (cs-server-put server "/kiwi/home/yoga.ics"
                     (cs-event-text "UID:yoga@example.org"
                                    "SUMMARY:Yoga"
                                    "DTSTART;TZID=Europe/Stockholm:20261110T180000"
                                    "DTEND;TZID=Europe/Stockholm:20261110T190000"))
      (let* ((text (cs-sync server (format nil "#+title: Calendars~%")))
             (cancelled (concatenate 'string
                                     (cl-ppcre:regex-replace "\\*\\* Yoga" text
                                                             (format nil
                                                                     "** CANCELLED Yoga~%CLOSED: [2026-10-28 Wed 12:00]"))
                                     ;; cancelled before it was ever sent
                                     (format nil
                                             "** CANCELLED Pottery~%CLOSED: [2026-10-28 Wed 12:00]~%<2026-11-12 Thu 18:00-19:00>~%")))
             (synced (cs-sync server cancelled)))
        (false (gethash "/kiwi/home/yoga.ics" (cs-server-events server)) "the yoga deleted there")
        (true (find "DELETE" (cs-server-requests server) :key #'first :test #'string=))
        (is = 0 (cs-puts server) "the pottery, never sent, is not sent now")
        (true (search (format nil "** CANCELLED Yoga :removed:~%CLOSED: [2026-10-28 Wed 12:00]") synced) "~a" synced)
        (true (search "<2026-11-10 Tue 18:00-19:00>" synced) "its time still active")
        (true (search "** CANCELLED Pottery" synced))
        ;; and again: nothing sent, nothing deleted
        (setf (cs-server-requests server) '())
        (is string= synced (cs-sync server synced))
        (false (find-if (lambda (r) (member (first r) '("PUT" "DELETE") :test #'string=)) (cs-server-requests server)))))))

(defun cs-count-lines (regex text)
  "How many lines of TEXT REGEX matches."
  (/ (length (cl-ppcre:all-matches (concatenate 'string "(?m)" regex) text)) 2))

(define-test (caldav occurrence-changes-kept)
  ;; one more time of a repeating event cancelled here: the calendar's other changes of its times kept, a change
  ;; of its words alone and a move whose RECURRENCE-ID the server wrote in UTC alike
  (with-cs-state ()
    (let ((server (make-cs-server)))
      (cs-server-put server "/kiwi/home/board.ics"
                     (cs-ical-lines "BEGIN:VCALENDAR" "VERSION:2.0"
                                    "BEGIN:VEVENT" "UID:board@example.org" "SUMMARY:Board"
                                    "DTSTART;TZID=Europe/Stockholm:20261103T090000"
                                    "DTEND;TZID=Europe/Stockholm:20261103T100000" "RRULE:FREQ=WEEKLY" "END:VEVENT"
                                    "BEGIN:VEVENT" "UID:board@example.org" "SUMMARY:Board (room 4)"
                                    "RECURRENCE-ID;TZID=Europe/Stockholm:20261110T090000"
                                    "DTSTART;TZID=Europe/Stockholm:20261110T090000"
                                    "DTEND;TZID=Europe/Stockholm:20261110T100000" "END:VEVENT"
                                    "BEGIN:VEVENT" "UID:board@example.org" "SUMMARY:Board" "LOCATION:Room 9"
                                    "RECURRENCE-ID:20261124T080000Z"
                                    "DTSTART;TZID=Europe/Stockholm:20261125T140000"
                                    "DTEND;TZID=Europe/Stockholm:20261125T150000" "END:VEVENT"
                                    "END:VCALENDAR"))
      (let* ((text (cs-sync server (format nil "#+title: Calendars~%")))
             (note (tuatara:org-occurrence-note :cancelled (cons (tuatara:day-number 2026 11 17) 900) nil (cs-now)))
             (edited (cl-ppcre:regex-replace (format nil ":LOGBOOK:~%") text (format nil ":LOGBOOK:~%~a~%" note)))
             (synced (cs-sync server edited))
             (sent (cdr (gethash "/kiwi/home/board.ics" (cs-server-events server)))))
        (true (search ":LOGBOOK:" text) "~a" text)
        (is = 1 (cs-puts server))
        (true (search "EXDATE;TZID=Europe/Stockholm:20261117T090000" sent) "~a" sent)
        (true (search "SUMMARY:Board (room 4)" sent) "the change of its words kept: ~a" sent)
        (true (search "RECURRENCE-ID;TZID=Europe/Stockholm:20261110T090000" sent) "~a" sent)
        (true (search "LOCATION:Room 9" sent) "what the move kept, kept: ~a" sent)
        (true (search "DTSTART;TZID=Europe/Stockholm:20261125T140000" sent) "~a" sent)
        (is = 3 (cs-count-lines "^BEGIN:VEVENT" sent) "~a" sent)
        ;; and again: the same, nothing sent
        (is string= synced (cs-sync server synced))
        (is = 0 (cs-puts server))
        ;; its move taken back here: that change gone, the change of words still kept
        (let* ((move (format nil "~a~%" (tuatara:org-occurrence-note :moved (cons (tuatara:day-number 2026 11 24) 900)
                                                                     (cons (tuatara:day-number 2026 11 25) 1400)
                                                                     (cs-now))))
               (back (cl-ppcre:regex-replace (cl-ppcre:quote-meta-chars move) synced "")))
          (false (string= back synced) "~a" synced)
          (cs-sync server back)
          (let ((sent (cdr (gethash "/kiwi/home/board.ics" (cs-server-events server)))))
            (is = 1 (cs-puts server))
            (true (search "SUMMARY:Board (room 4)" sent) "~a" sent)
            (false (search "Room 9" sent) "~a" sent)
            (is = 2 (cs-count-lines "^BEGIN:VEVENT" sent) "~a" sent)))))))

(define-test (caldav your-lines-kept)
  ;; the lines of an entry that are yours, kept when its event is written again
  (let ((own (format nil
                     "** Dentist :health:~%:PROPERTIES:~%:UID: d@x~%:LOCATION: Nelson~%:MINE: yes~%:END:~%:LOGBOOK:~%- State \"CANCELLED\"  for [2026-11-12 Thu 14:00] [2026-10-28 Wed 13:00]~%CLOCK: [2026-11-05 Thu 14:00]--[2026-11-05 Thu 14:40] =>  0:40~%:END:~%<2026-11-05 Thu 14:00-15:00 +1w>~%Bring the card.~%#+name: description~%#+begin_example~%From the clinic~%#+end_example~%- [ ] floss~%")))
    (multiple-value-bind (props logbook body) (caldav::own-lines own)
      (is equal '(":MINE: yes") props)
      (is equal '("CLOCK: [2026-11-05 Thu 14:00]--[2026-11-05 Thu 14:40] =>  0:40") logbook)
      (is equal '("Bring the card." "- [ ] floss") body)
      (is string=
          (format nil
                  "** Dentist~%:PROPERTIES:~%:UID: d@x~%:MINE: yes~%:END:~%:LOGBOOK:~%CLOCK: [2026-11-05 Thu 14:00]--[2026-11-05 Thu 14:40] =>  0:40~%:END:~%<2026-11-05 Thu 16:00>~%Bring the card.~%- [ ] floss~%#+name: description~%#+begin_example~%New~%#+end_example~%")
          (caldav::with-own-lines (format nil
                                          "** Dentist~%:PROPERTIES:~%:UID: d@x~%:END:~%<2026-11-05 Thu 16:00>~%#+name: description~%#+begin_example~%New~%#+end_example~%")
                                         props logbook body))))
  (is string= "** Board :work:removed:" (caldav::heading-tagged "** Board :work:" "removed"))
  (is string= "** Board :removed:" (caldav::heading-tagged "** Board" "removed"))
  (is string= "** Board :removed:" (caldav::heading-tagged "** Board :removed:" "removed")))

(define-test (caldav untrusted-calendars-bounded)
  ;; a rule's lists: each value once, no more of them than there are values
  (is equal '(1 2) (caldav::ical-recur-by-hour (caldav::read-ical-recur "FREQ=DAILY;BYHOUR=2,1,2,1")))
  (false (caldav::read-ical-recur (format nil "FREQ=DAILY;BYHOUR=~{~a~^,~}" (loop repeat 20000 collect 0))))
  (false (caldav::read-ical-recur (format nil "FREQ=DAILY;BYDAY=~{~a~^,~}" (loop repeat 20000 collect "MO"))))
  (is = 1 (length (caldav::ical-recur-by-day (caldav::read-ical-recur "FREQ=WEEKLY;BYDAY=MO,MO,MO"))))
  ;; a time zone's name of a megabyte is no zone's, at once
  (let ((zones (caldav::calendar-zones (cs-calendar)))
        (start (get-internal-real-time)))
    (false (funcall zones (format nil "~{~a~^/~}" (loop repeat 100000 collect "Europe"))))
    (true (< (- (get-internal-real-time) start) (* 1/2 internal-time-units-per-second))))
  ;; a VTIMEZONE whose only change is past the years worked out: no zone, not an error
  (false (caldav::vtimezone-zone
          (first (caldav::ical-components-of
                  (cs-calendar "BEGIN:VTIMEZONE" "TZID:Far" "BEGIN:STANDARD" "DTSTART:99990101T000000"
                               "TZOFFSETFROM:+0100" "TZOFFSETTO:+0100" "END:STANDARD" "END:VTIMEZONE")
                  "VTIMEZONE"))))
  ;; one UID of many changes, grouped in order, at once
  (let* ((calendar (caldav::make-ical-component
                    "VCALENDAR" '()
                    (cons (caldav::make-ical-component "VEVENT" (list (caldav::make-ical-property "UID" "u")))
                          (loop for i below 60000
                                collect (caldav::make-ical-component
                                         "VEVENT" (list (caldav::make-ical-property "UID" "u")
                                                        (caldav::make-ical-property "RECURRENCE-ID" (format nil "~d" i))))))))
         (start (get-internal-real-time))
         (groups (caldav::uid-groups calendar)))
    (true (< (- (get-internal-real-time) start) internal-time-units-per-second))
    (is = 1 (length groups))
    (false (caldav::ical-property-of (first (first groups)) "RECURRENCE-ID"))
    (is string= "59999" (caldav::ical-value-of (car (last (first groups))) "RECURRENCE-ID")))
  ;; many times left out of a rule cost no time each against the others
  (let* ((calendar (cs-calendar "BEGIN:VEVENT" "UID:x" "DTSTART:20260101T090000Z" "RRULE:FREQ=DAILY;COUNT=5000"
                                (format nil "EXDATE:~{~a~^,~}" (loop for d from 0 below 5000 by 2
                                                                     collect (cs-ical-written (+ (cs-ical-local "20260101T090000") (* d 86400)))))
                                "END:VEVENT"))
         (start (get-internal-real-time))
         (found (caldav::icalendar-occurrences calendar
                                               (* 86400 (tuatara:day-number 2026 1 1))
                                               (* 86400 (tuatara:day-number 2041 1 1))
                                                      :zone (tuatara:fixed-time-zone 0 "UTC"))))
    (is = 2500 (length found))
    (true (< (- (get-internal-real-time) start) (* 2 internal-time-units-per-second))))
  ;; a rule of hours written as its first time alone, not a timestamp an hour
  (let ((text (cs-entries (cs-calendar "BEGIN:VEVENT"
                                       "UID:h"
                                       "SUMMARY:Ping"
                                       "DTSTART:20261029T090000Z"
                                       "RRULE:FREQ=HOURLY"
                                       "END:VEVENT"))))
    (is = 1 (count #\< text)))
  ;; the state of two long addresses alike for 100 characters kept apart
  (let ((a (format nil "https://cal.example.org/~a/a/" (make-string 150 :initial-element #\x)))
        (b (format nil "https://cal.example.org/~a/b/" (make-string 150 :initial-element #\x))))
    (false (string= (caldav::safe-name a) (caldav::safe-name b))))
  ;; words with no mark come back as they are
  (let ((words "plain words"))
    (true (eq words (caldav::agenda-unguarded words))))
  ;; a line break in a name or password never reaches curl's configuration
  (true (search "line break"
                (handler-case (progn
                                (caldav::curl-request "GET"
                                                      "https://cal.example.invalid/"
                                                      :user (format nil "kiwi~%url = https://elsewhere.invalid/")
                                                      :password "x")
                                "sent")
                  (caldav::caldav-error (e) (princ-to-string e))))))

(define-test (caldav refusals-and-limits)
  (with-cs-state ()
    (let ((server (make-cs-server)))
      (dotimes (i 3)
        (cs-server-put server (format nil "/kiwi/home/e~d.ics" i)
                       (cs-event-text (format nil "UID:e~d@example.org" i)
                                      (format nil "SUMMARY:Event ~d" i)
                                      "DTSTART;VALUE=DATE:20261120")))
      ;; a sync fetches so many at most; the next fetches the rest
      (let ((text (let ((caldav::*most-fetched* 2)) (cs-sync server ""))))
        (is = 2 (cs-count-lines "^\\*\\* Event" text))
        (let ((text (let ((caldav::*most-fetched* 2)) (cs-sync server text))))
          (is = 3 (cs-count-lines "^\\*\\* Event" text))
          ;; a server refusing a change: noted, the entry kept, what changed there fetched all the same
          (setf (cs-server-refuse-puts server) t)
          (cs-server-put server "/kiwi/home/e0.ics"
                         (cs-event-text "UID:e0@example.org" "SUMMARY:Event zero" "DTSTART;VALUE=DATE:20261120"))
          (let* ((edited (cl-ppcre:regex-replace "\\*\\* Event 1" text "** Event one"))
                 (caldav::*transport* (cs-transport server))
                 (account '(:name "Home" :url "https://cal.example.org/" :user "kiwi" :password "p\"w"))
                 (sections (caldav::calendar-sections edited (caldav::file-entries edited)))
                 (calendar (first (caldav::account-calendars account)))
                 (pass (caldav::sync-calendar account calendar (caldav::section-of sections (getf calendar :url))
                                                     :zone (cs-zone) :now (cs-now))))
            (is = 1 (length (caldav::calendar-pass-failed pass)))
            (true (search "refused the change of Event one" (first (caldav::calendar-pass-failed pass))))
            (is = 1 (caldav::calendar-pass-fetched pass))
            (true (search "** Event zero" (caldav::merged-text edited (list pass))))))))))

(define-test (caldav failures-told)
  ;; a server not reached says why, as curl found it
  (let ((said (handler-case (progn (caldav::curl-request "GET" "http://127.0.0.1:9/") "reached")
                (caldav::caldav-error (e) (princ-to-string e)))))
    (true (search "http://127.0.0.1:9/ not reached: " said) "said: ~a" said)
    (true (search "connect" said) "said: ~a" said))
  ;; failures are told as a notification too, nothing when there are none
  (let ((told '()))
    (sb-int:encapsulate 'tuatara:notify 'cs-told
                        (lambda (function title words &rest keys)
                          (declare (ignore function))
                          (push (list title words (getf keys :source)) told)))
    (unwind-protect
         (progn
           (caldav::tell-failures "Calendars not all synced" '())
           (is equal '() told)
           (caldav::tell-failures "Calendars not all synced"
                                  '("EteSync: http://localhost:37358/ not reached: Could not connect" "Holidays: bad"))
           (is equal
               '(("Calendars not all synced"
                  "EteSync: http://localhost:37358/ not reached: Could not connect; Holidays: bad"
                  "Calendars"))
               told))
      (sb-int:unencapsulate 'tuatara:notify 'cs-told))))

(define-test (caldav calendars-chosen)
  ;; every calendar when the account names none, else those it names, in any case
  (let ((calendars '((:name "Personal" :url "a") (:name "Family" :url "b") (:name "Work" :url "c"))))
    (is equal '("a" "b" "c") (mapcar (lambda (c) (getf c :url)) (caldav::chosen-calendars '(:name "E") calendars)))
    (is equal '("a" "c") (mapcar (lambda (c) (getf c :url))
                                 (caldav::chosen-calendars '(:name "E" :calendars ("work" "Personal")) calendars)))
    (is equal '() (caldav::chosen-calendars '(:name "E" :calendars ("Holidays")) calendars))))

(define-test (caldav password-commands)
  (flet ((password (command) (caldav::command-password (list :name "EteSync" :password-command command))))
    ;; the first line printed, quotes kept as a shell keeps them, no shell run
    (is string= "p\"w x" (password "printf '%s\\nsecond line\\n' 'p\"w x'"))
    (is string= "$HOME;echo" (password "printf %s '$HOME;echo'"))
    ;; a command failing, or printing nothing, says so and never what it printed
    (let ((said (handler-case (password "sh -c 'echo secret; exit 3'") (caldav::caldav-error (e) (princ-to-string e)))))
      (true (search "gave no password" said))
      (false (search "secret" said)))
    (fail (password "true") 'caldav::caldav-error)
    (fail (password "no-such-program-here x") 'caldav::caldav-error)
    (fail (password "printf 'open") 'caldav::caldav-error)
    ;; a GnuPG file's passphrase, the file decrypted, in a GnuPG home of the test's own
    (when (tuatara:find-program "gpg")
      (let ((home (merge-pathnames (format nil "tuatara-gpg-~d/" (sb-posix:getpid)) (uiop:temporary-directory)))
            (was (uiop:getenv "GNUPGHOME")))
        (unwind-protect
             (progn
               (ensure-directories-exist home)
               (sb-posix:chmod (namestring home) #o700)
               (sb-posix:setenv "GNUPGHOME" (namestring home) 1)
               (let ((clear (namestring (merge-pathnames "pass" home)))
                     (sealed (namestring (merge-pathnames "pass.gpg" home))))
                 (with-open-file (out clear :direction :output) (format out "dav-password~%"))
                 (true (nth-value 1
                                  (tuatara:program-output (list (tuatara:find-program "gpg")
                                                                "--batch"
                                                                "--quiet"
                                                                "--pinentry-mode"
                                                                "loopback"
                                                          "--passphrase" "kiwi" "--symmetric" "--output" sealed clear)
                                                    :seconds 30)))
                 (is string= "dav-password"
                     (password (format nil
                                       "gpg --quiet --batch --pinentry-mode loopback --passphrase kiwi --for-your-eyes-only --no-tty --decrypt ~a"
                                       sealed)))))
          (if was (sb-posix:setenv "GNUPGHOME" was 1) (sb-posix:unsetenv "GNUPGHOME"))
          (ignore-errors (uiop:run-program (list "gpgconf" "--homedir" (namestring home) "--kill" "gpg-agent")))
          (uiop:delete-directory-tree home :validate t :if-does-not-exist :ignore))))))

(define-test (caldav password-wiped)
  ;; the password is in memory while the work runs, and wiped when it ends, an error too
  (let ((kept nil))
    (caldav::with-signed-in (signed '(:name "E" :password-command "printf dav-password"))
      (setf kept (getf signed :password))
      (is string= "dav-password" kept))
    (true (every (lambda (c) (char= c (code-char 0))) kept))
    (ignore-errors
     (caldav::with-signed-in (signed '(:name "E" :password-command "printf other"))
       (setf kept (getf signed :password))
       (error "midway")))
    (true (every (lambda (c) (char= c (code-char 0))) kept))))

(define-test (caldav other-failures-told-by-kind)
  ;; a failure not the package's own, its words holding the password, is told by its kind alone
  (let ((told '())
        (caldav::*told-last* nil)
        (tuatara-user::*caldav-accounts* '((:name "Home" :url "https://cal.example.org/" :user "kiwi"
                                            :password-command "printf kiwi-fake-pass")))
        (tuatara-user::*caldav-subscriptions* '())
        (caldav::*transport* (lambda (method url &key user password &allow-other-keys)
                               (declare (ignore method url))
                               (error "~a" (format nil "signed in as ~a:~a" user password))))
        (job (caldav::make-caldav-job nil nil)))
    (sb-int:encapsulate 'tuatara:notify 'cs-told
                        (lambda (function title words &rest keys)
                          (declare (ignore function keys))
                          (push (list title words) told)))
    (unwind-protect
         (progn
           (caldav::sync-work job)
           (is equal '("Home: a simple-error") (caldav::caldav-job-failed job))
           (caldav::job-take-in job)
           (is = 1 (length told))
           (false (search "kiwi-fake-pass" (second (first told))) "~a" told))
      (sb-int:unencapsulate 'tuatara:notify 'cs-told)))
  ;; the package's own failures keep their words
  (is string= "https://cal.example.org/ not reached: no answer"
      (handler-case (caldav::caldav-fail "https://cal.example.org/ not reached: no answer")
        (error (e) (caldav::failure-said e)))))

(define-test (caldav deletion-failures-told-by-kind)
  ;; deleting events: a failure not the package's own, its words holding the password, is noted by its kind alone
  (let* ((tuatara-user::*caldav-accounts* '((:name "Home" :url "https://cal.example.org/" :user "kiwi"
                                             :password-command "printf kiwi-fake-pass")))
         (caldav::*transport* (lambda (method url &key user password &allow-other-keys)
                                (declare (ignore method url))
                                (error "~a" (format nil "signed in as ~a:~a" user password))))
         (url "https://cal.example.org/kiwi/home/")
         (missing (list (list "/nowhere/" (caldav::make-agreed (concatenate 'string url "walk.ics") "\"1\"" "walk.ics"
                                                               "walk@example.org")
                              url)))
         (job (caldav::make-calendar-delete-job nil missing)))
    (caldav::delete-missing-work job)
    (is equal '() (caldav::calendar-delete-job-deleted job))
    (is equal '("walk@example.org: a simple-error") (caldav::calendar-delete-job-failed job))))

(define-test (caldav password-kept-out-of-the-debug-log)
  ;; a failure while signed in is logged by its kind alone: no password, no call's arguments
  (let ((log (merge-pathnames (format nil "tuatara-cs-debug-~d.log" (sb-posix:getpid)) (uiop:temporary-directory))))
    (unwind-protect
         (let ((tuatara.runtime:*debug-log-path* (namestring log))
               (tuatara.runtime::*debug-log-begun* nil)
               (caldav::*transport* (lambda (method url &rest r)
                                      (declare (ignore method r))
                                      (tuatara:ignoring-errors-reported ("answering ~a" url)
                                        (error "the stand-in server broke on ~a" url))
                                      (values 500 '() ""))))
           (clrhash tuatara.runtime::*error-report-places*)
           (tuatara.runtime:set-debug t)
           (caldav::with-signed-in (signed '(:name "Home" :url "https://cal.example.org/" :user "kiwi"
                                             :password-command "printf kiwi-fake-pass"))
             (is = 500 (caldav::request signed "PROPFIND" "https://cal.example.org/kiwi/")))
           (tuatara.runtime:set-debug nil)
           (let ((written (file-text log)))
             (true (search "failed: a simple-error" written) "~a" written)
             (false (search "kiwi-fake-pass" written) "~a" written)
             (false (search "cal.example.org" written) "~a" written)
             (false (search "the stand-in server broke" written) "~a" written)))
      (tuatara.runtime:set-debug nil)
      (loop while (sb-concurrency:dequeue tuatara.runtime:*debug-reports*))
      (dolist (type '("log" "log.1" "log.2" "log.3"))
        (uiop:delete-file-if-exists (make-pathname :type type :defaults log))))))

(define-test (caldav syncs-on-their-own)
  (let ((started '())
        (caldav::*next-sync* nil)
        (caldav::*sync-job* nil))
    (sb-int:encapsulate 'caldav::start-sync
                        'cs-started
                        (lambda (function quiet) (declare (ignore function)) (push quiet started) nil))
    (unwind-protect
         (let ((tuatara-user::*caldav-accounts* '((:name "E" :url "http://localhost:37358/" :user "u")))
               (tuatara-user::*caldav-minutes* 1))
           ;; the first a few seconds after starting, the editor sleeping until then
           (is = caldav::*first-sync-seconds* (caldav::sync-tick nil))
           (true (<= 1 (caldav::sync-tick nil) caldav::*first-sync-seconds*))
           (is equal '() started)
           ;; due: one sync, quiet, and the next a minute on
           (setf caldav::*next-sync* (- (get-universal-time) 1))
           (true (<= 59 (caldav::sync-tick nil) 60))
           (is equal '(t) started)
           ;; none when not set, or with no accounts
           (let ((tuatara-user::*caldav-minutes* nil)) (false (caldav::sync-tick nil)))
           (let ((tuatara-user::*caldav-accounts* '())) (false (caldav::sync-tick nil))))
      (sb-int:unencapsulate 'caldav::start-sync 'cs-started)))
  ;; a sync on its own tells a failure once, not again at each sync while it lasts
  (let ((told '()) (caldav::*told-last* nil))
    (sb-int:encapsulate 'tuatara:notify
                        'cs-told
                        (lambda (function title words &rest keys)
                          (declare (ignore function keys))
                          (push (list title words) told)))
    (unwind-protect
         (flet ((sync-failing (why quiet)
                  (let ((job (caldav::make-caldav-job nil quiet)))
                    (setf (caldav::caldav-job-failed job) (and why (list why)))
                    (caldav::job-take-in job))))
           (sync-failing "EteSync: not reached" t)
           (sync-failing "EteSync: not reached" t)
           (is = 1 (length told))
           (sync-failing "EteSync: refused the name and password" t)
           (is = 2 (length told))
           ;; asked for, it always tells
           (sync-failing "EteSync: refused the name and password" nil)
           (is = 3 (length told)))
      (sb-int:unencapsulate 'tuatara:notify 'cs-told))))

(define-test (caldav new-event-in-a-form)
  ;; C-c s n: the calendar chosen, the time asked, the title typed, filed under the calendar's heading
  (with-cs-state ()
    (let ((file (namestring (merge-pathnames (format nil "tuatara-cs-new-~d.org" (sb-posix:getpid))
                                             (uiop:temporary-directory)))))
      (unwind-protect
           (let ((caldav::*caldav-file* file))
             (alexandria:write-string-into-file
              (format nil
                      "* Home~%:PROPERTIES:~%:CALENDAR: https://cal.example.org/kiwi/home/~%:END:~%* Work~%:PROPERTIES:~%:CALENDAR: https://cal.example.org/kiwi/work/~%:END:~%")
              file :if-exists :supersede)
             (run-keys "M-x c a l d a v - e v e n t - n e w RET W o r k RET D e n t i s t RET N e l s o n RET 2 0 2 6 - 1 1 - 0 5 SPC 1 4 : 0 0 RET B r i n g SPC t h e SPC c a r d C-c C-c"
                       :text "x" :width 120 :height 16)
             (let ((text (file-text file)))
               (true (search (format nil
                                     "* Work~%:PROPERTIES:~%:CALENDAR: https://cal.example.org/kiwi/work/~%:END:~%** Dentist~%:PROPERTIES:~%:LOCATION: Nelson~%:END:~%<2026-11-05 Thu 14:00>~%#+name: description~%#+begin_example~%Bring the card~%#+end_example")
                             text)
                     "~a" text)
               ;; an entry the next sync sends as an event
               (let ((entry (cs-titled "Dentist" (tuatara:org-agenda-file-entries file text))))
                 (true entry)
                 ;; sent with its place and description
                 (let ((event (first (cs-sent entry))))
                   (is string= "Dentist" (caldav::ical-value-of event "SUMMARY"))
                   (is string= "Nelson" (caldav::ical-value-of event "LOCATION"))
                   (is string= "Bring the card" (caldav::ical-value-of event "DESCRIPTION")))))
             ;; no place and no description: neither sent
             (run-keys "M-x c a l d a v - e v e n t - n e w RET H o m e RET L u n c h RET RET 2 0 2 6 - 1 1 - 0 6 SPC 1 2 : 0 0 RET C-c C-c"
                       :text "x" :width 120 :height 16)
             (let* ((text (file-text file))
                    (entry (cs-titled "Lunch" (tuatara:org-agenda-file-entries file text)))
                    (event (first (cs-sent entry))))
               (true (search "<2026-11-06 Fri 12:00>" text) "~a" text)
               (is string= "Lunch" (caldav::ical-value-of event "SUMMARY"))
               (false (caldav::ical-value-of event "LOCATION"))
               (false (caldav::ical-value-of event "DESCRIPTION"))))
        (let ((b (tuatara.buffer:find-buffer (file-namestring file))))
          (when b (tuatara.buffer:buffer-mark-saved b) (tuatara.buffer:kill-buffer b)))
        (uiop:delete-file-if-exists file)))))

(define-test (caldav endless-answer-stopped)
  ;; a server sending without end, its length never said, is stopped at the most an answer may hold, not
  ;; written to the drive until the time runs out; the password given to curl is wiped once used; only
  ;; what the fake curl was given is kept, the editor's own threads starting programs meanwhile
  (with-test-directory (dir)
    (let ((curl (namestring (merge-pathnames "curl" dir))) (given '()))
      (alexandria:write-string-into-file
       (format nil "#!/bin/sh~%out=/dev/stdout~%while [ $# -gt 0 ]; do [ \"$1\" = --output ] && out=$2; shift; done~%~
                    cat > /dev/null~%exec yes kea > \"$out\"~%")
       curl)
      (sb-posix:chmod curl #o755)
      (sb-int:encapsulate 'tuatara:program-output 'cs-given
                          (lambda (function command &rest keys)
                            (when (equal (first command) curl)
                              (push (getf keys :input) given))
                            (apply function command keys)))
      (unwind-protect
           (with-environment-variable ("PATH" (format nil "~a:/usr/bin:/bin" (string-right-trim "/" (namestring dir))))
             (let ((caldav::*largest-answer* 100000) (caldav::*request-seconds* 2)
                   (start (get-internal-real-time)))
               (fail (caldav::curl-request "GET" "https://cal.example.invalid/" :user "kiwi" :password "pw")
                     'caldav::caldav-error)
               (true (< (- (get-internal-real-time) start) (* 6 internal-time-units-per-second)))))
        (sb-int:unencapsulate 'tuatara:program-output 'cs-given))
      (true (and (= 1 (length given)) (stringp (first given)) (plusp (length (first given)))
                 (every (lambda (c) (char= c (code-char 0))) (first given)))))))

(define-test (caldav password-read-wiped)
  ;; what the password command printed is wiped once the password is taken from it; only printf's
  ;; output is kept, the editor's own threads starting programs meanwhile
  (let ((said '()))
    (sb-int:encapsulate 'tuatara:program-output 'cs-said
                        (lambda (function command &rest keys)
                          (let ((values (multiple-value-list (apply function command keys))))
                            (when (equal "printf" (file-namestring (first command)))
                              (push (first values) said))
                            (values-list values))))
    (unwind-protect
         (is string= "dav-password" (caldav::command-password '(:name "E" :password-command "printf dav-password")))
      (sb-int:unencapsulate 'tuatara:program-output 'cs-said))
    (true (and (= 1 (length said)) (plusp (length (first said)))
               (every (lambda (c) (char= c (code-char 0))) (first said))))))

(define-test (caldav keyring-password-of-line-breaks-none)
  ;; the keyring answering line breaks alone: no password, not an empty one; a password's line end left off
  (flet ((password (answer)
           (sb-int:encapsulate 'tuatara:find-program 'cs-keyring
                               (lambda (function name &rest rest)
                                 (if (equal name "secret-tool") "/x/secret-tool" (apply function name rest))))
           (sb-int:encapsulate 'tuatara:program-output 'cs-keyring
                               (lambda (function command &rest keys)
                                 (if (equal (first command) "/x/secret-tool")
                                     (values (copy-seq answer) t)
                                     (apply function command keys))))
           (unwind-protect (caldav::account-password '(:name "E" :user "kiwi"))
             (sb-int:unencapsulate 'tuatara:program-output 'cs-keyring)
             (sb-int:unencapsulate 'tuatara:find-program 'cs-keyring))))
    (false (password (format nil "~%~c~%" #\Return)))
    (false (password ""))
    (is string= "p w" (password (format nil "p w~c~%" #\Return)))))

(define-test (caldav names-of-one-octet-a-character)
  ;; a name made from a long text in any script stays within what a file system takes
  (dolist (letter (list #\x (code-char #x416) (code-char #x4E2D)))
    (let ((name (caldav::safe-name (make-string 150 :initial-element letter))))
      (true (<= (length (tuatara.text:string-octets name)) 255)))))

(defun cs-put-now (change &optional quiet)
  "Put into the calendars' file what CHANGE, a function of its text, gives,
on this thread, as PUT-INTO-CALENDARS puts edits worked out, with QUIET: the
outcome."
  (let ((buffer (caldav::calendars-buffer)))
    (caldav::put-calendars-edits buffer
                                 (tuatara:line-edits (tuatara:buffer-text buffer)
                                                     (funcall change (tuatara.buffer:buffer-string buffer)))
                                 quiet)))

(defun cs-pass (server text)
  "What syncing the first calendar of SERVER with TEXT, the calendars' file, does: its CALENDAR-PASS."
  (let* ((caldav::*transport* (cs-transport server))
         (account '(:name "Home" :url "https://cal.example.org/" :user "kiwi" :password "p\"w"))
         (sections (caldav::calendar-sections text (caldav::file-entries text)))
         (calendar (first (caldav::account-calendars account))))
    (caldav::sync-calendar account calendar (caldav::section-of sections (getf calendar :url))
                           :zone (cs-zone) :now (cs-now))))

(define-test (caldav quiet-sync-does-nothing)
  ;; once an entry agrees with its event, a sync that finds nothing changed reads no copy of an event, writes
  ;; nothing, and asks the server only for its calendars, not where they are
  (with-cs-state ()
    (let ((server (make-cs-server)) (caldav::*account-homes* (make-hash-table :test 'equal)) (read 0))
      (cs-server-put server "/kiwi/home/walk.ics"
                     (cs-event-text "UID:walk@example.org" "SUMMARY:Walk" "DTSTART;VALUE=DATE:20261120"))
      (let ((text (cs-sync server "")))
        (setf text (cs-sync server text))
        (setf (cs-server-requests server) '())
        (sb-int:encapsulate 'caldav::agreed-calendar 'cs-read (lambda (function &rest arguments)
                                                                 (incf read)
                                                                 (apply function arguments)))
        (unwind-protect
             (let ((pass (cs-pass server text)))
               (is = 0 read)
               (false (caldav::calendar-pass-kept pass))
               (false (caldav::calendar-pass-edits-p pass))
               (is = 1 (count "PROPFIND" (cs-server-requests server) :key #'first :test #'string=)))
          (sb-int:unencapsulate 'caldav::agreed-calendar 'cs-read))))))

(define-test (caldav quiet-sync-that-could-not-save-is-not-agreed)
  ;; a file changed on disk is not saved by a sync that asks nothing: that is said, and the calendars are
  ;; not recorded as agreed with their server
  (with-cs-state ()
    (let* ((directory (merge-pathnames (format nil "tuatara-cs-file-~d/" (sb-posix:getpid)) (uiop:temporary-directory)))
           (file (namestring (merge-pathnames "calendars.org" directory)))
           (caldav::*caldav-file* file)
           (buffer nil))
      (ensure-directories-exist file)
      (unwind-protect
           (progn
             (with-open-file (out file :direction :output :if-exists :supersede) (format out "#+title: Calendars~%"))
             (setf buffer (caldav::calendars-buffer))
             (with-open-file (out file :direction :output :if-exists :supersede) (format out "# changed on disk~%"))
             (sb-posix:utimes file (+ (get-universal-time) 100) (+ (get-universal-time) 100))
             (let ((put (cs-put-now (lambda (text) (concatenate 'string text (format nil "* Home~%"))) t)))
               (is eq :refused put)
               (true (caldav::not-saved-words put))
               (true (tuatara.buffer:buffer-modified-p buffer))))
        (when buffer (tuatara.buffer:kill-buffer buffer))
        (uiop:delete-directory-tree directory :validate t :if-does-not-exist :ignore)))))

(define-test (caldav sync-take-in-does-not-wait-for-the-save)
  ;; the edits a sync puts in are saved without keeping the editor's thread waiting for the file to be written
  (with-cs-state ()
    (let* ((directory (merge-pathnames (format nil "tuatara-cs-wait-~d/" (sb-posix:getpid)) (uiop:temporary-directory)))
           (file (namestring (merge-pathnames "calendars.org" directory)))
           (caldav::*caldav-file* file)
           (buffer nil) (waits '()))
      (ensure-directories-exist file)
      (unwind-protect
           (progn
             (with-open-file (out file :direction :output :if-exists :supersede) (format out "#+title: Calendars~%"))
             (setf buffer (caldav::calendars-buffer))
             (sb-int:encapsulate 'caldav::save-buffer-with-care 'cs-wait
                                 (lambda (function &rest arguments)
                                   (push (getf (rest arguments) :wait :not-given) waits)
                                   (apply function arguments)))
             (is eq :saved (cs-put-now (lambda (text) (concatenate 'string text (format nil "* Home~%"))) t))
             (is equal '(0) waits))
        (sb-int:unencapsulate 'caldav::save-buffer-with-care 'cs-wait)
        (when buffer (tuatara.buffer:buffer-mark-saved buffer) (tuatara.buffer:kill-buffer buffer))
        (uiop:delete-directory-tree directory :validate t :if-does-not-exist :ignore)))))

(define-test (caldav new-entry-already-on-the-server-fetched)
  ;; an entry with a UID the state does not know, as a calendars' file shared with another machine holds, whose
  ;; event is on the server: not sent, the server's event written into it; one whose event is not there is sent
  (with-cs-state ()
    (let* ((server (make-cs-server))
           (url "https://cal.example.org/kiwi/home/")
           (text (format nil "* Home~%:PROPERTIES:~%:CALENDAR: ~a~%:END:~%** Walk~%:PROPERTIES:~%~
                              :UID: walk@example.org~%:END:~%<2026-11-21 Sat>~%** Swim~%:PROPERTIES:~%~
                              :UID: swim@example.org~%:END:~%<2026-11-22 Sun>~%" url)))
      (cs-server-put server "/kiwi/home/elsewhere.ics"
                     (cs-event-text "UID:walk@example.org" "SUMMARY:Walk" "DTSTART;VALUE=DATE:20261120"))
      (setf (cs-server-requests server) '())
      (let ((pass (cs-pass server text)))
        (is equal '() (caldav::calendar-pass-failed pass))
        (is = 1 (cs-puts server))
        (is = 1 (caldav::calendar-pass-sent pass))
        (is equal '("walk@example.org") (mapcar #'first (caldav::calendar-pass-incoming pass)))
        (is = 2 (hash-table-count (cs-server-events server)))))))

(define-test (caldav new-entry-sent-not-counted-deleted)
  ;; an entry made here with no UID yet is sent, and not counted as deleted here while its UID is not written in
  (with-cs-state ()
    (let* ((server (make-cs-server))
           (url "https://cal.example.org/kiwi/home/")
           (text (format nil "* Home~%:PROPERTIES:~%:CALENDAR: ~a~%:END:~%** Walk~%<2026-11-21 Sat>~%" url))
           (pass (cs-pass server text)))
      (is = 1 (caldav::calendar-pass-sent pass))
      (is = 0 (caldav::calendar-pass-missing pass)))))

(define-test (caldav counted-rule-starts-where-asked)
  ;; a rule of seconds counted in thousands of millions, begun years before, gives the times asked for at once
  (let ((start (get-internal-real-time))
        (times (cs-recur-times "FREQ=SECONDLY;COUNT=1000000000" "20240101T000000"
                               :from "20261113T100000" :to "20261113T100003")))
    (is equal '("20261113T100000" "20261113T100001" "20261113T100002") times)
    (true (< (- (get-internal-real-time) start) (floor internal-time-units-per-second 2))))
  ;; its count still ends it: a million seconds from the start are long over
  (is equal '() (cs-recur-times "FREQ=SECONDLY;COUNT=1000000" "20240101T000000"
                                :from "20261113T100000" :to "20261113T100003")))

(define-test (caldav periods-bounded-together)
  ;; rules that give nothing for long take no more steps together than a file may take
  (let ((caldav::*recur-steps-left* 1000) (start (get-internal-real-time)))
    (dotimes (i 50)
      (is equal '() (cs-recur-times "FREQ=DAILY;BYMONTH=2;BYMONTHDAY=30" "20000101T000000"
                                    :from "20010101T000000")))
    (true (minusp caldav::*recur-steps-left*))
    (true (< (- (get-internal-real-time) start) (floor internal-time-units-per-second 2)))))

(define-test (caldav content-lines-folded-by-octets)
  ;; a title of characters of two octets each: lines of 75 octets at most, none cut inside a character
  (let* ((title (make-string 100 :initial-element #\é))
         (text (caldav::icalendar-write (cs-calendar "BEGIN:VEVENT" (format nil "SUMMARY:~a" title) "END:VEVENT")))
         (lines (cl-ppcre:split "\\r\\n" text)))
    (true (every (lambda (line) (<= (tuatara:string-octet-length line) 75)) lines))
    (is string= title (caldav::ical-text (caldav::ical-value-of (first (caldav::calendar-events
                                                                         (first (caldav::icalendar-read text))))
                                                                "SUMMARY")))))

(define-test (caldav rules-of-an-entry-bounded-together)
  ;; an event of 50 counted rules that never give a time, begun centuries ago: its entry worked out within
  ;; the steps allowed together
  (let* ((caldav::*icalendar-most-steps-together* 1000)
         (calendar (apply #'cs-calendar "BEGIN:VEVENT" "UID:many@example.org" "SUMMARY:Many"
                          "DTSTART:16010101T000000Z"
                          (append (loop repeat 50 collect "RRULE:FREQ=DAILY;COUNT=10;BYMONTH=2;BYMONTHDAY=30")
                                  (list "END:VEVENT"))))
         (start (get-internal-run-time)))
    (true (search "* Many" (caldav::event-entry (first (caldav::uid-groups calendar)) calendar
                                                :zone (cs-zone) :now (cs-now))))
    (true (< (- (get-internal-run-time) start) (floor internal-time-units-per-second 2)))))

(define-test (caldav state-files-kept-inside-their-directory)
  ;; an event of the state whose file names a path, or nothing, is left out; the names written are kept
  (with-test-directory (dir)
    (alexandria:write-string-into-file
     (with-output-to-string (out)
       (format out "token~ct1~%" #\Tab)
       (loop for file in '("abc123.ics" "../../outside.ics" "/etc/passwd" "" "a/b.ics" "..")
             for i from 0
             do (format out "event~@{~c~a~}~%" #\Tab (format nil "u~d" i) #\Tab "e" #\Tab file #\Tab "uid")))
     (merge-pathnames "state" dir))
    (let ((events (nth-value 1 (caldav::read-calendar-state (namestring dir)))))
      (is equal '("abc123.ics") (mapcar #'caldav::agreed-file events)))))

(define-test (caldav entries-put-back-in-the-background)
  ;; an entry deleted here and put back: written by a job's work, as the server has it
  (with-cs-state ()
    (let ((server (make-cs-server)))
      (cs-server-put server
                     "/kiwi/home/walk.ics"
                     (cs-event-text "UID:walk@example.org" "SUMMARY:Walk" "DTSTART;VALUE=DATE:20261121"))
      (cs-sync server (format nil "#+title: Calendars~%"))
      (let* ((url "https://cal.example.org/kiwi/home/")
             (directory (caldav::calendar-directory url))
             (agreed (first (nth-value 1 (caldav::read-calendar-state directory))))
             (job (caldav::make-calendar-restore-job nil (list (list directory agreed url)))))
        (caldav::restore-missing-work job)
        (let ((pass (first (caldav::calendar-restore-job-passes job))))
          (true pass)
          (true (search "** Walk" (second (first (caldav::calendar-pass-incoming pass))))))))))

(define-test (caldav entries-not-read-said-once)
  ;; a calendar file that could not be read in the background is told in one sentence
  (let ((started '()) (said '()) (buffer (tuatara.buffer:make-buffer "cs-read")))
    (sb-int:encapsulate 'tuatara:start-job-thread 'held
                        (lambda (f job work &rest arguments)
                          (declare (ignore f arguments))
                          (push (cons job work) started)))
    (sb-int:encapsulate 'tuatara:take-in-soon 'held (lambda (f &rest arguments) (declare (ignore f arguments))))
    (sb-int:encapsulate 'tuatara:current-buffer 'held (lambda (f) (declare (ignore f)) buffer))
    (sb-int:encapsulate 'tuatara:message 'told
                        (lambda (f control &rest arguments)
                          (declare (ignore f))
                          (push (apply #'format nil control arguments) said)))
    (unwind-protect
         (progn
           (caldav::with-text-read "x" "reading" #'identity #'identity)
           (let ((job (car (first started))))
             (setf (tuatara.runtime:job-status job) :failed)
             (caldav::job-take-in job))
           (is = 1 (length said) "~s" said)
           (false (search "were not read" (first said)) "~s" said))
      (sb-int:unencapsulate 'tuatara:start-job-thread 'held)
      (sb-int:unencapsulate 'tuatara:take-in-soon 'held)
      (sb-int:unencapsulate 'tuatara:current-buffer 'held)
      (sb-int:unencapsulate 'tuatara:message 'told)
      (tuatara.buffer:kill-buffer buffer))))

(define-test (caldav deleted-asked-at-a-short-prompt)
  ;; the calendars' file and the copies of the events are read in the background, the command returning at
  ;; once; the question comes when that job is taken in: a short question, the events' titles and what each
  ;; answer does in its details beside it
  (let ((asked nil) (started '()) (calendars (tuatara.buffer:make-buffer "cs-calendars")))
    (sb-int:encapsulate 'caldav::calendars-buffer 'scratch (lambda (f) (declare (ignore f)) calendars))
    (sb-int:encapsulate 'caldav::missing-events 'three (lambda (f text) (declare (ignore f text)) (list 1 2 3)))
    (sb-int:encapsulate 'caldav::missing-title 'titled
                        (lambda (f missing) (declare (ignore f)) (format nil "Event number ~d" missing)))
    (sb-int:encapsulate 'tuatara:yes-or-no-p* 'noted
                        (lambda (f prompt &rest keys) (declare (ignore f)) (setf asked (cons prompt keys)) nil))
    (sb-int:encapsulate 'tuatara:start-job-thread 'held
                        (lambda (f job work &rest arguments)
                          (declare (ignore f arguments))
                          (push (cons job work) started)))
    (sb-int:encapsulate 'tuatara:take-in-soon 'held (lambda (f &rest arguments) (declare (ignore f arguments))))
    (unwind-protect
         (progn
           (caldav::caldav-deleted)
           (false asked)
           (is = 1 (length started))
           (destructuring-bind (job . work) (first started)
             (funcall work job)
             ;; ended as the job runner ends it
             (setf (tuatara.runtime:job-status job) :done)
             (caldav::job-take-in job)))
      (dolist (name '(caldav::calendars-buffer caldav::missing-events caldav::missing-title tuatara:yes-or-no-p*
                      tuatara:start-job-thread tuatara:take-in-soon))
        (sb-int:unencapsulate name (case name
                                     (caldav::calendars-buffer 'scratch)
                                     (caldav::missing-events 'three) (caldav::missing-title 'titled)
                                     (tuatara:yes-or-no-p* 'noted) (t 'held))))
      (tuatara.buffer:kill-buffer calendars))
    (let ((prompt (first asked)) (details (getf (rest asked) :details)))
      (true (search "3 events" prompt) "~a" prompt)
      (true (< (length prompt) 60) "~d columns" (length prompt))
      (false (search "Event number" prompt))
      (true (search "Event number 2" details) "~a" details)
      (true (search "no puts them back" details)))))

(define-test (caldav deleted-job-belongs-to-the-buffer-it-began-in)
  ;; the question comes when the reading job is taken in, by when another buffer may be the current one;
  ;; the job started after the answer still belongs to the buffer the command began in
  (let* ((began (tuatara.buffer:make-buffer "cs-began")) (later (tuatara.buffer:make-buffer "cs-later"))
         (calendars (tuatara.buffer:make-buffer "cs-calendars")) (shown began) (started '()))
    (sb-int:encapsulate 'tuatara:current-buffer 'shown (lambda (f) (declare (ignore f)) shown))
    (sb-int:encapsulate 'caldav::calendars-buffer 'scratch (lambda (f) (declare (ignore f)) calendars))
    (sb-int:encapsulate 'caldav::missing-events 'one (lambda (f text) (declare (ignore f text)) (list 1)))
    (sb-int:encapsulate 'caldav::missing-title 'titled (lambda (f missing) (declare (ignore f missing)) "Event"))
    (sb-int:encapsulate 'tuatara:yes-or-no-p* 'switching
                        (lambda (f &rest arguments) (declare (ignore f arguments)) (setf shown later) nil))
    (sb-int:encapsulate 'tuatara:start-job-thread 'held
                        (lambda (f job work &rest arguments)
                          (declare (ignore f arguments))
                          (push (cons job work) started)))
    (sb-int:encapsulate 'tuatara:take-in-soon 'held (lambda (f &rest arguments) (declare (ignore f arguments))))
    (unwind-protect
         (progn
           (caldav::caldav-deleted)
           (destructuring-bind (job . work) (first started)
             (funcall work job)
             ;; ended as the job runner ends it
             (setf (tuatara.runtime:job-status job) :done)
             (caldav::job-take-in job))
           (is = 2 (length started))
           (is eq began (tuatara.runtime:job-buffer (car (first started)))))
      (dolist (name '(tuatara:current-buffer caldav::calendars-buffer caldav::missing-events caldav::missing-title
                      tuatara:yes-or-no-p* tuatara:start-job-thread tuatara:take-in-soon))
        (sb-int:unencapsulate name (case name
                                     (tuatara:current-buffer 'shown) (caldav::calendars-buffer 'scratch)
                                     (caldav::missing-events 'one) (caldav::missing-title 'titled)
                                     (tuatara:yes-or-no-p* 'switching) (t 'held))))
      (dolist (buffer (list began later calendars)) (tuatara.buffer:kill-buffer buffer)))))

(define-test (caldav new-event-taken-from-where-it-began)
  ;; the form opens once the reading job is taken in, by when another buffer may be the current one; it is
  ;; still taken from the buffer the command began in
  (let* ((began (tuatara.buffer:make-buffer "cs-began")) (later (tuatara.buffer:make-buffer "cs-later"))
         (calendars (tuatara.buffer:make-buffer "cs-calendars")) (shown began) (started '()) (origin nil))
    (sb-int:encapsulate 'tuatara:current-buffer 'shown (lambda (f) (declare (ignore f)) shown))
    (sb-int:encapsulate 'caldav::calendars-buffer 'scratch (lambda (f) (declare (ignore f)) calendars))
    (sb-int:encapsulate 'caldav::calendar-headings 'one
                        (lambda (f text) (declare (ignore f text)) (list (list "Work"))))
    (sb-int:encapsulate 'tuatara:org-capture-with 'seen
                        (lambda (f name target text &key ((:origin given)))
                          (declare (ignore f name target text))
                          (setf origin given)))
    (sb-int:encapsulate 'tuatara:start-job-thread 'held
                        (lambda (f job work &rest arguments)
                          (declare (ignore f arguments))
                          (push (cons job work) started)))
    (sb-int:encapsulate 'tuatara:take-in-soon 'held (lambda (f &rest arguments) (declare (ignore f arguments))))
    (unwind-protect
         (progn
           (caldav::caldav-event-new)
           (setf shown later)
           (destructuring-bind (job . work) (first started)
             (funcall work job)
             ;; ended as the job runner ends it
             (setf (tuatara.runtime:job-status job) :done)
             (caldav::job-take-in job))
           (is eq began origin))
      (dolist (name '(tuatara:current-buffer caldav::calendars-buffer caldav::calendar-headings
                      tuatara:org-capture-with tuatara:start-job-thread tuatara:take-in-soon))
        (sb-int:unencapsulate name (case name
                                     (tuatara:current-buffer 'shown) (caldav::calendars-buffer 'scratch)
                                     (caldav::calendar-headings 'one) (tuatara:org-capture-with 'seen)
                                     (t 'held))))
      (dolist (buffer (list began later calendars)) (tuatara.buffer:kill-buffer buffer)))))

(define-test (caldav export-entries-chosen-by-octets)
  ;; the entries written are chosen from point or the selection, octet positions, on the job's thread
  (let ((text (format nil "* Café~%* Two~%** Under~%* Three~%")))
    (is = 7 (tuatara:string-octet-char-index text 8))
    (flet ((titles (region point)
             (mapcar (lambda (e) (tuatara:agenda-entry-get e :title))
                     (caldav::export-chosen-entries "/x/walks.org" text region point))))
      (is equal '("Two" "Under") (titles nil 8))
      (is equal '("Café") (titles nil 3))
      (is equal '("Under" "Three") (titles (list 16 (length (tuatara.text:string-octets text))) 0)))))

(define-test (caldav zones-read-once-a-calendar)
  ;; a calendar of 1,000 events in its own time zone: the zone read once
  (let ((calendar (apply #'cs-calendar
                         (append '("BEGIN:VTIMEZONE" "TZID:Eastern"
                                   "BEGIN:STANDARD" "DTSTART:16011104T020000" "RRULE:FREQ=YEARLY;BYDAY=1SU;BYMONTH=11"
                                   "TZOFFSETFROM:-0400" "TZOFFSETTO:-0500" "TZNAME:EST" "END:STANDARD"
                                   "BEGIN:DAYLIGHT" "DTSTART:16010311T020000" "RRULE:FREQ=YEARLY;BYDAY=2SU;BYMONTH=3"
                                   "TZOFFSETFROM:-0500" "TZOFFSETTO:-0400" "TZNAME:EDT" "END:DAYLIGHT"
                                   "END:VTIMEZONE")
                                 (loop for k from 0 below 1000
                                       append (list "BEGIN:VEVENT" (format nil "UID:e~d@example.org" k) "SUMMARY:Walk"
                                                    "DTSTART;TZID=Eastern:20261105T140000" "END:VEVENT"))))))
    (multiple-value-bind (count calls) (counting-calls (caldav::vtimezone-zone)
                                         (nth-value 1 (caldav::calendar-entries calendar :zone (cs-zone)
                                                                                         :now (cs-now))))
      (is = 1000 count)
      (is = 1 calls)))
  ;; within a sync, a time zone held by many calendar files is read once
  (let ((caldav::*vtimezones-read* (make-hash-table :test 'equal)))
    (is = 1 (nth-value 1 (counting-calls (caldav::vtimezone-zone)
                           (dotimes (k 3)
                             (funcall (caldav::calendar-zones
                                       (cs-calendar "BEGIN:VTIMEZONE" "TZID:Fixed" "BEGIN:STANDARD"
                                                    "DTSTART:19700101T000000" "TZOFFSETFROM:+1200"
                                                    "TZOFFSETTO:+1200" "RRULE:FREQ=YEARLY" "END:STANDARD"
                                                    "END:VTIMEZONE"))
                                      "Fixed")))))))

(define-test (caldav moved-event-synced)
  ;; an event moved there to a new address: the sync writes its entry once and keeps its state, again and again
  (with-cs-state ()
    (let ((server (make-cs-server)))
      (cs-server-put server
                     "/kiwi/home/old.ics"
                     (cs-event-text "UID:move@example.org" "SUMMARY:Swim" "DTSTART;VALUE=DATE:20261121"))
      (let ((text (cs-sync server (format nil "#+title: Calendars~%"))))
        (cs-server-delete server "/kiwi/home/old.ics")
        (cs-server-put server
                       "/kiwi/home/new.ics"
                       (cs-event-text "UID:move@example.org" "SUMMARY:Swim, moved" "DTSTART;VALUE=DATE:20261122"))
        (let ((synced (cs-sync server text)))
          (is = 1 (cs-count-lines "^\\*\\* Swim" synced) "~a" synced)
          (true (search "** Swim, moved" synced))
          (is string= synced (cs-sync server synced))
          (is equal '("https://cal.example.org/kiwi/home/new.ics")
              (mapcar #'caldav::agreed-url
                      (nth-value 1 (caldav::read-calendar-state
                                    (caldav::calendar-directory "https://cal.example.org/kiwi/home/"))))))))))

(define-test (caldav responses-without-an-address-left-out)
  ;; a multistatus with a response naming no address: the others read
  (let ((responses (caldav::multistatus-responses
                    (cs-multistatus "<d:status>HTTP/1.1 200 OK</d:status>"
                                    (cs-ok "/kiwi/home/a.ics" "<d:getetag>\"1\"</d:getetag>")))))
    (is = 1 (length responses))
    (is string= "/kiwi/home/a.ics" (getf (first responses) :href))))

(define-test (caldav entries-exported-in-the-background)
  ;; entries written as a calendar file by a job's work, those with no time left out
  (with-test-directory (dir)
    (let* ((path (namestring (merge-pathnames "walk.ics" dir)))
           (entries (tuatara:org-agenda-file-entries "/x/walks.org"
                                                     (format nil "* Walk~%<2026-11-21 Sat 10:00>~%* Some day~%")))
           (job (caldav::make-calendar-export-job nil entries path)))
      (caldav::export-entries-work job)
      (is = 1 (caldav::calendar-export-job-count job))
      (true (search "SUMMARY:Walk" (uiop:read-file-string path)))
      (false (search "Some day" (uiop:read-file-string path))))))

(define-test (caldav readers-documented)
  (true (search "the calendar" (documentation 'caldav::calendar-pass-url 'function)))
  (true (search "unique identifier" (documentation 'caldav::agreed-uid 'function)))
  ;; a reader's documentation is its slot's, the one text written beside the slot
  (let ((week-start (documentation 'caldav::ical-recur-week-start 'function)))
    (true (and (search "Monday (1)" week-start) (search "0 for Sunday" week-start)) "~a" week-start))
  (true (search "ICAL-PROPERTY" (documentation 'caldav::ical-property-value 'function)))
  (true (search "ICAL-OCCURRENCE" (documentation 'caldav::ical-occurrence-start 'function))))

(define-test (caldav import-lines-worked-out-off-the-editor-thread)
  ;; the lines an import changes in the calendars' file are worked out on the job's thread, not the editor's
  (with-test-directory (dir)
    (let* ((org (namestring (merge-pathnames "calendars.org" dir)))
           (ics (namestring (merge-pathnames "walk.ics" dir)))
           (editor-thread sb-thread:*current-thread*)
           (on-editor '())
           (on-job '())
           (caldav::*caldav-file* org))
      (alexandria:write-string-into-file (format nil "* Home~%:PROPERTIES:~%:CALENDAR: https://cal.example.org/kiwi/home/~%:END:~%")
                                         org)
      (alexandria:write-string-into-file
       (cs-ical-lines "BEGIN:VCALENDAR" "VERSION:2.0" "BEGIN:VEVENT" "UID:walk@example.org" "SUMMARY:Walk"
                      "DTSTART:20261105T100000Z" "DTEND:20261105T110000Z" "END:VEVENT" "END:VCALENDAR")
       ics)
      (sb-int:encapsulate 'tuatara.defaults::rope-line-hashes 'cs-threads
                          (lambda (function &rest arguments)
                            (if (eq sb-thread:*current-thread* editor-thread) (push t on-editor) (push t on-job))
                            (apply function arguments)))
      (unwind-protect
           (let ((f (auto-save-session
                     (list (format nil "M-x c a l d a v - i m p o r t RET C-a C-k ~a RET ~a RET"
                                   (rimu-typed ics) (rimu-typed caldav::*not-synced*))
                           (list :until (lambda () (search "** Walk" (file-text-or-empty org)))))
                     :width 120)))
             (declare (ignore f))
             (true (search "** Walk" (file-text org)) "~a" (file-text org))
             (false on-editor)
             (true on-job))
        (sb-int:unencapsulate 'tuatara.defaults::rope-line-hashes 'cs-threads)
        (let ((b (tuatara.buffer:find-buffer "calendars.org")))
          (when b (tuatara.buffer:buffer-mark-saved b) (tuatara.buffer:kill-buffer b)))))))

(define-test (caldav a-sync-reads-the-calendars-file-once)
  ;; the file is read into entries to find the calendars in it and again to write what was fetched into it:
  ;; one reading serves both while the sync works on its thread
  (with-cs-state ()
    (with-test-directory (dir)
      (let* ((org (namestring (merge-pathnames "calendars.org" dir)))
             (server (make-cs-server))
             (caldav::*caldav-file* org)
             (caldav::*caldav-accounts* (list '(:name "Home" :url "https://cal.example.org/" :user "kiwi")))
             (caldav::*transport* (cs-transport server))
             (caldav::*sync-job* nil)
             (caldav::*account-homes* (make-hash-table :test 'equal))
             (readings 0)
             (started '()))
        (alexandria:write-string-into-file (format nil "#+title: Calendars~%") org)
        (cs-server-put server "/kiwi/home/walk.ics"
                       (cs-event-text "UID:walk@example.org" "SUMMARY:Walk" "DTSTART;VALUE=DATE:20261120"))
        (sb-int:encapsulate 'caldav::signed-in 'cs-once
                            (lambda (function account)
                              (declare (ignore function))
                              (list* :password (copy-seq "p\"w") account)))
        (sb-int:encapsulate 'tuatara:start-job-thread 'cs-once
                            (lambda (function job work &rest keys)
                              (declare (ignore function keys))
                              (push (cons job work) started)
                              job))
        (sb-int:encapsulate 'caldav::org-agenda-file-entries 'cs-once
                            (lambda (function &rest arguments)
                              (incf readings)
                              (apply function arguments)))
        (unwind-protect
             (progn
               (caldav::start-sync nil)
               (destructuring-bind (job . work) (first started)
                 (funcall work job)
                 (is = 1 (loop for p in (caldav::caldav-job-passes job) sum (caldav::calendar-pass-fetched p)))
                 (true (caldav::calendars-file-job-edits job))
                 (is = 1 readings)))
          (sb-int:unencapsulate 'caldav::org-agenda-file-entries 'cs-once)
          (sb-int:unencapsulate 'tuatara:start-job-thread 'cs-once)
          (sb-int:unencapsulate 'caldav::signed-in 'cs-once)
          (let ((b (tuatara.buffer:find-buffer "calendars.org")))
            (when b (tuatara.buffer:buffer-mark-saved b) (tuatara.buffer:kill-buffer b))))))))

(define-test (caldav a-sync-keeps-its-state-off-the-editor-thread)
  ;; what the calendars agree with their servers is written once what a sync fetched is in the file, in the
  ;; background, and no sync starts before it is
  (with-cs-state ()
    (let* ((server (make-cs-server)) (caldav::*account-homes* (make-hash-table :test 'equal))
           (caldav::*sync-job* nil) (here sb-thread:*current-thread*) (writers '()))
      (cs-server-put server "/kiwi/home/walk.ics"
                     (cs-event-text "UID:walk@example.org" "SUMMARY:Walk" "DTSTART;VALUE=DATE:20261120"))
      (let* ((pass (cs-pass server ""))
             (job (caldav::make-caldav-job nil t)))
        (setf (caldav::caldav-job-passes job) (list pass))
        (true (caldav::calendar-pass-kept pass))
        (sb-int:encapsulate 'caldav::write-calendar-state 'cs-off
                            (lambda (function &rest arguments)
                              (push sb-thread:*current-thread* writers)
                              (apply function arguments)))
        (unwind-protect
             (progn
               (caldav::sync-taken-in job nil)
               (loop while (and caldav::*sync-job* (tuatara.runtime:job-running-p caldav::*sync-job*))
                     do (sleep 0.01))
               (tuatara.runtime:take-in-jobs)
               (is = 1 (length writers))
               (false (member here writers))
               (is = 1 (length (nth-value 1 (caldav::read-calendar-state (caldav::calendar-pass-directory pass))))))
          (sb-int:unencapsulate 'caldav::write-calendar-state 'cs-off))))))

(define-test (caldav one-sync-at-a-time)
  ;; a sync asked for while one runs starts no second job; starting one copies no text on the asking thread
  (with-test-directory (dir)
    (let* ((org (namestring (merge-pathnames "calendars.org" dir)))
           (caldav::*caldav-file* org)
           (caldav::*sync-job* nil)
           (here sb-thread:*current-thread*)
           (copied-here 0)
           (release nil))
      (alexandria:write-string-into-file (format nil "* Home~%") org)
      (sb-int:encapsulate 'caldav::sync-work 'cs-held
                          (lambda (function job)
                            (declare (ignore function job))
                            (loop until release do (sleep 0.01))))
      (sb-int:encapsulate 'tuatara.buffer:buffer-string 'cs-here
                          (lambda (function &rest arguments)
                            (when (eq sb-thread:*current-thread* here) (incf copied-here))
                            (apply function arguments)))
      (unwind-protect
           (let ((first (caldav::start-sync t)))
             (true first)
             (is = 0 copied-here)
             (false (caldav::start-sync t))
             (let ((tuatara-user::*caldav-accounts* '((:name "E" :url "https://cal.example.org/" :user "u"))))
               (with-messages-said (said)
                 (caldav::caldav-sync)
                 (true (search "A sync is running" (said)) "~a" (said))))
             (is eq first caldav::*sync-job*)
             (setf release t)
             (loop while (tuatara.runtime:job-running-p first) do (sleep 0.01)))
        (setf release t)
        (sb-int:unencapsulate 'caldav::sync-work 'cs-held)
        (sb-int:unencapsulate 'tuatara.buffer:buffer-string 'cs-here)
        (let ((b (tuatara.buffer:find-buffer "calendars.org")))
          (when b (tuatara.buffer:buffer-mark-saved b) (tuatara.buffer:kill-buffer b)))))))

(define-test (caldav quiet-sync-keeps-your-changes-unsaved)
  ;; events fetched into a calendars' file with changes of yours are put in, not saved, and nothing is asked;
  ;; a quiet sync into a file changed on disk asks nothing either
  (with-test-directory (dir)
    (let* ((org (namestring (merge-pathnames "calendars.org" dir)))
           (caldav::*caldav-file* org)
           (on-disk (format nil "* Home~%"))
           (asked '()))
      (alexandria:write-string-into-file on-disk org)
      (dolist (asker '(tuatara:yes-or-no-p* tuatara:y-or-n-p* tuatara:read-key-choice))
        (sb-int:encapsulate asker 'cs-asked
                            (lambda (function &rest arguments)
                              (declare (ignore function))
                              (push arguments asked)
                              nil)))
      (unwind-protect
           (let ((buffer (caldav::calendars-buffer))
                 (fetched (lambda (text) (concatenate 'string text (format nil "** Walk~%")))))
             (tuatara.buffer:buffer-insert buffer (tuatara.buffer:buffer-size buffer) (format nil "Mine~%"))
             (is eq :not-saved (cs-put-now fetched))
             (true (search "** Walk" (tuatara.buffer:buffer-string buffer)))
             (true (search "Mine" (tuatara.buffer:buffer-string buffer)))
             (is string= on-disk (file-text org))
             (tuatara.buffer:buffer-mark-saved buffer)
             (alexandria:write-string-into-file (format nil "* Home~%Changed on disk~%") org :if-exists :supersede)
             (cs-put-now (lambda (text) (concatenate 'string text (format nil "** Swim~%"))) t)
             (is equal '() asked))
        (dolist (asker '(tuatara:yes-or-no-p* tuatara:y-or-n-p* tuatara:read-key-choice))
          (sb-int:unencapsulate asker 'cs-asked))
        (let ((b (tuatara.buffer:find-buffer "calendars.org")))
          (when b (tuatara.buffer:buffer-mark-saved b) (tuatara.buffer:kill-buffer b)))))))

(defun cs-curl-arguments (url)
  "The arguments CURL-REQUEST gives curl for a GET of URL, as a fake curl
that answers 200 at once records them: a list of strings."
  (with-test-directory (dir)
    (let ((curl (namestring (merge-pathnames "curl" dir)))
          (given (namestring (merge-pathnames "given" dir))))
      (alexandria:write-string-into-file
       (format nil "#!/bin/sh~%printf '%s\\n' \"$@\" > '~a'~%cat > /dev/null~%printf '\\n200\\n'~%" given)
       curl)
      (sb-posix:chmod curl #o755)
      (with-environment-variable ("PATH" (format nil "~a:/usr/bin:/bin" (string-right-trim "/" (namestring dir))))
        (ignore-errors (caldav::curl-request "GET" url)))
      (uiop:read-file-lines given))))

(define-test (caldav requests-not-globbed)
  ;; a web address holding brackets or braces is one request, never a range curl spreads into several
  (let ((arguments (cs-curl-arguments "https://cal.example.invalid/a[1-2].ics")))
    (true (member "--globoff" arguments :test #'string=) "~s" arguments)
    (is string= "https://cal.example.invalid/a[1-2].ics" (car (last arguments)))))

(define-test (caldav requests-here-not-through-a-proxy)
  ;; a proxy the environment names is passed by for this machine, its password in clear otherwise; a
  ;; server elsewhere is left to the proxy settings
  (let ((here (cs-curl-arguments "http://localhost:37358/kiwi/"))
        (there (cs-curl-arguments "https://cal.example.invalid/")))
    (true (search '("--noproxy" "*") here :test #'string=) "~s" here)
    (false (member "--noproxy" there :test #'string=) "~s" there)))

(defun cs-calls (name function)
  "How many times the function NAME was called while FUNCTION ran, and what
FUNCTION gave: two values."
  (let ((calls 0) (result nil))
    (sb-int:encapsulate name 'cs-calls (lambda (f &rest arguments) (incf calls) (apply f arguments)))
    (unwind-protect (setf result (funcall function))
      (sb-int:unencapsulate name 'cs-calls))
    (values calls result)))

(defun cs-never-yearly (count &key (first 0))
  "The lines of COUNT events whose yearly rule, begun in year 1 and counted,
never gives a time (the 30th of February), their UIDs numbered from FIRST."
  (loop for i from first below (+ first count)
        append (list "BEGIN:VEVENT" (format nil "UID:never-~d@example.org" i) "SUMMARY:Never"
                     "DTSTART;VALUE=DATE:00010101" "RRULE:FREQ=YEARLY;COUNT=5;BYMONTH=2;BYMONTHDAY=30" "END:VEVENT")))

(define-test (caldav rule-steps-bounded)
  ;; the days the rules of a file look at are bounded, however few periods they have
  (let ((caldav::*icalendar-most-steps-together* 50000))
    (true (<= (cs-calls 'caldav::day-allowed
                        (lambda () (caldav::calendar-entries (apply #'cs-calendar (cs-never-yearly 20))
                                                             :zone (cs-zone) :now (cs-now))))
              (+ 50000 366)))
    ;; a file of many calendars shares one bound
    (with-cs-state ()
      (let* ((text (apply #'concatenate 'string
                          (loop for i below 10
                                collect (apply #'cs-ical-lines
                                               (append '("BEGIN:VCALENDAR" "VERSION:2.0")
                                                       (cs-never-yearly 1 :first i)
                                                       '("END:VCALENDAR"))))))
             (caldav::*transport* (lambda (method url &key &allow-other-keys)
                                    (declare (ignore method url))
                                    (values 200 '() text))))
        (multiple-value-bind (checks count)
            (cs-calls 'caldav::day-allowed
                      (lambda () (caldav::fetch-subscription '(:name "Feed" :url "https://cal.example.invalid/f.ics")
                                                             :zone (cs-zone) :now (cs-now))))
          (is = 10 count)
          (true (<= checks (+ 50000 366)))
          (dolist (path (list (caldav::subscription-file '(:name "Feed" :url "https://cal.example.invalid/f.ics") "org")
                              (caldav::subscription-file '(:name "Feed" :url "https://cal.example.invalid/f.ics")
                                                         "answer")))
            (ignore-errors (tuatara:remove-file path)))))))
  ;; a time zone's observance of many rules: a few of them read
  (let ((zone (first (caldav::ical-components-of
                      (apply #'cs-calendar "BEGIN:VTIMEZONE" "TZID:Many" "BEGIN:STANDARD" "DTSTART:19700101T030000"
                             "TZOFFSETFROM:+0200" "TZOFFSETTO:+0100"
                             (append (loop for m from 1 to 12
                                           collect (format nil "RRULE:FREQ=YEARLY;BYMONTH=~d;BYDAY=-1SU" m))
                                     '("END:STANDARD" "END:VTIMEZONE")))
                      "VTIMEZONE"))))
    (true (<= (cs-calls 'caldav::recur-expand (lambda () (caldav::vtimezone-zone zone))) 4))))

(define-test (caldav sync-failing-after-a-put-keeps-it)
  ;; a sync that fails after sending a new entry keeps its UID and state: the next sync sends no second copy
  (with-cs-state ()
    (let* ((server (make-cs-server))
           (url "https://cal.example.org/kiwi/home/")
           (text (format nil "* Home~%:PROPERTIES:~%:CALENDAR: ~a~%:END:~%** Walk~%<2026-11-21 Sat>~%" url))
           (good (cs-transport server))
           (fail-fetch t)
           (account '(:name "Home" :url "https://cal.example.org/" :user "kiwi" :password "p\"w")))
      (cs-server-put server "/kiwi/home/other.ics"
                     (cs-event-text "UID:other@example.org" "SUMMARY:Other" "DTSTART;VALUE=DATE:20261120"))
      (flet ((sync-once ()
               ;; as the sync's job does: the pass is had whether the calendar's sync ends or fails
               (let* ((caldav::*transport*
                        (lambda (method url &rest rest &key body &allow-other-keys)
                          (if (and fail-fetch (string= method "REPORT") (search "calendar-multiget" body))
                              (caldav::caldav-fail "~a not reached: timed out" url)
                              (apply good method url rest))))
                      (sections (caldav::calendar-sections text (caldav::file-entries text)))
                      (passes (loop for c in (caldav::account-calendars account)
                                    collect (let ((pass (caldav::calendar-pass-for c)))
                                              (ignore-errors
                                               (caldav::sync-calendar account c
                                                                      (caldav::section-of sections (getf c :url))
                                                                      :zone (cs-zone) :now (cs-now) :pass pass))
                                              pass))))
                 (setf text (cs-taken-in text passes))))
             (walks ()
               (loop for v being the hash-values of (cs-server-events server)
                     count (search "SUMMARY:Walk" (cdr v)))))
        (sync-once)
        (is = 1 (walks))
        (true (search ":UID:" text))
        (sync-once)
        (is = 1 (walks))
        (setf fail-fetch nil)
        (sync-once)
        (is = 1 (walks))
        (true (search "** Other" text))))))

(defun cs-rule-days (calendar from days)
  "The day numbers CALENDAR's occurrences fall on, on the tests' clock, in the
DAYS days from the universal time FROM, each once."
  (let ((zone (cs-zone)))
    (remove-duplicates
     (loop for o in (caldav::icalendar-occurrences calendar from (+ from (* 86400 days)) :zone zone)
           collect (floor (tuatara:zone-local-time zone (caldav::ical-occurrence-start o)) 86400)))))

(defun cs-org-days (stamp first days)
  "The day numbers the timestamp STAMP says, from the day number FIRST, in the
DAYS days from it: by its rule, or its own day when it has none."
  (if (tuatara:org-rule-text-p stamp)
      (let ((rule (tuatara:org-read-rule stamp)))
        (loop with day = first
              for next = (tuatara:org-rule-next rule day)
              while (and next (< next (+ first days)))
              collect next
              do (setf day (1+ next))))
      (list (tuatara:org-ts-get (tuatara:org-read-ts stamp) :day-number))))

(defun cs-days-written (rule start &optional (days 400))
  "For an event at START, a local time on the tests' clock as a calendar file
writes it, with the rule of recurrence RULE: the days its entry's timestamp
says and the days its rule gives, from START for DAYS days, two lists."
  (let* ((calendar (cs-calendar "BEGIN:VEVENT" "UID:days@example.org" "SUMMARY:Days"
                                (format nil "DTSTART;TZID=Europe/Stockholm:~a" start)
                                (format nil "RRULE:~a" rule) "END:VEVENT"))
         (time (caldav::read-ical-time start "Europe/Stockholm"))
         (entry (cs-titled "Days" (nth-value 1 (cs-entries calendar))))
         (stamp (first (tuatara:agenda-entry-get entry :stamps))))
    (values (sort (cs-org-days stamp (caldav::ical-time-day time) days) #'<)
            (sort (cs-rule-days calendar
                                (tuatara:zone-universal-time (cs-zone) (caldav::ical-local time))
                                days)
                  #'<))))

(define-test (caldav weekly-rules-in-their-weeks)
  ;; every N weeks on several weekdays: Org's days are the rule's, a weekday earlier in the week than the first
  ;; day's in the rule's next week of its own
  (dolist (case '(("FREQ=WEEKLY;INTERVAL=2;BYDAY=MO,WE" "20261104T090000")
                  ("FREQ=WEEKLY;INTERVAL=3;BYDAY=TU,TH" "20261105T090000")
                  ("FREQ=WEEKLY;INTERVAL=2;BYDAY=SU,WE;WKST=SU" "20261104T090000")
                  ("FREQ=WEEKLY;INTERVAL=2;BYDAY=WE,FR" "20261104T090000")))
    (multiple-value-bind (org rule) (apply #'cs-days-written case)
      (is equal rule org "~a" (first case))))
  ;; the other way: Org's every two weeks on Monday and Wednesday, from a Wednesday, sent as the same days
  (let* ((stamp "<%%(or (diary-cyclic 14 11 9 2026) (diary-cyclic 14 11 4 2026)) 09:00>")
         (entry (second (tuatara:org-agenda-file-entries "/x/a.org" (format nil "* Calendar~%** Shift~%~a~%" stamp))))
         (calendar (caldav::components-calendar (cs-sent entry) nil))
         (first (tuatara:day-number 2026 11 4)))
    (is equal (cs-org-days stamp first 400)
        (sort (cs-rule-days calendar (tuatara:zone-universal-time (cs-zone) (* 86400 first)) 400) #'<))))

(define-test (caldav until-earlier-in-the-day)
  ;; a rule ending earlier in its last day than its times: Org ends with the rule's last time, not a day after
  (multiple-value-bind (org rule) (cs-days-written "FREQ=DAILY;UNTIL=20261110T070000Z" "20261104T090000")
    (is equal rule org))
  (multiple-value-bind (org rule) (cs-days-written "FREQ=DAILY;UNTIL=20261110T080000Z" "20261104T090000")
    (is equal rule org)))

(define-test (caldav two-events-of-one-uid)
  ;; two events of one UID, as some public calendars hold: an entry each, in order, each with its own day and
  ;; neither said to be written out
  (let* ((calendar (cs-calendar "BEGIN:VEVENT" "UID:same@example.org" "DTSTART;VALUE=DATE:20261201" "SUMMARY:First"
                                "END:VEVENT"
                                "BEGIN:VEVENT" "UID:same@example.org" "DTSTART;VALUE=DATE:20261205" "SUMMARY:Second"
                                "END:VEVENT"))
         (text (cs-entries calendar)))
    (is equal '("First" "Second")
        (mapcar (lambda (g) (caldav::ical-value-of (first g) "SUMMARY")) (caldav::uid-groups calendar)))
    (true (search (format nil "** First~%:PROPERTIES:~%:UID: same@example.org~%:END:~%<2026-12-01 Tue>") text))
    (true (search (format nil "** Second~%:PROPERTIES:~%:UID: same@example.org~%:END:~%<2026-12-05 Sat>") text))
    (false (search ":RRULE:" text))))

(define-test (caldav several-times-of-an-entry)
  ;; an entry of three times, two on one day, one longer: one event of one UID, its other times added dates
  ;; (RDATE), sent in one request; when the server's copy changes, the entry written back with all three
  (with-cs-state ()
    (let* ((server (make-cs-server))
           (url "https://cal.example.org/kiwi/home/")
           (text (format nil "* Home~%:PROPERTIES:~%:CALENDAR: ~a~%:END:~%** Fair~%<2026-11-23 Mon 09:00-10:00>~%~
                              <2026-11-24 Tue 09:00-10:00>~%<2026-11-24 Tue 15:00-17:00>~%" url)))
      (setf text (cs-sync server text))
      (is = 1 (cs-puts server))
      (is = 1 (hash-table-count (cs-server-events server)))
      (let* ((path (loop for p being the hash-keys of (cs-server-events server) return p))
             (copy (cdr (gethash path (cs-server-events server))))
             (events (caldav::calendar-events (first (caldav::icalendar-read copy)))))
        (is = 1 (length events))
        (is string= "DTSTART;TZID=Europe/Stockholm:20261123T090000" (cs-property-line (first events) "DTSTART"))
        (is equal '("RDATE;TZID=Europe/Stockholm:20261124T090000"
                    "RDATE;VALUE=PERIOD;TZID=Europe/Stockholm:20261124T150000/20261124T170000")
            (mapcar #'caldav::property-line (caldav::ical-properties-of (first events) "RDATE")))
        ;; changed on the server: its title, the times as they were
        (cs-server-put server path (cl-ppcre:regex-replace "SUMMARY:Fair" copy "SUMMARY:Fair day"))
        (setf text (cs-sync server text))
        (true (search "** Fair day" text) "~a" text)
        (true (search "<2026-11-23 Mon 09:00-10:00>" text))
        (true (search "<2026-11-24 Tue 09:00-10:00>" text))
        (true (search "<2026-11-24 Tue 15:00-17:00>" text))
        ;; nothing changed here since: nothing sent
        (setf text (cs-sync server text))
        (is = 0 (cs-puts server))))))

(define-test (caldav added-dates-as-timestamps)
  ;; an event of another calendar with added dates: one entry of all its times, one cancelled left out and one
  ;; moved where it went, and read back as the same times
  (let* ((calendar (cs-calendar "BEGIN:VEVENT" "UID:fair@example.org" "SUMMARY:Fair"
                                "DTSTART;TZID=Europe/Stockholm:20261123T090000"
                                "DTEND;TZID=Europe/Stockholm:20261123T100000"
                                "RDATE;TZID=Europe/Stockholm:20261124T090000,20261125T090000,20261126T090000"
                                "RDATE;VALUE=PERIOD:20261127T140000Z/PT2H"
                                "EXDATE;TZID=Europe/Stockholm:20261125T090000" "END:VEVENT"
                                "BEGIN:VEVENT" "UID:fair@example.org"
                                "RECURRENCE-ID;TZID=Europe/Stockholm:20261126T090000"
                                "DTSTART;TZID=Europe/Stockholm:20261126T130000"
                                "DTEND;TZID=Europe/Stockholm:20261126T140000" "SUMMARY:Fair" "END:VEVENT")))
    (multiple-value-bind (text entries) (cs-entries calendar)
      (false (search ":RRULE:" text) "~a" text)
      (is equal '("<2026-11-23 Mon 09:00-10:00>" "<2026-11-24 Tue 09:00-10:00>" "<2026-11-26 Thu 13:00-14:00>"
                  "<2026-11-27 Fri 15:00-17:00>")
          (sort (copy-list (tuatara:agenda-entry-get (cs-titled "Fair" entries) :stamps)) #'string<))
      ;; read back against the calendar's copy: its times hold, kept as the calendar wrote them
      (let ((sent (cs-sent (cs-titled "Fair" entries) :agreed calendar)))
        (is = 2 (length sent))
        (is equal (mapcar #'caldav::property-line (caldav::ical-properties-of (first (caldav::calendar-events calendar))
                                                                              "RDATE"))
            (mapcar #'caldav::property-line (caldav::ical-properties-of (first sent) "RDATE"))))))
  ;; a time that repeats other than the first is no event a calendar can take
  (let ((entry (second (tuatara:org-agenda-file-entries
                        "/x/a.org" (format nil "* Calendar~%** Odd~%<2026-11-23 Mon>~%<2026-11-30 Mon +1w>~%")))))
    (is string= "only the first of an entry's times may repeat"
        (handler-case (progn (cs-sent entry) "sent") (caldav::entry-error (e) (caldav::entry-error-text e))))))

(define-test (caldav old-events-of-several-times-read-whole)
  ;; a calendar file an older caldav wrote, an event for each of an entry's times: one entry of them all, sent
  ;; back as one event with added dates at the next sync
  (with-cs-state ()
    (let* ((server (make-cs-server))
           (url "https://cal.example.org/kiwi/home/")
           (text (format nil "* Home~%:PROPERTIES:~%:CALENDAR: ~a~%:END:~%" url)))
      (cs-server-put server "/kiwi/home/fair.ics"
                     (cs-ical-lines "BEGIN:VCALENDAR" "VERSION:2.0"
                                    "BEGIN:VEVENT" "UID:fair@tuatara" "SUMMARY:Fair"
                                    "DTSTART;VALUE=DATE:20261123" "DTEND;VALUE=DATE:20261124" "END:VEVENT"
                                    "BEGIN:VEVENT" "UID:fair@tuatara-20261124" "SUMMARY:Fair"
                                    "DTSTART;VALUE=DATE:20261124" "DTEND;VALUE=DATE:20261125" "END:VEVENT"
                                    "END:VCALENDAR"))
      (setf text (cs-sync server text))
      (true (search (format nil "<2026-11-23 Mon>~%<2026-11-24 Tue>") text) "~a" text)
      (setf text (cs-sync server text))
      (let ((events (caldav::calendar-events
                     (first (caldav::icalendar-read (cdr (gethash "/kiwi/home/fair.ics" (cs-server-events server))))))))
        (is equal '("fair@tuatara") (mapcar (lambda (e) (caldav::ical-value-of e "UID")) events))
        (is string= "RDATE;VALUE=DATE:20261124" (cs-property-line (first events) "RDATE"))))))

(define-test (caldav new-entries-of-one-heading)
  ;; two new entries named alike: each given its own UID, and no third event made
  (with-cs-state ()
    (let* ((server (make-cs-server))
           (url "https://cal.example.org/kiwi/home/")
           (text (format nil "* Home~%:PROPERTIES:~%:CALENDAR: ~a~%:END:~%** Gym~%<2026-11-23 Mon 18:00>~%~
                              ** Gym~%<2026-11-25 Wed 18:00>~%" url)))
      (dotimes (i 3) (setf text (cs-sync server text)))
      (is = 2 (hash-table-count (cs-server-events server)))
      (let ((uids (loop for e in (caldav::file-entries text)
                        for uid = (caldav::entry-property e "UID")
                        when uid collect uid)))
        (is = 2 (length uids))
        (is = 2 (length (remove-duplicates uids :test #'string=)))))))

(define-test (caldav uid-written-in-the-first-drawer)
  ;; a UID goes into the entry's own drawer alone, not into a drawer quoted further down
  (let ((text (caldav::with-uid (format nil "** Talk~%:PROPERTIES:~%:LOCATION: Hall~%:END:~%<2026-11-23 Mon>~%~
                                             #+begin_example~%:PROPERTIES:~%:END:~%#+end_example~%")
                                "talk@example.org")))
    (is = 1 (cs-count-lines "^:UID: talk@example.org$" text))
    (true (search (format nil "** Talk~%:PROPERTIES:~%:UID: talk@example.org~%:LOCATION: Hall~%") text))))

(define-test (caldav range-of-days-by-rule)
  ;; a date by rule that is a range of days alone: every day of it
  (let* ((entry (second (tuatara:org-agenda-file-entries
                         "/x/a.org" (format nil "* Calendar~%** Camp~%<%%(diary-block 11 4 2026 11 9 2026)>~%"))))
         (event (first (cs-sent entry))))
    (is string= "DTSTART;VALUE=DATE:20261104" (cs-property-line event "DTSTART"))
    (is string= "RRULE:FREQ=DAILY;UNTIL=20261109" (cs-property-line event "RRULE"))))

(define-test (caldav unreadable-entry-leaves-the-others)
  ;; an entry that cannot be read as an event is said, and the calendar's other entries are sent all the same
  (with-cs-state ()
    (let* ((server (make-cs-server))
           (url "https://cal.example.org/kiwi/home/")
           (text (format nil "* Home~%:PROPERTIES:~%:CALENDAR: ~a~%:END:~%** Bad~%<2026-11-23 Mon>~%~
                              ** Good~%<2026-11-24 Tue>~%" url)))
      (sb-int:encapsulate 'caldav::entry-components 'cs-bad
                          (lambda (f entry &rest arguments)
                            (if (string= (tuatara:agenda-entry-get entry :title) "Bad")
                                (error "unreadable")
                                (apply f entry arguments))))
      (unwind-protect
           (let ((pass (cs-pass server text)))
             (is = 1 (caldav::calendar-pass-sent pass))
             (true (find-if (lambda (f) (search "Bad could not be read" f)) (caldav::calendar-pass-failed pass))))
        (sb-int:unencapsulate 'caldav::entry-components 'cs-bad)))))

(defun cs-forget-subscription (subscription)
  "Remove the files of SUBSCRIPTION from the tests' cache."
  (dolist (ending '("org" "answer"))
    (ignore-errors (tuatara:remove-file (caldav::subscription-file subscription ending)))))

(define-test (caldav subscription-asked-whether-changed)
  ;; a subscription is asked whether it changed since its copy: unchanged, nothing is fetched or written; its
  ;; text the same, nothing is written; a sync on its own asks for it once an hour
  (with-cs-state ()
    (let* ((feed (cs-ical-lines "BEGIN:VCALENDAR" "VERSION:2.0" "BEGIN:VEVENT" "UID:h@example.org"
                                "SUMMARY:Holiday" "DTSTART;VALUE=DATE:20261225" "END:VEVENT" "END:VCALENDAR"))
           (subscription '(:name "Holidays" :url "https://cal.example.invalid/h.ics"))
           (asked '())
           (etag "\"1\"")
           (caldav::*transport* (lambda (method url &key headers &allow-other-keys)
                                  (declare (ignore method url))
                                  (push (cdr (assoc "If-None-Match" headers :test #'string-equal)) asked)
                                  (if (equal (first asked) etag)
                                      (values 304 '() "")
                                      (values 200 (and etag (list (cons "etag" etag))) feed))))
           (written 0))
      ;; the cache is the tests' own, kept from one run to the next
      (cs-forget-subscription subscription)
      (sb-int:encapsulate 'tuatara:replace-file 'cs-written
                          (lambda (function path &rest arguments)
                            (when (search "subscriptions" (princ-to-string path)) (incf written))
                            (apply function path arguments)))
      (unwind-protect
           (progn
             (is = 1 (caldav::fetch-subscription subscription :zone (cs-zone) :now (cs-now)))
             (is = 2 written)
             (true (search "* Holiday" (tuatara:file-text (caldav::subscription-file subscription "org"))))
             ;; unchanged: asked with its entity tag, answered 304
             (is = 1 (caldav::fetch-subscription subscription :zone (cs-zone) :now (cs-now)))
             (is equal etag (first asked))
             (is = 2 written)
             ;; a server that keeps no entity tags, its text the same: nothing written
             (setf etag nil)
             (is = 1 (caldav::fetch-subscription subscription :zone (cs-zone) :now (cs-now)))
             (is = 3 written))
        (sb-int:unencapsulate 'tuatara:replace-file 'cs-written)
        (cs-forget-subscription subscription))
      (let ((caldav::*subscriptions-asked* (make-hash-table :test 'equal)))
        (true (caldav::subscription-due-p subscription 1000000))
        (setf (gethash (getf subscription :url) caldav::*subscriptions-asked*) 1000000)
        (false (caldav::subscription-due-p subscription (+ 1000000 600)))
        (true (caldav::subscription-due-p subscription (+ 1000000 3600)))))))

(define-test (caldav idle-sync-reads-nothing)
  ;; the calendars' file as the last sync that had nothing to send left it, and the server saying nothing
  ;; changed: the sync reads neither the file nor the calendar's state; once the server changes, it syncs
  (with-cs-state ()
    (let* ((server (make-cs-server))
           (url "https://cal.example.org/kiwi/home/")
           (inner (cs-transport server))
           (caldav::*transport*
             (lambda (method url &rest rest &key body &allow-other-keys)
               (multiple-value-bind (status headers answer) (apply inner method url rest)
                 (values status headers
                         (if (and (string= method "PROPFIND") (search "resourcetype/><d:displayname" body))
                             (cl-ppcre:regex-replace
                              "</d:displayname>" answer
                              (format nil "</d:displayname><cs:getctag xmlns:cs=\"http://calendarserver.org/ns/\">~
                                           c~d</cs:getctag>" (cs-server-token server)))
                             answer)))))
           (tuatara-user::*caldav-accounts* '((:name "Home" :url "https://cal.example.org/" :user "kiwi"
                                               :password-command "printf %s 'p\"w'")))
           (tuatara-user::*caldav-subscriptions* '())
           (caldav::*quiet-calendars* (make-hash-table :test 'equal))
           (caldav::*account-homes* (make-hash-table :test 'equal))
           (states 0))
      (cs-server-put server "/kiwi/home/walk.ics"
                     (cs-event-text "UID:walk@example.org" "SUMMARY:Walk" "DTSTART;VALUE=DATE:20261120"))
      (let* ((account '(:name "Home" :url "https://cal.example.org/" :user "kiwi" :password "p\"w"))
             (text (format nil "* Home~%:PROPERTIES:~%:CALENDAR: ~a~%:END:~%" url))
             (pass nil))
        ;; two syncs as the command's, with this server's tags: the second has nothing to send or fetch
        (dotimes (i 2)
          (let ((sections (caldav::calendar-sections text (caldav::file-entries text)))
                (calendar (first (caldav::account-calendars account))))
            (setf pass (caldav::sync-calendar account calendar (caldav::section-of sections url)
                                              :zone (cs-zone) :now (cs-now)))
            (setf text (cs-taken-in text (list pass)))))
        ;; as the sync's taking in notes a calendar whose pass ended whole
        (true (caldav::calendar-pass-whole pass))
        (setf (gethash url caldav::*quiet-calendars*)
              (cons (caldav::calendar-pass-ctag pass) (caldav::calendar-pass-missing pass)))
        (sb-int:encapsulate 'caldav::read-calendar-state 'cs-states
                            (lambda (function &rest arguments) (incf states) (apply function arguments)))
        (unwind-protect
             (flet ((idle-job (text)
                      (let ((job (caldav::make-caldav-job nil t)))
                        (setf (caldav::caldav-job-idle job) t
                              (caldav::calendars-file-job-before job) (list 1 nil text))
                        (setf (cs-server-requests server) '())
                        (caldav::sync-work job)
                        job)))
               ;; no text given: reading it would fail
               (let ((job (idle-job nil)))
                 (is equal '() (caldav::caldav-job-failed job))
                 (is = 0 states)
                 (false (find "REPORT" (cs-server-requests server) :key #'first :test #'string=)))
               (cs-server-put server "/kiwi/home/swim.ics"
                              (cs-event-text "UID:swim@example.org" "SUMMARY:Swim" "DTSTART;VALUE=DATE:20261121"))
               (let ((job (idle-job text)))
                 (is equal '() (caldav::caldav-job-failed job))
                 (is = 1 states)
                 (is = 1 (caldav::calendar-pass-fetched (first (caldav::caldav-job-passes job))))))
          (sb-int:unencapsulate 'caldav::read-calendar-state 'cs-states))))))

(define-test (caldav deleted-by-the-account-holding-them)
  ;; events deleted here, of two accounts on one server: each deleted by its own account, signed in once each,
  ;; each calendar's state written once; a refusal said as one, not as a change
  (with-cs-state ()
    (let* ((deleted '())
           (caldav::*transport*
             (lambda (method url &key body user &allow-other-keys)
               (let ((path (caldav::url-path url)))
                 (cond ((string= method "DELETE")
                        (push (list user path) deleted)
                        (if (search "refused" path) (values 403 '() "") (values 204 '() "")))
                       ((search "current-user-principal" body)
                        (values 207 '() (cs-multistatus
                                         (cs-ok path (format nil "<d:current-user-principal><d:href>/~a/</d:href>~
                                                                  </d:current-user-principal>" user)))))
                       ((search "calendar-home-set" body)
                        (values 207 '() (cs-multistatus
                                         (cs-ok path (format nil "<c:calendar-home-set><d:href>/~a/</d:href>~
                                                                  </c:calendar-home-set>" user)))))
                       (t (values 207 '() (cs-multistatus
                                           (cs-ok (format nil "/~a/home/" user)
                                                  "<d:resourcetype><d:collection/><c:calendar/></d:resourcetype>"))))))))
           (tuatara-user::*caldav-accounts*
             '((:name "Kiwi" :url "https://cal.example.org/" :user "kiwi" :password-command "printf %s k")
               (:name "Weka" :url "https://cal.example.org/" :user "weka" :password-command "printf %s w")))
           (caldav::*account-homes* (make-hash-table :test 'equal))
           (missing (loop for (user name) in '(("weka" "a") ("kiwi" "b") ("weka" "refused") ("weka" "c"))
                          for url = (format nil "https://cal.example.org/~a/home/" user)
                          for directory = (caldav::calendar-directory url)
                          collect (list directory
                                        (caldav::make-agreed (format nil "~a~a.ics" url name) "\"1\""
                                                             (format nil "~a.ics" name) name)
                                        url)))
           (job (caldav::make-calendar-delete-job nil missing)))
      (loop for (directory agreed) in missing
            do (multiple-value-bind (token events) (caldav::read-calendar-state directory)
                 (caldav::write-calendar-state directory token (cons agreed events))))
      (multiple-value-bind (sign-ins) (cs-calls 'caldav::signed-in
                                                (lambda ()
                                                  (multiple-value-bind (writes)
                                                      (cs-calls 'caldav::write-calendar-state
                                                                (lambda () (caldav::delete-missing-work job)))
                                                    (is = 2 writes))))
        (is = 2 sign-ins))
      (is equal '(("kiwi" "/kiwi/home/b.ics") ("weka" "/weka/home/a.ics") ("weka" "/weka/home/c.ics")
                  ("weka" "/weka/home/refused.ics"))
          (sort (copy-list deleted) #'string< :key (lambda (d) (format nil "~{~a~}" d))))
      (is equal '("refused: the server refused its deletion (403)") (caldav::calendar-delete-job-failed job))
      (is equal '("refused")
          (mapcar #'caldav::agreed-uid
                  (nth-value 1 (caldav::read-calendar-state
                                (caldav::calendar-directory "https://cal.example.org/weka/home/"))))))))

(define-test (caldav own-machine-however-spelled)
  ;; this machine by any spelling: http allowed to it, and no redirect from elsewhere to it
  (dolist (host '("localhost" "LocalHost:8080" "localhost." "cal.localhost" "127.0.0.1" "127.0.0.2:5232" "127.1"
                  "2130706433" "0x7f000001" "0177.0.0.1" "0.0.0.0" "[::1]" "[::1]:5232" "[0:0:0:0:0:0:0:1]"
                  "[::ffff:127.0.0.1]" "[::ffff:7f00:1]" "[::]"))
    (true (caldav::own-machine-p host) "~a" host)
    (false (caldav::redirect-allowed-p "https://cal.example.org/" (format nil "https://~a/x" host)) "~a" host))
  ;; nor by a user's name before it, which one program reads as part of the host and another not
  (dolist (url '("https://x@127.0.0.1:631/" "https://x@localhost/" "https://x@[::1]/" "https://a@b@127.0.0.1/"
                 "http://x:y@localhost:5232/"))
    (false (caldav::url-parts url) "~a" url)
    (false (caldav::url-allowed-p url) "~a" url)
    (false (caldav::redirect-allowed-p "https://cal.example.org/" url) "~a" url)
    (false (caldav::redirect-allowed-p "https://cal.example.org/" (caldav::url-joined "https://cal.example.org/a/" url))
           "~a" url))
  (dolist (host '("cal.example.org" "128.0.0.1" "10.0.0.1" "[2001:db8::1]" "[::ffff:10.0.0.1]" "localhost.example.org"
                  "127.0.0.1.example.org" "[::2]" "256.0.0.1"))
    (false (caldav::own-machine-p host) "~a" host)))

(define-test (caldav place-and-uid-kept-from-markup)
  ;; a calendar's place and UID are written kept from markup, as its title is, and read back as they were
  (let ((place "[[https://evil.example/login][Room 5]] @@latex:\\input{x}@@ {{{m}}}")
        (uid "[[https://evil.example/u][id]]"))
    (multiple-value-bind (text entries)
        (cs-entries (cs-calendar "BEGIN:VEVENT" (format nil "UID:~a" uid) "SUMMARY:Talk"
                                 (format nil "LOCATION:~a" (caldav::content-text-escaped place))
                                 "DTSTART;VALUE=DATE:20261120" "END:VEVENT"))
      (false (search "[[" text) "~a" text)
      (false (search "@@latex" text))
      (false (search "{{{" text))
      (let ((entry (cs-titled "Talk" entries)))
        (is string= place (caldav::entry-property entry "LOCATION"))
        (is string= uid (caldav::entry-property entry "UID"))
        (is string= (format nil "LOCATION:~a" (caldav::content-text-escaped place))
            (cs-property-line (first (cs-sent entry)) "LOCATION"))))))

(define-test (caldav stale-change-worked-out-again-in-the-background)
  ;; what a job worked out, the calendars' file changed meanwhile: worked out again by a job's work, never on
  ;; the thread that puts it in, and put in once that ends
  (with-test-directory (dir)
    (let* ((org (namestring (merge-pathnames "calendars.org" dir)))
           (caldav::*caldav-file* org)
           (here sb-thread:*current-thread*)
           (changed-here 0)
           (started '())
           (outcome :none))
      (alexandria:write-string-into-file (format nil "* Home~%") org)
      (sb-int:encapsulate 'tuatara:start-job-thread 'cs-held
                          (lambda (function job work &rest keys)
                            (declare (ignore function keys))
                            (push (cons job work) started)
                            job))
      (unwind-protect
           (let* ((buffer (caldav::calendars-buffer))
                  (change (lambda (text)
                            (when (eq sb-thread:*current-thread* here) (incf changed-here))
                            (concatenate 'string text (format nil "** Walk~%"))))
                  (job (caldav::make-calendar-import-job buffer "/x.ics" nil))
                  (caldav::*sync-job* job))
             (caldav::note-calendars-file job buffer)
             (caldav::prepare-calendars-change job change)
             (setf changed-here 0)
             (tuatara.buffer:buffer-insert buffer 0 (format nil "# a line of yours~%"))
             (is eq :later (caldav::put-into-calendars change job nil (lambda (put) (setf outcome put))))
             (is = 0 changed-here)
             (is = 1 (length started))
             (destructuring-bind (redo . work) (first started)
               (is eq redo caldav::*sync-job*)
               (sb-thread:join-thread (sb-thread:make-thread (lambda () (funcall work redo))))
               (caldav::job-take-in redo))
             (is = 0 changed-here)
             (is eq :not-saved outcome)
             (true (search "** Walk" (tuatara.buffer:buffer-string buffer)))
             (true (search "# a line of yours" (tuatara.buffer:buffer-string buffer))))
        (sb-int:unencapsulate 'tuatara:start-job-thread 'cs-held)
        (let ((b (tuatara.buffer:find-buffer "calendars.org")))
          (when b (tuatara.buffer:buffer-mark-saved b) (tuatara.buffer:kill-buffer b)))))))

(define-test (caldav rule-and-address-numbers-refused-unread)
  ;; a number of very many digits in a rule or an address is refused unread, never parsed for minutes
  (let ((digits (make-string 400000 :initial-element #\7))
        (start (get-internal-real-time)))
    (dolist (rule (list (format nil "FREQ=DAILY;INTERVAL=~a" digits) (format nil "FREQ=DAILY;COUNT=~a" digits)
                        (format nil "FREQ=DAILY;BYHOUR=~a" digits) (format nil "FREQ=MONTHLY;BYDAY=~aMO" digits)))
      (false (caldav::read-ical-recur rule)))
    (false (caldav::ipv4-number digits))
    (false (caldav::ipv4-number (concatenate 'string "0x" digits)))
    (false (caldav::own-machine-p (concatenate 'string "0" digits)))
    (true (< (- (get-internal-real-time) start) internal-time-units-per-second)))
  ;; numbers too long for a rule are no rule, though their value would fit
  (false (caldav::read-ical-recur "FREQ=DAILY;INTERVAL=00000000002"))
  (false (caldav::read-ical-recur "FREQ=DAILY;COUNT=12345678901"))
  (false (caldav::read-ical-recur "FREQ=MONTHLY;BYMONTHDAY=0000000001")))

(define-test (caldav subscriptions-of-one-name-apart)
  ;; two subscriptions of one name at two addresses keep their files apart, each listed in the agenda once
  (let ((one '(:name "Holidays" :url "https://a.example.org/h.ics"))
        (two '(:name "Holidays" :url "https://b.example.org/h.ics")))
    (dolist (ending '("org" "answer"))
      (false (equal (caldav::subscription-file one ending) (caldav::subscription-file two ending))))
    (true (search "Holidays" (caldav::subscription-file one "org")))))

(define-test (caldav whole-day-times-worked-out-once)
  ;; the occurrences of a whole-day rule are put in order by times worked out once each, not at every comparison
  (let ((calendar (cs-calendar "BEGIN:VEVENT" "UID:daily" "DTSTART;VALUE=DATE:20260101" "RRULE:FREQ=DAILY"
                               "SUMMARY:Each day" "END:VEVENT"))
        (from (* 86400 (tuatara:day-number 2026 1 1))))
    (multiple-value-bind (calls found)
        (cs-calls 'tuatara:zone-universal-time
                  (lambda () (caldav::icalendar-occurrences calendar from (+ from (* 86400 2000)) :zone (cs-zone))))
      (true (>= (length found) 2000))
      (true (<= calls (* 2 (length found))) "~d calls" calls))))

(define-test (caldav empty-line-goes-on-nothing)
  ;; a line beginning with a blank after an empty line is a line of its own, not one going on the empty line
  (let ((lines '()))
    (caldav::map-unfolded-lines (lambda (line number) (push (list number line) lines))
                                (format nil "BEGIN:VEVENT~%~% X-A:1~%SUMMARY:a~% b~%END:VEVENT~%"))
    (is equal '((1 "BEGIN:VEVENT") (3 " X-A:1") (4 "SUMMARY:ab") (6 "END:VEVENT")) (nreverse lines))))

(define-test (caldav one-zone-for-utc-times)
  ;; every time in UTC is in one zone, so that one already on its clock is not worked out again
  (let ((a (caldav::universal-ical-time 3000000000)) (b (caldav::universal-ical-time 3100000000))
        (none (lambda (name) (declare (ignore name)) nil)))
    (true (eq (caldav::time-zone-of a none nil) (caldav::time-zone-of b none nil)))
    (multiple-value-bind (calls local)
        (cs-calls 'tuatara:zone-universal-time
                  (lambda () (caldav::local-in a (caldav::time-zone-of b none nil) none nil)))
      (is = 0 calls)
      (is = (caldav::ical-local a) local))))

(define-test (caldav headings-of-one-title-told-apart)
  ;; a calendar named as a heading there already gets its account's name after it; a name not taken is kept
  (flet ((pass (url name account)
           (let ((pass (caldav::make-calendar-pass url name "/nonexistent/" account)))
             (setf (caldav::calendar-pass-incoming pass) (list (list "u" (format nil "** Walk~%"))))
             pass)))
    (let ((text (caldav::merged-text (format nil "* Personal~%:PROPERTIES:~%:CALENDAR: https://a.example/p/~%:END:~%")
                                     (list (pass "https://b.example/p/" "Personal" "Work")
                                           (pass "https://b.example/f/" "Family" "Work")))))
      (true (search (format nil "~%* Personal (Work)~%:PROPERTIES:~%:CALENDAR: https://b.example/p/") text) "~a" text)
      (true (search (format nil "~%* Family~%") text) "~a" text))
    ;; two new in one sync: the first keeps the name
    (let ((text (caldav::merged-text "" (list (pass "https://a.example/p/" "Personal" "Home")
                                              (pass "https://b.example/p/" "Personal" "Work")))))
      (is = 1 (cl-ppcre:count-matches "\\* Personal \\(" text))
      (true (search (format nil "* Personal~%") text) "~a" text))))

(define-test (caldav checkbox-under-a-calendar-is-no-event)
  ;; a list item with a checkbox and a date under a calendar's heading, or in an event's entry: never sent
  (with-cs-state ()
    (let* ((server (make-cs-server))
           (text (format nil "* Home~%:PROPERTIES:~%:CALENDAR: https://cal.example.org/kiwi/home/~%:END:~%~
                              - [ ] pack the bag <2026-11-09 Mon>~%** Trip~%<2026-11-10 Tue>~%~
                              - [ ] book the ferry <2026-11-08 Sun>~%")))
      (dotimes (i 3) (setf text (cs-sync server text)))
      (is = 1 (hash-table-count (cs-server-events server)))
      (is = 1 (cs-count-lines "^:PROPERTIES:\\n:UID:" text) "~a" text)
      (true (search (format nil ":END:~%- [ ] pack the bag <2026-11-09 Mon>~%** Trip") text) "~a" text))))

(define-test (caldav copied-entry-of-one-uid)
  ;; an entry copied with its UID: the first is the event's, the copy is left alone and said
  (with-cs-state ()
    (let ((server (make-cs-server)) (text ""))
      (cs-server-put server "/kiwi/home/one.ics"
                     (cs-event-text "UID:one@example.org" "SUMMARY:One" "DTSTART;VALUE=DATE:20261109"))
      (dotimes (i 2) (setf text (cs-sync server text)))
      (let ((copied (concatenate 'string text (cl-ppcre:regex-replace "One" (subseq text (search "** " text)) "Two"))))
        (cs-puts server)
        (dotimes (i 2) (is string= copied (cs-sync server copied)))
        (is = 0 (cs-puts server))
        (true (search "SUMMARY:One" (cdr (gethash "/kiwi/home/one.ics" (cs-server-events server)))))
        (true (find-if (lambda (f) (search "Two is not synced, as it has the UID of the entry One" f))
                       (caldav::calendar-pass-failed (cs-pass server copied))))
        ;; a copy set aside (tagged removed) above the entry does not keep the entry from being synced
        (let* ((at (search "** " text))
               (aside (concatenate 'string (subseq text 0 at)
                                   (cl-ppcre:regex-replace "One" (subseq text at) "Old :removed:")
                                   (cl-ppcre:regex-replace "One" (subseq text at) "One, later"))))
          (cs-sync server aside)
          (is = 1 (cs-puts server))
          (true (search "SUMMARY:One\\, later"
                        (cdr (gethash "/kiwi/home/one.ics" (cs-server-events server))))))))))

(defun cs-in-parts (server most)
  "A transport answering as SERVER does (CS-TRANSPORT), but giving at most MOST of what changed in one answer,
with a 507 for the calendar and a token to go on from while more is left, and a tag of the calendar that never
changes."
  (let ((inner (cs-transport server)))
    (lambda (method url &rest rest &key body &allow-other-keys)
      (multiple-value-bind (status headers answer) (apply inner method url rest)
        (values status headers
                (cond ((and (string= method "REPORT") (search "sync-collection" body))
                       (let* ((since (let ((m (nth-value 1 (cl-ppcre:scan-to-strings "token/(\\d+)<" body))))
                                       (if m (parse-integer (aref m 0)) 0)))
                              (changes (remove-if (lambda (c) (<= (first c) since))
                                                  (reverse (cs-server-changes server))))
                              (given (subseq changes 0 (min most (length changes))))
                              (token (if given (first (car (last given))) since)))
                         (cl-ppcre:regex-replace
                          "</d:multistatus>"
                          (apply #'cs-multistatus
                                 (append (loop for (nil p) in given
                                               for v = (gethash p (cs-server-events server))
                                               collect (if v
                                                           (cs-ok p (format nil "<d:getetag>~a</d:getetag>" (car v)))
                                                           (format nil "<d:href>~a</d:href>~
                                                                        <d:status>HTTP/1.1 404 Not Found</d:status>"
                                                                   p)))
                                         (and (< (length given) (length changes))
                                              (list "<d:href>/kiwi/home/</d:href><d:status>HTTP/1.1 507 Insufficient Storage</d:status>"))))
                          (format nil "<d:sync-token>token/~d</d:sync-token></d:multistatus>" token))))
                      ((and (string= method "PROPFIND") (search "resourcetype/><d:displayname" body))
                       (cl-ppcre:regex-replace "</d:displayname>" answer
                                               "</d:displayname><cs:getctag xmlns:cs=\"http://calendarserver.org/ns/\">same</cs:getctag>"))
                      (t answer)))))))

(defun cs-sync-through (transport text)
  "TEXT, the calendars' file, synced through TRANSPORT, as the command syncs it: its new text and the pass."
  (let* ((caldav::*transport* transport)
         (account '(:name "Home" :url "https://cal.example.org/" :user "kiwi" :password "p\"w"))
         (calendar (first (caldav::account-calendars account)))
         (section (caldav::section-of (caldav::calendar-sections text (caldav::file-entries text))
                                      (getf calendar :url)))
         (pass (caldav::sync-calendar account calendar section :zone (cs-zone) :now (cs-now))))
    (values (cs-taken-in text (list pass)) pass)))

(define-test (caldav changes-given-in-parts)
  ;; a server that gives what changed in parts (a 507 for the calendar) is asked until it has given all of it
  (with-cs-state ()
    (let ((server (make-cs-server)))
      (dotimes (i 5)
        (cs-server-put server (format nil "/kiwi/home/~d.ics" i)
                       (cs-event-text (format nil "UID:~d@example.org" i) (format nil "SUMMARY:Event ~d" i)
                                      "DTSTART;VALUE=DATE:20261109")))
      (let ((text (cs-sync-through (cs-in-parts server 2) "")))
        (is = 5 (cs-count-lines "^\\*\\* Event" text) "~a" text)
        (is string= text (cs-sync-through (cs-in-parts server 2) text)))))
  ;; a server giving parts with no token to go on from: every event is listed instead
  (with-cs-state ()
    (let* ((server (make-cs-server)) (inner (cs-in-parts server 0)))
      (cs-server-put server "/kiwi/home/walk.ics"
                     (cs-event-text "UID:walk@example.org" "SUMMARY:Walk" "DTSTART;VALUE=DATE:20261109"))
      (true (search "** Walk" (cs-sync-through inner ""))))))

(define-test (caldav events-the-server-would-not-give)
  ;; an event the server fails to give is said, and asked for again at the next sync
  (with-cs-state ()
    (let* ((server (make-cs-server)) (failing t) (inner (cs-transport server))
           (transport (lambda (method url &rest rest &key body &allow-other-keys)
                        (if (and failing (string= method "REPORT") (search "multiget" body))
                            (values 207 '() (cs-multistatus "<d:href>/kiwi/home/walk.ics</d:href><d:status>HTTP/1.1 503 Service Unavailable</d:status>"))
                            (apply inner method url rest)))))
      (cs-server-put server "/kiwi/home/walk.ics"
                     (cs-event-text "UID:walk@example.org" "SUMMARY:Walk" "DTSTART;VALUE=DATE:20261109"))
      (multiple-value-bind (text pass) (cs-sync-through transport "")
        (is equal '("Home & garden: 1 event not given by the server (503)") (caldav::calendar-pass-failed pass))
        (setf failing nil)
        (true (search "** Walk" (cs-sync-through transport text)))))))

(defun cs-altered (transport alter)
  "TRANSPORT with its answers changed by ALTER, a function of the request's kind (:CHANGES, :LIST, :GET or NIL)
and the answer's text, giving the text to answer with."
  (lambda (method url &rest rest &key body &allow-other-keys)
    (multiple-value-bind (status headers answer) (apply transport method url rest)
      (values status headers
              (funcall alter (cond ((null body) nil)
                                   ((search "sync-collection" body) :changes)
                                   ((search "multiget" body) :get)
                                   ((search "<d:getetag/><d:resourcetype/></d:prop></d:propfind>" body) :list))
                       answer)))))

(defun cs-two-events ()
  "A server holding two events, Walk and Swim, at walk.ics and swim.ics."
  (let ((server (make-cs-server)))
    (dolist (name '("walk" "swim") server)
      (cs-server-put server (format nil "/kiwi/home/~a.ics" name)
                     (cs-event-text (format nil "UID:~a@example.org" name)
                                    (format nil "SUMMARY:~a" (string-capitalize name)) "DTSTART;VALUE=DATE:20261109")))))

(define-test (caldav event-missing-from-an-answer)
  ;; an event asked for and not answered, or failing inside its propstat, or given with no text: said, and
  ;; asked for again
  (loop for (answer words) in '(("" "no answer for it")
                                ("<d:response><d:href>/kiwi/home/walk.ics</d:href><d:propstat><d:prop><c:calendar-data/></d:prop><d:status>HTTP/1.1 503 Service Unavailable</d:status></d:propstat></d:response>"
                                 "503")
                                ("<d:response><d:href>/kiwi/home/walk.ics</d:href><d:propstat><d:prop><d:getetag>1</d:getetag></d:prop><d:status>HTTP/1.1 200 OK</d:status></d:propstat></d:response>"
                                 "no answer for it"))
        do (with-cs-state ()
             (let* ((server (cs-two-events)) (inner (cs-transport server))
                    (failing (cs-altered inner (lambda (kind text)
                                                 (if (eq kind :get)
                                                     (cl-ppcre:regex-replace
                                                      "(?s)<d:response><d:href>/kiwi/home/walk.*?</d:response>" text answer)
                                                     text)))))
               (multiple-value-bind (text pass) (cs-sync-through failing "")
                 (true (search "** Swim" text))
                 (is equal (list (format nil "Home & garden: 1 event not given by the server (~a)" words))
                     (caldav::calendar-pass-failed pass))
                 (true (search "** Walk" (cs-sync-through inner text)) "~a" answer)))))
  ;; an address written another way in the answer is the same event
  (with-cs-state ()
    (multiple-value-bind (text pass)
        (cs-sync-through (cs-altered (cs-transport (cs-two-events))
                                     (lambda (kind text)
                                       (if (eq kind :get) (cl-ppcre:regex-replace "home/walk" text "home/w%61lk") text)))
                         "")
      (true (search "** Walk" text))
      (is equal '() (caldav::calendar-pass-failed pass)))))

(define-test (caldav event-there-though-its-tag-is-not)
  ;; every event listed, one whose tag the server cannot give: still there, its entry kept
  (dolist (empty-tokens '(t nil))
    (with-cs-state ()
      (let* ((server (cs-two-events)) (inner (cs-transport server)) (failing nil)
             (transport (cs-altered
                         (lambda (method url &rest rest &key body &allow-other-keys)
                           ;; a server that keeps no tokens refuses to say what changed
                           (if (and (not empty-tokens) body (search "sync-collection" body))
                               (values 403 '() "")
                               (apply inner method url rest)))
                         (lambda (kind text)
                           (if (and failing (member kind '(:changes :list)))
                               (cl-ppcre:regex-replace
                                "(home/walk.ics</d:href>.*?HTTP/1.1) 200 OK" text "\\1 500 Internal Server Error")
                               text))))
             (text ""))
        (setf (cs-server-empty-tokens server) empty-tokens)
        (dotimes (i 2) (setf text (cs-sync-through transport text)))
        (true (search "** Walk" text))
        (setf failing t)
        ;; edited here meanwhile: sent, no copy made
        (setf text (cs-sync-through transport (cl-ppcre:regex-replace "\\*\\* Walk" text "** Walk far")))
        (is string= text (cs-sync-through transport text))
        (false (search ":conflict:" text))
        (true (search "SUMMARY:Walk far" (cdr (gethash "/kiwi/home/walk.ics" (cs-server-events server)))))
        (multiple-value-bind (again pass) (cs-sync-through transport text)
          (is string= text again)
          (is equal '("Home & garden: 1 event not given by the server (no tag of it)")
              (caldav::calendar-pass-failed pass)))))))

(define-test (caldav listing-that-names-nothing)
  ;; asked without a token, a server that names no event while some are agreed is asked again by a listing that
  ;; names the calendar too: the entries stay, and when that names nothing either the sync fails
  (with-cs-state ()
    (let* ((server (cs-two-events)) (text "") (empty nil) (listing t)
           (transport (cs-altered (cs-transport server)
                                  (lambda (kind text)
                                    (if (or (and empty (eq kind :changes)) (and (not listing) (eq kind :list)))
                                        (cl-ppcre:regex-replace-all "(?s)<d:response>.*?</d:response>" text "")
                                        text)))))
      (setf (cs-server-empty-tokens server) t)
      (dotimes (i 2) (setf text (cs-sync-through transport text)))
      (is = 2 (cs-count-lines "^:UID: " text))
      (setf empty t)
      (is string= text (cs-sync-through transport text))
      (setf listing nil)
      (true (search "lists only part" (handler-case (progn (cs-sync-through transport text) "")
                                        (caldav::caldav-error (e) (princ-to-string e)))))
      (setf empty nil listing t)
      (is string= text (cs-sync-through transport text)))))

(define-test (caldav answer-cut-short)
  ;; a listing whose text ends in the middle: the sync fails, and nothing is taken for deleted
  (with-cs-state ()
    (let* ((server (cs-two-events)) (text "") (cut nil)
           (transport (cs-altered (cs-transport server)
                                  (lambda (kind text)
                                    (if (and cut (eq kind :changes))
                                        (subseq text 0 (search "</d:response>" text))
                                        text)))))
      (setf (cs-server-empty-tokens server) t)
      (dotimes (i 2) (setf text (cs-sync-through transport text)))
      (setf cut t)
      (true (search "cut short" (handler-case (progn (cs-sync-through transport text) "")
                                  (caldav::caldav-error (e) (princ-to-string e)))))
      (setf cut nil)
      (is string= text (cs-sync-through transport text)))))

(define-test (caldav parts-with-no-end)
  ;; a server that says for ever that there is more, with a new token each time: the events are listed instead
  (with-cs-state ()
    (let* ((server (cs-two-events)) (asked 0)
           (transport (cs-altered (cs-transport server)
                                  (lambda (kind text)
                                    (cond ((eq kind :changes)
                                           (cl-ppcre:regex-replace
                                            "<d:sync-token>" text
                                            (format nil "<d:response><d:href>/kiwi/home/</d:href><d:status>HTTP/1.1 507 ~
                                                         Insufficient Storage</d:status></d:response><d:sync-token>~d" (incf asked))))
                                          (t text))))))
      (is = 2 (cs-count-lines "^\\*\\* " (cs-sync-through transport "")))
      (true (< asked 5) "asked ~d times" asked))))

(defun cs-edited-meanwhile (server text edit)
  "TEXT, the calendars' file, synced with SERVER while EDIT, a function of it, changed the file."
  (let ((pass (cs-pass server text)))
    (cs-taken-in (funcall edit text) (list pass))))

(defmacro with-cs-entry ((server text &rest lines) &body body)
  "Run BODY with SERVER holding one event, of UID walk@example.org and LINES, at /kiwi/home/walk.ics, and TEXT
the calendars' file it is synced into, the entry agreed."
  `(with-cs-state ()
     (let ((,server (make-cs-server)) (,text ""))
       (cs-server-put ,server "/kiwi/home/walk.ics" (cs-event-text "UID:walk@example.org" ,@lines))
       (dotimes (i 2) (setf ,text (cs-sync ,server ,text)))
       ,@body)))

(define-test (caldav edited-while-a-sync-ran)
  ;; an entry edited while a sync ran that fetched its event: your words kept in a copy beside it
  (with-cs-entry (server text "SUMMARY:Walk" "DTSTART;VALUE=DATE:20261109")
    (cs-server-put server "/kiwi/home/walk.ics"
                   (cs-event-text "UID:walk@example.org" "SUMMARY:Walk" "LOCATION:Pier" "DTSTART;VALUE=DATE:20261109"))
    (let ((merged (cs-edited-meanwhile server text
                                       (lambda (text) (cl-ppcre:regex-replace "Walk" text "Walk, at noon")))))
      (true (search (format nil "** Walk~%:PROPERTIES:~%:UID: walk@example.org~%:LOCATION: Pier~%") merged) "~a" merged)
      (true (search (format nil "** Walk, at noon :conflict:~%<2026-11-09 Mon>~%") merged) "~a" merged)))
  ;; a line of your own written meanwhile is kept in the entry: no copy
  (with-cs-entry (server text "SUMMARY:Walk" "DTSTART;VALUE=DATE:20261109")
    (cs-server-put server "/kiwi/home/walk.ics"
                   (cs-event-text "UID:walk@example.org" "SUMMARY:Long walk" "DTSTART;VALUE=DATE:20261109"))
    (let ((merged (cs-edited-meanwhile server text
                                       (lambda (text) (concatenate 'string text (format nil "Bring water.~%"))))))
      (false (search ":conflict:" merged) "~a" merged)
      (true (search (format nil "** Long walk~%:PROPERTIES:~%:UID: walk@example.org~%:END:~%<2026-11-09 Mon>~%Bring water.~%")
                    merged)
            "~a" merged)))
  ;; a new entry whose heading was edited while it was sent: no UID given by a guess; its event is fetched as new
  ;; and the entry sent as another, nothing overwritten
  (with-cs-state ()
    (let* ((server (make-cs-server))
           (text (format nil "* Home~%:PROPERTIES:~%:CALENDAR: https://cal.example.org/kiwi/home/~%:END:~%~
                              ** Wal~%<2026-11-09 Mon>~%** Swim~%<2026-11-10 Tue>~%")))
      (setf text (cs-edited-meanwhile server text (lambda (text) (cl-ppcre:regex-replace "Wal" text "Walk"))))
      (is = 1 (cs-count-lines "^:UID: " text) "~a" text)
      (setf text (cs-sync server text))
      (is = 3 (hash-table-count (cs-server-events server)))
      (dolist (title '("Wal" "Walk"))
        (true (loop for v being the hash-values of (cs-server-events server)
                    thereis (search (format nil "SUMMARY:~a~c" title #\Return) (cdr v))))
        (true (search (format nil "** ~a~%" title) text) "~a" text)))))

(define-test (caldav edited-here-deleted-there)
  ;; an entry edited here whose event was deleted on the server: kept, tagged removed, not lost with its edit,
  ;; whether edited before the sync or while it ran
  (with-cs-entry (server text "SUMMARY:Walk" "DTSTART;VALUE=DATE:20261109")
    (cs-server-delete server "/kiwi/home/walk.ics")
    (cs-puts server)
    (let ((merged (cs-sync server (cl-ppcre:regex-replace "Walk" text "Walk, at noon"))))
      (true (search "** Walk, at noon :removed:" merged) "~a" merged)
      (is = 0 (cs-puts server))
      (is = 0 (hash-table-count (cs-server-events server)))))
  (with-cs-entry (server text "SUMMARY:Walk" "DTSTART;VALUE=DATE:20261109")
    (cs-server-delete server "/kiwi/home/walk.ics")
    (let ((merged (cs-edited-meanwhile server text
                                       (lambda (text) (cl-ppcre:regex-replace "Walk" text "Walk, at noon")))))
      (true (search "** Walk, at noon :removed:" merged) "~a" merged))))

(define-test (caldav descriptions-are-words)
  ;; a description with the lines of a drawer, or of a UID, in it: your own lines go into the entry's drawers and
  ;; none is lost, and no line of the description is taken for the entry's
  (dolist (words '("notes\\n:LOGBOOK:\\nhello" "notes\\n:PROPERTIES:\\n:X: 1\\n:END:\\nhello"
                   ":LOGBOOK:\\n:END:\\n:PROPERTIES:\\n:END:"))
    (with-cs-entry (server text "SUMMARY:Walk" "DTSTART;VALUE=DATE:20261109")
      (let* ((clock "CLOCK: [2026-11-01 Sun 10:00]--[2026-11-01 Sun 11:00] =>  1:00")
             (mine (cs-sync server (cl-ppcre:regex-replace
                                    ":UID: walk@example.org\\n:END:\\n" text
                                    (format nil ":UID: walk@example.org~%:MINE: 1~%:END:~%:LOGBOOK:~%~a~%:END:~%" clock)))))
        (cs-server-put server "/kiwi/home/walk.ics"
                       (cs-event-text "UID:walk@example.org" "SUMMARY:Walk" "DTSTART;VALUE=DATE:20261109"
                                      (concatenate 'string "DESCRIPTION:" words)))
        (let* ((merged (cs-sync server mine)) (at (search "#+name: description" merged)))
          (true (search (format nil ":MINE: 1~%:END:~%:LOGBOOK:~%~a~%:END:~%<2026-11-09 Mon>~%#+name:" clock) merged)
                "~a" merged)
          (is = 1 (cs-count-lines "^:MINE: 1$" merged))
          (is = 1 (cs-count-lines "^CLOCK: " merged))
          (true (search (format nil "~a~%#+end_example" (caldav::ical-text words)) merged :start2 at) "~a" merged)
          (cs-puts server)
          (is string= merged (cs-sync server merged))
          (is = 0 (cs-puts server))))))
  (is string= (format nil "** A~%#+name: description~%#+begin_example~%:UID: my card~%#+end_example~%")
      (caldav::without-uid (format nil "** A~%:PROPERTIES:~%:UID: a~%:END:~%#+name: description~%#+begin_example~%~
                                        :UID: my card~%#+end_example~%")))
  (is string= (format nil "** A~%DEADLINE: <2026-11-09 Mon>~%:PROPERTIES:~%:UID: a~%:END:~%#+begin_example~%~
                           :PROPERTIES:~%:END:~%#+end_example~%")
      (caldav::with-uid (format nil "** A~%DEADLINE: <2026-11-09 Mon>~%#+begin_example~%:PROPERTIES:~%:END:~%~
                                     #+end_example~%")
                        "a"))
  ;; what stands in a block of your own stays there
  (let ((block (format nil "#+begin_src org~%:PROPERTIES:~%:X: 1~%:END:~%<2026-11-09 Mon>~%#+end_src")))
    (multiple-value-bind (props logbook body) (caldav::own-lines (format nil "** A~%<2026-11-10 Tue>~%~a~%" block))
      (is equal '() props)
      (is equal '() logbook)
      (is string= block (format nil "~{~a~^~%~}" body)))))

(define-test (caldav subheadings-keep-their-entry)
  ;; a heading of yours under an entry stays under it: when its event is gone, and when a copy is put beside it
  (with-cs-state ()
    (let ((server (make-cs-server)) (text "") (mine (format nil "*** TODO my own subtask~%my notes~%")))
      (loop for (name day) in '(("first" "20261109") ("second" "20261110"))
            do (cs-server-put server (format nil "/kiwi/home/~a.ics" name)
                              (cs-event-text (format nil "UID:~a" name) (format nil "SUMMARY:The ~a" name)
                                             (format nil "DTSTART;VALUE=DATE:~a" day)))
               (setf text (cs-sync server text)))
      (setf text (cs-sync server (concatenate 'string text mine)))
      (cs-server-put server "/kiwi/home/second.ics"
                     (cs-event-text "UID:second" "SUMMARY:Theirs" "DTSTART;VALUE=DATE:20261110"))
      ;; another fetched for the first time too: the copy comes before it, on lines of its own
      (cs-server-put server "/kiwi/home/third.ics"
                     (cs-event-text "UID:third" "SUMMARY:The third" "DTSTART;VALUE=DATE:20261111"))
      (let ((both (cs-sync server (string-right-trim '(#\Newline) (cl-ppcre:regex-replace "The second" text "Mine")))))
        (true (search (format nil "<2026-11-10 Tue>~%~a** Mine :conflict:~%<2026-11-10 Tue>~%** The third~%" mine) both)
              "~a" both)
        (cs-server-delete server "/kiwi/home/second.ics")
        (let ((gone (cs-sync server both)))
          (true (search (format nil "** Theirs :removed:~%:PROPERTIES:~%:UID: second~%:END:~%[2026-11-10 Tue]~%~a" mine)
                        gone)
                "~a" gone))))))

(define-test (caldav event-that-cannot-be-read-said)
  ;; an event that is no calendar file, or whose entry cannot be written, is said and the others are fetched
  (with-cs-state ()
    (let ((server (make-cs-server)))
      (cs-server-put server "/kiwi/home/bad.ics"
                     (cs-ical-lines "BEGIN:VCALENDAR" "BEGIN:VEVENT" "UID:bad" "no colon here" "END:VEVENT"
                                    "END:VCALENDAR"))
      (cs-server-put server "/kiwi/home/walk.ics"
                     (cs-event-text "UID:walk@example.org" "SUMMARY:Walk" "DTSTART;VALUE=DATE:20261109"))
      (let ((pass (cs-pass server "")))
        (is = 1 (caldav::calendar-pass-fetched pass))
        (is = 1 (length (caldav::calendar-pass-failed pass)))
        (true (search "the event at https://cal.example.org/kiwi/home/bad.ics could not be read (Not a calendar file"
                      (or (first (caldav::calendar-pass-failed pass)) "")))))))

(define-test (caldav empty-calendar-has-its-heading)
  ;; a calendar with no events gets its heading at the first sync, once; one that had events and lost its heading
  ;; here is not given an empty one
  (with-cs-state ()
    (let* ((server (make-cs-server)) (text (cs-sync server "")))
      (is string= (format nil "* Home & garden~%:PROPERTIES:~%:CALENDAR: https://cal.example.org/kiwi/home/~%:END:~%")
          text)
      (is string= text (cs-sync server text))
      (false (caldav::calendar-pass-edits-p (cs-pass server text)))
      ;; deleted here while the calendar has no events: it comes back
      (is string= text (cs-sync server ""))
      (cs-server-put server "/kiwi/home/walk.ics"
                     (cs-event-text "UID:walk@example.org" "SUMMARY:Walk" "DTSTART;VALUE=DATE:20261109"))
      (true (search "** Walk" (cs-sync server text)))
      (is string= "" (cs-sync server "")))))

(defun cs-walk (server)
  "The calendar file SERVER holds at /kiwi/home/walk.ics."
  (cdr (gethash "/kiwi/home/walk.ics" (cs-server-events server))))

(define-test (caldav moved-occurrence-keeps-its-length)
  ;; one occurrence moved and made longer: kept so when another is cancelled, and when it is moved again; one as
  ;; long as the event follows the event's length
  (flet ((calendar (end)
           (cs-ical-lines "BEGIN:VCALENDAR" "VERSION:2.0"
                          "BEGIN:VEVENT" "UID:walk@example.org" "SUMMARY:Stand-up"
                          "DTSTART;TZID=Europe/Stockholm:20261109T090000" "DTEND;TZID=Europe/Stockholm:20261109T100000"
                          "RRULE:FREQ=WEEKLY" "END:VEVENT"
                          "BEGIN:VEVENT" "UID:walk@example.org" "SUMMARY:Workshop"
                          "RECURRENCE-ID;TZID=Europe/Stockholm:20261116T090000"
                          "DTSTART;TZID=Europe/Stockholm:20261117T130000"
                          (format nil "DTEND;TZID=Europe/Stockholm:20261117T~a0000" end) "END:VEVENT"
                          "END:VCALENDAR")))
    (with-cs-state ()
      (let ((server (make-cs-server)) (text ""))
        (cs-server-put server "/kiwi/home/walk.ics" (calendar 17))
        (dotimes (i 2) (setf text (cs-sync server text)))
        (let ((note (tuatara:org-occurrence-note :cancelled (cons (tuatara:day-number 2026 11 23) 900) nil (cs-now))))
          (setf text (cs-sync server (cl-ppcre:regex-replace ":LOGBOOK:\\n" text (format nil ":LOGBOOK:~%~a~%" note))))
          (true (search "EXDATE;TZID=Europe/Stockholm:20261123T090000" (cs-walk server)))
          (true (search "DTEND;TZID=Europe/Stockholm:20261117T170000" (cs-walk server)) "~a" (cs-walk server)))
        ;; moved again here, to the day after
        (cs-sync server (cl-ppcre:regex-replace-all "to \\[2026-11-17 Tue 13:00\\]" text "to [2026-11-18 Wed 13:00]"))
        (true (search "DTSTART;TZID=Europe/Stockholm:20261118T130000" (cs-walk server)) "~a" (cs-walk server))
        (true (search "DTEND;TZID=Europe/Stockholm:20261118T170000" (cs-walk server)) "~a" (cs-walk server))))
    (with-cs-state ()
      (let ((server (make-cs-server)) (text ""))
        (cs-server-put server "/kiwi/home/walk.ics" (calendar 14))
        (dotimes (i 2) (setf text (cs-sync server text)))
        (cs-sync server (cl-ppcre:regex-replace "09:00-10:00" text "09:00-11:00"))
        (true (search "DTEND;TZID=Europe/Stockholm:20261117T150000" (cs-walk server)) "~a" (cs-walk server))))))

(defun cs-task-edited (lines regex replacement)
  "What a server holds of a task of LINES once its entry, REGEX in it replaced by REPLACEMENT, is synced; the
entry as first written as a second value."
  (with-cs-state ()
    (let ((server (make-cs-server)) (text ""))
      (cs-server-put server "/kiwi/home/walk.ics"
                     (apply #'cs-ical-lines
                            (append '("BEGIN:VCALENDAR" "VERSION:2.0" "BEGIN:VTODO" "UID:walk@example.org") lines
                                    '("END:VTODO" "END:VCALENDAR"))))
      (dotimes (i 2) (setf text (cs-sync server text)))
      (is = 0 (cs-puts server) "a task not changed is not sent: ~a" text)
      (let ((edited (cl-ppcre:regex-replace regex text replacement)))
        (false (string= edited text) "~a" text)
        (cs-sync server edited)
        (is = 1 (cs-puts server) "sent once: ~a" edited))
      (values (cs-walk server) text))))

(defun cs-says (text &rest lines)
  "Check that TEXT, a calendar file, has each of LINES."
  (dolist (line lines) (true (search (format nil "~%~a~c~%" line #\Return) text) "~a in ~a" line text)))

(define-test (caldav repeating-task-keeps-its-rule)
  (let ((lines '("SUMMARY:Water plants" "DTSTART;VALUE=DATE:20261109" "DUE;VALUE=DATE:20261110" "RRULE:FREQ=WEEKLY"
                 "EXDATE;VALUE=DATE:20261123")))
    ;; its title changed: its dates and its rule as they were; the entry says that it repeats
    (multiple-value-bind (sent entry) (cs-task-edited lines "Water plants" "Water all plants")
      (cs-says sent "SUMMARY:Water all plants" "DTSTART;VALUE=DATE:20261109" "DUE;VALUE=DATE:20261110"
               "RRULE:FREQ=WEEKLY" "EXDATE;VALUE=DATE:20261123")
      (true (search ":RRULE: FREQ=WEEKLY" entry) "~a" entry))
    ;; its deadline changed: the rule stays
    (cs-says (cs-task-edited lines "DEADLINE: <2026-11-10 Tue>" "DEADLINE: <2026-11-11 Wed>")
             "DUE;VALUE=DATE:20261111" "DTSTART;VALUE=DATE:20261109" "RRULE:FREQ=WEEKLY")))

(define-test (caldav tasks-of-no-deadline)
  ;; a task with no date, done here
  (let ((sent (cs-task-edited '("SUMMARY:Buy milk") "TODO Buy" "DONE Buy")))
    (cs-says sent "BEGIN:VTODO" "STATUS:COMPLETED")
    (false (search "DTSTART" sent)))
  ;; one with a start alone, moved and done: still a task, with no end
  (let ((sent (cs-task-edited '("SUMMARY:Begin" "DTSTART;VALUE=DATE:20261109") "TODO Begin\\nSCHEDULED: <2026-11-09 Mon>"
                              (format nil "DONE Begin~%SCHEDULED: <2026-11-12 Thu>"))))
    (cs-says sent "DTSTART;VALUE=DATE:20261112" "STATUS:COMPLETED")
    (false (search "DTEND" sent) "~a" sent))
  ;; a finished one whose title is changed: when it was done is kept, to the second; opened again, it is gone
  (let ((lines '("SUMMARY:Was done" "STATUS:COMPLETED" "COMPLETED:20261101T100012Z")))
    (cs-says (cs-task-edited lines "Was done" "Was done well") "COMPLETED:20261101T100012Z" "STATUS:COMPLETED")
    (let ((sent (cs-task-edited lines "DONE Was done\\nCLOSED: [^\\n]*\\n" (format nil "TODO Was done~%"))))
      (cs-says sent "STATUS:NEEDS-ACTION")
      (false (search "COMPLETED" sent) "~a" sent)))
  ;; how long it takes, kept; a date on a line of its own in a task is yours, and stays when the task is fetched
  (cs-says (cs-task-edited '("SUMMARY:Paint" "DTSTART;VALUE=DATE:20261109" "DURATION:P3D") "Paint" "Paint it")
           "DTSTART;VALUE=DATE:20261109" "DURATION:P3D")
  (is equal '("<2026-11-12 Thu>")
      (nth-value 2 (caldav::own-lines (format nil "** TODO Paint~%:PROPERTIES:~%:UID: p~%:END:~%<2026-11-12 Thu>~%")
                                      :task t))))

(define-test (caldav categories-named-as-marks)
  ;; a category named as one of the tags the sync marks entries with is no such mark: kept, and the event synced
  (dolist (category '("cancelled" "conflict" "removed"))
    (with-cs-entry (server text "SUMMARY:Walk" "STATUS:CONFIRMED" (format nil "CATEGORIES:Outdoors,~a" category)
                           "DTSTART;VALUE=DATE:20261109")
      (true (search "** Walk :Outdoors:" text) "~a" text)
      (cs-puts server)
      (cs-sync server (cl-ppcre:regex-replace "Walk" text "Long walk"))
      (is = 1 (cs-puts server))
      (cs-says (cs-walk server) "SUMMARY:Long walk" "STATUS:CONFIRMED" (format nil "CATEGORIES:Outdoors,~a" category)))))

(define-test (caldav no-title-is-no-title)
  ;; the words written for an event with no title are not sent as its title; a title given here is
  (with-cs-entry (server text "DTSTART;VALUE=DATE:20261109")
    (let ((text (cs-sync server (cl-ppcre:regex-replace ":END:\\n<" text (format nil ":LOCATION: Pier~%:END:~%<")))))
      (cs-says (cs-walk server) "LOCATION:Pier")
      (false (search "SUMMARY" (cs-walk server)) "~a" (cs-walk server))
      (cs-sync server (cl-ppcre:regex-replace "\\(no title\\)" text "Walk"))
      (cs-says (cs-walk server) "SUMMARY:Walk"))))

(defun cs-nightly (&rest lines)
  "The calendar file of a shift every night since 2025, its times ones Org cannot say, and LINES."
  (apply #'cs-event-text "UID:walk@example.org" "SUMMARY:Night shift"
         "DTSTART;TZID=Europe/Stockholm:20250101T220000" "DTEND;TZID=Europe/Stockholm:20250102T060000" lines))

(defun cs-days-of (text)
  "The days of the timestamps of TEXT that stand at the beginning of a line, as written (2026-11-09), in order."
  (let ((days '()))
    (cl-ppcre:do-register-groups (day) ("(?m)^<(\\d{4}-\\d\\d-\\d\\d)" text) (push day days))
    (nreverse days)))

(define-test (caldav times-ahead-written-first)
  ;; more times than are written: the next ones, and the entry says until when; they are in order, each once
  (let* ((calendar (first (caldav::icalendar-read (cs-nightly "RRULE:FREQ=DAILY"))))
         (entry (caldav::event-entry (first (caldav::uid-groups calendar)) calendar :zone (cs-zone) :now (cs-now)))
         (days (cs-days-of entry)))
    (is = 500 (length days))
    (is string= "2026-10-28" (first days))
    (is string= "2028-03-10" (first (last days)))
    (true (search ":WRITTEN-UNTIL: [2028-03-10 Fri]" entry) "~a" (subseq entry 0 300)))
  ;; a rule that ends and whose times are all written: nothing more to say, and those gone by are there
  (let* ((calendar (first (caldav::icalendar-read (cs-nightly "RRULE:FREQ=DAILY;UNTIL=20261102T220000Z"))))
         (entry (caldav::event-entry (first (caldav::uid-groups calendar)) calendar :zone (cs-zone) :now (cs-now)))
         (days (cs-days-of entry)))
    (is string= "2026-11-02" (first (last days)))
    (true (string< (first days) "2025-12-01"))
    (is equal (remove-duplicates days :test #'string=) days)
    (false (search "WRITTEN-UNTIL" entry))))

(defun cs-replaced (text &rest pairs)
  "TEXT with each of PAIRS, a regular expression and what replaces it, replaced; each must be in it."
  (loop for (regex replacement) on pairs by #'cddr
        do (let ((new (cl-ppcre:regex-replace regex text replacement)))
             (false (string= new text) "~a in ~a" regex text)
             (setf text new)))
  text)

(define-test (caldav times-written-out-renewed)
  ;; the times written out of an event that goes on are written again by a sync before they run out, the server
  ;; having said nothing, also when a line of yours was added since; your lines stay, nothing is sent, and a day's
  ;; other syncs look no more
  (with-cs-state ()
    (let ((server (make-cs-server)) (text "") (now (cs-now)) (looked 0)
          (caldav::*times-looked-at* (make-hash-table :test 'equal)))
      (flet ((sync (days)
               (setf now (+ (cs-now) (* 86400 days))
                     text (let ((caldav::*transport* (cs-transport server))
                                (account '(:name "Home" :url "https://cal.example.org/" :user "kiwi" :password "p\"w")))
                            (let* ((calendar (first (caldav::account-calendars account)))
                                   (section (caldav::section-of
                                             (caldav::calendar-sections text (caldav::file-entries text))
                                             (getf calendar :url)))
                                   (pass (caldav::sync-calendar account calendar section :zone (cs-zone) :now now)))
                              (cs-taken-in text (list pass)))))))
        (cs-server-put server "/kiwi/home/walk.ics" (cs-nightly "RRULE:FREQ=DAILY"))
        (sync 0)
        (sync 0)
        (cs-puts server)
        (let ((before text))
          (sync 200)
          (is string= before text)
          (sb-int:encapsulate 'caldav::agreed-calendar 'cs-read (lambda (f &rest arguments)
                                                                   (incf looked) (apply f arguments)))
          (unwind-protect
               ;; a line of yours added meanwhile: the times are written again by that sync too
               (progn (setf text (concatenate 'string text (format nil "Bring a torch.~%")))
                      (sync 300)
                      (is string= "2029-01-04" (first (last (cs-days-of text))))
                      (true (search "Bring a torch." text))
                      (false (search ":conflict:" text))
                      (sync 300)
                      (let ((read looked)) (sync 300) (is = read looked)))
            (sb-int:unencapsulate 'caldav::agreed-calendar 'cs-read))
          (is = 0 (cs-puts server)))
        ;; retitled here when they are due: sent, and written again by that sync
        (setf text (cs-replaced text "\\*\\* Night shift" "** Late shift"))
        (sync 700)
        (is = 1 (cs-puts server))
        (true (search "SUMMARY:Late shift" (cs-walk server)))
        (true (string< "2029-01-04" (first (last (cs-days-of (cs-replaced text ":WRITTEN-UNTIL:[^\\n]*" "")))))
              "~a" text)
        ;; an entry of an older caldav, which says no day: written again too
        (setf text (cl-ppcre:regex-replace ":WRITTEN-UNTIL:[^\\n]*\\n" text ""))
        (sync 301) (sync 302)
        (true (search ":WRITTEN-UNTIL:" text))
        ;; one that ends, its last times left out by an older caldav; complete, it is left alone
        (cs-server-put server "/kiwi/home/walk.ics" (cs-nightly "RRULE:FREQ=DAILY;UNTIL=20271001T220000Z"))
        (sync 303)
        (false (search "WRITTEN-UNTIL" text))
        (let ((whole text))
          (setf text (cl-ppcre:regex-replace "<2027-09-30[^\\n]*\\n<2027-10-01[^\\n]*\\n" text ""))
          (false (string= whole text))
          (sync 303)
          (sync 304)
          (is string= "2027-10-01" (first (last (cs-days-of text)))))))))

(define-test (caldav subscription-written-again)
  ;; a subscription whose server says it did not change is fetched and written again once its file is old, as the
  ;; times of its events are written for the days around then
  (with-cs-state ()
    (let* ((subscription '(:name "Shifts" :url "https://cal.example.invalid/s.ics"))
           (caldav::*transport* (lambda (method url &key headers &allow-other-keys)
                                  (declare (ignore method url))
                                  (if (assoc "If-None-Match" headers :test #'string-equal)
                                      (values 304 '() "")
                                      (values 200 '(("etag" . "\"1\"")) (cs-nightly "RRULE:FREQ=DAILY"))))))
      (flet ((last-day (days)
               (caldav::fetch-subscription subscription :zone (cs-zone) :now (+ (cs-now) (* 86400 days)))
               (first (last (cs-days-of (tuatara:file-text (caldav::subscription-file subscription "org")))))))
        (cs-forget-subscription subscription)
        (is string= "2028-03-10" (last-day 0))
        (is string= "2028-03-10" (last-day 20))
        (is string= "2028-04-19" (last-day 40))
        (cs-forget-subscription subscription)))))

(define-test (caldav entries-left-out-of-a-file-said)
  ;; an entry whose times no calendar can say is left out of a calendar file, named with why
  (with-test-directory (dir)
    (let* ((path (namestring (merge-pathnames "out.ics" dir)))
           (text (format nil "* Good~%<2026-11-09 Mon>~%* Bad~%<2026-11-09 Mon>~%<2026-11-10 Tue +1w>~%~
                              * Odd~%<%%(diary-date '(2 7) 3 t)>~%* Some day~%"))
           (job (caldav::make-calendar-export-job nil (tuatara:org-agenda-file-entries "/x/a.org" text) path))
           (said '()))
      (caldav::export-entries-work job)
      (sb-int:encapsulate 'tuatara:message 'cs-said (lambda (f control &rest arguments)
                                                      (declare (ignore f))
                                                      (push (apply #'format nil control arguments) said)))
      (unwind-protect (caldav::job-take-in job) (sb-int:unencapsulate 'tuatara:message 'cs-said))
      (true (search "1 entry written to" (first said)) "~a" said)
      (true (search "left out: Bad (only the first of an entry's times may repeat), Odd (" (first said)) "~a" said)
      (false (search "Some day" (first said)) "~a" said))))

(define-test (caldav failures-told-once-a-source)
  ;; a subscription that fails each time it is asked is told of once, though the syncs between do not ask it;
  ;; once it answered, its next failure is told again
  (with-cs-state ()
    (let* ((failing t) (told 0)
           (tuatara-user::*caldav-accounts* '())
           (tuatara-user::*caldav-subscriptions* '((:name "Holidays" :url "https://cal.example.invalid/h.ics")))
           (caldav::*told-last* nil) (caldav::*idle-sync* nil)
           (caldav::*subscriptions-asked* (make-hash-table :test 'equal))
           (caldav::*transport* (lambda (method url &key &allow-other-keys)
                                  (declare (ignore method url))
                                  (values (if failing 500 200) '()
                                          (cs-event-text "UID:h" "SUMMARY:Holiday" "DTSTART;VALUE=DATE:20261225")))))
      (flet ((sync (&key asking)
               (when asking (clrhash caldav::*subscriptions-asked*))
               (let ((job (caldav::make-caldav-job nil t)))
                 (caldav::sync-work job)
                 (caldav::sync-said job nil))))
        (sb-int:encapsulate 'tuatara:notify 'cs-told (lambda (f &rest arguments)
                                                       (declare (ignore f arguments))
                                                       (incf told)))
        (sb-int:encapsulate 'tuatara:message 'cs-told (lambda (f &rest arguments) (declare (ignore f arguments)) nil))
        (unwind-protect
             (progn (cs-forget-subscription (first tuatara-user::*caldav-subscriptions*))
                    (dotimes (hour 3) (sync :asking t) (sync) (sync))
                    (is = 1 told)
                    (setf failing nil)
                    (sync :asking t)
                    (setf failing t)
                    (sync :asking t)
                    (is = 2 told))
          (cs-forget-subscription (first tuatara-user::*caldav-subscriptions*))
          (sb-int:unencapsulate 'tuatara:notify 'cs-told)
          (sb-int:unencapsulate 'tuatara:message 'cs-told))))))

(defun cs-edited (server text regex replacement)
  "TEXT, the calendars' file, with REGEX in it replaced by REPLACEMENT, synced with SERVER; the edit must change it."
  (let ((edited (cl-ppcre:regex-replace regex text replacement)))
    (false (string= edited text) "~a in ~a" regex text)
    (cs-sync server edited)))

(define-test (caldav alarms-kept)
  ;; an event's alarms go back with it, whatever is edited here: its words, its times, a time of it moved
  (let ((alarm '("BEGIN:VALARM" "ACTION:DISPLAY" "TRIGGER:-PT15M" "DESCRIPTION:Soon" "END:VALARM")))
    (flet ((sent (lines regex replacement &optional (kind "VEVENT"))
             (with-cs-state ()
               (let ((server (make-cs-server)) (text ""))
                 (cs-server-put server "/kiwi/home/walk.ics"
                                (apply #'cs-ical-lines
                                       `("BEGIN:VCALENDAR" "VERSION:2.0" ,(format nil "BEGIN:~a" kind)
                                         "UID:walk@example.org" "SUMMARY:Walk" ,@lines ,@alarm
                                         ,(format nil "END:~a" kind) "END:VCALENDAR")))
                 (dotimes (i 2) (setf text (cs-sync server text)))
                 (cs-edited server text regex replacement)
                 (is = 1 (cs-puts server))
                 (cs-walk server)))))
      (dolist (text (list (sent '("DTSTART:20261109T080000Z") "Walk" "Walk far")
                          (sent '("DTSTART:20261109T080000Z") "2026-11-09 Mon" "2026-11-10 Tue")
                          (sent '("DTSTART:20261109T080000Z" "RRULE:FREQ=MONTHLY;BYDAY=MO,TU;BYSETPOS=-1")
                                "Walk" "Walk far")
                          (sent '("DUE;VALUE=DATE:20261109") "TODO" "DONE" "VTODO")))
        (is = 1 (cs-count-lines "(?m)^BEGIN:VALARM" text) "~a" text)
        (cs-says text "TRIGGER:-PT15M"))
      ;; one time of a repeating event moved here: it has the event's alarm too
      (let ((text (sent '("DTSTART;TZID=Europe/Stockholm:20261109T090000" "RRULE:FREQ=WEEKLY")
                        ":END:\\n(?=<)"
                        (format nil ":END:~%:LOGBOOK:~%~a~%:END:~%"
                                (tuatara:org-occurrence-note :moved (cons (tuatara:day-number 2026 11 16) 900)
                                                             (cons (tuatara:day-number 2026 11 17) 1000) (cs-now))))))
        (is = 2 (cs-count-lines "(?m)^BEGIN:VALARM" text) "~a" text)))))

(define-test (caldav changes-follow-a-new-time-of-day)
  ;; a weekly event moved to another time of day here: its times cancelled, moved and changed stay those times,
  ;; at the second change as at the first, and one the calendar named at no time of the event's stays as it is
  (with-cs-state ()
    (let ((server (make-cs-server)) (text ""))
      (cs-server-put server "/kiwi/home/walk.ics"
                     (cs-ical-lines "BEGIN:VCALENDAR" "VERSION:2.0"
                                    "BEGIN:VEVENT" "UID:walk@example.org" "SUMMARY:Walk"
                                    "DTSTART;TZID=Europe/Stockholm:20261109T090000"
                                    "DTEND;TZID=Europe/Stockholm:20261109T100000" "RRULE:FREQ=WEEKLY"
                                    "EXDATE;TZID=Europe/Stockholm:20261130T090000"
                                    "EXDATE;TZID=Europe/Stockholm:20261207T070000" "END:VEVENT"
                                    "BEGIN:VEVENT" "UID:walk@example.org" "SUMMARY:Long walk"
                                    "RECURRENCE-ID;TZID=Europe/Stockholm:20261116T090000"
                                    "DTSTART;TZID=Europe/Stockholm:20261116T130000"
                                    "DTEND;TZID=Europe/Stockholm:20261116T170000" "END:VEVENT"
                                    "BEGIN:VEVENT" "UID:walk@example.org" "SUMMARY:Walk with Kim"
                                    "RECURRENCE-ID;TZID=Europe/Stockholm:20261123T090000"
                                    "DTSTART;TZID=Europe/Stockholm:20261123T090000"
                                    "DTEND;TZID=Europe/Stockholm:20261123T100000" "END:VEVENT" "END:VCALENDAR"))
      (dotimes (i 2) (setf text (cs-sync server text)))
      (loop for (from to sent) in '(("09:00-10:00 \\+1w" "10:00-11:00 +1w" "10") ("10:00-11:00 \\+1w" "11:00-12:00 +1w" "11")
                                    ("Walk" "Stroll" "11"))
            do (setf text (cs-edited server text from to))
               (flet ((at (name day) (format nil "~a;TZID=Europe/Stockholm:~aT~a0000" name day sent)))
                 (cs-says (cs-walk server) (at "DTSTART" 20261109) (at "RECURRENCE-ID" 20261116) "SUMMARY:Long walk"
                          "DTSTART;TZID=Europe/Stockholm:20261116T130000" "DTEND;TZID=Europe/Stockholm:20261116T170000"
                          (at "RECURRENCE-ID" 20261123) "SUMMARY:Walk with Kim" (at "DTSTART" 20261123))
                 (true (search (format nil "20261130T~a0000" sent) (cs-walk server)) "~a" (cs-walk server))
                 (true (search "20261207T070000" (cs-walk server)) "~a" (cs-walk server)))))))

(defun cs-synced (server text &key (days 0) (zone (cs-zone)) (edit #'identity))
  "TEXT, the calendars' file, synced with SERVER DAYS after CS-NOW on ZONE's clock, changed by EDIT, a function of
the text, while the sync ran: its new text, and the pass."
  (let* ((caldav::*transport* (cs-transport server))
         (account '(:name "Home" :url "https://cal.example.org/" :user "kiwi" :password "p\"w"))
         (calendar (first (caldav::account-calendars account)))
         (section (caldav::section-of (caldav::calendar-sections text (caldav::file-entries text))
                                      (getf calendar :url)))
         (pass (caldav::sync-calendar account calendar section :zone zone :now (+ (cs-now) (* 86400 days)))))
    (values (cs-taken-in (funcall edit text) (list pass)) pass)))

(defun cs-stamps (text)
  "The lines of TEXT that are timestamps."
  (remove-if-not (lambda (line) (uiop:string-prefix-p "<" line)) (uiop:split-string text :separator '(#\Newline))))

(defun cs-read-back (event &key (days 0))
  "The timestamps the package writes for EVENT, a calendar file, DAYS after CS-NOW: its times as its reader reads
them."
  (cs-stamps (caldav::calendar-entries (first (caldav::icalendar-read event))
                                       :zone (cs-zone) :now (+ (cs-now) (* 86400 days)))))

(define-test (caldav added-periods-last-their-own-length)
  ;; an added date of a period (RDATE;VALUE=PERIOD) of an event whose times are written out lasts to its end, or
  ;; for its length
  (let ((stamps (cs-stamps (cs-entries (cs-calendar "BEGIN:VEVENT" "UID:night@example.org" "SUMMARY:Night shift"
                                                    "DTSTART;TZID=Europe/Stockholm:20261130T220000"
                                                    "DTEND;TZID=Europe/Stockholm:20261201T060000"
                                                    "RRULE:FREQ=MONTHLY;BYDAY=MO,TU,WE,TH,FR;BYSETPOS=-1"
                                                    (concatenate 'string "RDATE;VALUE=PERIOD;TZID=Europe/Stockholm:"
                                                                 "20261024T230000/PT10H,"
                                                                 "20261110T230000/20261111T090000,"
                                                                 "20261112T200000/PT1H30M")
                                                    "END:VEVENT")))))
    ;; a length in hours is time passed, across the clock's change on 25 October too
    (is equal '("<2026-10-24 Sat 23:00>--<2026-10-25 Sun 08:00>" "<2026-11-10 Tue 23:00>--<2026-11-11 Wed 09:00>"
                "<2026-11-12 Thu 20:00-21:30>" "<2026-11-30 Mon 22:00>--<2026-12-01 Tue 06:00>")
        (subseq stamps 0 4)))
  ;; and so is an event's own length (DURATION)
  (is equal '("<2026-10-24 Sat 23:00>--<2026-10-25 Sun 08:00>")
      (cs-stamps (cs-entries (cs-calendar "BEGIN:VEVENT" "UID:late@example.org" "SUMMARY:Late shift"
                                          "DTSTART;TZID=Europe/Stockholm:20261024T230000" "DURATION:PT10H"
                                          "END:VEVENT")))))

(define-test (caldav written-out-sent-again-as-written)
  ;; a cancel taken back while the sync deleted an event of times written out: the event sent anew has the times
  ;; as they were written, the one left out and the one moved too, and goes on after them
  (with-cs-state ()
    (let ((server (make-cs-server)) (text ""))
      (cs-server-put server "/kiwi/home/walk.ics"
                     (cs-ical-lines "BEGIN:VCALENDAR" "VERSION:2.0" "BEGIN:VEVENT" "UID:walk@example.org"
                                    "SUMMARY:Night shift" "DTSTART;TZID=Europe/Stockholm:20250101T220000"
                                    "DTEND;TZID=Europe/Stockholm:20250102T060000" "RRULE:FREQ=DAILY"
                                    "EXDATE;TZID=Europe/Stockholm:20261105T220000" "END:VEVENT"
                                    "BEGIN:VEVENT" "UID:walk@example.org" "SUMMARY:Night shift"
                                    "RECURRENCE-ID;TZID=Europe/Stockholm:20261110T220000"
                                    "DTSTART;TZID=Europe/Stockholm:20261110T230000"
                                    "DTEND;TZID=Europe/Stockholm:20261111T070000" "END:VEVENT"
                                    "BEGIN:VEVENT" "UID:walk@example.org" "SUMMARY:Night shift"
                                    "RECURRENCE-ID;TZID=Europe/Stockholm:20261112T220000"
                                    "DTSTART;TZID=Europe/Stockholm:20261112T220000"
                                    "DTEND;TZID=Europe/Stockholm:20261113T080000" "END:VEVENT" "END:VCALENDAR"))
      (dotimes (i 2) (setf text (cs-synced server text)))
      (flet ((stamps (text) (cs-stamps text)))
        (let ((before (stamps text)))
          ;; the last day written is that of the last time written, a time left out not counted among them
          (true (search ":WRITTEN-UNTIL: [2028-03-11 Sat]" text) "~a" (subseq text 0 300))
          (true (member "<2026-11-10 Tue 23:00>--<2026-11-11 Wed 07:00>" before :test #'string=))
          (true (member "<2026-11-12 Thu 22:00>--<2026-11-13 Fri 08:00>" before :test #'string=))
          (false (member "<2026-11-05 Thu 22:00>--<2026-11-06 Fri 06:00>" before :test #'string=))
          (setf text (cs-synced server (cs-replaced text "Night" "CANCELLED Night") :edit (constantly text)))
          (is = 0 (hash-table-count (cs-server-events server)))
          (dotimes (i 2) (setf text (cs-synced server text)))
          (is = 1 (hash-table-count (cs-server-events server)))
          (is equal before (stamps text))
          ;; the event sent, read back, has those times, and goes on after them; in the plainest form: its start
          ;; the first time written, the rule's times not written left out, a time moved added, one longer changed
          (let* ((sent (loop for (nil . e) being the hash-values of (cs-server-events server) return e))
                 (unfolded (cl-ppcre:regex-replace-all "\\r\\n[ \\t]" sent "")))
            (is equal before (cs-read-back sent))
            (cs-says unfolded "RRULE:FREQ=DAILY"
                     (format nil "DTSTART;TZID=Europe/Stockholm:~aT220000" (remove #\- (subseq (first before) 1 11)))
                     "EXDATE;TZID=Europe/Stockholm:20261105T220000,20261110T220000"
                     "RDATE;TZID=Europe/Stockholm:20261110T230000"
                     "RECURRENCE-ID;TZID=Europe/Stockholm:20261112T220000"
                     "DTEND;TZID=Europe/Stockholm:20261113T080000")
            (is = 1 (cs-count-lines "^RDATE" unfolded))
            (false (search "UNTIL=" unfolded)))
          ;; a rule that cannot be read is said
          (let* ((entry (subseq text (search "** " text)))
                 (copy (cs-replaced entry ":UID: [^\\n]*\\n" "" "FREQ=DAILY" "FREQ=SOMETIMES" "Night" "Day")))
            (multiple-value-bind (after pass) (cs-synced server (concatenate 'string text copy))
              (declare (ignore after))
              (true (find-if (lambda (f) (search "its rule cannot be read: FREQ=SOMETIMES" f))
                             (caldav::calendar-pass-failed pass))
                    "~a" (caldav::calendar-pass-failed pass))))))))
  ;; a rule that ends after a count, after the times written, is not sent from a start it does not have: the
  ;; entry is said
  (with-cs-state ()
    (let ((server (make-cs-server)) (text ""))
      (cs-server-put server "/kiwi/home/walk.ics" (cs-nightly "RRULE:FREQ=DAILY;COUNT=2000"))
      (dotimes (i 2) (setf text (cs-synced server text)))
      (setf text (cs-synced server (cs-replaced text "Night" "CANCELLED Night") :edit (constantly text)))
      (multiple-value-bind (after pass) (cs-synced server text)
        (is = 0 (hash-table-count (cs-server-events server)))
        (true (find-if (lambda (f) (search "counts its times from a start not written" f))
                       (caldav::calendar-pass-failed pass)))
        (true (search "** Night shift" after)))))
  ;; one that ends within the times written ends at the last of them
  (with-cs-state ()
    (let ((server (make-cs-server)) (text ""))
      (cs-server-put server "/kiwi/home/walk.ics" (cs-nightly "RRULE:FREQ=DAILY;COUNT=900"))
      (dotimes (i 2) (setf text (cs-synced server text)))
      (false (search ":WRITTEN-UNTIL:" text))
      (let ((before (cs-stamps text)))
        (setf text (cs-synced server (cs-replaced text "Night" "CANCELLED Night") :edit (constantly text)))
        (dotimes (i 2) (setf text (cs-synced server text)))
        (let ((sent (loop for (nil . e) being the hash-values of (cs-server-events server) return e)))
          (is equal before (cs-read-back (or sent "")))
          (cs-says (or sent "") "RRULE:FREQ=DAILY;UNTIL=20270619T200000Z")
          (false (search "RDATE" (or sent ""))))))))

(define-test (caldav renewed-entry-deleted-meanwhile)
  ;; an entry deleted while the sync that wrote its times again ran stays deleted
  (with-cs-state ()
    (let ((server (make-cs-server)) (text ""))
      (cs-server-put server "/kiwi/home/walk.ics" (cs-nightly "RRULE:FREQ=DAILY"))
      (dotimes (i 2) (setf text (cs-synced server text)))
      (let ((after (cs-synced server text :days 300
                                          :edit (lambda (text) (subseq text 0 (search "** Night shift" text))))))
        (false (search "Night shift" after) "~a" after)))))

(define-test (caldav copy-chosen-of-alike-entries)
  ;; an entry and its copy with its UID, each changed as much: the first is the event's
  (with-cs-state ()
    (let ((server (make-cs-server)) (text ""))
      (cs-server-put server "/kiwi/home/one.ics"
                     (cs-event-text "UID:one@example.org" "SUMMARY:One" "DTSTART;VALUE=DATE:20261109"))
      (dotimes (i 2) (setf text (cs-synced server text)))
      (let* ((entry (subseq text (search "** " text)))
             (placed (lambda (entry room) (cs-replaced entry ":END:" (format nil ":LOCATION: ~a~%:END:" room)))))
        (setf text (concatenate 'string (subseq text 0 (search "** " text))
                                (funcall placed entry "Room 1") (funcall placed entry "Room 2")))
        (cs-synced server text)
        (cs-says (cdr (gethash "/kiwi/home/one.ics" (cs-server-events server))) "LOCATION:Room 1")))))

(define-test (caldav repeating-task-done-counts-its-times)
  ;; a time left out is passed over whatever zone it is written in, and counts in the rule's count; a part of
  ;; another name that ends in COUNT is left alone; one of two rules is never moved
  (flet ((done-once (&rest lines)
           (with-cs-state ()
             (let ((server (make-cs-server)) (text ""))
               (cs-server-put server "/kiwi/home/walk.ics"
                              (apply #'cs-ical-lines
                                     (append '("BEGIN:VCALENDAR" "VERSION:2.0" "BEGIN:VTODO" "UID:walk@example.org"
                                               "SUMMARY:Water plants")
                                             lines '("END:VTODO" "END:VCALENDAR"))))
               (dotimes (i 2) (setf text (cs-synced server text)))
               (cs-synced server (cs-replaced text "TODO Water" "DONE Water"))
               (cs-walk server)))))
    (cs-says (done-once "DTSTART;TZID=Europe/Stockholm:20261109T090000" "DUE;TZID=Europe/Stockholm:20261109T100000"
                        "RRULE:FREQ=WEEKLY;COUNT=3" "EXDATE:20261116T080000Z")
             "DTSTART;TZID=Europe/Stockholm:20261123T090000" "DUE;TZID=Europe/Stockholm:20261123T100000"
             "RRULE:FREQ=WEEKLY;COUNT=1" "STATUS:NEEDS-ACTION")
    (cs-says (done-once "DUE;VALUE=DATE:20261110" "RRULE:FREQ=WEEKLY;X-RECOUNT=7;COUNT=3")
             "DUE;VALUE=DATE:20261117" "RRULE:FREQ=WEEKLY;X-RECOUNT=7;COUNT=2")
    ;; two rules: left done, its dates where they were
    (let ((walk (done-once "DUE;VALUE=DATE:20261110" "RRULE:FREQ=WEEKLY" "RRULE:FREQ=MONTHLY;BYMONTHDAY=10")))
      (cs-says walk "DUE;VALUE=DATE:20261110" "STATUS:COMPLETED")
      (false (search "NEEDS-ACTION" walk)))))

(define-test (caldav written-out-copy-sent-as-new)
  ;; an entry of times written out, copied without its UID: sent as a new event of its times and its rule, which
  ;; read back gives those times
  (with-cs-state ()
    (let ((server (make-cs-server)) (text ""))
      (cs-server-put server "/kiwi/home/walk.ics"
                     (cs-event-text "UID:walk@example.org" "SUMMARY:Pay rent"
                                    "DTSTART;TZID=Europe/Stockholm:20261130T090000"
                                    "DTEND;TZID=Europe/Stockholm:20261130T100000"
                                    "RRULE:FREQ=MONTHLY;BYDAY=MO,TU,WE,TH,FR;BYSETPOS=-1"))
      (dotimes (i 2) (setf text (cs-synced server text)))
      (true (search ":RRULE:" text) "~a" text)
      (let* ((at (search "** " text)) (entry (subseq text at)))
        (setf text (cs-synced server
                              (concatenate 'string text
                                           (cs-replaced entry "Pay rent" "Pay the loan" ":UID: [^\\n]*\\n" "")))))
      (is = 2 (hash-table-count (cs-server-events server)) "~a" text)
      (let ((sent (loop for (nil . e) being the hash-values of (cs-server-events server)
                        when (search "SUMMARY:Pay the loan" e) return e)))
        (true sent)
        (cs-says (or sent "") "RRULE:FREQ=MONTHLY;BYDAY=MO,TU,WE,TH,FR;BYSETPOS=-1")
        (is equal (cs-stamps (subseq text (search "** Pay the loan" text))) (cs-read-back (or sent ""))))
      (is = 2 (cs-count-lines "^:UID: " text) "~a" text)
      (is string= text (cs-synced server text)))))

(define-test (caldav repeating-task-done-moves-on)
  ;; done here, a repeating task moves on to its next time, the times left out passed over, on both sides
  (with-cs-state ()
    (let ((server (make-cs-server)) (text ""))
      (cs-server-put server "/kiwi/home/walk.ics"
                     (cs-ical-lines "BEGIN:VCALENDAR" "VERSION:2.0" "BEGIN:VTODO" "UID:walk@example.org"
                                    "SUMMARY:Water plants" "DTSTART;VALUE=DATE:20261109" "DUE;VALUE=DATE:20261110"
                                    "RRULE:FREQ=WEEKLY;COUNT=5" "EXDATE;VALUE=DATE:20261116" "END:VTODO"
                                    "END:VCALENDAR"))
      (dotimes (i 2) (setf text (cs-synced server text)))
      (cs-puts server)
      (setf text (cs-synced server (cs-replaced text
                                                "TODO Water plants\\n"
                                                (format nil "DONE Water plants~%CLOSED: [2026-11-10 Tue 10:00] ")
                                                ":END:\\n"
                                                (format nil ":END:~%:LOGBOOK:~%- State \"DONE\"       from ~
                                                             \"TODO\"       [2026-11-10 Tue 10:00]~%:END:~%"))))
      (is = 1 (cs-puts server))
      (false (search "CLOSED" text) "~a" text)
      (true (search "- State \"DONE\"" text) "~a" text)
      (cs-says (cs-walk server) "DTSTART;VALUE=DATE:20261123" "DUE;VALUE=DATE:20261124" "STATUS:NEEDS-ACTION"
               "RRULE:FREQ=WEEKLY;COUNT=3" "EXDATE;VALUE=DATE:20261116")
      (false (search "COMPLETED" (cs-walk server)))
      (true (search "** TODO Water plants" text) "~a" text)
      (true (search "DEADLINE: <2026-11-24 Tue>" text) "~a" text)
      (true (search "SCHEDULED: <2026-11-23 Mon>" text) "~a" text)
      (dotimes (i 2) (is string= text (cs-synced server text)))
      (is = 0 (cs-puts server))
      ;; its last time done: done for good
      (cs-server-put server "/kiwi/home/walk.ics"
                     (cs-ical-lines "BEGIN:VCALENDAR" "VERSION:2.0" "BEGIN:VTODO" "UID:walk@example.org"
                                    "SUMMARY:Water plants" "DUE;VALUE=DATE:20261124" "RRULE:FREQ=WEEKLY;COUNT=1"
                                    "END:VTODO" "END:VCALENDAR"))
      (setf text (cs-synced server text))
      (cs-puts server)
      (setf text (cs-synced server (cs-replaced text "TODO Water" "DONE Water")))
      (cs-says (cs-walk server) "DUE;VALUE=DATE:20261124" "STATUS:COMPLETED")
      (true (search "** DONE Water plants" text) "~a" text))))

(define-test (caldav renewed-times-alone-change)
  ;; times written out again: your keyword, priority, deadline, note and own timestamp stay, and so does an edit
  ;; made while the sync ran; an entry deleted meanwhile stays deleted
  (with-cs-state ()
    (let ((server (make-cs-server)) (text ""))
      (cs-server-put server "/kiwi/home/walk.ics" (cs-nightly "RRULE:FREQ=DAILY"))
      (dotimes (i 2) (setf text (cs-synced server text)))
      (setf text (cs-replaced text "\\*\\* Night shift\\n" (format nil "** TODO [#A] Night shift~%DEADLINE: <2026-11-01 Sun>~%")
                              "\\n\\z" (format nil "~%<2026-11-07 Sat 12:00>~%Bring a torch.~%")))
      (setf text (cs-synced server text))
      (is = 0 (cs-puts server))
      (multiple-value-bind (kept pass)
          (cs-synced server text :days 300 :edit (lambda (text) (cs-replaced text "torch" "lamp")))
        (is string= "" (cs-synced server text :days 300 :edit (constantly "")))
        (is string= "2029-01-04" (first (last (sort (cs-days-of kept) #'string<))))
        (true (search (format nil "** TODO [#A] Night shift~%DEADLINE: <2026-11-01 Sun>~%:PROPERTIES:") kept)
              "~a" (subseq kept 0 400))
        (is = 1 (cs-count-lines "^<2026-11-07 Sat 12:00>$" kept))
        (true (search "Bring a lamp." kept))
        (false (search ":conflict:" kept))
        (is = 501 (length (cs-days-of kept)))
        (is equal '() (caldav::calendar-pass-failed pass))
        (is string= "" (caldav::merged-text "" (list pass)))
        (cs-synced server kept :days 300)
        (is = 0 (cs-puts server))))))

(define-test (caldav marks-of-yours-on-an-event)
  ;; a keyword, a priority, a deadline and, beside times written out, a timestamp put on an event: kept when it
  ;; changes on the server, and the entry kept when it is deleted there; nothing of them is sent
  (with-cs-entry (server text "SUMMARY:Walk" "DTSTART;VALUE=DATE:20261109")
    (cs-puts server)
    (setf text (cs-sync server (cs-replaced text "\\*\\* Walk\\n"
                                            (format nil "** TODO [#A] Walk~%DEADLINE: <2026-11-01 Sun>~%"))))
    (is = 0 (cs-puts server))
    (cs-server-put server "/kiwi/home/walk.ics"
                   (cs-event-text "UID:walk@example.org" "SUMMARY:Long walk" "DTSTART;VALUE=DATE:20261110"))
    (setf text (cs-sync server text))
    (true (search (format nil "** TODO [#A] Long walk~%DEADLINE: <2026-11-01 Sun>~%:PROPERTIES:") text) "~a" text)
    (true (search "<2026-11-10 Tue>" text))
    (false (search "<2026-11-09 Mon>" text))
    (false (search ":conflict:" text))
    (cs-server-delete server "/kiwi/home/walk.ics")
    (true (search "** TODO [#A] Long walk :removed:" (cs-sync server text))))
  (with-cs-state ()
    (let ((server (make-cs-server)) (text ""))
      (cs-server-put server "/kiwi/home/walk.ics" (cs-nightly "RRULE:FREQ=DAILY"))
      (dotimes (i 2) (setf text (cs-sync server text)))
      (setf text (cs-sync server (concatenate 'string text (format nil "<2026-11-07 Sat 12:00>~%"))))
      (cs-server-put server "/kiwi/home/walk.ics" (cs-nightly "LOCATION:Harbour" "RRULE:FREQ=DAILY"))
      (setf text (cs-sync server text))
      (true (search "Harbour" text))
      (is = 1 (cs-count-lines "^<2026-11-07 Sat 12:00>$" text))
      (false (search ":conflict:" text)))))

(define-test (caldav new-entry-found-again)
  ;; new entries edited while the sync that sent them ran: each event's UID goes into its own entry, found by its
  ;; text or its title and times as they were, or into none, the event fetched as new
  (flet ((file (&rest entries)
           (format nil "* Home~%:PROPERTIES:~%:CALENDAR: https://cal.example.org/kiwi/home/~%:END:~%~{** ~a~%~}" entries))
         (held (server)
           (sort (loop for (nil . text) being the hash-values of (cs-server-events server)
                       collect (aref (nth-value 1 (cl-ppcre:scan-to-strings "SUMMARY:([^\\r\\n]*)" text)) 0))
                 #'string<)))
    (loop for (before after events) in
          '((("Dentist~%<2026-11-09 Mon>") ("Party~%<2026-11-20 Fri>") ("Dentist" "Party"))
            (("Wal~%<2026-11-09 Mon>" "Swim~%<2026-11-10 Tue>")
             ("Walk~%<2026-11-09 Mon>" "Swim~%<2026-11-10 Tue>" "Extra~%<2026-11-11 Wed>")
             ("Extra" "Swim" "Wal" "Walk"))
            (("Dentist~%<2026-11-09 Mon>" "Never~%<2026-11-09 Mon>~%<2026-11-10 Tue +1w>")
             ("Never~%<2026-11-09 Mon>~%<2026-11-10 Tue +1w>") ("Dentist"))
            ;; one deleted while it was sent is not another of the same day: it is fetched again
            (("Dentist~%<2026-11-09 Mon>") ("Lunch~%<2026-11-09 Mon>") ("Dentist" "Lunch"))
            ;; nor one whose title begins alike
            (("Call Anna~%<2026-11-09 Mon 10:00>") ("Call Bob~%<2026-11-09 Mon 10:00>") ("Call Anna" "Call Bob")))
          do (with-cs-state ()
               (let* ((server (make-cs-server))
                      (before (apply #'file (mapcar (lambda (e) (format nil e)) before)))
                      (after (apply #'file (mapcar (lambda (e) (format nil e)) after)))
                      (text (cs-synced server before :edit (constantly after))))
                 (dotimes (i 2) (setf text (cs-synced server text)))
                 (is equal events (held server) "~a" text)
                 (dolist (title events) (true (search (format nil "** ~a~%" title) text) "~a" text))
                 (is string= text (cs-synced server text)))))))

(define-test (caldav which-of-two-is-the-event)
  ;; two entries of one UID, the copy above: the event's is the one unchanged, else of its title
  (with-cs-entry (server text "SUMMARY:Walk" "ORGANIZER:mailto:kim@example.org" "DTSTART;VALUE=DATE:20261109")
    (let* ((at (search "** " text)) (entry (subseq text at)))
      (flet ((above (copy) (concatenate 'string (subseq text 0 at) copy entry)))
        (cs-puts server)
        (let ((other (above (cs-replaced entry "Walk" "Two" "Mon" "Mon 10:00"))))
          (is string= other (cs-sync server other))
          (is string= (cs-replaced other "Walk" "Walk far") (cs-sync server (cs-replaced other "Walk" "Walk far")))
          (true (search "SUMMARY:Walk far" (cs-walk server)))
          (cs-sync server other))
        ;; a cancelled copy deletes nothing while the other stands
        (cs-sync server (above (cs-replaced entry "Walk" "CANCELLED Walk")))
        (true (cs-walk server))
        (true (search "ORGANIZER" (cs-walk server)))
        ;; deleted on the server: neither brings it back
        (let ((both (cs-sync server (above (cs-replaced entry "Walk" "Two")))))
          (cs-server-delete server "/kiwi/home/walk.ics")
          (dotimes (i 2) (setf both (cs-sync server both)))
          (false (cs-walk server))
          (true (search "** Two :removed:" both) "~a" both))))))

(define-test (caldav tags-of-an-older-caldav)
  ;; an entry an older caldav tagged for a category of its event named as a mark: said, with what to do, and the
  ;; event is neither cancelled nor left unsynced without a word
  (with-cs-entry (server text "SUMMARY:Walk" "STATUS:CONFIRMED" "CATEGORIES:work,cancelled,conflict"
                              "DTSTART;VALUE=DATE:20261109")
    (cs-puts server)
    (multiple-value-bind (now pass) (cs-synced server (cs-replaced text "Walk[^\\n]*" "Walk far :work:cancelled:"))
      (is = 1 (cs-puts server))
      (cs-says (cs-walk server) "SUMMARY:Walk far" "STATUS:CONFIRMED" "CATEGORIES:work,cancelled,conflict")
      (is = 1 (count-if (lambda (f) (search "Walk far is tagged cancelled for a category of its event" f))
                        (caldav::calendar-pass-failed pass)))
      (true (null (caldav::calendar-pass-failed (nth-value 1 (cs-synced server now)))))
      (let ((aside (cs-replaced now "cancelled:" "conflict:" "far" "farther")))
        (multiple-value-bind (after pass) (cs-synced server aside)
          (is string= aside after)
          (is = 0 (cs-puts server))
          (true (find-if (lambda (f) (search "Walk farther is not synced, as it is tagged conflict" f))
                         (caldav::calendar-pass-failed pass)))))))
  ;; the tag cancels an event that has no such category
  (with-cs-entry (server text "SUMMARY:Walk" "DTSTART;VALUE=DATE:20261109")
    (cs-sync server (cs-replaced text "Walk" "Walk :cancelled:"))
    (cs-says (cs-walk server) "STATUS:CANCELLED")))

(define-test (caldav cancelling-taken-back-meanwhile)
  ;; CANCELLED taken back while the sync deletes the event: the entry is sent again as a new event
  (with-cs-entry (server text "SUMMARY:Walk" "DTSTART;VALUE=DATE:20261109")
    (let ((after (cs-synced server (cs-replaced text "Walk" "CANCELLED Walk") :edit (constantly text))))
      (is = 0 (hash-table-count (cs-server-events server)))
      (false (search ":removed:" after))
      (setf after (cs-synced server after))
      (is = 1 (hash-table-count (cs-server-events server)))
      (is = 1 (cs-count-lines "^:UID:" after))
      ;; under a UID of its own: the deleted event's is not used again
      (false (search "walk@example.org" after) "~a" after)
      (false (loop for (nil . e) being the hash-values of (cs-server-events server)
                   thereis (search "UID:walk@example.org" e))))))

(define-test (caldav entry-read-in-its-own-zone)
  ;; the system's zone changed after an entry was written: its times are still those of the zone it was written in
  (with-cs-state ()
    (let ((server (make-cs-server)) (text "") (tokyo (tuatara:time-zone-named "Asia/Tokyo")))
      (cs-server-put server "/kiwi/home/walk.ics"
                     (cs-event-text "UID:walk@example.org" "SUMMARY:Walk"
                                    "DTSTART;TZID=Europe/Stockholm:20261109T090000"
                                    "DTEND;TZID=Europe/Stockholm:20261109T100000"))
      (dotimes (i 2) (setf text (cs-synced server text)))
      (cs-puts server)
      (dotimes (i 2) (is string= text (cs-synced server text :zone tokyo)))
      (is = 0 (cs-puts server))
      (dolist (title '("Walk far" "Walk farther"))
        (setf text (cs-synced server (cs-replaced text "\\*\\* [^\\n]*" (format nil "** ~a" title)) :zone tokyo))
        (cs-says (cs-walk server) (format nil "SUMMARY:~a" title) "DTSTART;TZID=Europe/Stockholm:20261109T090000"))
      ;; changed on the server, it is written on the clock of today's zone, and read on it
      (cs-server-put server "/kiwi/home/walk.ics"
                     (cs-event-text "UID:walk@example.org" "SUMMARY:Walk"
                                    "DTSTART;TZID=Europe/Stockholm:20261110T090000"
                                    "DTEND;TZID=Europe/Stockholm:20261110T100000"))
      (setf text (cs-synced server text :zone tokyo))
      (true (search "<2026-11-10 Tue 17:00-18:00>" text) "~a" text)
      (cs-synced server (cs-replaced text "17:00-18:00" "18:00-19:00") :zone tokyo)
      (cs-says (cs-walk server) "DTSTART;TZID=Asia/Tokyo:20261110T180000"))))

;;; The sync under random changes. Both sides change at random, the calendars' file here and the stand-in server
;;; there, some while a sync runs, and some answers of the server fail; a plain model keeps every word written.
;;; FUZZ_SEED=N FUZZ_ROUNDS=1 tools/test.sh runs round N again, FUZZ_ROUNDS=2000 a long run; FUZZ_SHOW=1 shows
;;; the file and the server after each sync.

(defun cs-environment (name)
  "The text of the environment variable NAME, or NIL when it is not set or empty."
  (let ((text (uiop:getenv name))) (and text (plusp (length text)) text)))

(defun cs-environment-number (name default)
  "The number the environment variable NAME holds, or DEFAULT."
  (let ((text (cs-environment name))) (if text (parse-integer text) default)))

(defparameter *cs-random-rounds* 120
  "How many rounds of random changes the normal suite runs.")

(defparameter *cs-random-kept* '(9 28 36 86 326 1158 1295)
  "The seeds of rounds that failed once, run each time.")

(defstruct cs-known
  "What the model knows of one event: NUMBER, its KIND (:SINGLE, :ALLDAY, :WEEKLY, :MONTHLY, :TASK), its UID once
it has one, whether you deleted it here (GONE-HERE) or it was deleted there (GONE-THERE), whether you cancelled it,
gave it a priority (MARKED) or a keyword (KEYWORD); WRITTEN, the words written here, the latest first, each (FIELD
HERE THERE) as the file and the server say it; OWN, your own lines; ALARMS; DESCRIBED, the description last written
there; HERE and THERE, whether it was edited on that side; UNSEEN, whether edited there since the last sync that
ended whole; AFTER-GONE, whether edited there since you deleted it or unseen then; COPIED, whether you copied
it with its UID (:WHOLE when with all its lines); DELETED-UID, the UID of its event a sync deleted as you
cancelled it, and UNCANCELLED, whether you took a cancel back."
  number kind uid gone-here gone-there cancelled marked keyword written own alarms described here there unseen
  after-gone copied deleted-uid uncancelled)

(defstruct cs-world
  "One round: the SERVER, the TEXT of the calendars' file, the events KNOWN, the NUMBER of words made so far, the
DAYS gone by, the text of the file each sync read (SEEN), every text the server was sent (SENT), the STEPS done
and the FAULTS found, the latest first, whether the server lists every event (LISTS), the COPIES of entries made
with their UID, each the word that marks it, and their titles (COPY-TITLES), and the DIRECTORY the calendar's
state is kept in."
  (server (make-cs-server)) (text "") (known '()) (number 0) (days 0) (seen '()) (sent '()) (steps '()) (faults '())
  lists (copies '()) (copy-titles '()) directory)

(defun cs-step (world control &rest arguments)
  "Note a step of WORLD's round."
  (push (apply #'format nil control arguments) (cs-world-steps world)))

(defun cs-fault (world control &rest arguments)
  "Note a fault found in WORLD."
  (pushnew (apply #'format nil control arguments) (cs-world-faults world) :test #'string=))

(defun cs-word (world letter)
  "A word beginning with LETTER that is nowhere else in WORLD."
  (format nil "~a~dq" letter (incf (cs-world-number world))))

(defun cs-pick (list)
  "One of LIST at random, or NIL."
  (and list (nth (random (length list)) list)))

(defun cs-slot (world)
  "A start no other event of WORLD has: as the file says it, and as the server does."
  (let ((n (incf (cs-world-number world))))
    (multiple-value-bind (days minute) (floor (* n 7) 60)
      (multiple-value-bind (year month day) (tuatara:day-date (+ (tuatara:day-number 2026 11 2) (mod (* 3 days) 25)))
        (let ((hour (+ 8 (mod days 10))))
          (values (format nil "~a ~2,'0d:~2,'0d-~2,'0d:~2,'0d"
                          (subseq (tuatara:org-day-timestamp-text (tuatara:day-number year month day)) 1 15)
                          hour minute (1+ hour) minute)
                  (format nil "~4,'0d~2,'0d~2,'0dT~2,'0d~2,'0d00" year month day hour minute)))))))

(defun cs-later (start)
  "An hour after START, as the server says a time."
  (format nil "~a~2,'0d~a" (subseq start 0 9) (1+ (parse-integer start :start 9 :end 11)) (subseq start 11)))

;;; The entries of the file as text

(defun cs-chunks (text)
  "TEXT, the calendars' file, in its parts: what is before its first entry, then each entry."
  (let ((starts (append (let ((at '())) (cl-ppcre:do-matches (s e "(?m)^\\*\\* " text (nreverse at)) (push s at)))
                        (list (length text)))))
    (cons (subseq text 0 (first starts))
          (loop for (a b) on starts while b collect (subseq text a b)))))

(defun cs-aside-p (chunk)
  "True when CHUNK, an entry, is tagged as one the sync leaves alone."
  (cl-ppcre:scan "\\A[^\\n]*:(?:conflict|removed):" chunk))

(defun cs-chunk-of-p (chunk known)
  "True when CHUNK is an entry of the event KNOWN."
  (or (search (format nil "- own-~d:" (cs-known-number known)) chunk)
      (and (cs-known-uid known) (search (format nil ":UID: ~a~%" (cs-known-uid known)) chunk))))

(defun cs-live-p (chunk known)
  "True when CHUNK, an entry, is a synced one of KNOWN: not tagged aside, nor a copy of yours."
  (and (not (cs-aside-p chunk)) (not (search "- copy-" chunk)) (cs-chunk-of-p chunk known)))

(defun cs-live (text known)
  "The entries of KNOWN in TEXT that are synced (CS-LIVE-P)."
  (remove-if-not (lambda (chunk) (cs-live-p chunk known)) (rest (cs-chunks text))))

(defun cs-with-chunk (text known change)
  "TEXT with the first synced entry of KNOWN changed by CHANGE, a function of it giving its new text."
  (let* ((chunks (cs-chunks text))
         (chunk (find-if (lambda (c) (cs-live-p c known)) (rest chunks))))
    (format nil "~{~a~}" (mapcar (lambda (c) (if (eq c chunk) (funcall change c) c)) chunks))))

(defun cs-event-of (world known)
  "The event of KNOWN on WORLD's server: its path, and its text; NIL when it is not there."
  (when (cs-known-uid known)
    (loop for path being the hash-keys of (cs-server-events (cs-world-server world)) using (hash-value (nil . text))
          when (search (format nil "UID:~a~c" (cs-known-uid known) #\Return) text)
            do (return (values path text)))))

(defun cs-field (text regex)
  "The first group of REGEX in TEXT, or NIL."
  (let ((found (nth-value 1 (cl-ppcre:scan-to-strings regex text)))) (and found (aref found 0))))

;;; Changes here

(defun cs-write (known field here there)
  "Note that FIELD of KNOWN was written here, HERE in the file and THERE for the server."
  (setf (cs-known-here known) t
        (cs-known-written known) (cons (list field here there)
                                       (remove field (cs-known-written known) :key #'first :test #'equal))))

(defun cs-new-here (world text)
  "TEXT with a new entry, an event's or a task's."
  (let* ((title (cs-word world "T")) (kind (cs-pick '(:single :single :allday :task))) (task (eq kind :task))
         (known (make-cs-known :number (incf (cs-world-number world)) :kind kind))
         (own (cs-word world "own")))
    (multiple-value-bind (here there) (cs-slot world)
      (when (eq kind :allday) (setf here (subseq here 0 14) there (subseq there 0 8)))
      (push known (cs-world-known world))
      (cs-write known :title title title)
      (cs-write known :start (subseq here 0 (min 20 (length here))) there)
      (push own (cs-known-own known))
      (cs-step world "here: new ~(~a~) ~d, ~a at ~a" (cs-known-kind known) (cs-known-number known) title here)
      (concatenate 'string
                   (if (search ":CALENDAR:" text)
                       text
                       (format nil "* Home~%:PROPERTIES:~%:CALENDAR: https://cal.example.org/kiwi/home/~%:END:~%"))
                   (if task
                       (format nil "** TODO ~a~%DEADLINE: <~a>~%- own-~d: ~a~%" title (subseq here 0 20)
                               (cs-known-number known) own)
                       (format nil "** ~a~%<~a>~%- own-~d: ~a~%" title here (cs-known-number known) own))))))

(defvar *cs-meanwhile* nil
  "True while a change is made as a sync runs.")

(defvar *cs-focus* nil
  "What a random round makes more of, or NIL: :RENEWAL, events whose times are written out, long waits and
deletions while a sync writes them again; :COPIES, copies with their UID and their entries retitled; :CANCELS,
events whose times are written out, cancels and cancels taken back while a sync runs.")

(defun cs-change-here (world text known)
  "TEXT with the entry of KNOWN changed at random."
  (let* ((chunk (first (cs-live text known))) (drawer (search ":PROPERTIES:" chunk)) (kind (cs-known-kind known))
         (n (cs-known-number known)))
    (flet ((change (regex new) (cs-with-chunk text known (lambda (c) (cl-ppcre:regex-replace regex c new)))))
      ;; a copy with its UID is left alone, and so is its entry but for words: the copy is the event's when that is
      ;; cancelled or deleted
      (ecase (cs-pick `(:title :title :own :own :start :mark
                               ,@(and (not (cs-known-copied known)) (not (cs-known-uncancelled known))
                                      ;; a sync is often hit by a deletion while it runs
                                      (if *cs-meanwhile*
                                          '(:delete :delete :delete :delete :delete :cancel)
                                          '(:delete :cancel)))
                               ,@(and (eq *cs-focus* :cancels) (not (cs-known-copied known))
                                      (not (cs-known-uncancelled known)) '(:cancel :cancel :cancel :cancel))
                               ,@(and drawer '(:place :place :copy))
                               ,@(and drawer (eq *cs-focus* :copies) '(:copy :copy :copy))
                               ,@(and (eq *cs-focus* :copies) (cs-known-copied known) '(:title :title :title :title))
                               ,@(and (eq kind :weekly) '(:occurrence :occurrence))
                               ,@(and (not (eq kind :task)) '(:keyword))))
        (:title (let ((title (cs-word world "T")))
                  (cs-write known :title title title)
                  (cs-step world "here: ~d titled ~a" n title)
                  (change "T\\d+q" title)))
        (:own (let ((own (cs-word world "own")))
                (push own (cs-known-own known))
                (cs-step world "here: ~d given the line ~a" n own)
                (cs-with-chunk text known (lambda (c) (format nil "~a- own-~d: ~a~%" c n own)))))
        (:start (multiple-value-bind (here there) (cs-slot world)
                  (case kind
                    ((:single :task)
                     (cs-write known :start (subseq here 0 20) there)
                     (cs-step world "here: ~d moved to ~a" n here)
                     (change "<2026[^>]*>" (format nil "<~a>" (if (eq kind :task) (subseq here 0 20) here))))
                    (:allday
                     (when (search (format nil "<~a>" (subseq here 0 14)) chunk) (return-from cs-change-here text))
                     (cs-write known :start (subseq here 0 14) (subseq there 0 8))
                     (cs-step world "here: ~d moved to ~a" n (subseq here 0 14))
                     (change "<2026[^>]*>" (format nil "<~a>" (subseq here 0 14))))
                    (t text))))
        (:keyword (setf (cs-known-keyword known) t)
         (cs-step world "here: ~d given a keyword" n)
         (if (cl-ppcre:scan "\\A\\*\\* (?:TODO|DONE|CANCELLED) " chunk) text (change "\\A\\*\\* " "** TODO ")))
        (:copy (let ((word (cs-word world "copy")) (uid (cs-field chunk ":UID: (\\S+)")))
                 (if (null uid)
                     text
                     (progn
                       (push word (cs-world-copies world))
                       (setf (cs-known-copied known) (if (eq *cs-focus* :copies) :whole t))
                       (cs-step world "here: ~d copied with its UID, ~a" n word)
                       (let ((title (cs-word world "T"))
                             ;; the entry retitled too, so that neither is as the event was
                             (retitled (and (eq *cs-focus* :copies) (zerop (random 2)) (cs-word world "T"))))
                         (push title (cs-world-copy-titles world))
                         (when retitled
                           (cs-write known :title retitled retitled)
                           (cs-step world "here: ~d titled ~a" n retitled))
                         ;; the copy has the entry's lines, or only its UID
                         (cs-with-chunk text known
                                        (lambda (c)
                                          (format nil "~a~a- copy-~d: ~a~%"
                                                  (if retitled (cl-ppcre:regex-replace "T\\d+q" c retitled) c)
                                                  (if (eq *cs-focus* :copies)
                                                      (cl-ppcre:regex-replace "T\\d+q" c title)
                                                      (format nil "** ~a~%:PROPERTIES:~%:UID: ~a~%:END:~%" title uid))
                                                  n word))))))))
        (:place (let ((place (cs-word world "P")))
                  (cs-write known :place place place)
                  (cs-step world "here: ~d placed ~a" n place)
                  (if (search ":LOCATION:" chunk)
                      (change ":LOCATION: [^\\n]*" (format nil ":LOCATION: ~a" place))
                      (change ":PROPERTIES:\\n" (format nil ":PROPERTIES:~%:LOCATION: ~a~%" place)))))
        (:delete (setf (cs-known-gone-here known) t (cs-known-after-gone known) (cs-known-unseen known))
         (cs-step world "here: ~d deleted" n)
         (cs-with-chunk text known (constantly "")))
        (:cancel (setf (cs-known-cancelled known) t (cs-known-here known) t (cs-known-keyword known) nil)
         (cs-step world "here: ~d cancelled" n)
         (change "\\A\\*\\* (?:TODO |DONE |CANCELLED )?" "** CANCELLED "))
        (:mark (setf (cs-known-marked known) t)
         (cs-step world "here: ~d given a priority" n)
         (if (search "[#A]" chunk) text (change "\\A\\*\\* (TODO |DONE |CANCELLED )?" "** \\1[#A] ")))
        (:occurrence
         (let* ((start (cs-field chunk "<(2026-\\d\\d-\\d\\d)"))
                (clock (cs-field chunk "<2026[^>]*? (\\d\\d:\\d\\d)-")))
           (if (or (null start) (null clock))
               text
               (let* ((day (+ (tuatara:day-number 2026 (parse-integer start :start 5 :end 7)
                                                  (parse-integer start :start 8))
                              (* 7 (1+ (random 8)))))
                      (time (+ (* 100 (parse-integer clock :end 2)) (parse-integer clock :start 3)))
                      (note (tuatara:org-occurrence-note :cancelled (cons day time) nil (cs-now)))
                      (stamp (cs-field note "for \\[([^\\]]*)\\]")))
                 (multiple-value-bind (year month of-month) (tuatara:day-date day)
                   (cs-write known (list :occurrence day) stamp
                             (format nil "~4,'0d~2,'0d~2,'0dT~4,'0d00" year month of-month time)))
                 (cs-step world "here: ~d cancelled on ~a" n stamp)
                 (if (search ":LOGBOOK:" chunk)
                     (change ":LOGBOOK:\\n" (format nil ":LOGBOOK:~%~a~%" note))
                     (change ":END:\\n" (format nil ":END:~%:LOGBOOK:~%~a~%:END:~%" note)))))))))))

(defun cs-edit-here (world text)
  "TEXT, the calendars' file of WORLD, with one random change of yours: a new entry, a change of one, a cancel
taken back, or, while a sync runs, often the deletion of an entry whose times are written out."
  (let* ((live (remove-if-not (lambda (k) (cs-live text k)) (cs-world-known world)))
         ;; one deleted here and written back as it changed there is left alone, and so is one copied whole, which
         ;; stays the event's only while it says as much of it as its copy
         (there (remove-if (lambda (k) (or (cs-known-cancelled k) (cs-known-gone-here k)
                                           (eq (cs-known-copied k) :whole)))
                           live))
         ;; a cancel is taken back while the sync that deletes the event runs, once
         (cancelled (and *cs-meanwhile*
                         (remove-if-not (lambda (k)
                                          (and (cs-known-cancelled k)
                                               (not (cs-known-gone-here k)) (not (cs-known-gone-there k))
                                               (uiop:string-prefix-p "** CANCELLED " (first (cs-live text k)))))
                                        live)))
         (monthly (and (eq *cs-focus* :cancels) (not *cs-meanwhile*)
                       (find-if (lambda (k) (and (eq (cs-known-kind k) :monthly) (not (cs-known-copied k))
                                                 (not (cs-known-uncancelled k))))
                                there)))
         (written (remove-if-not (lambda (k) (and (not (cs-known-copied k))
                                                  (search ":WRITTEN-UNTIL:" (first (cs-live text k)))))
                                 there)))
    (cond ((and cancelled (or (eq *cs-focus* :cancels) (zerop (random 3))))
           ;; wanted again: a line of yours keeps it known should it lose its UID
           (let ((known (cs-pick cancelled)) (own (cs-word world "own")))
             (setf (cs-known-cancelled known) nil (cs-known-here known) t (cs-known-uncancelled known) t)
             (push own (cs-known-own known))
             (cs-step world "here: ~d cancelled no more, given the line ~a" (cs-known-number known) own)
             (cs-with-chunk text known
                            (lambda (c)
                              (format nil "~a- own-~d: ~a~%"
                                      (cl-ppcre:regex-replace "\\A\\*\\* CANCELLED " c
                                                              (if (eq (cs-known-kind known) :task) "** TODO " "** "))
                                      (cs-known-number known) own)))))
          ((and *cs-meanwhile* written (or (eq *cs-focus* :renewal) (zerop (random 2))))
           (let ((known (cs-pick written)))
             (setf (cs-known-gone-here known) t (cs-known-after-gone known) (cs-known-unseen known))
             (cs-step world "here: ~d, its times written out, deleted" (cs-known-number known))
             (cs-with-chunk text known (constantly ""))))
          ;; an event of times written out cancelled, for a cancel to be taken back while the sync deletes it
          (monthly
           (let ((known monthly))
             (setf (cs-known-cancelled known) t (cs-known-here known) t (cs-known-keyword known) nil)
             (cs-step world "here: ~d cancelled" (cs-known-number known))
             (cs-with-chunk text known
                            (lambda (c) (cl-ppcre:regex-replace "\\A\\*\\* (?:TODO |DONE |CANCELLED )?" c
                                                                "** CANCELLED ")))))
          ((or (null there) (zerop (random 4))) (cs-new-here world text))
          (t (cs-change-here world text (cs-pick there))))))

;;; Changes there

(defun cs-alarm (word)
  "The lines of an alarm saying WORD."
  (list "BEGIN:VALARM" "ACTION:DISPLAY" "TRIGGER:-PT15M" (format nil "DESCRIPTION:~a" word) "END:VALARM"))

(defun cs-new-there (world)
  "A new event on WORLD's server."
  (let* ((n (incf (cs-world-number world)))
         ;; times written out, by renewals and by cancels taken back
         (kind (cs-pick (if (member *cs-focus* '(:renewal :cancels))
                            '(:monthly :monthly :single)
                            '(:single :allday :weekly :monthly :task))))
         (known (make-cs-known :number n :kind kind :uid (format nil "u~d@example.org" n) :there t))
         (start (nth-value 1 (cs-slot world))) (alarm (and (zerop (random 2)) (cs-word world "A")))
         (title (cs-word world "T")))
    (push known (cs-world-known world))
    (when alarm (push alarm (cs-known-alarms known)))
    (cs-step world "there: new ~(~a~) ~d, ~a at ~a~@[, alarm ~a~]" kind n title start alarm)
    (cs-server-put (cs-world-server world) (format nil "/kiwi/home/u~d.ics" n)
                   (apply #'cs-ical-lines
                          `("BEGIN:VCALENDAR" "VERSION:2.0" ,(if (eq kind :task) "BEGIN:VTODO" "BEGIN:VEVENT")
                            ,(format nil "UID:~a" (cs-known-uid known)) ,(format nil "SUMMARY:~a" title)
                            ,@(case kind
                                (:task (list (format nil "DUE;TZID=Europe/Stockholm:~a" start)))
                                (:allday (list (format nil "DTSTART;VALUE=DATE:~a" (subseq start 0 8))))
                                (t (list (format nil "DTSTART;TZID=Europe/Stockholm:~a" start)
                                         (format nil "DTEND;TZID=Europe/Stockholm:~a" (cs-later start)))))
                            ,@(case kind
                                (:weekly '("RRULE:FREQ=WEEKLY"))
                                ;; a time left out
                                (:monthly (list "RRULE:FREQ=MONTHLY;BYDAY=MO,TU,WE,TH,FR;BYSETPOS=-1"
                                                (format nil "EXDATE;TZID=Europe/Stockholm:20270129~a"
                                                        (subseq start 8)))))
                            ,@(and alarm (cs-alarm alarm))
                            ,(if (eq kind :task) "END:VTODO" "END:VEVENT")
                            ;; often one of its times moved and made longer, written out as an added period
                            ,@(and (eq kind :monthly) (or *cs-focus* (zerop (random 2)))
                                   (let* ((clock (subseq start 8)) (moved (concatenate 'string "20261231" clock)))
                                     (cs-step world "there: ~d, its time on 2026-12-31 moved" n)
                                     `("BEGIN:VEVENT" ,(format nil "UID:~a" (cs-known-uid known))
                                       ,(format nil "SUMMARY:~a" title)
                                       ,(format nil "RECURRENCE-ID;TZID=Europe/Stockholm:~a" moved)
                                       ,(format nil "DTSTART;TZID=Europe/Stockholm:~a" (cs-later moved))
                                       ,(format nil "DTEND;TZID=Europe/Stockholm:~a"
                                                (cs-later (cs-later (cs-later moved))))
                                       "END:VEVENT")))
                            "END:VCALENDAR")))))

(defun cs-change-there (world known)
  "Change the event of KNOWN on WORLD's server at random."
  (multiple-value-bind (path text) (cs-event-of world known)
    (let ((n (cs-known-number known)) (end (format nil "~c~%" #\Return)))
      (flet ((change (regex new)
               (setf (cs-known-there known) t (cs-known-unseen known) t (cs-known-after-gone known) t)
               (cs-server-put (cs-world-server world) path (cl-ppcre:regex-replace regex text new))))
        (ecase (cs-pick '(:title :place :words :start :alarm :delete))
          (:title (let ((title (cs-word world "T")))
                    (cs-step world "there: ~d titled ~a" n title)
                    (change "SUMMARY:T\\d+q" (format nil "SUMMARY:~a" title))))
          ((:place :words)
           (let ((place (cs-word world "P")) (name (cs-pick '("LOCATION" "DESCRIPTION"))))
             (cs-step world "there: ~d, ~a ~a" n name place)
             (when (string= name "DESCRIPTION") (setf (cs-known-described known) place))
             (if (search (format nil "~%~a:P" name) text)
                 (change (format nil "~a:P\\d+q" name) (format nil "~a:~a" name place))
                 (change "SUMMARY:" (format nil "~a:~a~aSUMMARY:" name place end)))))
          (:start (let ((start (nth-value 1 (cs-slot world))))
                    (when (member (cs-known-kind known) '(:single :allday :task))
                      (cs-step world "there: ~d moved to ~a" n start)
                      (case (cs-known-kind known)
                        (:task (change "DUE[^:]*:\\S+" (format nil "DUE;TZID=Europe/Stockholm:~a" start)))
                        (:allday (change "DTSTART[^:]*:\\S+" (format nil "DTSTART;VALUE=DATE:~a" (subseq start 0 8))))
                        (t (change "DTSTART[^:]*:\\S+\\s+DTEND[^:]*:\\S+"
                                   (format nil "DTSTART;TZID=Europe/Stockholm:~a~aDTEND;TZID=Europe/Stockholm:~a"
                                           start end (cs-later start))))))))
          (:alarm (let ((alarm (cs-word world "A")))
                    (cs-step world "there: ~d, alarm ~a" n alarm)
                    (push alarm (cs-known-alarms known))
                    (change "END:(VEVENT|VTODO)"
                            (format nil "~{~a~a~}END:\\1"
                                    (loop for line in (cs-alarm alarm) collect line collect end)))))
          (:delete (cs-step world "there: ~d deleted" n)
           (setf (cs-known-gone-there known) t (cs-known-unseen known) t (cs-known-after-gone known) t)
           (cs-server-delete (cs-world-server world) path)))))))

(defun cs-edit-there (world)
  "One random change on WORLD's server."
  (let ((there (remove-if-not (lambda (k) (cs-event-of world k)) (cs-world-known world))))
    (if (or (null there) (zerop (random 4))) (cs-new-there world) (cs-change-there world (cs-pick there)))))

;;; The server's answers, and what it is sent

(defun cs-words-of (text)
  "The words of the model TEXT, an event's, holds."
  (let ((words '()))
    (cl-ppcre:do-matches-as-strings (word "\\b[TPA]\\d+q" text (remove-duplicates words :test #'string=))
      (push word words))))

(defun cs-watched (world)
  "A transport to WORLD's server that checks what it is sent: no word is taken out of an event that the file did not
hold when the sync read it, no alarm at all, and no event is deleted that you did not cancel."
  (let* ((server (cs-world-server world)) (inner (cs-transport server)))
    (lambda (method url &rest rest)
      (let* ((path (caldav::url-path url)) (before (cdr (gethash path (cs-server-events server))))
             (known (and before (find-if (lambda (k) (equal path (cs-event-of world k))) (cs-world-known world)))))
        (multiple-value-prog1 (apply inner method url rest)
          (let ((after (cdr (gethash path (cs-server-events server)))))
            (when (and (string= method "PUT") (not (equal before after)))
              (push after (cs-world-sent world))
              (when (cl-ppcre:scan "own\\d+q" after) (cs-fault world "a line of yours was sent: ~a" after))
              (dolist (word (set-difference (cs-words-of before) (cs-words-of after) :test #'string=))
                (cond ((char= (char word 0) #\A) (cs-fault world "the alarm ~a was lost" word))
                      ((notany (lambda (text) (search word text)) (cs-world-seen world))
                       (cs-fault world "~a, written there, was overwritten unseen" word)))))
            (when (and (string= method "DELETE") before (null after))
              (if (and known (cs-known-cancelled known))
                  ;; what the event alone held goes with it
                  (setf (cs-known-deleted-uid known) (cs-known-uid known)
                        (cs-known-alarms known) '() (cs-known-described known) nil)
                  (cs-fault world "an event nobody cancelled was deleted on the server: ~a" before)))))))))

(defun cs-failing (world how transport)
  "TRANSPORT of WORLD failing in the way HOW: answers in parts, an event missing from one, failing inside it, its tag
failing, an answer cut short, or what is sent refused; NIL for not at all."
  (let ((server (cs-world-server world)) (at (random 1000)))
    (labels ((kind (method body)
               (cond ((null body) nil)
                     ((string= method "PUT") :put)
                     ((search "sync-collection" body) :changes)
                     ((search "multiget" body) :get)
                     ((search "<d:getetag/><d:resourcetype/></d:prop></d:propfind>" body) :list)))
             (one-response (text change)
               ;; TEXT with one of the responses for an event changed
               (let ((places '()))
                 (cl-ppcre:do-matches (s e "(?s)<d:response><d:href>[^<]*\\.ics</d:href>.*?</d:response>" text)
                   (push (cons s e) places))
                 (if (null places)
                     text
                     (destructuring-bind (s . e) (nth (mod at (length places)) places)
                       (concatenate 'string (subseq text 0 s) (funcall change (subseq text s e)) (subseq text e)))))))
      (lambda (method url &rest rest &key body &allow-other-keys)
        (let ((kind (kind method body)))
          (cond
            ((and (eq kind :changes) (eq (cs-world-lists world) :refuses)) (values 403 '() ""))
            ((and (eq how :refused) (eq kind :put)) (values 503 '() ""))
            ((and (eq how :parts) (eq kind :changes) (not (cs-world-lists world)))
             ;; the CS-IN-PARTS server has a tag of the calendar that never changes: its answer to this alone is taken
             (apply (cs-in-parts server 2) method url rest))
            (t (multiple-value-bind (status answered answer) (apply transport method url rest)
                 (values status answered
                         (case how
                           (:missing (if (eq kind :get) (one-response answer (constantly "")) answer))
                           (:inside (if (eq kind :get)
                                        (one-response answer
                                                      (lambda (r) (cl-ppcre:regex-replace "200 OK" r "503 Busy")))
                                        answer))
                           (:tag (if (member kind '(:changes :list))
                                     (one-response answer (lambda (r) (cl-ppcre:regex-replace "200 OK" r "500 Oops")))
                                     answer))
                           (:cut (if (member kind '(:changes :list :get))
                                     (subseq answer 0 (mod at (max 1 (- (length answer) 20))))
                                     answer))
                           (t answer)))))))))))

;;; A round

(defun cs-note-uids (world pass)
  "Note the UID of each event made here, once its entry has one. An event PASS sent from an entry deleted or
renamed meanwhile is fetched as new by the next sync: known as an event of its own, made there."
  (dolist (k (cs-world-known world))
    (unless (cs-known-uid k)
      (dolist (chunk (cs-live (cs-world-text world) k))
        (let ((uid (cs-field chunk ":UID: (\\S+)"))) (when uid (setf (cs-known-uid k) uid)))))
    ;; a cancel taken back while its event was deleted, by the sync or there: the entry is sent as new, with a UID
    ;; of its own
    (when (and (cs-known-uid k) (null (cs-event-of world k)))
      (dolist (chunk (cs-live (cs-world-text world) k))
        (let ((uid (cs-field chunk ":UID: (\\S+)")))
          (when (and uid (not (equal uid (cs-known-uid k)))) (setf (cs-known-uid k) uid))))))
  ;; read by its name, so that the test runs on an older caldav too
  (dolist (uid (and (fboundp 'caldav::calendar-pass-unclaimed) (funcall 'caldav::calendar-pass-unclaimed pass)))
    (unless (find uid (cs-world-known world) :key #'cs-known-uid :test #'equal)
      (let* ((known (make-cs-known :number (incf (cs-world-number world)) :uid uid :there t))
             (event (nth-value 1 (cs-event-of world known))))
        (when event
          (let ((title (cs-field event "SUMMARY:(T\\d+q)")))
            (setf (cs-known-kind known) (cond ((search "BEGIN:VTODO" event) :task)
                                              ((search "RRULE:" event) :monthly)
                                              (t :single)))
            (cs-write known :title title title)
            (setf (cs-known-here known) nil)
            (cs-step world "unclaimed: ~a, made ~d" title (cs-known-number known))
            (push known (cs-world-known world))))))))

(defun cs-check-kept (world before after)
  "Check that of the words BEFORE a sync's changes to the file, AFTER them every line of yours is there, and every
word written here that the server was never sent."
  (dolist (k (cs-world-known world))
    (let ((n (cs-known-number k)))
      (dolist (own (cs-known-own k))
        (when (and (search own before) (not (search own after))) (cs-fault world "~d: your line ~a was lost" n own)))
      ;; a word is written nowhere else; a time may be another entry's too: looked for in the entries of K alone,
      ;; and in the copies a conflict made, which have no UID
      (flet ((of-k (text)
               (format nil "~{~a~}" (remove-if-not (lambda (c) (or (cs-chunk-of-p c k)
                                                                   (cl-ppcre:scan "\\A[^\\n]*:conflict:" c)))
                                                    (rest (cs-chunks text))))))
        (let ((times-before (of-k before)) (times-after (of-k after)))
          (loop for (field here there) in (cs-known-written k)
                for (was is) = (if (member field '(:title :place)) (list before after) (list times-before times-after))
                when (and (search here was) (not (search here is))
                          (notany (lambda (sent) (search there sent)) (cs-world-sent world)))
                  do (cs-fault world "~d: ~(~a~) ~a, written here and never sent, was lost" n field here)))))))

(defun cs-round-sync (world &key how meanwhile)
  "Sync WORLD's file, the server failing as HOW says (CS-FAILING), MEANWHILE a function of the text, the change made
while the sync ran, or NIL; check what must hold after any sync."
  (let* ((text (cs-world-text world))
         (account '(:name "Home" :url "https://cal.example.org/" :user "kiwi" :password "p\"w"))
         (caldav::*transport* (cs-failing world how (cs-watched world)))
         (calendar (list :url "https://cal.example.org/kiwi/home/" :name "Home"))
         (section (caldav::section-of (caldav::calendar-sections text (caldav::file-entries text))
                                      (getf calendar :url)))
         (pass (caldav::calendar-pass-for calendar account)))
    (push text (cs-world-seen world))
    (setf (cs-server-requests (cs-world-server world)) '())
    (handler-case (caldav::sync-calendar account calendar section :zone (cs-zone) :pass pass
                                                                  :now (+ (cs-now) (* 86400 (cs-world-days world))))
      (caldav::caldav-error (e) (unless how (cs-fault world "a sync with nothing in its way failed: ~a" e))))
    (when meanwhile (setf text (funcall meanwhile text)))
    (setf (cs-world-directory world) (caldav::calendar-pass-directory pass))
    (let ((new (cs-taken-in text (list pass))))
      (setf (cs-world-text world) new)
      (when (and (caldav::calendar-pass-whole pass) (null (caldav::calendar-pass-failed pass)))
        (dolist (k (cs-world-known world)) (setf (cs-known-unseen k) nil)))
      (push new (cs-world-seen world))
      (when (cs-environment "FUZZ_SHOW")
        (cs-step world "the file became:~%~a~%the server holds:~%~{~a~%~}failed: ~s" new
                 (loop for (nil . text) being the hash-values of (cs-server-events (cs-world-server world))
                       collect text)
                 (caldav::calendar-pass-failed pass)))
      (cs-note-uids world pass)
      (dolist (note (caldav::calendar-pass-failed pass))
        (let ((title (cs-field note "(T\\d+q) is not synced, as it has the UID")))
          (when (and title (not (member title (cs-world-copy-titles world) :test #'string=)))
            (cs-fault world "~a, not a copy, was left unsynced for a copy of its UID" title))))
      (cs-check-kept world text new)
      (values (equal text new) pass))))

(defun cs-check-settled (world)
  "Check WORLD's file against its server once all is quiet."
  (let ((text (cs-world-text world)))
    (dolist (k (cs-world-known world))
      (let ((n (cs-known-number k)) (live (cs-live text k)) (event (nth-value 1 (cs-event-of world k))))
        (when (rest live) (cs-fault world "~d: ~d entries of it are synced" n (length live)))
        (when (and event (null live) (not (cs-known-gone-here k)))
          (cs-fault world "~d: on the server, with no entry" n))
        (when (and live (null event) (not (and (cs-known-cancelled k) (null (cs-known-uid k)))))
          (cs-fault world "~d: an entry, and nothing on the server" n))
        (when (and event (cs-known-gone-there k)) (cs-fault world "~d: deleted there, and back again" n))
        (when (and (cs-known-deleted-uid k)
                   (loop for (nil . text) being the hash-values of (cs-server-events (cs-world-server world))
                         thereis (search (format nil "UID:~a~c" (cs-known-deleted-uid k) #\Return) text)))
          (cs-fault world "~d: the event deleted as it was cancelled is back under its UID" n))
        (when (and (null event) (not (cs-known-gone-there k)) (not (cs-known-cancelled k))
                   (not (cs-known-deleted-uid k))
                   (or (cs-known-uid k) (not (cs-known-gone-here k))))
          (cs-fault world "~d: not on the server, and nobody deleted it there" n))
        (when (and event (not (cs-known-gone-here k)))
          (dolist (alarm (cs-known-alarms k))
            (unless (search alarm event) (cs-fault world "~d: without its alarm ~a" n alarm))))
        (when (and live (cs-known-marked k) (not (cs-known-gone-here k)) (not (search "[#A]" (first live))))
          (cs-fault world "~d: without its priority" n))
        (when (and live (cs-known-keyword k) (not (cs-known-gone-here k))
                   (not (cl-ppcre:scan "\\A\\*\\* (?:TODO|DONE|CANCELLED) " (first live))))
          (cs-fault world "~d: without its keyword" n))
        (when (and live (cs-known-gone-here k) (not (cs-known-after-gone k)))
          (cs-fault world "~d: deleted here, and written back though nothing changed there" n))
        (when (and event (cs-known-described k) (not (search (cs-known-described k) event)))
          (cs-fault world "~d: the description ~a is lost" n (cs-known-described k)))
        (when (and live event)
          (loop for (name here there) in `((:title "\\A\\*\\* (?:[A-Z]+ )?(?:\\[#A\\] )?(T\\d+q)" "SUMMARY:(T\\d+q)")
                                           (:place ":LOCATION: (P\\d+q)" "LOCATION:(P\\d+q)")
                                           (:words "(?m)^(P\\d+q)$" "DESCRIPTION:(P\\d+q)"))
                do (unless (equal (cs-field (first live) here) (cs-field event there))
                     (cs-fault world "~d: its ~(~a~) is not the same here and there" n name)))
          (let ((day (cs-field event "(?s)BEGIN:V(?:EVENT|TODO).*?(?:DTSTART|DUE)[^:]*:(\\d{8}(?:T\\d{4})?)"))
                (stamp (cs-field (first live) "<(2026[^>]*)>")))
            ;; a time before the days kept is not written
            (when (and stamp (member (cs-known-kind k) '(:single :allday :task))
                       (not (equal day (let ((ts (tuatara:org-read-ts (format nil "<~a>" stamp))))
                                         (multiple-value-bind (y m d)
                                             (tuatara:day-date (tuatara:org-ts-get ts :day-number))
                                           (format nil "~4,'0d~2,'0d~2,'0d~@[T~2,'0d~]~@[~2,'0d~]" y m d
                                                   (tuatara:org-ts-get ts :hour) (tuatara:org-ts-get ts :minute)))))))
              (cs-fault world "~d: at ~a here and ~a there" n stamp day)))
          (loop for (field here there) in (cs-known-written k)
                ;; the event's lines unfolded, as a long list of times is folded
                when (and (consp field)
                          (not (eq (and (search here (first live)) t)
                                   (and (search there (cl-ppcre:regex-replace-all "\\r\\n[ \\t]" event "")) t))))
                  do (cs-fault world "~d: its time ~a cancelled on one side alone" n here)))
          ;; times written out are the event's times as read back, over the days written that a sync now writes
          (when (and live event (search ":RRULE:" (first live)) (not (eq (cs-known-kind k) :task)))
            (flet ((day (offset)
                     (multiple-value-bind (y m d)
                         (tuatara:day-date (+ (floor (cs-now) 86400) (cs-world-days world) offset))
                       (format nil "<~4,'0d-~2,'0d-~2,'0d" y m d))))
              (let* ((here (cs-stamps (first live)))
                     (from (and here (if (string< (first here) (day -360)) (day -360) (first here))))
                     (to (and here (if (string< (day 720) (car (last here))) (day 720) (car (last here))))))
                (flet ((within (stamps) (remove-if (lambda (s) (or (string< s from) (string< to s))) stamps)))
                  (unless (equal (within here) (within (cs-read-back event :days (cs-world-days world))))
                    (cs-fault world "~d: its times written are not the event's read back" n))))))
        ;; a copy only of what changed on both sides
        (when (and (find-if (lambda (c) (and (cl-ppcre:scan "\\A[^\\n]*:conflict:" c) (cs-chunk-of-p c k)))
                            (rest (cs-chunks text)))
                   (not (and (cs-known-here k) (cs-known-there k))))
          (cs-fault world "~d: a conflict, and it did not change on both sides" n))))
    (dolist (word (cs-world-copies world))
      (unless (search word text) (cs-fault world "the copy ~a is lost" word)))
    (unless (= (hash-table-count (cs-server-events (cs-world-server world)))
               (count-if (lambda (k) (cs-event-of world k)) (cs-world-known world)))
      (cs-fault world "the server holds an event nobody made, or one twice"))))

(defun cs-older-state (world)
  "Write WORLD's calendar state as an older caldav did, which kept no zones."
  (let* ((path (tuatara:path-join (cs-world-directory world) "state"))
         (text (ignore-errors (uiop:read-file-string path))))
    (when text
      (cs-step world "the state as an older caldav kept it")
      (with-open-file (out path :direction :output :if-exists :supersede)
        (write-string (cl-ppcre:regex-replace-all "(?m)^(?:event-)?zone\\t[^\\n]*\\n" text "") out)))))

(defun cs-random-round (seed)
  "Run the round SEED: what it found wrong, and its steps in order."
  (let* ((*random-state* (sb-ext:seed-random-state seed)) (world (make-cs-world))
         (caldav::*times-looked-at* (make-hash-table :test 'equal))
         (*cs-focus* (cs-pick '(nil nil :renewal :copies :cancels))))
    (setf (cs-world-lists world) (cs-pick '(nil nil :empty :refuses))
          (cs-server-empty-tokens (cs-world-server world)) (eq (cs-world-lists world) :empty))
    (when *cs-focus* (cs-step world "more ~(~a~)" *cs-focus*))
    (with-cs-state ()
      (handler-case
          (progn
            (loop repeat (+ 3 (random 5))
                  do (dotimes (i (+ (random 4) (if (eq *cs-focus* :cancels) 1 0)))
                       (setf (cs-world-text world) (cs-edit-here world (cs-world-text world))))
                     (dotimes (i (random 4)) (cs-edit-there world))
                     (when (and (cs-world-directory world) (zerop (random 6))) (cs-older-state world))
                     (let ((how (and (zerop (random 2)) (cs-pick '(:parts :missing :inside :tag :cut :refused))))
                           (meanwhile (or (eq *cs-focus* :cancels) (zerop (random (if *cs-focus* 2 3))))))
                       (cs-step world "sync on day ~d~@[, ~(~a~)~]~:[~;, and meanwhile~]"
                                (cs-world-days world) how meanwhile)
                       (cs-round-sync world :how how
                                            :meanwhile (and meanwhile
                                                            (lambda (text)
                                                              (let ((*cs-meanwhile* t)) (cs-edit-here world text))))))
                     (incf (cs-world-days world)
                           (cs-pick (if (eq *cs-focus* :renewal) '(1 200 400 400) '(0 0 1 5 200 400)))))
            (cs-step world "quiet syncs")
            (loop repeat 4 until (cs-round-sync world))
            (cs-check-settled world)
            (unless (and (cs-round-sync world) (= 0 (cs-puts (cs-world-server world))))
              (cs-fault world "a sync with nothing changed sends or writes something")))
        (error (e) (cs-fault world "an error: ~a" e))))
    (values (reverse (cs-world-faults world)) (reverse (cs-world-steps world)) (cs-world-text world))))

(define-test (caldav random-changes-on-both-sides)
  ;; nothing written on either side is lost, deleted unasked or there twice, whatever changes when, and whatever
  ;; answer of the server fails (CS-RANDOM-ROUND)
  (let* ((seed (cs-environment-number "FUZZ_SEED" 1)) (rounds (cs-environment-number "FUZZ_ROUNDS" *cs-random-rounds*))
         (failed 0) (kinds (make-hash-table :test 'equal)))
    (dolist (seed (append (and (null (cs-environment "FUZZ_SEED")) *cs-random-kept*)
                          (loop for i from seed repeat rounds collect i)))
      (multiple-value-bind (faults steps) (cs-random-round seed)
        (dolist (fault faults) (incf (gethash (cl-ppcre:regex-replace-all "\\d+" fault "N") kinds 0)))
        (when faults
          (when (<= (incf failed) 5)
            (format t "~&random sync, seed ~d (FUZZ_SEED=~d FUZZ_ROUNDS=1 tools/test.sh):~%~{  ~a~%~}found:~%~{  ~a~%~}"
                    seed seed steps faults)))))
    (is = 0 failed "~d of ~d random rounds found something wrong~@[: ~{~a (~d)~^, ~}~]" failed rounds
        (loop for (words . count) in (sort (alexandria:hash-table-alist kinds) #'> :key #'cdr)
              collect words collect count))))
