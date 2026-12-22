;;;; events.lisp --- Calendar events and tasks written as Org entries, and entries read back as events.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; An event's times are written in Org's own words where Org has them: a
;;;; timestamp or a range of them, a repeater (+1w), a date by rule
;;;; (<%%(diary-float t 2 2)>), and a note in the logbook for each time
;;;; cancelled or moved. Times Org cannot say are written out one by one
;;;; within the days kept, the rule kept in the RRULE property, and are never
;;;; sent back. Times are on the system's clock. Words from a calendar are
;;;; untrusted: a title, a place and a UID stay one line kept from markup, a
;;;; description stays inside its block, and none becomes a heading, a link,
;;;; a timestamp or a note the agenda reads.

(in-package #:caldav)

(define-condition entry-error (error)
  ((text :initarg :text :reader entry-error-text))
  (:report (lambda (condition stream) (write-string (entry-error-text condition) stream)))
  (:documentation "An entry that says no event a calendar can take: why, in words."))

(setf (documentation 'entry-error-text 'function) "Why an entry says no event a calendar can take, in words.")

(defun entry-fail (text)
  "Signal an ENTRY-ERROR saying TEXT."
  (error 'entry-error :text text))

(defun unread-words (condition)
  "Why an entry or an event could not be read, CONDITION, in words: its own
when they are this package's, else its kind alone."
  (typecase condition
    (entry-error (entry-error-text condition))
    (icalendar-error (princ-to-string condition))
    (t (string-downcase (type-of condition)))))

(defparameter *uid-property* "UID"
  "The property of an entry that holds the unique identifier (UID) of its event.")

(defparameter *rule-property* "RRULE"
  "The property of an entry whose times were written out one by one, and of a
task that repeats: the rules of recurrence of its event as written. An event's
times are then the calendar's and are not sent back; a task's rule is kept as
the calendar has it.")

(defparameter *written-until-property* "WRITTEN-UNTIL"
  "The property of an entry whose times were written out one by one and go on
past them: the last day whose times are all written.")

(defparameter *description-name* "description"
  "The name of the example block that holds an entry's description.")

(defparameter *cancelled-tag* "cancelled"
  "The tag of an entry whose event is cancelled.")

(defparameter *removed-tag* "removed"
  "The tag of an entry whose event was deleted on the server.")

(defparameter *conflict-tag* "conflict"
  "The tag of your copy of an entry whose event changed on the server too.")

(defun mark-tag-p (tag)
  "True when TAG is one of those a sync marks entries with, which say how an
entry stands rather than what its event's categories are."
  (member tag (list *cancelled-tag* *removed-tag* *conflict-tag*) :test #'string=))

(defun mark-category-p (component tag)
  "True when COMPONENT, an event, has a category whose tag is TAG, one of the
marks of a sync (MARK-TAG-P): the tag in its entry may be that category, as an
older caldav wrote it."
  (loop for p in (ical-properties-of component "CATEGORIES")
        thereis (member tag (ical-texts (ical-property-value p)) :key #'tag-name :test #'equal)))

(defun cancelled-by-category-p (entry kept)
  "True when the tag cancelled of ENTRY is only a category of its event, KEPT as
the calendar has it (or NIL), which is not cancelled: an older caldav wrote such
a category as the tag."
  (and kept (member *cancelled-tag* (agenda-entry-get entry :local-tags) :test #'string=)
       (mark-category-p kept *cancelled-tag*) (not (component-cancelled-p kept))))

(defparameter *no-title* "(no title)"
  "The heading of an entry whose event has no title.")

(defparameter *days-written-before* 365
  "How many days back the times of an event Org cannot say are written out.")

(defparameter *days-written-after* 730
  "How many days ahead the times of an event Org cannot say are written out.")

(defparameter *most-times-written* 500
  "The most times of one event written out one by one, the times ahead before
those gone by: a calendar file holds what it likes. The times after these are
written once half of them are past (TIMES-RUN-OUT-P).")

(defparameter *mark* (string (code-char #x200B))
  "The zero-width space set into words from a calendar where Org would read
them as something other than words; taken out again when they are sent back.")

(defparameter *managed-properties*
  '("UID" "SUMMARY" "LOCATION" "CATEGORIES" "STATUS" "DESCRIPTION" "DTSTAMP" "COMPLETED")
  "The properties of an event an entry says; the others are kept as the
calendar last had them.")

(defparameter *timing-properties*
  '("DTSTART" "DTEND" "DURATION" "DUE" "RRULE" "RDATE" "EXDATE")
  "The properties of an event that say its times.")

;;; Words

(defun tag-name (category)
  "CATEGORY as an Org tag: each run of characters a tag cannot hold (any but
letters, digits and _ @ # %) an underscore, none at its ends; NIL when
nothing is left."
  (let* ((marked (map 'string (lambda (c) (if (or (alphanumericp c) (find c "_@#%")) c #\Space)) category))
         (name (format nil "~{~a~^_~}" (uiop:split-string (string-trim " " marked) :separator " "))))
    (setf name (cl-ppcre:regex-replace-all "_{2,}" name "_"))
    (and (plusp (length name)) name)))

(defun agenda-guarded (text)
  "TEXT with a mark where the agenda would read it as more than words: after
each < that begins a timestamp, after CLOCK and CLOSED before their colon,
and after the hyphen in front of State in a note."
  (cl-ppcre:regex-replace-all "<(?=\\d|%%)|\\b(?:CLOCK|CLOSED)(?=:)|-(?=[ \\t]+State[ \\t])" text
                              (lambda (match) (concatenate 'string match *mark*))
                              :simple-calls t))

(defparameter *unguard-scanner*
  (cl-ppcre:create-scanner (format nil "(<|\\bCLOCK|\\bCLOSED|-)~a(?=\\d|%%|:|[ \\t]+State[ \\t])" *mark*))
  "The marks AGENDA-GUARDED sets, where it sets them, made ready once.")

(defun agenda-unguarded (text)
  "TEXT, written by AGENDA-GUARDED, as it was: as it is when it holds no mark."
  (if (find (char *mark* 0) text)
      (cl-ppcre:regex-replace-all *unguard-scanner* text "\\1")
      text))

(defun marks-doubled (text)
  "TEXT, words from a calendar, each *MARK* it holds written twice, so that a
mark of the calendar's own is told from one set here; MARKS-UNDOUBLED reads
them back."
  (if (find (char *mark* 0) text)
      (cl-ppcre:regex-replace-all *mark* text (concatenate 'string *mark* *mark*))
      text))

(defun marks-undoubled (text)
  "TEXT, written by MARKS-DOUBLED and the marks set after it taken out, as it
was: each two marks together one, a mark alone kept."
  (if (find (char *mark* 0) text)
      (cl-ppcre:regex-replace-all (concatenate 'string *mark* *mark*) text *mark*)
      text))

(defun property-words (text)
  "TEXT, words from a calendar, as an entry's property writes them: its own
marks doubled (MARKS-DOUBLED), on one line kept from markup (ORG-SAFE-LINE),
and marked where the agenda would read more than words (AGENDA-GUARDED).
ENTRY-PROPERTY reads them back."
  (agenda-guarded (org-safe-line (one-line (marks-doubled text)))))

(defun heading-words (summary)
  "SUMMARY, an event's title, as an entry's heading writes it: as
PROPERTY-WORDS writes words, with a mark before a first word Org could read
as a keyword or a priority, and after a last word it could read as tags."
  (let ((title (property-words summary)))
    (when (cl-ppcre:scan "^(?:[A-Z]{2,}(?:\\s|$)|\\[#)" title)
      (setf title (concatenate 'string *mark* title)))
    (when (cl-ppcre:scan "\\s:\\S+:$" title)
      (setf title (concatenate 'string title *mark*)))
    title))

(defun summary-words (title)
  "TITLE, an entry's, as an event's title: what HEADING-WORDS wrote it from.
A mark HEADING-WORDS set at an end stands alone there, where the calendar's
own come two together."
  (let* ((size (length title))
         (leading (or (position (char *mark* 0) title :test-not #'char=) size))
         (trailing (- size 1 (or (position (char *mark* 0) title :test-not #'char= :from-end t) -1)))
         (start (if (oddp leading) 1 0))
         (end (if (oddp trailing) (1- size) size)))
    (marks-undoubled (org-safe-line-words (agenda-unguarded (subseq title start (max start end)))))))

(defun description-block (description)
  "DESCRIPTION written as an entry's description, an example block named
*DESCRIPTION-NAME*: its own marks doubled (MARKS-DOUBLED), its lines that
would end the block, or begin a heading or a keyword, escaped as Org escapes
them, and marked where the agenda would read more than words
\(AGENDA-GUARDED)."
  (let ((text (string-right-trim '(#\Newline) (remove #\Return description))))
    (format nil
            "#+name: ~a~%#+begin_example~%~a~%#+end_example~%"
            *description-name*
            (org-escape-block (agenda-guarded (marks-doubled text))))))

(defparameter *description-block-scanner*
  (cl-ppcre:create-scanner
   (format nil
           "(?ims)^[ \\t]*#\\+name:[ \\t]*~a[ \\t]*\\n~
            [ \\t]*#\\+begin_example[^\\n]*\\n(.*?)^[ \\t]*#\\+end_example"
           *description-name*))
  "An entry's description block, its text the first register, made ready once.")

(defun block-description (text start end)
  "The description of the entry in TEXT from START below END, from its block
named *DESCRIPTION-NAME*, as DESCRIPTION-BLOCK wrote it from; NIL when it has none."
  (multiple-value-bind (match groups)
      (cl-ppcre:scan-to-strings *description-block-scanner* text :start start :end end)
    (when match
      (marks-undoubled (agenda-unguarded (string-right-trim '(#\Newline) (org-unescape-block (aref groups 0))))))))

;;; Times on the system's clock

(defun day-text (day)
  "The day number DAY as a date by rule writes it: month, day, year (11 3 2026)."
  (multiple-value-bind (year month date) (day-date day)
    (format nil "~d ~d ~d" month date year)))

(defun local-timestamp (local &key end whole-day repeat)
  "The active timestamp of the local time LOCAL (a day number for WHOLE-DAY),
to END when it is given (the day after the last for WHOLE-DAY): one
timestamp for one day, a range of two for days apart. REPEAT, (VALUE UNIT),
is a repeater for it."
  (flet ((stamp (day &optional hour minute end-hour end-minute)
           (multiple-value-bind (year month date) (day-date day)
             (org-ts-text (make-org-ts :active t :year year :month month :day date :hour hour :minute minute
                                       :end-hour end-hour :end-minute end-minute
                                       :repeater (and repeat :cumulate)
                                       :repeat-value (first repeat)
                                       :repeat-unit (second repeat))))))
    (if whole-day
        (let ((last (max local (1- (or end (1+ local))))))
          (if (= last local)
              (stamp local)
              (format nil "~a--~a" (stamp local) (stamp last))))
        (multiple-value-bind (day seconds) (floor local 86400)
          (let ((hour (floor seconds 3600)) (minute (floor (mod seconds 3600) 60)))
            (if (or (null end) (= end local))
                (stamp day hour minute)
                (multiple-value-bind (end-day end-seconds) (floor end 86400)
                  (let ((end-hour (floor end-seconds 3600)) (end-minute (floor (mod end-seconds 3600) 60)))
                    (if (= end-day day)
                        (stamp day hour minute end-hour end-minute)
                        (format nil "~a--~a" (stamp day hour minute) (stamp end-day end-hour end-minute)))))))))))

(defun occurrence-of-local (local whole-day)
  "The local time LOCAL as an occurrence a note says, (DAY . TIME), TIME 930
for 09:30 or NIL for WHOLE-DAY."
  (multiple-value-bind (day seconds) (floor local 86400)
    (cons day (and (not whole-day) (+ (* 100 (floor seconds 3600)) (floor (mod seconds 3600) 60))))))

(defun event-span (component zones zone)
  "COMPONENT's times on ZONE's clock, as four values: its start and end
\(day numbers, the end the day after the last, when it is of whole days;
else local times), true when it is of whole days, and the ICAL-TIME it
starts at. NIL when it has no start."
  (multiple-value-bind (start own length) (component-span component zones zone)
    (when start
      (if (ical-time-date-p start)
          (let ((day (ical-time-day start)))
            (values day (+ day (max 1 (ceiling length 86400))) t start))
          (let ((local (local-in start zone zones zone)))
            (values local (zone-local-time zone (zone-universal-time own (+ (ical-local start) length))) nil start))))))

(defun repeat-of (recur start-day)
  "What Org's repeater says of RECUR, a rule of an event first on the day
number START-DAY, as (VALUE UNIT); NIL when Org's repeater says something else."
  (multiple-value-bind (year month date) (day-date start-day)
    (declare (ignore year))
    (let ((freq (ical-recur-freq recur)))
      (and (null (ical-recur-count recur)) (null (ical-recur-until recur))
           (null (ical-recur-by-second recur)) (null (ical-recur-by-minute recur)) (null (ical-recur-by-hour recur))
           (null (ical-recur-by-set-pos recur))
           (null (ical-recur-by-week-no recur))
           (null (ical-recur-by-year-day recur))
           (case freq
             (:daily (and (null (ical-recur-by-day recur))
                          (null (ical-recur-by-month-day recur))
                          (null (ical-recur-by-month recur))))
             (:weekly (and (member (ical-recur-by-day recur)
                                   (list nil (list (cons nil (weekday start-day))))
                                   :test #'equal)
                           (null (ical-recur-by-month-day recur)) (null (ical-recur-by-month recur))))
             (:monthly (and (null (ical-recur-by-day recur)) (<= date 28)
                            (member (ical-recur-by-month-day recur) (list nil (list date)) :test #'equal)
                            (null (ical-recur-by-month recur))))
             (:yearly (and (null (ical-recur-by-day recur)) (not (and (= month 2) (= date 29)))
                           (member (ical-recur-by-month-day recur) (list nil (list date)) :test #'equal)
                           (member (ical-recur-by-month recur) (list nil (list month)) :test #'equal))))
           (list (ical-recur-interval recur)
                 (ecase freq (:daily #\d) (:weekly #\w) (:monthly #\m) (:yearly #\y)))))))

(defun rule-form (recur start-day last)
  "What a date by rule says of RECUR, a rule of an event first on the day
number START-DAY, its last day LAST or NIL, written as the repeat menu of
the date prompt writes it (diary-float t 2 2), without its first and last
days; and true when the form begins at START-DAY of itself. NIL when no form
says it."
  (multiple-value-bind (year month date) (day-date start-day)
    (let ((by-day (ical-recur-by-day recur)) (interval (ical-recur-interval recur))
          (month-day (ical-recur-by-month-day recur)) (by-month (ical-recur-by-month recur)))
      (flet ((cyclic (n day)
               (format nil "diary-cyclic ~d ~a" n (day-text day)))
             (plain-days ()
               (and (every (lambda (d) (null (car d))) by-day) (sort (mapcar #'cdr by-day) #'<))))
        (when (and (null (ical-recur-by-second recur))
                   (null (ical-recur-by-minute recur))
                   (null (ical-recur-by-hour recur))
                   (null (ical-recur-by-set-pos recur))
                   (null (ical-recur-by-week-no recur))
                   (null (ical-recur-by-year-day recur)))
          (case (ical-recur-freq recur)
            (:daily
             (when (and (null month-day) (null by-month))
               (let ((days (plain-days)))
                 (cond ((null by-day) (values (cyclic interval start-day) t))
                       ((null days) nil)
                       ((= interval 1) (format nil "memq (calendar-day-of-week date) ~a" (org-rule-part-text days)))
                       (t (values (format nil "and (~a) (memq (calendar-day-of-week date) ~a)"
                                          (cyclic interval start-day) (org-rule-part-text days))
                                  t))))))
            (:weekly
             (when (and (null month-day) (null by-month))
               (let ((days (if by-day (plain-days) (list (weekday start-day))))
                     ;; the first day of the rule's first week, the week of START-DAY beginning on its week start
                     (week (- start-day (mod (- (weekday start-day) (ical-recur-week-start recur)) 7))))
                 (flet ((first-on (d)
                          ;; weekday D's first day: in the first week, or INTERVAL weeks on when that is before
                          (let ((day (+ week (mod (- d (ical-recur-week-start recur)) 7))))
                            (if (< day start-day) (+ day (* 7 interval)) day))))
                   (cond ((null days) nil)
                         ((null (rest days)) (values (cyclic (* 7 interval) (first-on (first days))) t))
                         ((= interval 1)
                          (format nil "memq (calendar-day-of-week date) ~a" (org-rule-part-text days)))
                         (t (values (format nil "or~{ (~a)~}"
                                            (mapcar (lambda (d) (cyclic (* 7 interval) (first-on d))) days))
                                    t)))))))
            (:monthly
             (let ((months (org-rule-months start-day interval)))
               (when (and months (null by-month))
                 (cond ((and (= (length by-day) 1)
                             (car (first by-day))
                             (<= (abs (car (first by-day))) 5)
                             (null month-day))
                        (format nil "diary-float ~a ~d ~d"
                                (org-rule-part-text months) (cdr (first by-day)) (car (first by-day))))
                       ((and (null by-day) (member month-day (list nil (list date)) :test #'equal))
                        (format nil "diary-date ~a ~d t" (org-rule-part-text months) date))))))
            (:yearly
             (cond ((and (= interval 1) (= (length by-month) 1) (= (length by-day) 1) (car (first by-day))
                         (<= (abs (car (first by-day))) 5) (null month-day))
                    (format nil "diary-float ~d ~d ~d" (first by-month) (cdr (first by-day)) (car (first by-day))))
                   ((and (null by-day) (member by-month (list nil (list month)) :test #'equal)
                         (member month-day (list nil (list date)) :test #'equal))
                    (cond ((= interval 1) (format nil "diary-anniversary ~d ~d" month date))
                          (last (format nil "diary-date ~d ~d ~a" month date
                                        (org-rule-part-text
                                         (loop for y from year to (day-date last) by interval collect y))))))))))))))

(defun rule-last-day (recur start-local whole-day zones zone)
  "The day number of the last time of RECUR, a rule beginning at the local
time START-LOCAL, on ZONE's clock, by its UNTIL or COUNT; NIL when it has
neither, or more times than are worked out."
  (cond ((ical-recur-until recur)
         (let* ((until (ical-recur-until recur))
                (local (if (or whole-day (ical-time-date-p until))
                           (ical-local until)
                           (local-in until zone zones zone))))
           ;; an end earlier in its day than the times of the rule: its last time is the day before
           (if (and (not whole-day) (not (ical-time-date-p until)) (< (mod local 86400) (mod start-local 86400)))
               (1- (floor local 86400))
               (floor local 86400))))
        ((ical-recur-count recur)
         (when (<= (ical-recur-count recur) *icalendar-most-occurrences*)
           (let ((times (recur-expand recur start-local start-local (+ start-local (* 86400 366 400))
                                      :date whole-day)))
             (and times (= (length times) (ical-recur-count recur))
                  (floor (car (last times)) 86400)))))))

(defun org-times-of (master changes zones zone now)
  "The times of MASTER, an event, and CHANGES, the components changing its
occurrences, as Org says them on ZONE's clock: a list of timestamps' texts
and a list of the notes of times cancelled and moved, noted at the universal
time NOW; NIL when Org cannot say them. The first timestamp says the event's
first time and its rule; each time its added dates (RDATE) give is one more
timestamp, left out when cancelled and where a change moves it when moved."
  (multiple-value-bind (start end whole-day start-time) (event-span master zones zone)
    (when start
      (let* ((rules (rule-properties master))
             (recur (and rules (read-ical-recur (ical-property-value (first rules)) (ical-time-zone start-time))))
             (local (if whole-day (* 86400 start) start))
             (start-day (floor local 86400))
             (one-day (if whole-day (= end (1+ start)) (= (floor end 86400) start-day)))
             (own-clock (or whole-day (null (ical-time-zone start-time))
                            (equal (ical-time-zone start-time) (time-zone-name zone))
                            (and (stringp (ical-time-zone start-time))
                                 (eq (funcall zones (ical-time-zone start-time)) zone))))
             (local-of (lambda (time) (local-in time zone zones zone)))
             (excluded (let ((table (make-hash-table)))
                         (dolist (p (ical-properties-of master "EXDATE") table)
                           (dolist (time (ical-property-times p))
                             (setf (gethash (funcall local-of time) table) t)))))
             (changed (changes-by-time changes local-of))
             (added (added-periods master))
             ;; the times added dates give, whose cancelling and moving their own timestamps say
             (taken (make-hash-table)))
        (when (> (length added) *most-times-written*)
          (return-from org-times-of nil))
        (flet ((time-stamp (own &optional time-end)
                 ;; the timestamp of the time at OWN, a local time: as a change of it says, none when it is
                 ;; cancelled, else lasting to TIME-END (PERIOD-END-LOCAL), or as long as the event
                 (let ((c (gethash own changed)))
                   (cond ((gethash own excluded) nil)
                         ((and c (component-cancelled-p c)) nil)
                         (c (multiple-value-bind (s e w) (event-span c zones zone)
                              (and s (local-timestamp s :end e :whole-day w))))
                         (whole-day
                          (let ((day (floor own 86400)))
                            (local-timestamp day :end (if time-end
                                                          (max (1+ day)
                                                               (floor (period-end-local own time-end zone local-of)
                                                                      86400))
                                                          (+ day (- end start)))
                                                 :whole-day t)))
                         (t (local-timestamp own :end (if time-end
                                                          (period-end-local own time-end zone local-of)
                                                          (+ own (- end start)))))))))
          (let ((added-stamps (loop for (time . time-end) in added
                                    for own = (funcall local-of time)
                                    do (setf (gethash own taken) t)
                                    collect (time-stamp own time-end))))
            (cond ((null rules)
                   ;; its one time, as a change of it says, and its added times
                   (let ((stamps (remove nil (cons (time-stamp (funcall local-of start-time)) added-stamps))))
                     (and stamps (list stamps '()))))
                  ((or (rest rules) (null recur) (not one-day) (not own-clock))
                   nil)
                  (t
                   (let ((notes '()))
                     (flet ((occurrence-of (time)
                              (occurrence-of-local (if whole-day (ical-local time) (local-in time zone zones zone))
                                                   whole-day)))
                       (dolist (p (ical-properties-of master "EXDATE"))
                         (dolist (time (ical-property-times p))
                           (unless (gethash (funcall local-of time) taken)
                             (push (org-occurrence-note :cancelled (occurrence-of time) nil now) notes))))
                       (dolist (c changes)
                         (let* ((id (ical-property-time (ical-property-of c "RECURRENCE-ID")))
                                (from (and id (not (gethash (funcall local-of id) taken)) (occurrence-of id))))
                           (when from
                             (if (component-cancelled-p c)
                                 (push (org-occurrence-note :cancelled from nil now) notes)
                                 (multiple-value-bind (moved-start moved-end moved-whole) (event-span c zones zone)
                                   (declare (ignore moved-end))
                                   (let ((to (and moved-start
                                                  (occurrence-of-local
                                                   (if moved-whole (* 86400 moved-start) moved-start)
                                                   moved-whole))))
                                     (when (and to (not (equal to from)))
                                       (push (org-occurrence-note :moved from to now) notes)))))))))
                     ;; more times cancelled or moved than are written out: its times written out instead
                     (when (> (length notes) *most-times-written*)
                       (return-from org-times-of nil))
                     (let ((repeat (repeat-of recur start-day)))
                       (if repeat
                           (list (cons (local-timestamp start :end end :whole-day whole-day :repeat repeat)
                                       (remove nil added-stamps))
                                 (nreverse notes))
                           (let ((last (rule-last-day recur local whole-day zones zone)))
                             (multiple-value-bind (form from-start) (rule-form recur start-day last)
                               (when (and form
                                          (or last
                                              (and (null (ical-recur-count recur)) (null (ical-recur-until recur)))))
                                 (let* ((time (and (not whole-day)
                                                   (org-ts-time-text (org-read-ts (local-timestamp start :end end)))))
                                        (text (if (or last (not from-start))
                                                  (org-rule-timestamp form
                                                                    time
                                                                    start-day
                                                                    (or last (org-rule-open-end start-day)))
                                                  (org-rule-timestamp form time)))
                                        (rule (org-read-rule text)))
                                   ;; the form must take the event's first day, or it says other days than the event's
                                   (when (and rule (eql (org-rule-next rule start-day) start-day))
                                     (list (cons text (remove nil added-stamps)) (nreverse notes))))))))))))))))))

(defun times-written-out (members zones zone from now to)
  "The occurrences of MEMBERS, an event and the components changing it, of a
calendar whose time zones are ZONES (CALENDAR-ZONES), those not cancelled, as
timestamps' texts on ZONE's clock: from the universal time NOW below TO, then,
while they are fewer than *MOST-TIMES-WRITTEN*, the last of those from FROM
below NOW, in the order they happen. A second value is the last day number
whose times are all written when the event goes on after it, else NIL."
  (let* (;; a rule of hours, minutes or seconds would be a timestamp each: its next time alone
         (most (if (some (lambda (p) (let ((r (read-ical-recur (ical-property-value p))))
                                       (and r (member (ical-recur-freq r) '(:hourly :minutely :secondly)))))
                         (rule-properties (first members)))
                   1
                   *most-times-written*))
         (calendar (make-ical-component "VCALENDAR" '() members)))
    (labels ((within (from to most)
               (icalendar-occurrences calendar from to :zone zone :zones zones :most most))
             (day (o)
               (if (ical-occurrence-whole-day o)
                   (ical-occurrence-start o)
                   (floor (zone-local-time zone (ical-occurrence-start o)) 86400)))
             (stamp (o)
               (if (ical-occurrence-whole-day o)
                   (local-timestamp (ical-occurrence-start o) :end (ical-occurrence-end o) :whole-day t)
                   (local-timestamp (zone-local-time zone (ical-occurrence-start o))
                                    :end (zone-local-time zone (ical-occurrence-end o))))))
      (let* ((found (within (max now from) to (1+ most)))
             (ahead (subseq found 0 (min most (length found))))
             (room (- most (length ahead)))
             (past (and (plusp room) (< from now) (last (within from now *icalendar-most-occurrences*) room)))
             (to-day (floor (zone-local-time zone to) 86400)))
        (values (remove-duplicates (loop for o in (append past ahead)
                                         unless (component-cancelled-p (ical-occurrence-component o))
                                           collect (stamp o))
                                   :test #'equal :from-end t)
                ;; the day before the first time not written; a time left out is not counted in MOST, so when
                ;; MOST are written the next is looked for
                (let ((next (cond ((nthcdr most found) (nth most found))
                                  ((= (length ahead) most)
                                   ;; the first that begins after the last written, not those still running then
                                   (let ((last (car (last ahead))))
                                     (find-if (lambda (o) (> (ical-occurrence-start o) (ical-occurrence-start last)))
                                              (within (if (ical-occurrence-whole-day last)
                                                          (zone-universal-time
                                                           zone (* 86400 (1+ (ical-occurrence-start last))))
                                                          (1+ (ical-occurrence-start last)))
                                                      to 16)))))))
                  (cond (next (1- (day next)))
                        ((event-goes-on-p (first members) to-day zones zone) (1- to-day)))))))))

(defun event-goes-on-p (master day zones zone)
  "True when MASTER, an event, has a rule that may give times on the day number
DAY or after, on ZONE's clock, its time zones read with ZONES (CALENDAR-ZONES)."
  (multiple-value-bind (start end whole-day start-time) (event-span master zones zone)
    (declare (ignore end))
    (and start
         (some (lambda (p)
                 (let ((recur (read-ical-recur (ical-property-value p) (ical-time-zone start-time))))
                   (and recur
                        (let ((last (rule-last-day recur (if whole-day (* 86400 start) start) whole-day zones zone)))
                          (or (null last) (>= last day))))))
               (rule-properties master)))))

(defun entry-text (entry)
  "ENTRY's own text."
  (subseq (agenda-entry-get entry :text) (agenda-entry-get entry :position) (agenda-entry-get entry :end)))

(defun entry-drawer (text)
  "Where the property drawer of TEXT, an entry, is, as characters of TEXT: where
it begins, or would be put, after the heading and its planning line; and when
there is one, where its first property begins, where its :END: line begins and
where that ends. A drawer further down is words of the entry's, not its own."
  (let ((size (length text)))
    (labels ((line-end (at) (or (position #\Newline text :start at) size))
             (next-line (at) (min size (1+ (line-end at))))
             (says-p (words at) (string-equal words (string-trim '(#\Space #\Tab) (subseq text at (line-end at))))))
      (let* ((after (next-line 0))
             (at (if (org-planning-line-p text :start after :end (line-end after)) (next-line after) after))
             (first (and (says-p ":PROPERTIES:" at) (next-line at)))
             (end (and first (loop for line = first then (next-line line)
                                   while (< line size)
                                   when (says-p ":END:" line) return line))))
        (if end (values at first end (next-line end)) at)))))

(defun written-until (text)
  "The last day number whose times TEXT, an entry whose times were written out,
holds, by its *WRITTEN-UNTIL-PROPERTY*, or NIL when the event has none after
those written."
  (multiple-value-bind (begin first end) (entry-drawer text)
    (declare (ignore begin))
    (let* ((value (and first (nth-value 1 (cl-ppcre:scan-to-strings
                                           (format nil "(?mi)^[ \\t]*:~a:[ \\t]*(\\[[^\\]\\n]*\\])"
                                                   *written-until-property*)
                                           text :start first :end end))))
           (ts (and value (org-read-ts (aref value 0)))))
      (and ts (org-ts-get ts :day-number)))))

(defun event-times (stamps calendar zone)
  "Those of STAMPS, timestamps on lines of their own in an entry whose times were
written out on ZONE's clock, that are times of the events of CALENDAR, a
calendar (VCALENDAR): the others are yours."
  (let ((starts (loop for stamp in stamps
                      for ts = (stamp-ends (string-trim '(#\Space #\Tab) stamp))
                      when ts collect (list stamp (ts-local ts) (null (org-ts-get ts :hour))))))
    (when starts
      (let* ((first-day (floor (reduce #'min starts :key #'second) 86400))
             (last-day (floor (reduce #'max starts :key #'second) 86400))
             (found (icalendar-occurrences calendar (zone-universal-time zone (* 86400 first-day))
                                           (zone-universal-time zone (* 86400 (1+ last-day))) :zone zone))
             (given (make-hash-table :test 'equal)) (latest 0))
        (dolist (o found)
          (let* ((whole (ical-occurrence-whole-day o))
                 (start (if whole
                            (* 86400 (ical-occurrence-start o))
                            (zone-local-time zone (ical-occurrence-start o)))))
            ;; a timestamp says no seconds
            (setf latest (max latest start) (gethash (cons (* 60 (floor start 60)) (and whole t)) given) t)))
        (loop with cut = (>= (length found) *icalendar-most-occurrences*)
              for (stamp start whole) in starts
              when (or (gethash (cons start whole) given) (and cut (> start latest)))
                collect stamp)))))

(defun last-day-written (text)
  "The latest day number of the timestamps TEXT, an entry whose times were
written out, has at the beginning of its lines, or 0."
  (let ((last 0))
    (cl-ppcre:do-register-groups (stamp) ("(?m)^(<\\d[^>\\n]*>)" text last)
      (let ((ts (org-read-ts stamp)))
        (when ts (setf last (max last (org-ts-get ts :day-number))))))))

(defun times-run-out-p (entry today)
  "True when ENTRY, whose event's times were written out one by one
\(*RULE-PROPERTY*), may need the times after them: fewer than half as many as
are written are from the day number TODAY on, and they end within half the days
they are written ahead. An entry that does not say until when they are written
may too: an older caldav wrote it, or it holds them all."
  (and (entry-property entry *rule-property*)
       (let ((until (written-until (entry-text entry))))
         (or (null until)
             (and (< until (+ today (floor *days-written-after* 2)))
                  (< (count-if (lambda (stamp) (let ((ts (org-read-ts stamp)))
                                                 (and ts (>= (org-ts-get ts :day-number) today))))
                               (append (agenda-entry-get entry :stamps)
                                       (mapcar #'first (agenda-entry-get entry :ranges))))
                     (floor *most-times-written* 2)))))))

;;; Events written as entries

(defun entry-groups (calendar &optional uid)
  "The groups (UID-GROUPS) of CALENDAR, one event's calendar file, that one
entry says, as two values: the group of unique identifier (UID) UID, or the
first group when UID is NIL, and the groups of the entry's other times as
an older caldav wrote them, an event each, whose UIDs are that UID, a hyphen
and the day (UID-20261124). NIL when it has no such group."
  (let* ((groups (uid-groups calendar))
         (main (if uid (group-of-uid calendar uid groups) (first groups)))
         (prefix (and main (concatenate 'string (or (ical-value-of (first main) "UID") "") "-"))))
    (values main
            (and prefix
                 (remove-if-not (lambda (g) (and (not (eq g main))
                                                 (uiop:string-prefix-p prefix (or (ical-value-of (first g) "UID") ""))))
                                groups)))))

(defun task-done-p (task)
  "True when TASK, a component (VTODO), says it is done."
  (or (string-equal (or (ical-value-of task "STATUS") "") "COMPLETED")
      (and (ical-property-of task "COMPLETED") t)))

(defun task-moved-on (task zones floating)
  "TASK, a repeating task (VTODO) done, moved on to its next time, as a
repeater of Org moves a task marked done: its start (DTSTART) and due date
(DUE) moved by as much, the count of each rule lowered by the times of it
passed, those left out too, and no longer done. NIL when its rules have no
time after its own, or when it has more than one rule (RRULE): the times of
each would move apart. The times they leave out (EXDATE) are passed over, in
whatever zone they are written. ZONES and FLOATING read the times as
LOCAL-IN does."
  (let* ((anchor (ical-property-time (or (ical-property-of task "DTSTART") (ical-property-of task "DUE"))))
         (rules (ical-properties-of task "RRULE"))
         (zones (or zones (constantly nil))))
    (when (and anchor rules (null (rest rules)))
      (let* ((local (ical-local anchor))
             (date (ical-time-date-p anchor))
             (own-zone (time-zone-of anchor zones floating))
             (left-out (loop for p in (ical-properties-of task "EXDATE")
                             nconc (mapcar (lambda (time) (local-in time own-zone zones floating))
                                           (ical-property-times p))))
             (recurs (loop for p in rules collect (read-ical-recur (ical-property-value p) (ical-time-zone anchor))))
             (next (loop for recur in recurs
                         for found = (and recur
                                          (find-if-not (lambda (l) (member l left-out))
                                                       (recur-expand recur local (1+ local) (+ local (* 86400 366 10))
                                                                     :date date :most 400)))
                         when found collect found)))
        (when next
          (let* ((next (reduce #'min next)) (by (- next local)))
            (flet ((moved (p)
                     (let* ((time (ical-property-time p)) (at (+ (ical-local time) by)))
                       (ical-time-property (ical-property-name p)
                                           (make-ical-time (floor at 86400)
                                                           (and (ical-time-second time) (mod at 86400))
                                                           (ical-time-zone time)))))
                   (counted-down (p recur)
                     ;; COUNT less the times of RECUR from the old start to the new, none if none are left
                     (let* ((passed (if recur (length (recur-expand recur local local next :date date :most 400)) 0))
                            (left nil)
                            (value (cl-ppcre:regex-replace-all
                                    "(?i)(^|;)COUNT=(\\d+)" (ical-property-value p)
                                    (lambda (match start count)
                                      (declare (ignore match))
                                      (setf left (- (parse-integer count) passed))
                                      (format nil "~aCOUNT=~d" start left))
                                    :simple-calls t)))
                       (and (or (null left) (plusp left))
                            (make-ical-property "RRULE" value (ical-property-parameters p))))))
              (make-ical-component
               (ical-component-name task)
               (loop for p in (ical-component-properties task)
                     for name = (ical-property-name p)
                     for new = (cond ((member name '("COMPLETED" "PERCENT-COMPLETE") :test #'string-equal) nil)
                                     ((member name '("DTSTART" "DUE") :test #'string-equal) (moved p))
                                     ((string-equal name "RRULE")
                                      (counted-down p (nth (position p rules) recurs)))
                                     ((string-equal name "STATUS") (make-ical-property "STATUS" "NEEDS-ACTION"))
                                     (t p))
                     when new collect new)
               (ical-component-components task)))))))))

(defun task-planning (task zones zone)
  "What the planning line of the entry of TASK, a component (VTODO), says on
ZONE's clock, its time zone identifiers (TZID) read with ZONES
\(CALENDAR-ZONES): the timestamps of its deadline, of when it is scheduled and
of when it was done, three values, each NIL when TASK says none."
  (flet ((planned (name)
           (let ((time (ical-property-time (ical-property-of task name))))
             (and time
                  (local-timestamp (if (ical-time-date-p time) (ical-time-day time) (local-in time zone zones zone))
                                   :whole-day (ical-time-date-p time))))))
    (values (planned "DUE")
            (planned "DTSTART")
            (let* ((time (ical-property-time (ical-property-of task "COMPLETED")))
                   (local (and time (local-in time zone zones zone))))
              (and local (org-day-timestamp-text (floor local 86400)
                                                 :hour (floor (mod local 86400) 3600)
                                                 :minute (floor (mod local 3600) 60)))))))

(defun event-entry (members calendar &key (level 2) (zone (system-time-zone)) (now (get-universal-time))
                                          (from (- now (* 86400 *days-written-before*)))
                                          (to (+ now (* 86400 *days-written-after*)))
                                          (zones (calendar-zones calendar))
                                          others)
  "The Org entry, a heading of LEVEL stars and its text, for MEMBERS, an event
or a task of CALENDAR and the components changing its occurrences
\(UID-GROUPS), on ZONE's clock. OTHERS are the groups of the entry's other
times (ENTRY-GROUPS), each written after its own. Times Org cannot say are
written out from the universal time FROM below TO, its rules held to the
steps of WITH-STEPS-TOGETHER; notes are noted at NOW. ZONES is CALENDAR's
time zones (CALENDAR-ZONES), given when they are known already."
  (with-steps-together
    (let* ((master (or (find-if-not (lambda (c) (ical-property-of c "RECURRENCE-ID")) members) (first members)))
           (changes (remove master members))
           (task (string-equal (ical-component-name master) "VTODO"))
           (tags (remove-duplicates
                  (append (loop for p in (ical-properties-of master "CATEGORIES")
                                nconc (loop for c in (ical-texts (ical-property-value p))
                                            for tag = (tag-name c)
                                            ;; a category named as a mark is kept apart (ENTRY-SAID)
                                            when (and tag (not (mark-tag-p tag)))
                                              collect tag))
                          (and (component-cancelled-p master) (list *cancelled-tag*)))
                  :test #'string= :from-end t))
           (summary (ical-text (or (ical-value-of master "SUMMARY") "")))
           (location (let ((v (ical-value-of master "LOCATION"))) (and v (one-line (ical-text v)))))
           (description (let ((v (ical-value-of master "DESCRIPTION"))) (and v (ical-text v))))
           (uid (ical-value-of master "UID"))
           (times (and (not task) (org-times-of master changes zones zone now)))
           (written (and (not task) (null times)
                         (multiple-value-list (times-written-out members zones zone from now to))))
           (written-out (first written))
           (written-until (second written))
           (other-times (and (not task)
                             (loop for group in others
                                   append (or (first (org-times-of (first group) (rest group) zones zone now))
                                              (values (times-written-out group zones zone from now to)))))))
      (with-output-to-string (out)
        (format out "~a ~a~a~@[ :~{~a~^:~}:~]~%"
                (make-string level :initial-element #\*)
                (cond ((not task) "") ((task-done-p master) "DONE ") (t "TODO "))
                (heading-words (if (unless-blank summary) summary *no-title*)) tags)
        (when task
          (multiple-value-bind (deadline scheduled closed) (task-planning master zones zone)
            (when (or deadline scheduled closed)
              (format out "~{~a~^ ~}~%"
                      (remove nil (list (and closed (format nil "CLOSED: ~a" closed))
                                        (and deadline (format nil "DEADLINE: ~a" deadline))
                                        (and scheduled (format nil "SCHEDULED: ~a" scheduled))))))))
        (format out ":PROPERTIES:~%")
        (when uid (format out ":~a: ~a~%" *uid-property* (property-words uid)))
        (when location (format out ":LOCATION: ~a~%" (property-words location)))
        (when (or written-out
                  (and task (or (rule-properties master) (ical-property-of master "RDATE"))))
          (format out ":~a: ~{~a~^ ~}~%" *rule-property*
                  (or (loop for p in (rule-properties master)
                            collect (property-words (ical-property-value p)))
                      (list "RDATE"))))
        (when written-until
          (format out ":~a: ~a~%" *written-until-property* (org-day-timestamp-text written-until)))
        (format out ":END:~%")
        (when (second times)
          (format out ":LOGBOOK:~%~{~a~%~}:END:~%" (second times)))
        (dolist (stamp (append (or (first times) written-out) other-times)) (format out "~a~%" stamp))
        (when (and description (plusp (length (string-trim '(#\Space #\Newline #\Return) description))))
          (write-string (description-block description) out))))))

(defun calendar-entries (calendar &rest arguments &key level zone now from to)
  "The Org entries of the events and tasks of CALENDAR, a calendar (VCALENDAR),
each a heading of LEVEL stars, as EVENT-ENTRY writes them with LEVEL, ZONE,
NOW, FROM and TO, and its defaults for those not given; how many as a second
value."
  (declare (ignore level zone now from to))
  (let ((groups (uid-groups calendar)) (zones (calendar-zones calendar)))
    (with-steps-together
      (values (format nil "~{~a~}"
                      (loop for members in groups
                            collect (apply #'event-entry members calendar :zones zones arguments)))
              (length groups)))))

;;; Entries read back as events

(defun zone-tzid (zone)
  "The time zone identifier (TZID) ZONE is written with: its name, when it is a
zone's name; NIL when it has none, and times are written in Coordinated
Universal Time (UTC)."
  (let ((name (time-zone-name zone)))
    (and name (time-zone-name-p name) name)))

(defun local-ical-time (local zone)
  "The local time LOCAL on ZONE's clock as an ICAL-TIME: in ZONE by its name,
else in Coordinated Universal Time (UTC)."
  (let ((tzid (zone-tzid zone)))
    (if tzid
        (make-ical-time (floor local 86400) (mod local 86400) tzid)
        (let ((universal (zone-universal-time zone local)))
          (universal-ical-time universal)))))

(defun ts-local (ts)
  "The start of the timestamp (TS) as a local time, midnight when it has no time."
  (+ (* 86400 (org-ts-get ts :day-number))
     (* 3600 (or (org-ts-get ts :hour) 0))
     (* 60 (or (org-ts-get ts :minute) 0))))

(defun range-end (day end-hour end-minute next-day)
  "The local time a time range written after a start on the day number DAY
ends at: END-HOUR and END-MINUTE of that day, or of the next with NEXT-DAY
\(22:00-06:00); NIL when END-HOUR is NIL."
  (and end-hour (+ (* 86400 (if next-day (1+ day) day)) (* 3600 end-hour) (* 60 (or end-minute 0)))))

(defun start-end-properties (start end zone &key date)
  "The start (DTSTART) and end (DTEND) of a time from START to END, two
properties: with DATE, START and END are day numbers, END the last day,
written as dates, the end the day after the last; else local times on ZONE's
clock, the end left out unless it is after START."
  (if date
      (list (ical-time-property "DTSTART" (make-ical-time start))
            (ical-time-property "DTEND" (make-ical-time (1+ (max start end)))))
      (list* (ical-time-property "DTSTART" (local-ical-time start zone))
             (and end (> end start) (list (ical-time-property "DTEND" (local-ical-time end zone)))))))

(defun timing-of-stamp (text zone)
  "The properties saying the times of TEXT, a timestamp or a range of two, on
ZONE's clock: start (DTSTART), end (DTEND), and recurrence rule (RRULE) for a
repeater; NIL when TEXT is none."
  (multiple-value-bind (ts until) (stamp-ends text)
    (when ts
      (append
       (if (or (null (org-ts-get ts :hour)) (and until (null (org-ts-get until :hour))))
           (let ((day (org-ts-get ts :day-number)))
             (start-end-properties day (if until (org-ts-get until :day-number) day) zone :date t))
           (let ((start (ts-local ts)))
             (start-end-properties start
                                   (if until
                                       (ts-local until)
                                       (range-end (org-ts-get ts :day-number) (org-ts-get ts :end-hour)
                                                  (org-ts-get ts :end-minute) (org-ts-get ts :ends-next-day)))
                                   zone)))
       (when (and (org-ts-get ts :repeat-value) (plusp (org-ts-get ts :repeat-value)))
         (list (make-ical-property "RRULE"
                                   (format nil "FREQ=~a~@[;INTERVAL=~d~]"
                                           (ecase (org-ts-get ts :repeat-unit)
                                             (#\h "HOURLY")
                                             (#\d "DAILY")
                                             (#\w "WEEKLY")
                                             (#\m "MONTHLY")
                                             (#\y "YEARLY"))
                                           (let ((n (org-ts-get ts :repeat-value))) (and (/= 1 n) n))))))))))

(defun evenly-interval (months)
  "The interval of MONTHS, a list of months a date by rule takes, when they
come evenly through the year (every 2 months for six of them), and the first
of them; NIL when they do not."
  (let* ((sorted (sort (copy-list months) #'<)) (count (length sorted)))
    (when (and (plusp count) (zerop (mod 12 count))
               (loop for (a b) on sorted while b always (= (- b a) (/ 12 count))))
      (values (/ 12 count) (first sorted)))))

(defun recur-of-rule (rule)
  "What RULE, a date by rule as the repeat menu writes it, says as a rule of
recurrence: an ICAL-RECUR with no end, and the first and last day numbers it
gives, or NIL for each; NIL when no rule of recurrence says it."
  (let ((parts (if (eq (org-rule-get rule :kind) :all) (first (org-rule-get rule :arguments)) (list rule)))
        (first nil) (last nil))
    (let ((block (find :block parts :key (lambda (part) (org-rule-get part :kind)))))
      (when block
        (setf parts (remove block parts)
              first (first (org-rule-get block :arguments))
              last (second (org-rule-get block :arguments)))
        (when (= last (org-rule-open-end first)) (setf last nil))))
    (flet ((kind (k) (find k parts :key (lambda (part) (org-rule-get part :kind)))))
      (let ((recur
              (cond
                ;; every so many days on some days of the week
                ((and (= (length parts) 2) (kind :cyclic) (kind :weekdays))
                 (destructuring-bind (n start) (org-rule-get (kind :cyclic) :arguments)
                   (setf first (or first start))
                   (make-ical-recur :daily
                                    :interval n
                                    :by-day (mapcar (lambda (wd) (cons nil wd))
                                                    (sort (copy-list (first (org-rule-get (kind :weekdays) :arguments)))
                                                          #'<)))))
                ;; a range of days alone: every day of it
                ((null parts) (and first (make-ical-recur :daily)))
                ((rest parts) nil)
                (t
                 (let ((main (first parts)))
                   (destructuring-bind (&optional a b c d) (org-rule-get main :arguments)
                     (case (org-rule-get main :kind)
                       (:float (and (integerp b) (null d)
                                    (cond ((eq a t) (make-ical-recur :monthly :by-day (list (cons c b))))
                                          ((integerp a)
                                           (make-ical-recur :yearly :by-month (list a) :by-day (list (cons c b))))
                                          ((consp a) (let ((interval (evenly-interval a)))
                                                       (and interval
                                                            (make-ical-recur :monthly
                                                                             :interval interval
                                                                             :by-day (list (cons c b)))))))))
                       (:weekdays (make-ical-recur :weekly :by-day (mapcar (lambda (wd) (cons nil wd))
                                                                           (sort (copy-list a) #'<))))
                       (:cyclic (setf first (or first b))
                        (if (zerop (mod a 7))
                            (make-ical-recur :weekly :interval (/ a 7))
                            (make-ical-recur :daily :interval a)))
                       ;; every so many weeks on several days: a cycle of weeks each, their first days in
                       ;; one week of the rule's
                       (:any (let ((cycles (mapcar (lambda (r) (org-rule-get r :arguments)) a)))
                               (when (and (every (lambda (r) (eq (org-rule-get r :kind) :cyclic)) a)
                                          (every (lambda (c) (and (= (first c) (first (first cycles)))
                                                                  (zerop (mod (first c) 7))))
                                                 cycles)
                                          (< (- (reduce #'max cycles :key #'second)
                                                (reduce #'min cycles :key #'second))
                                             7))
                                 (let* ((earliest (reduce #'min cycles :key #'second))
                                        (monday (- earliest (mod (- (weekday earliest) 1) 7))))
                                   (setf first (or first earliest))
                                   (make-ical-recur :weekly
                                                    :interval (/ (first (first cycles)) 7)
                                                    :by-day (sort (mapcar (lambda (c) (cons nil (weekday (second c))))
                                                                          cycles)
                                                                  #'<
                                                                  :key #'cdr)
                                                    ;; weeks from Monday, as a rule's are, when they serve
                                                    :week-start (if (some (lambda (c) (>= (second c) (+ monday 7)))
                                                                          cycles)
                                                                    (weekday earliest)
                                                                    1))))))
                       (:date (cond ((and (eq a t) (integerp c) (eq b t))
                                     (make-ical-recur :monthly :by-month-day (list c)))
                                    ((and (eq a t) (integerp c) (integerp b))
                                     (make-ical-recur :yearly :by-month (list b) :by-month-day (list c)))
                                    ((and (eq a t) (integerp c) (consp b))
                                     (let ((interval (evenly-interval b)))
                                       (and interval
                                            (make-ical-recur :monthly :interval interval :by-month-day (list c)))))
                                    ((and (consp a) (integerp b) (integerp c) (rest a))
                                     (let* ((years (sort (copy-list a) #'<)) (step (- (second years) (first years))))
                                       (when (and (plusp step)
                                                  (loop for (x y) on years while y always (= (- y x) step)))
                                         (setf first (or first (day-number (first years) b c))
                                               last (or last (day-number (car (last years)) b c)))
                                         (make-ical-recur :yearly
                                                          :interval step
                                                          :by-month (list b)
                                                          :by-month-day (list c)))))))
                       (:anniversary (setf first (or first (and c (day-number c a b))))
                        (make-ical-recur :yearly :by-month (list a) :by-month-day (list b))))))))))
        (and recur (values recur first last))))))

(defun timing-of-rule (text zone today agreed-start)
  "The properties saying the times of TEXT, a timestamp by rule, on ZONE's
clock: start (DTSTART), end (DTEND) and recurrence rule (RRULE), the first time
that of its range of days, else AGREED-START (a day number) when the rule takes
it, else the first the rule takes from the day number TODAY; NIL when no rule of
recurrence says it."
  (let ((rule (org-read-rule text)))
    (when rule
      (multiple-value-bind (recur first last) (recur-of-rule rule)
        (when recur
          (let ((first (or (and first (org-rule-next rule first))
                           (and agreed-start (eql (org-rule-next rule agreed-start) agreed-start) agreed-start)
                           (org-rule-next rule today))))
            (when first
              (let* ((hour (org-rule-get rule :hour))
                     (start (+ (* 86400 first) (* 3600 (or hour 0)) (* 60 (or (org-rule-get rule :minute) 0))))
                     (end (and hour (range-end first (org-rule-get rule :end-hour) (org-rule-get rule :end-minute)
                                               (org-rule-get rule :ends-next-day)))))
                (when last
                  (setf (ical-recur-until recur)
                        (if hour
                            (universal-ical-time (zone-universal-time zone (+ (* 86400 last) (mod start 86400))))
                            (make-ical-time last))))
                (append (if hour
                            (start-end-properties start end zone)
                            (start-end-properties first first zone :date t))
                        (list (make-ical-property "RRULE" (ical-recur-text recur))))))))))))

(defun entry-description (entry)
  "ENTRY's description, from its block (BLOCK-DESCRIPTION), or NIL."
  (block-description (agenda-entry-get entry :text) (agenda-entry-get entry :position) (agenda-entry-get entry :end)))

(defun unless-blank (text)
  "TEXT, or NIL when it is NIL or holds nothing but spaces and line breaks."
  (and text (string/= "" (string-trim '(#\Space #\Tab #\Newline #\Return) text)) text))

(defun entry-property (entry name)
  "The value of ENTRY's property NAME, as PROPERTY-WORDS wrote it from, or NIL."
  (let ((value (cdr (assoc name (agenda-entry-get entry :properties) :test #'string-equal))))
    (and value (marks-undoubled (org-safe-line-words (agenda-unguarded value))))))

(defun occurrence-time (occurrence start zone)
  "OCCURRENCE, (DAY . TIME) as a note says it, as an ICAL-TIME of the kind of
START, the ICAL-TIME of its event's first time: a date for a date, else its
time (the first time's when the note gives none) on ZONE's clock."
  (destructuring-bind (day . time) occurrence
    (if (ical-time-date-p start)
        (make-ical-time day)
        (let ((seconds (if time (+ (* 3600 (floor time 100)) (* 60 (mod time 100)))
                           (mod (if (stringp (ical-time-zone start)) (ical-time-second start)
                                    (zone-local-time zone (ical-local start)))
                                86400))))
          (local-ical-time (+ (* 86400 day) seconds) zone)))))

(defun changed-properties (kept managed)
  "The properties of an event: KEPT, those it had, in their order, each of a
name MANAGED gives replaced by MANAGED's of that name in its place, and
MANAGED's others after."
  (let ((names (remove-duplicates (mapcar #'ical-property-name managed) :test #'string-equal))
        (placed '()))
    (append (loop for p in kept
                  for name = (ical-property-name p)
                  if (member name names :test #'string-equal)
                    nconc (unless (member name placed :test #'string-equal)
                            (push name placed)
                            ;; a copy: REMOVE may give MANAGED's own tail, which NCONC would lengthen
                            (copy-list (remove name managed :key #'ical-property-name :test-not #'string-equal)))
                  else unless (or (member name *managed-properties* :test #'string-equal)
                                  (member name *timing-properties* :test #'string-equal))
                         collect p)
            (remove-if (lambda (p) (member (ical-property-name p) placed :test #'string-equal)) managed))))

(defun agreed-members (agreed uid)
  "The components of AGREED, a calendar (VCALENDAR) or NIL, of the unique
identifier (UID) UID: the one recurring first, those changing it after."
  (and agreed (group-of-uid agreed uid)))

(defun agreed-times (members agreed zone)
  "The times MEMBERS, an event as agreed with the calendar (of AGREED, its
calendar (VCALENDAR)), says, as Org would write them on ZONE's clock: a list of
its timestamps, its times cancelled and its times moved (ORG-OCCURRENCE-NOTES);
NIL when Org cannot say them."
  (let ((said (org-times-of (first members) (rest members) (calendar-zones agreed) zone 0)))
    (when said
      (let ((text (format nil "~{~a~%~}" (second said))))
        (cons (first said) (multiple-value-list (org-occurrence-notes text 0 (length text))))))))

(defun agreed-times-hold-p (said stamps cancelled moved)
  "True when SAID, the times of an event as agreed with the calendar
\(AGREED-TIMES), are those of an entry with the timestamps STAMPS, in any order,
and the times CANCELLED and MOVED (ORG-OCCURRENCE-NOTES)."
  (and said
       (destructuring-bind (agreed-stamps agreed-cancelled agreed-moved) said
         (and (equal (sort (copy-list agreed-stamps) #'string<) (sort (copy-list stamps) #'string<))
              (null (set-exclusive-or agreed-cancelled cancelled :test #'equal))
              (null (set-exclusive-or agreed-moved moved :test #'equal))))))

(defun new-uid ()
  "A unique identifier (UID) for an event made here, no other like it."
  (format nil "~(~a~)@tuatara" (random-name)))

(defun stamp-ends (text)
  "TEXT, a timestamp or a range of two, read: its first timestamp and its
second, or NIL for a single one (ORG-READ-TS each)."
  (let ((dash (search ">--<" text)))
    (values (org-read-ts (if dash (subseq text 0 (1+ dash)) text))
            (and dash (org-read-ts (subseq text (+ dash 3)))))))

(defun repeating-p (text)
  "True when TEXT, a timestamp of an entry, says a time that repeats: by rule,
or with a repeater."
  (or (org-rule-text-p text)
      (let ((ts (stamp-ends text)))
        (and ts (org-ts-get ts :repeat-value) (plusp (org-ts-get ts :repeat-value))))))

(defun kept-timing (component)
  "The properties of COMPONENT that say its times (*TIMING-PROPERTIES*)."
  (remove-if-not (lambda (p) (member (ical-property-name p) *timing-properties* :test #'string-equal))
                 (ical-component-properties component)))

(defun entry-components (entry &key agreed uid (zone (system-time-zone)) (now (get-universal-time)))
  "The events or the task ENTRY, an agenda entry (ORG-AGENDA-FILE-ENTRIES),
says, on ZONE's clock: a list of components, the event's changes of its
occurrences after it. Its unique identifier (UID) property names the event.
Its first time is the event's start and its rule, and each other time is one
more of its times (RDATE); an ENTRY-ERROR when another repeats, or has a time
of day where the first has none or the other way.
AGREED, a calendar (VCALENDAR) holding the events as the calendar last had
them, gives what an entry does not say: the properties it keeps, the
categories as written, and the times of an event whose times the entry does
not say (written out, or said as the calendar said them). UID, when given, is
the UID of an entry that has none yet (NEW-UID); time stamp (DTSTAMP) is NOW.
Its rules are held to the steps of WITH-STEPS-TOGETHER."
  (with-steps-together
    (let* ((uid (one-line (or (entry-property entry *uid-property*) uid (new-uid))))
           (stamps (agenda-entry-get entry :stamps))
           (ranges (mapcar (lambda (r) (format nil "~a--~a" (first r) (second r))) (agenda-entry-get entry :ranges)))
           (kept (first (agreed-members agreed uid)))
           (cancelled (and (member *cancelled-tag* (agenda-entry-get entry :local-tags) :test #'string=)
                           (not (cancelled-by-category-p entry kept))))
           ;; what the calendar has as a task is one, whatever dates it says; a new one is a TODO with a deadline
           (task (or (and kept (string-equal (ical-component-name kept) "VTODO"))
                     (and (agenda-entry-get entry :todo-type) (agenda-entry-get entry :deadline)
                          (null stamps) (null ranges))))
           (rule (entry-property entry *rule-property*))
           ;; its times in the order written, each looked for once
           (written (let ((text (agenda-entry-get entry :text))
                          (from (agenda-entry-get entry :position))
                          (end (agenda-entry-get entry :end)))
                      (flet ((placed (stamp) (cons (or (search stamp text :start2 from :end2 end) 0) stamp)))
                        (mapcar #'cdr (stable-sort (mapcar #'placed (append stamps ranges)) #'< :key #'car)))))
           (times (cond ((or task rule) nil)
                        (written written)
                        ((and (agenda-entry-get entry :scheduled)
                              (char= (char (agenda-entry-get entry :scheduled) 0) #\<))
                         (list (agenda-entry-get entry :scheduled)))))
           (said (entry-said entry (universal-ical-time now) kept))
           (status-of (lambda (kept-master)
                        ;; the status an event of the entry has: cancelled when tagged so, else as it was
                        (let ((was (and kept-master (string-upcase (or (ical-value-of kept-master "STATUS") "")))))
                          (cond (cancelled "CANCELLED")
                                ((and was (plusp (length was)) (string/= was "CANCELLED")) was))))))
      (cond (task (entry-task-components entry uid agreed zone said status-of))
            ((and rule (null kept) written)
             (written-out-components entry rule written uid agreed zone now said status-of))
            ((or rule (and (null times) kept))
             ;; times written out, or none written (all before the days written): the
             ;; calendar's stand, the rest as the entry says
             (entry-kept-components uid agreed said status-of))
            (t (multiple-value-bind (cancelled moved)
                   (org-occurrence-notes (agenda-entry-get entry :text) (agenda-entry-get entry :position)
                                         (agenda-entry-get entry :end))
                 (destructuring-bind (&optional first &rest others) times
                   (when (some #'repeating-p others)
                     (entry-fail "only the first of an entry's times may repeat"))
                   (when first
                     (let ((repeats (repeating-p first)))
                       (entry-time-components first uid agreed zone (floor (zone-local-time zone now) 86400)
                                              (and repeats cancelled) (and repeats moved) said status-of
                                              others))))))))))

(defun written-out-components (entry rule written uid agreed zone now said status-of)
  "The components of a new event made of ENTRY, whose times WRITTEN were
written out by its rule RULE (the words of its *RULE-PROPERTY*) and which no
event of the calendar has, in the plainest form calendars agree on: its start
\(DTSTART) the first time written that its rule gives, its rule (RRULE), the
rule's times not written left out (EXDATE), a time written that the rule does
not give added (RDATE, a period when it lasts otherwise), and one that it gives
but lasting otherwise a change of that time (RECURRENCE-ID). When the event
goes on after the times written (WRITTEN-UNTIL), so does its rule; else the
rule ends at its last time written (UNTIL). Without a rule, or with two that
end within the times written, the times written are its start and its added
dates. The times before the first written are not sent. An ENTRY-ERROR when a
rule that goes on ends after a count (COUNT), as it counts from a start the
entry does not hold, or when two do. UID, AGREED, ZONE, NOW, SAID and
STATUS-OF are as ENTRY-COMPONENTS has them."
  (let* ((rules (remove-if (lambda (one) (or (string= one "") (string-equal one "RDATE")))
                           (uiop:split-string rule :separator " ")))
         (until (and rules (written-until (subseq (agenda-entry-get entry :text) (agenda-entry-get entry :position)
                                                  (agenda-entry-get entry :end)))))
         (today (floor (zone-local-time zone now) 86400)))
    (cond ((or (null rules) (and (rest rules) (null until)))
           (entry-time-components (first written) uid agreed zone today nil nil said status-of (rest written)))
          ((rest rules)
           (entry-fail "it has two rules (RRULE), each of its own start; write its times as one rule"))
          ((and until (cl-ppcre:scan "(?i)(^|;)COUNT=" (first rules)))
           (entry-fail
            "its rule counts its times from a start not written; give it an end day (UNTIL) in place of COUNT"))
          (t (rule-written-out-components (first rules) until written uid agreed zone today said status-of)))))

(defun rule-written-out-components (rule until written uid agreed zone today said status-of)
  "The components WRITTEN-OUT-COMPONENTS makes of the times WRITTEN, timestamps'
texts on ZONE's clock, of one rule RULE, going on after the day number UNTIL,
or ending at the last of them when UNTIL is NIL. An ENTRY-ERROR when RULE
cannot be read. The cost grows with the times written and the rule's times
among them."
  (let* ((spans (loop for text in written
                      for timing = (timing-of-stamp text zone)
                      for start = (ical-property-time (find "DTSTART" timing :key #'ical-property-name
                                                                            :test #'string-equal))
                      for end = (let ((p (find "DTEND" timing :key #'ical-property-name :test #'string-equal)))
                                  (and p (ical-property-time p)))
                      when start collect (list text start end)))
         (date (ical-time-date-p (second (first spans))))
         (recur (or (read-ical-recur rule (ical-time-zone (second (first spans))))
                    (entry-fail (format nil "its rule cannot be read: ~a" rule))))
         (last-day (or until (floor (ical-local (second (car (last spans)))) 86400)))
         (by-start (let ((table (make-hash-table)))
                     (dolist (span spans table) (setf (gethash (ical-local (second span)) table) span))))
         (length-of (lambda (span) (and (third span) (- (ical-local (third span)) (ical-local (second span))))))
         (rule-times (lambda (span)
                       (let ((local (ical-local (second span))))
                         (recur-expand recur local local (* (1+ last-day) 86400) :date date))))
         ;; the start: of the first times written, the one whose rule gives most of the others, a time moved
         ;; away from the rule's giving few
         (anchor (let ((best nil) (most -1))
                   (loop for span in spans repeat 10
                         for given = (count-if (lambda (local) (gethash local by-start)) (funcall rule-times span))
                         when (> given most) do (setf best span most given))
                   best))
         (times (funcall rule-times anchor))
         (given (let ((table (make-hash-table))) (dolist (local times table) (setf (gethash local table) t))))
         (length (funcall length-of anchor))
         (anchor-zone (ical-time-zone (second anchor)))
         (components (entry-time-components (first anchor) uid agreed zone today nil nil said status-of))
         (master (first components)))
    (flet ((time-of (local) (make-ical-time (floor local 86400) (and (not date) (mod local 86400)) anchor-zone))
           (listed (name times)
             (and times (list (make-ical-property name (format nil "~{~a~^,~}" (mapcar #'ical-time-text times))
                                                  (ical-property-parameters
                                                   (ical-time-property name (first times))))))))
      (let* ((left-out (loop for local in times unless (gethash local by-start) collect local))
             (added (remove-if (lambda (span) (gethash (ical-local (second span)) given)) spans))
             (changed (remove-if-not (lambda (span) (and (gethash (ical-local (second span)) given)
                                                         (not (eql (funcall length-of span) length))))
                                     spans))
             (rule-text (if until
                            rule
                            ;; ended at its last time written, in Coordinated Universal Time (UTC) for a time
                            (format nil "~{~a;~}UNTIL=~a"
                                    (remove-if (lambda (part) (cl-ppcre:scan "(?i)^(COUNT|UNTIL)=" part))
                                               (uiop:split-string rule :separator ";"))
                                    (let ((last (car (last times))))
                                      (if date
                                          (ical-time-text (time-of last))
                                          (ical-time-text (universal-ical-time (zone-universal-time zone last))))))))
             (plain (remove-if (lambda (p) (member (ical-property-name p) '("RRULE" "RDATE" "EXDATE" "DTSTART" "DTEND"
                                                                             "DURATION")
                                                   :test #'string-equal))
                               (ical-component-properties master))))
        (append (list (make-ical-component
                       (ical-component-name master)
                       (append (ical-component-properties master)
                               (list (make-ical-property "RRULE" rule-text))
                               (listed "EXDATE" (mapcar #'time-of left-out))
                               (and added (added-dates (mapcar #'first added) (second anchor) length zone)))
                       (ical-component-components master)))
                (loop for (text start) in changed
                      for timing = (timing-of-stamp text zone)
                      collect (make-ical-component
                               (ical-component-name master)
                               (append plain
                                       (list (ical-time-property "RECURRENCE-ID" start))
                                       (remove-if-not (lambda (p) (member (ical-property-name p) '("DTSTART" "DTEND")
                                                                          :test #'string-equal))
                                                      timing))))
                (rest components))))))

(defun entry-said (entry stamp kept)
  "A function of a kind (:TASK, :SAME, :CHANGED, :OCCURRENCE) and a status,
giving the properties ENTRY says of its event, of which the calendar kept the
component KEPT (or NIL): summary, unless it is the one written for an event
with none; location, categories as KEPT wrote them, those named as a mark of
the sync's (MARK-TAG-P), which no tag says, with them; status, description, the
time stamp (DTSTAMP) STAMP, and for :CHANGED the next sequence number."
  (let* ((kept-categories (and kept (loop for p in (ical-properties-of kept "CATEGORIES")
                                          append (ical-texts (ical-property-value p)))))
         (categories (append (loop for tag in (agenda-entry-get entry :local-tags)
                                   unless (mark-tag-p tag)
                                     collect (or (find tag kept-categories :key #'tag-name :test #'equal) tag))
                             (remove-if-not #'mark-tag-p kept-categories :key #'tag-name)))
         ;; a field left blank, as a form leaves it, is none
         (description (unless-blank (entry-description entry)))
         (location (unless-blank (entry-property entry "LOCATION")))
         (title (agenda-entry-get entry :title))
         (untitled (and kept (string= title *no-title*)
                        (null (unless-blank (ical-text (or (ical-value-of kept "SUMMARY") "")))))))
    (lambda (kind status)
      (let ((sequence (and (eq kind :changed) kept (ical-value-of kept "SEQUENCE"))))
        (remove nil
                (list (and (not untitled)
                           (make-ical-property "SUMMARY" (content-text-escaped (summary-words title))))
                      (and location (make-ical-property "LOCATION" (content-text-escaped location)))
                      (and categories (make-ical-property "CATEGORIES" (ical-texts-escaped categories)))
                      (and status (make-ical-property "STATUS" status))
                      (and description (make-ical-property "DESCRIPTION" (content-text-escaped description)))
                      (ical-time-property "DTSTAMP" stamp)
                      (and sequence
                           (make-ical-property
                            "SEQUENCE" (princ-to-string (1+ (or (whole-number sequence :most-digits 10) 0)))))))))))

(defun entry-task-components (entry uid agreed zone said status-of)
  "The task (VTODO) ENTRY says, its unique identifier (UID) UID, and the
changes of its occurrences AGREED kept: its due date from its deadline, its
start from when it is scheduled, completed when done, the rest from SAID and
STATUS-OF as ENTRY-COMPONENTS makes them. A date ENTRY says as the calendar did
is as the calendar wrote it, and the rule it repeats by stays the calendar's
while it has a date; the other properties AGREED kept of it are kept."
  (let* ((members (agreed-members agreed uid))
         (kept (first members))
         (zones (and agreed (calendar-zones agreed)))
         (done (string= (symbol-name (agenda-entry-get entry :todo-type)) "DONE"))
         (was-done (and kept (task-done-p kept))))
    (multiple-value-bind (was-deadline was-scheduled was-closed) (and kept (task-planning kept zones zone))
      (flet ((planned (name text was)
               ;; the property NAME the timestamp TEXT says, as the calendar wrote it when it said WAS, the same
               (if (equal text was)
                   (and kept (ical-property-of kept name))
                   (let ((p (and text (first (timing-of-stamp text zone)))))
                     (and p (make-ical-property name (ical-property-value p) (ical-property-parameters p)))))))
        (let* ((deadline (agenda-entry-get entry :deadline))
               (scheduled (agenda-entry-get entry :scheduled))
               (closed (agenda-entry-get entry :closed))
               (closed-at (and closed (org-read-ts closed)))
               (due (planned "DUE" deadline was-deadline))
               (start (planned "DTSTART" scheduled was-scheduled))
               (repeats (and kept (or due start)
                             (remove-if-not (lambda (p) (member (ical-property-name p) '("RRULE" "RDATE" "EXDATE")
                                                                :test #'string-equal))
                                            (kept-timing kept))))
               (duration (and kept start (null due) (ical-property-of kept "DURATION")))
               (completed (cond ((not done) nil)
                                ((and closed-at (not (equal closed was-closed)))
                                 (ical-time-property "COMPLETED" (universal-ical-time
                                                                  (zone-universal-time zone (ts-local closed-at)))))
                                (kept (ical-property-of kept "COMPLETED"))))
               (status (cond ((eq done (and was-done t)) (funcall status-of kept))
                             (done "COMPLETED")
                             (t "NEEDS-ACTION")))
               (task (make-ical-component
                      "VTODO"
                      (changed-properties (if kept (ical-component-properties kept) '())
                                          (append (list (make-ical-property "UID" uid))
                                                  (funcall said :task status)
                                                  (remove nil (list due start duration completed))
                                                  repeats))
                      (and kept (ical-component-components kept)))))
          ;; done, a repeating task moves on to its next time instead, when its rule has one
          (when (and done (not was-done) repeats)
            (let ((on (task-moved-on task zones zone))) (when on (setf task on))))
          (cons task
                (if (and (equal deadline was-deadline) (equal scheduled was-scheduled))
                    (rest members)
                    (changes-had task (rest members) zone zones))))))))

(defun entry-kept-components (uid agreed said status-of)
  "The components of the event of unique identifier (UID) UID as AGREED kept
them, its times as the calendar said them and the rest from SAID and
STATUS-OF as ENTRY-COMPONENTS makes them; NIL when AGREED has none."
  (let* ((members (agreed-members agreed uid)) (kept (first members)))
    (when kept
      (cons (make-ical-component (ical-component-name kept)
                                 (changed-properties (ical-component-properties kept)
                                                     (append (list (make-ical-property "UID" uid))
                                                             (funcall said :same (funcall status-of kept))
                                                             (kept-timing kept)))
                                 (ical-component-components kept))
            (rest members)))))

(defun added-dates (others start length zone)
  "The added dates (RDATE) OTHERS, an entry's timestamps other than its first,
say of its event, first at START, an ICAL-TIME, and lasting LENGTH local
seconds or NIL, on ZONE's clock: properties, a period (VALUE=PERIOD) for a
time whose length is not the event's. An ENTRY-ERROR when one has a time of
day where START has none or the other way, or is of other days than it."
  (let ((plain '()) (periods '()) (parameters nil))
    (dolist (text others)
      (let* ((timing (timing-of-stamp text zone))
             (time (ical-property-time (find "DTSTART" timing :key #'ical-property-name :test #'string=)))
             (end (ical-property-time (find "DTEND" timing :key #'ical-property-name :test #'string=)))
             (own (and end (- (ical-local end) (ical-local time)))))
        (unless (eq (ical-time-date-p time) (ical-time-date-p start))
          (entry-fail "each of an entry's times has a time of day, or none does"))
        (setf parameters (ical-property-parameters (ical-time-property "RDATE" time)))
        (cond ((eql own length) (push (ical-time-text time) plain))
              ((ical-time-date-p time) (entry-fail "each of an entry's times is of as many days as its first"))
              (t (push (format nil "~a/~a" (ical-time-text time) (ical-time-text (or end time))) periods)))))
    (append (and plain (list (make-ical-property "RDATE" (format nil "~{~a~^,~}" (nreverse plain)) parameters)))
            (and periods (list (make-ical-property "RDATE" (format nil "~{~a~^,~}" (nreverse periods))
                                                   (cons (list "VALUE" "PERIOD") parameters)))))))

(defun entry-time-components (text uid agreed zone today cancelled moved said status-of &optional others)
  "The components of the event an entry's timestamp TEXT says, and OTHERS, its
other timestamps, its unique identifier (UID) UID: the event, its times from
TEXT and OTHERS (ADDED-DATES) unless they still hold as AGREED kept them, the
occurrences CANCELLED left out, a change of each occurrence MOVED, as
ORG-OCCURRENCE-NOTES gives them, and the other changes AGREED kept, as
OCCURRENCE-CHANGES keeps them; the rest from SAID and STATUS-OF as
ENTRY-COMPONENTS makes them. TODAY is the day number a rule's times are
worked out from. An ENTRY-ERROR when TEXT is a date by rule that no rule of
recurrence says. A time of day CANCELLED and MOVED give that is none of the
entry's is its first's, as when the event was moved to another time of day
after they were noted (NOTES-ON-TIME); the changes AGREED kept follow the event
the same way (CHANGES-ON-TIME)."
  (let* ((members (agreed-members agreed uid))
         (kept (first members))
         (said-there (and kept (agreed-times members agreed zone)))
         (on-time (notes-on-time (cons text others) said-there))
         (cancelled (mapcar on-time cancelled))
         (moved (loop for (from . to) in moved collect (cons (funcall on-time from) to)))
         (hold (agreed-times-hold-p said-there (cons text others) cancelled moved))
         (timing (cond (hold (kept-timing kept))
                       ((org-rule-text-p text)
                        (timing-of-rule text zone today
                                        (let ((s (and kept (ical-property-time (ical-property-of kept "DTSTART")))))
                                          (and s (ical-time-day s)))))
                       (t (timing-of-stamp text zone)))))
    (unless timing
      (entry-fail "no rule of a calendar says when it repeats"))
    (flet ((timing-time (name)
             (ical-property-time (find name timing :key #'ical-property-name :test #'string-equal))))
      (let* ((start (timing-time "DTSTART"))
             (end (timing-time "DTEND"))
             (length (and start end (- (ical-local end) (ical-local start))))
             (added (and (not hold) others (added-dates others start length zone)))
             (exdates (and (not hold) cancelled
                           (let ((times (mapcar (lambda (o) (occurrence-time o start zone)) cancelled)))
                             (list (make-ical-property "EXDATE"
                                                       (format nil "~{~a~^,~}" (mapcar #'ical-time-text times))
                                                       (ical-property-parameters
                                                        (ical-time-property "EXDATE" (first times))))))))
             (master (make-ical-component (if kept (ical-component-name kept) "VEVENT")
                                          (changed-properties (if kept (ical-component-properties kept) '())
                                                              (append (list (make-ical-property "UID" uid))
                                                                      (funcall said (if hold :same :changed)
                                                                               (funcall status-of kept))
                                                                      timing added exdates))
                                          (and kept (ical-component-components kept)))))
        (cons master
              (if hold
                  (rest members)
                  (occurrence-changes master
                                      (if agreed
                                          (changes-on-time (rest members) kept start zone (calendar-zones agreed))
                                          '())
                                      uid start length zone
                                      (if agreed (calendar-zones agreed) (constantly nil))
                                      cancelled moved (funcall said :occurrence (funcall status-of nil))
                                      kept)))))))

(defun stamp-clock (text)
  "The time of day TEXT, a timestamp of an entry or a date by rule, starts at,
900 for 9:00, or NIL when it has none."
  (if (org-rule-text-p text)
      (let ((rule (org-read-rule text)))
        (and rule (org-rule-get rule :hour)
             (+ (* 100 (org-rule-get rule :hour)) (or (org-rule-get rule :minute) 0))))
      (let ((ts (stamp-ends text)))
        (and ts (org-ts-get ts :hour) (+ (* 100 (org-ts-get ts :hour)) (or (org-ts-get ts :minute) 0))))))

(defun notes-on-time (stamps said)
  "A function of an occurrence, (DAY . TIME) as a note of an entry says it,
giving it at the time of day the first of STAMPS, the entry's timestamps,
starts at, when TIME is none of theirs; but as it is when the calendar, whose
times of the event are SAID (AGREED-TIMES), has it at that TIME too, though its
event starts at another."
  (destructuring-bind (&optional agreed-stamps cancelled moved) said
    (let* ((clocks (mapcar #'stamp-clock stamps))
           (agreed-clock (and agreed-stamps (stamp-clock (first agreed-stamps))))
           (kept (remove agreed-clock (append cancelled (mapcar #'car moved)) :key #'cdr)))
      (lambda (occurrence)
        (destructuring-bind (day . time) occurrence
          (if (or (null time) (null (first clocks)) (member time clocks) (member occurrence kept :test #'equal))
              occurrence
              (cons day (first clocks))))))))

(defun changes-on-time (changes kept start zone zones)
  "CHANGES, the calendar's changes of occurrences of the event KEPT, for the
event first at START, an ICAL-TIME: when KEPT started at another time of day,
those of an occurrence at that time are of the one at START's time on that day,
and stand there too when they had not moved it. Times are on ZONE's clock, the
calendar's time zones (TZID) read with ZONES (CALENDAR-ZONES)."
  (let* ((was (component-span kept zones zone))
         (was-clock (and was (not (ical-time-date-p was)) (mod (local-in was zone zones zone) 86400)))
         (by (if (and was-clock (not (ical-time-date-p start)))
                 (- (mod (local-in start zone zones zone) 86400) was-clock)
                 0)))
    (if (zerop by)
        changes
        (flet ((shifted (p)
                 (ical-time-property (ical-property-name p)
                                     (local-ical-time (+ by (local-in (ical-property-time p) zone zones zone)) zone))))
          (loop for c in changes
                for id = (ical-property-of c "RECURRENCE-ID")
                for time = (and id (ical-property-time id))
                for at = (and time (not (ical-time-date-p time)) (local-in time zone zones zone))
                for begins = (ical-property-time (ical-property-of c "DTSTART"))
                for stays = (and at begins (not (ical-time-date-p begins)) (= at (local-in begins zone zones zone)))
                collect (if (and at (= (mod at 86400) was-clock))
                            (make-ical-component
                             (ical-component-name c)
                             (loop for p in (ical-component-properties c)
                                   for name = (ical-property-name p)
                                   collect (if (or (eq p id)
                                                   (and stays (member name '("DTSTART" "DTEND") :test #'string-equal)
                                                        (ical-property-time p)))
                                               (shifted p)
                                               p))
                             (ical-component-components c))
                            c))))))

(defun changes-had (master changes zone zones)
  "Those of CHANGES, changes of the occurrences of an event, whose occurrence
MASTER, the event as it is now, has, in their order: of two changes of one
occurrence the last, as the calendar's occurrences take it. Occurrences are
matched by their time on ZONE's clock, whatever form the calendar wrote them in,
its time zone identifiers (TZID) read with ZONES (CALENDAR-ZONES)."
  (when changes
    (let* ((local-of (lambda (time) (local-in time zone zones zone)))
           (by-time (changes-by-time changes local-of))
           (locals (loop for local being the hash-keys of by-time collect local)))
      (when locals
        (multiple-value-bind (given known-to) (master-occurrences master locals zone zones)
          (loop for c in changes
                for id = (ical-property-time (ical-property-of c "RECURRENCE-ID"))
                for local = (and id (funcall local-of id))
                when (and local (eq (gethash local by-time) c)
                          (or (gethash local given) (> local known-to)))
                  collect c))))))

(defun occurrence-changes (master changes uid start length zone zones cancelled moved said kept)
  "The changes of the occurrences of MASTER, an event of unique identifier
\(UID) UID first at START, an ICAL-TIME, each LENGTH seconds long (or NIL),
to send: each of CHANGES, those the calendar kept, as it was, unless its
occurrence is CANCELLED or MOVED, MASTER no longer has that occurrence
\(CHANGES-HAD), or it moved its occurrence and no note says so any more; and a
change of each occurrence MOVED. That is the calendar's own when it stands where
the note says already, else one made with the properties SAID
\(MOVED-OCCURRENCE), as long as the calendar's was when that was not as long as
the event, which was KEPT (or NIL), else LENGTH. CANCELLED and MOVED are as
ORG-OCCURRENCE-NOTES gives them."
  (let* ((local-of (lambda (time) (local-in time zone zones zone)))
         (by-time (changes-by-time changes local-of))
         (kept-length (and kept changes (nth-value 2 (component-span kept zones zone))))
         (noted (make-hash-table)))
    (dolist (o (append cancelled (mapcar #'car moved)))
      (setf (gethash (funcall local-of (occurrence-time o start zone)) noted) t))
    (append
     (remove-if (lambda (c)
                  (let* ((id (ical-property-time (ical-property-of c "RECURRENCE-ID"))) (local (funcall local-of id)))
                    (or (gethash local noted)
                        (multiple-value-bind (c-start c-end c-whole) (event-span c zones zone)
                          (declare (ignore c-end))
                          (and c-start
                               (not (equal (occurrence-of-local (if c-whole (* 86400 c-start) c-start) c-whole)
                                           (occurrence-of-local local (ical-time-date-p id)))))))))
                (changes-had master changes zone zones))
     (loop for (from . to) in moved
           for id = (occurrence-time from start zone)
           for new = (occurrence-time to start zone)
           for change = (gethash (funcall local-of id) by-time)
           ;; one the calendar had cancelled says nothing of where it is now
           for was = (and change (not (component-cancelled-p change)) change)
           collect (multiple-value-bind (was-start was-zone was-length) (and was (component-span was zones zone))
                     (declare (ignore was-zone))
                     (let* ((alike (and was-start (eq (ical-time-date-p was-start) (ical-time-date-p new))))
                            (lasts (or (if (and alike (not (eql was-length kept-length))) was-length length) 0)))
                       (if (and alike (= was-length lasts) (= (funcall local-of was-start) (funcall local-of new)))
                           was
                           (moved-occurrence master was uid id new (and (plusp lasts) lasts) said))))))))

(defun master-occurrences (master locals zone zones)
  "Which of LOCALS, local times on ZONE's clock, MASTER, an event, has as
occurrences, its time zone identifiers (TZID) read with ZONES: a table of
those it has, and the local time it was looked through to, past which a
time is not known either way (when there are more occurrences between the
first of LOCALS and the last than ICALENDAR-OCCURRENCES works out at once)."
  (let* ((last (reduce #'max locals))
         (found (icalendar-occurrences (make-ical-component "VCALENDAR" '() (list master))
                                       (zone-universal-time zone (reduce #'min locals))
                                       (1+ (zone-universal-time zone last))
                                       :zone zone :zones zones))
         (given (make-hash-table))
         (latest nil))
    (dolist (o found)
      (let ((id (ical-occurrence-recurrence-id o)))
        (when id
          (let ((local (local-in id zone zones zone)))
            (setf (gethash local given) t latest (max local (or latest local)))))))
    (values given (if (and latest (>= (length found) *icalendar-most-occurrences*)) latest last))))

(defun moved-occurrence (master was uid id new length said)
  "The change of the occurrence ID of MASTER, an event of unique identifier
\(UID) UID, moved to start at NEW and take LENGTH seconds (or NIL), with the
properties SAID; when the calendar kept a change of it, WAS, that change
moved, its own words and RECURRENCE-ID as it wrote them kept and the time
stamp (DTSTAMP) of SAID. Its alarms are WAS's, or MASTER's."
  (make-ical-component
   (ical-component-name master)
   (changed-properties
    (if was (ical-component-properties was) '())
    (append (list (make-ical-property "UID" uid)
                  (or (and was (ical-property-of was "RECURRENCE-ID")) (ical-time-property "RECURRENCE-ID" id)))
            (if was
                (append (remove-if-not (lambda (p)
                                         (let ((name (ical-property-name p)))
                                           (and (member name *managed-properties* :test #'string-equal)
                                                (not (member name '("UID" "DTSTAMP") :test #'string-equal)))))
                                       (ical-component-properties was))
                        (remove "DTSTAMP" said :key #'ical-property-name :test-not #'string-equal))
                said)
            (list (ical-time-property "DTSTART" new))
            (and length
                 (list (ical-time-property "DTEND"
                                           (if (ical-time-date-p new)
                                               (make-ical-time (+ (ical-time-day new) (floor length 86400)))
                                               (let ((l (+ (ical-local new) length)))
                                                 (make-ical-time (floor l 86400) (mod l 86400)
                                                                 (ical-time-zone new)))))))))
   (ical-component-components (or was master))))

(defun entry-calendar (entry &rest arguments &key agreed uid zone now)
  "A calendar (VCALENDAR) of what ENTRY says (ENTRY-COMPONENTS, with AGREED, the
unique identifier (UID), ZONE and NOW), as COMPONENTS-CALENDAR makes one."
  (declare (ignore uid zone now))
  (components-calendar (apply #'entry-components entry arguments) agreed))

(defun components-calendar (components agreed)
  "A calendar (VCALENDAR) of COMPONENTS, with the time zone (VTIMEZONE) of each
zone their times name: AGREED's own (a VCALENDAR, or NIL), else one written from
the system's zone of that name."
  (let* ((tzids (remove-duplicates
                 (loop for c in components
                       nconc (loop for p in (ical-component-properties c)
                                   for tzid = (ical-parameter-of p "TZID")
                                   when tzid collect tzid))
                 :test #'string=)))
    (make-ical-component
     "VCALENDAR"
     (list (make-ical-property "VERSION" "2.0") (make-ical-property "PRODID" "-//Tuatara//caldav//EN"))
     (append (loop for tzid in tzids
                   for zone = (time-zone-named tzid)
                   for kept = (and agreed (calendar-vtimezone agreed tzid))
                   when (or kept zone) collect (or kept (zone-vtimezone zone)))
             components))))
