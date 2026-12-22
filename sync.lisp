;;;; sync.lisp --- The calendars of CalDAV accounts kept in an Org file, both ways; subscriptions read
;;;; into files of their own.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; Each calendar is a top heading of *CALDAV-FILE*, its address the
;;;; CALENDAR property, its events the headings under it. A sync reads that
;;;; file as it stands, sends the entries changed here, fetches what changed
;;;; on the server since the last sync (its sync token), and writes it into
;;;; the file, only the lines that differ, the lines of your own in each entry
;;;; kept. What each calendar last agreed with the server, every event's copy
;;;; and the token, is kept in the state directory, never in the file.
;;;;
;;;; Nothing is deleted unasked: an event deleted on the server takes its
;;;; entry with it, unless the entry holds lines of yours, subheadings or an
;;;; edit not sent, when it stays, tagged removed; an entry deleted here is
;;;; deleted on the server only when asked (CALDAV-DELETED). When an event changed both here
;;;; and on the server, the server's stands in the entry and yours is kept
;;;; beside it, tagged conflict.

(in-package #:caldav)

(defparameter *calendar-property* "CALENDAR"
  "The property of a calendar's heading that holds the calendar's address.")

;;; Where things are kept

(defun sync-file-path ()
  "The Org file the calendars are kept in, a native path: *CALDAV-FILE*
as written when it is a path, else that name beside the agenda's main file."
  (let ((name *caldav-file*))
    (if (or (find #\/ name) (uiop:string-prefix-p "~" name))
        (native (expand-path name))
        (path-join (parent-path (org-agenda-main-file)) name))))

(defun safe-name (text)
  "TEXT as a name of a file of its own: each character but the letters a to
z and A to Z, digits, dot and hyphen an underscore, at most 100 of them, and
a hash of the whole TEXT after them, so that two texts alike there are two
names. Each character takes one octet, so the name is never too long for a
file system, whatever the script of TEXT."
  (let ((name (map 'string (lambda (c) (if (or (name-char-p c) (char= c #\.)) c #\_)) text)))
    (format nil "~a-~36r" (subseq name 0 (min 100 (length name))) (string-hash text))))

(defun calendar-directory (url)
  "The directory in the state directory that keeps what the calendar at web
address (URL) last agreed with its server."
  (private-state-directory (format nil "calendars/~a/" (safe-name url))))

(defun subscription-file (subscription ending)
  "A file of SUBSCRIPTION, a plist of *CALDAV-SUBSCRIPTIONS*, in the cache, its
name ending in ENDING: \"org\" for the Org file it is written into, \"answer\"
for what its server said of the copy written there. Named by its name and a
hash of its address, so that two subscriptions of one name keep files apart."
  (path-join (private-cache-directory "caldav/subscriptions/")
             (format nil "~a-~36r.~a"
                     (safe-name (getf subscription :name)) (string-hash (or (getf subscription :url) "")) ending)))

(defvar *agenda-paths* nil
  "The paths of the calendars' file and the subscriptions' files there, worked
out last: (SETTINGS TIME . PATHS), for the settings they were worked out from.")

(defun sync-agenda-files ()
  "The files caldav adds to the agenda: the calendars' file and the
subscriptions' files, those there. The agenda asks often, as often as it is
drawn: where they are, and which are there, is worked out again only when the
settings change or a few seconds have gone."
  (let ((settings (list *caldav-file* *caldav-subscriptions*))
        (kept *agenda-paths*))
    (unless (and kept (equal (first kept) settings) (< (- (get-universal-time) (second kept)) 5))
      (setf kept (list* settings (get-universal-time)
                        (remove-if-not (lambda (path) (ignore-errors (path-kind path)))
                                       (cons (sync-file-path)
                                             (mapcar (lambda (s) (subscription-file s "org")) *caldav-subscriptions*))))
            *agenda-paths* kept))
    (cddr kept)))

(pushnew 'sync-agenda-files *org-agenda-file-functions*)

;;; What a calendar last agreed with its server

(define-record (agreed (:constructor make-agreed (url etag file uid &optional hash zone)))
  "An event as its calendar last agreed with the server."
  (url nil :documentation "The web address of the event AGREED holds.")
  (etag nil :documentation "The entity tag of the event AGREED holds, as the server gave it.")
  (file nil :documentation "The file the copy of the event AGREED holds is kept in.")
  (uid nil :documentation "The unique identifier (UID) of the event AGREED holds.")
  (hash nil
        :documentation "The hash (STRING-HASH) of the event's entry text as it stood when AGREED was made, or NIL
when that is not known.")
  (zone nil
        :documentation "The name of the time zone the entry of the event AGREED holds was written in, on whose clock
its times are, or NIL when that is not known."))

(defun read-calendar-state (directory)
  "What the calendar kept in DIRECTORY last agreed with its server, three
values: its sync token (NIL for none), its events, a list of AGREED, and the
calendar's tag of its contents (ctag) then, or NIL. An event whose file is
not one of the names the state is written with (letters and digits, then
.ics) is left out, so that no file outside DIRECTORY is read, written or
removed for it. A line zone names the time zone of every entry, and a line
event-zone that of the entry of one file when it is another."
  (let ((text (ignore-errors (file-text (path-join directory "state") :limit *icalendar-largest*)))
        (token nil) (events '()) (ctag nil) (zone nil) (zones (make-hash-table :test 'equal)))
    (when text
      (dolist (line (uiop:split-string text :separator (string #\Newline)))
        (let ((fields (uiop:split-string line :separator (string #\Tab))))
          (cond ((and (member (first fields) '("token" "ctag") :test #'string=)
                      (second fields) (plusp (length (second fields))))
                 (if (string= (first fields) "token")
                     (setf token (second fields))
                     (setf ctag (second fields))))
                ((and (string= (first fields) "zone") (second fields)) (setf zone (second fields)))
                ((and (string= (first fields) "event-zone") (third fields))
                 (setf (gethash (second fields) zones) (third fields)))
                ((and (string= (first fields) "event") (<= 5 (length fields) 6)
                      (cl-ppcre:scan "^[0-9A-Za-z]+\\.ics\\z" (fourth fields)))
                 (destructuring-bind (url etag file uid &optional hash) (rest fields)
                   (push (make-agreed url (and (plusp (length etag)) etag) file uid
                                      (and hash (parse-integer hash :radix 36 :junk-allowed t)))
                         events))))))
      (dolist (event events) (setf (agreed-zone event) (gethash (agreed-file event) zones zone))))
    (values token (nreverse events) ctag)))

(defun field (text)
  "TEXT as a field of the state file: on one line, no tab in it."
  (one-line (or text "")))

(defun write-calendar-state (directory token events &optional ctag)
  "Keep TOKEN, EVENTS, a list of AGREED, and CTAG, the calendar's tag of its
contents, as what the calendar in DIRECTORY agreed with its server."
  (replace-file (path-join directory "state")
                (with-output-to-string (out)
                  (format out "token~c~a~%" #\Tab (field token))
                  (when ctag (format out "ctag~c~a~%" #\Tab (field ctag)))
                  (let ((zone (and events (agreed-zone (first events)))))
                    (when zone (format out "zone~c~a~%" #\Tab (field zone)))
                    (dolist (e events)
                      (when (and (agreed-zone e) (not (equal zone (agreed-zone e))))
                        (format out "event-zone~c~a~c~a~%" #\Tab (field (agreed-file e))
                                #\Tab (field (agreed-zone e))))))
                  (dolist (e events)
                    (format out "event~c~a~c~a~c~a~c~a~@[~c~36r~]~%" #\Tab (field (agreed-url e))
                            #\Tab (field (agreed-etag e)) #\Tab (field (agreed-file e)) #\Tab (field (agreed-uid e))
                            (and (agreed-hash e) #\Tab) (agreed-hash e))))
                :mode #o600))

(defun agreed-calendar (directory event)
  "The copy of EVENT (an AGREED) kept in DIRECTORY, read as a calendar
\(VCALENDAR), or NIL."
  (let ((text (ignore-errors (file-text (path-join directory (agreed-file event)) :limit *icalendar-largest*))))
    (and text (first (ignore-errors (icalendar-read text))))))

;;; The Org file read

(defvar *entries-kept* nil
  "While a sync works on its own thread, a cons (TEXT . ENTRIES) holding the
text of the calendars' file last read into entries and what it gave, so that
the sync, which reads the same text to find its calendars and again to write
what it fetched into it, reads it once; else NIL.")

(defun file-entries (text)
  "The entries of TEXT, the calendars' Org file, as the agenda reads them. The
text a sync read last on its own thread is not read again (*ENTRIES-KEPT*)."
  (let ((kept *entries-kept*))
    (if (and kept (eq (car kept) text))
        (cdr kept)
        (let ((entries (org-agenda-file-entries (sync-file-path) text)))
          (when kept (setf (car kept) text (cdr kept) entries))
          entries))))

(defun set-aside-p (entry)
  "The tag of ENTRY saying that the sync leaves it alone: its event deleted on
the server (removed), or your copy of an event changed there too (conflict);
NIL when it has neither."
  (first (intersection (list *removed-tag* *conflict-tag*) (agenda-entry-get entry :local-tags) :test #'string=)))

(defun calendar-sections (text entries)
  "The calendars of TEXT, whose ENTRIES are given: each a plist, :URL, :ENTRY
\(its heading's), :END (where its headings end in TEXT), :EVENTS (the
entries of its events, the headings right under it) and :BY-UID (a table of
them by their unique identifier (UID): of several entries of one, the first
that is synced, until SETTLE-COPIES says which) and :COPIES (a table of the
lists of entries of each UID more than one synced entry has). A list item with a
checkbox, which the agenda takes for a task, is no event, only a line of the
entry it is in."
  (let* ((headings (remove :checkbox entries :key (lambda (e) (agenda-entry-get e :kind))))
         (tops (remove-if-not (lambda (e) (= 1 (agenda-entry-get e :level))) headings)))
    (loop for (top next) on tops
          for url = (entry-property top *calendar-property*)
          for end = (if next (agenda-entry-get next :position) (length text))
          when url
            collect (let ((events (remove-if-not (lambda (e) (and (= 2 (agenda-entry-get e :level))
                                                                  (< (agenda-entry-get top :position)
                                                                     (agenda-entry-get e :position)
                                                                     end)))
                                                 headings))
                          (by-uid (make-hash-table :test 'equal)) (copies (make-hash-table :test 'equal)))
                      (dolist (e events)
                        (let* ((uid (entry-property e *uid-property*)) (other (and uid (gethash uid by-uid))))
                          (when (and uid (or (null other) (and (set-aside-p other) (not (set-aside-p e)))))
                            (setf (gethash uid by-uid) e))
                          (when (and other (not (set-aside-p other)) (not (set-aside-p e)))
                            (setf (gethash uid copies) (append (gethash uid copies (list other)) (list e))))))
                      (list :url url :entry top :end end :events events :by-uid by-uid :copies copies)))))

(defun settle-copies (section choose)
  "Make the entry of each unique identifier (UID) several entries of SECTION have
the one CHOOSE, a function of the UID and the entries, gives."
  (when section
    (loop for uid being the hash-keys of (getf section :copies) using (hash-value entries)
          do (setf (gethash uid (getf section :by-uid)) (funcall choose uid entries)))))

(defun entries-of-uid (section uid)
  "Every synced entry of SECTION whose unique identifier (UID) is UID."
  (or (gethash uid (getf section :copies))
      (let ((entry (entry-of-uid section uid))) (and entry (list entry)))))

(defun section-of (sections url)
  "The calendar of SECTIONS whose address is web address (URL), or NIL."
  (find url sections :key (lambda (s) (getf s :url)) :test #'string=))

(defun entry-of-uid (section uid)
  "The entry of SECTION's events whose unique identifier (UID) is UID, or NIL."
  (gethash uid (getf section :by-uid)))

;;; Your lines in an entry, kept when the server's version is written

(defparameter *event-property-scanner*
  (cl-ppcre:create-scanner (format nil "(?i)^:(~a|LOCATION|~a|~a):" *uid-property* *rule-property*
                                   *written-until-property*))
  "The lines of an entry's property drawer that are its event's, made ready once.")

(defparameter *description-name-scanner*
  (cl-ppcre:create-scanner (format nil "(?i)^#\\+name:[ \\t]*~a[ \\t]*$" *description-name*))
  "The line naming an entry's description block, trimmed, made ready once.")

(defparameter *uid-line-scanner*
  (cl-ppcre:create-scanner (format nil "(?mi)^[ \\t]*:~a:.*\\n" *uid-property*))
  "An entry's lines of its unique identifier (UID) property, made ready once.")

(defparameter *tags-scanner* (cl-ppcre:create-scanner "\\s(:[^\\s:]+(?::[^\\s:]+)*:)$")
  "The tags at the end of a heading line, made ready once: they are its first register.")

(defun timestamp-line-p (line)
  "True when LINE holds active timestamps alone, as an entry written here holds
its times."
  (cl-ppcre:scan "^[ \\t]*<(?:%%\\(.*\\)|\\d{4}-[^>]*)>(?:--<\\d{4}-[^>]*>)?[ \\t]*$" line))

(defun map-entry-lines (function text &key task)
  "Call FUNCTION with each line of TEXT, an entry's own text, and what the line
is: :HEADING; :DRAWER, the beginning or end of its property drawer or its
logbook; :PROPERTY and :OWN-PROPERTY, a property of its event's and one of
yours; :NOTE, a time cancelled or moved, and :LOG, the logbook's other lines;
:PLANNING; :TIME, timestamps alone on their line; :DESCRIPTION, its event's
description; and :OWN, any other line. With TASK, TEXT is a task's, whose times
are on its planning line: a :TIME is :OWN. What is in a block of yours is :OWN,
whatever it says."
  (let ((lines (uiop:split-string (string-right-trim '(#\Newline) text) :separator (string #\Newline)))
        ;; where the line is: :PROPS, :LOGBOOK, :NAME, :DESCRIPTION, or in a block of yours, the line that ends it
        (in nil) (drawer nil) (begun nil))
    (funcall function (pop lines) :heading)
    (dolist (line lines)
      (let* ((trimmed (string-trim '(#\Space #\Tab) line))
             (kind (cond ((eq in :description)
                          (when (cl-ppcre:scan "(?i)^#\\+end_example" trimmed) (setf in nil))
                          :description)
                         ((stringp in) (when (string-equal trimmed in) (setf in nil)) :own)
                         ((and (string-equal trimmed ":PROPERTIES:") (not drawer) (not begun))
                          (setf in :props drawer t)
                          :drawer)
                         ((string-equal trimmed ":LOGBOOK:") (setf in :logbook) :drawer)
                         ((and (member in '(:props :logbook)) (string-equal trimmed ":END:")) (setf in nil) :drawer)
                         ((eq in :props)
                          (if (cl-ppcre:scan *event-property-scanner* trimmed) :property :own-property))
                         ((eq in :logbook)
                          (if (cl-ppcre:scan "^- State \"(CANCELLED|MOVED)\"" trimmed) :note :log))
                         ((and (not drawer) (not begun) (org-planning-line-p trimmed)) :planning)
                         ((and (not task) (timestamp-line-p line)) :time)
                         ((cl-ppcre:scan *description-name-scanner* trimmed) (setf in :name) :description)
                         ((and (eq in :name) (cl-ppcre:scan "(?i)^#\\+begin_example" trimmed))
                          (setf in :description)
                          :description)
                         (t (let ((block (nth-value 1 (cl-ppcre:scan-to-strings "(?i)^#\\+begin_(\\S+)" trimmed))))
                              (setf in (and block (format nil "#+end_~a" (aref block 0))))
                              :own)))))
        (when (eq kind :own) (setf begun t))
        (funcall function line kind)))))

(defun heading-parts (line keyword)
  "LINE, an entry's heading, whose keyword is KEYWORD (or NIL), in four: its
stars, KEYWORD when it stands there, its priority ([#A]) or NIL, and the rest."
  (let* ((stars (or (position #\* line :test-not #'char=) (length line)))
         (at (or (position #\Space line :start stars :test-not #'char=) (length line)))
         (worded (and keyword (uiop:string-prefix-p (concatenate 'string keyword " ") (subseq line at))))
         (at (if worded (position #\Space line :start (+ at (length keyword)) :test-not #'char=) at))
         (priority (and at (nth-value 1 (cl-ppcre:scan-to-strings "^(\\[#[A-Za-z0-9]+\\])\\s*" (subseq line at))))))
    (values (subseq line 0 stars) (and worded keyword) (and priority (aref priority 0))
            (if priority
                (string-left-trim " " (subseq line (+ at (length (aref priority 0)))))
                (subseq line (or at (length line)))))))

(defun own-lines (own &key task (times :all) keyword done)
  "The lines of OWN, an entry's own text, that are yours rather than its
event's, as three lists: the properties, the logbook's lines other than the
notes of times cancelled and moved, and the rest of its text; the lines that
are its event's as a fourth, its heading the first; and as a fifth what of its
heading and planning line is yours, a plist: :KEYWORD (and :DONE, true when it is
one of the DONE ones), :PRIORITY and :PLANNING, each when there is one. With
TASK, OWN is a task's: its planning line is the task's, and so is DONE, whether
its KEYWORD is one of the DONE ones. A keyword that cancels is its event's, as
it cancels the event. TIMES are the event's of the timestamps on lines of their
own, :ALL for every one (MAP-ENTRY-LINES)."
  (let ((props '()) (logbook '()) (body '()) (event '()) (planning nil) (timed nil))
    (map-entry-lines (lambda (line kind)
                       (ecase kind
                         ((:heading :property :note :description) (push line event))
                         (:drawer)
                         (:own-property (push line props))
                         (:log (push line logbook))
                         (:own (push line body))
                         (:planning (if task (push line event) (setf planning line)))
                         (:time (cond ((or (eq times :all) (member line times :test #'string=))
                                       (setf timed t)
                                       (push line event))
                                      (t (push line body))))))
                     own :task task)
    (setf event (nreverse event))
    ;; an event with no timestamp has the time it is scheduled at
    (when (and planning (not timed))
      (multiple-value-bind (start end) (cl-ppcre:scan "SCHEDULED:\\s*<[^>]*>(?:--<[^>]*>)?\\s*" planning)
        (when start
          (setf event (append event (list (subseq planning start end)))
                planning (unless-blank (concatenate 'string (subseq planning 0 start) (subseq planning end)))))))
    (multiple-value-bind (stars keyword priority rest) (heading-parts (first event) keyword)
      (let* ((cancels (member keyword *org-cancel-keywords* :test #'equal))
             (said (cond (cancels keyword) ((not task) nil) (done "DONE") (t "TODO"))))
        (values (nreverse props) (nreverse logbook) (nreverse body)
                (cons (format nil "~a ~@[~a ~]~a" stars said rest) (rest event))
                (append (and keyword (not (equal keyword said)) (list :keyword keyword :done done))
                        (and priority (list :priority priority))
                        (and planning (list :planning planning))))))))

(defun entry-own-lines (entry &key task (times :all))
  "OWN-LINES of ENTRY's text as it stands, with TASK and TIMES."
  (own-lines (entry-text entry) :task task :times times :keyword (agenda-entry-get entry :todo)
                                :done (string= (symbol-name (agenda-entry-get entry :todo-type)) "DONE")))

(defun written-lines (text)
  "The lines of TEXT, an entry as EVENT-ENTRY writes it, that are its event's, as
OWN-LINES gives them."
  (let ((keyword (first (last (coerce (nth-value 1 (task-text-p text)) 'list)))))
    (nth-value 3 (own-lines text :task (and keyword t) :keyword keyword :done (equal keyword "DONE")))))

(defun task-text-p (text)
  "True when TEXT, an entry as EVENT-ENTRY writes it, is a task's: its heading
has a keyword, which an event's never has. The keyword, in a vector, is a second
value."
  (cl-ppcre:scan-to-strings "^\\*+ (TODO|DONE) " text))

(defun with-own-heading (line own)
  "LINE, the heading of an entry as EVENT-ENTRY writes it, with the keyword and
priority of OWN, the fifth value of OWN-LINES. Of a task, whose keyword says
whether it is done, a keyword of yours stays only while it says the same."
  (multiple-value-bind (stars keyword priority rest)
      (heading-parts line (let ((is (nth-value 1 (task-text-p line)))) (and is (aref is 0))))
    (declare (ignore priority))
    (let ((mine (getf own :keyword)))
      (format nil "~a ~@[~a ~]~@[~a ~]~a" stars
              (if (and mine (or (null keyword) (eq (getf own :done) (equal keyword "DONE")))) mine keyword)
              (getf own :priority) rest))))

(defun with-own-lines (text props logbook body &optional own)
  "TEXT, an entry as EVENT-ENTRY writes it, with your PROPS in its property
drawer, your LOGBOOK lines in its logbook, the rest of your BODY after its
times, before its description, and the keyword, priority and planning line of
OWN (OWN-LINES). The description's own lines are words, whatever they say."
  (if (and (null props) (null logbook) (null body) (null own))
      text
      (let* ((lines (uiop:split-string (string-right-trim '(#\Newline) text) :separator (string #\Newline)))
             (description (member-if (lambda (line) (cl-ppcre:scan *description-name-scanner* line)) lines))
             (above (ldiff lines description))
             (logged (member ":LOGBOOK:" above :test #'string=))
             (out (append (and (getf own :planning) (list (getf own :planning)))
                          (list (with-own-heading (first above) own))))
             (in nil))
        (dolist (line (rest above))
          (when (string= line ":END:")
            (dolist (mine (if (eq in :logbook) logbook props)) (push mine out)))
          (push line out)
          (cond ((string= line ":LOGBOOK:") (setf in :logbook))
                ((and (string= line ":END:") (null in) logbook (not logged))
                 (push ":LOGBOOK:" out) (dolist (l logbook) (push l out)) (push ":END:" out)
                 (setf in :logbook))))
        (format nil "~{~a~%~}" (append (nreverse out) body description)))))

(defun written-times (text)
  "The timestamps on lines of their own in TEXT, an entry."
  (let ((times '()))
    (map-entry-lines (lambda (line kind) (when (eq kind :time) (push line times))) text)
    (nreverse times)))

(defun written-out-p (written)
  "True when WRITTEN, an entry as EVENT-ENTRY writes it, holds its event's times
written out one by one (*RULE-PROPERTY*)."
  (some (lambda (line) (uiop:string-prefix-p (format nil ":~a:" *rule-property*) line)) (written-lines written)))

(defun with-times-renewed (text written times)
  "TEXT, an entry whose event's times were written out, with those of WRITTEN,
the same entry written again, in place of TIMES, its event's (EVENT-TIMES), and
WRITTEN's last day written; nothing else in it changes."
  (let ((until nil) (put nil) (new (written-times written)))
    (flet ((until-line-p (line)
             (uiop:string-prefix-p (format nil ":~a:" *written-until-property*)
                                   (string-left-trim '(#\Space #\Tab) line))))
      (map-entry-lines (lambda (line kind)
                         (when (and (eq kind :property) (until-line-p line)) (setf until line)))
                       written)
      (with-output-to-string (out)
        (map-entry-lines (lambda (line kind)
                           (cond ((and (eq kind :time) (member line times :test #'string=))
                                  (unless put (format out "~{~a~%~}" new) (setf put t)))
                                 ((and (eq kind :property) (until-line-p line)))
                                 (t (format out "~a~%" line)
                                    (when (and until (eq kind :property)
                                               (uiop:string-prefix-p (format nil ":~a:" *rule-property*)
                                                                     (string-left-trim '(#\Space #\Tab) line)))
                                      (format out "~a~%" until)))))
                         text)))))

(defun heading-tagged (heading-line tag)
  "HEADING-LINE, an entry's first line, with TAG among its tags."
  (let* ((line (string-right-trim '(#\Space #\Tab #\Return) heading-line))
         (tags (nth-value 1 (cl-ppcre:scan-to-strings *tags-scanner* line))))
    (cond ((null tags) (format nil "~a :~a:" line tag))
          ((search (format nil ":~a:" tag) (aref tags 0)) line)
          (t (format nil "~a~a:" line tag)))))

(defun removed-entry (text)
  "TEXT, an entry whose event was deleted on its server, tagged removed, its
times outside the event's description made inactive ([2026-11-05 Thu]
for <2026-11-05 Thu>), so that the agenda shows it no more and your lines
in it are kept."
  (let ((lines (uiop:split-string (string-right-trim '(#\Newline) text) :separator (string #\Newline)))
        (in-description nil))
    (format nil "~{~a~%~}"
            (cons (heading-tagged (first lines) *removed-tag*)
                  (loop for line in (rest lines)
                        for trimmed = (string-trim '(#\Space #\Tab) line)
                        collect (cond (in-description
                                       (when (cl-ppcre:scan "(?i)^#\\+end_example" trimmed) (setf in-description nil))
                                       line)
                                      ((cl-ppcre:scan "(?i)^#\\+begin_example" trimmed)
                                       (setf in-description t)
                                       line)
                                      (t (cl-ppcre:regex-replace-all "<((?:\\d{4}-|%%\\()[^>]*)>" line "[\\1]"))))))))

(defun without-uid (text)
  "TEXT, an entry, without its unique identifier (UID) property, its property
drawer gone when nothing is left in it: a copy that is no event's."
  (multiple-value-bind (begin first end after) (entry-drawer text)
    (if (null first)
        text
        (let ((left (cl-ppcre:regex-replace-all *uid-line-scanner* (subseq text first end) "")))
          (concatenate 'string (subseq text 0 begin)
                       (if (string= left "")
                           ""
                           (concatenate 'string (subseq text begin first) left (subseq text end after)))
                       (subseq text after))))))

(defun with-uid (text uid)
  "TEXT, an entry, with the unique identifier (UID) UID as its UID property, in
its property drawer, made after its heading and planning when it has none."
  (multiple-value-bind (begin first) (entry-drawer text)
    (let ((line (format nil ":~a: ~a~%" *uid-property* (field uid))))
      (if first
          (concatenate 'string (subseq text 0 first) line (subseq text first))
          (format nil "~a~@[~%~*~]:PROPERTIES:~%~a:END:~%~a" (subseq text 0 begin)
                  (and (= begin (length text)) (not (ends-with-newline-p text))) line (subseq text begin))))))

;;; Events compared as the calendar would read them

(defparameter *text-properties* '("SUMMARY" "LOCATION" "DESCRIPTION")
  "The properties of an event compared as the words they say.")

(defun said-lines (components)
  "COMPONENTS, events, as what they say, to compare: each property a line,
time stamp (DTSTAMP) and SEQUENCE left out, words compared as words, sorted."
  (sort (loop for c in components
              nconc (cons (format nil "~a ~a" (ical-component-name c) (or (ical-value-of c "RECURRENCE-ID") ""))
                          (loop for p in (ical-component-properties c)
                                for name = (ical-property-name p)
                                unless (member name
                                               '("DTSTAMP" "SEQUENCE" "LAST-MODIFIED" "CREATED")
                                               :test #'string-equal)
                                  collect (let ((value (ical-property-value p)))
                                            (cond ((member name *text-properties* :test #'string-equal)
                                                   (let ((words (string-trim '(#\Space #\Newline #\Return #\Tab)
                                                                             (ical-text value))))
                                                     (and (plusp (length words))
                                                          (format nil
                                                                  "~a:~a"
                                                                  name
                                                                  (if (string-equal name "DESCRIPTION")
                                                                      words
                                                                      (one-line words))))))
                                                  ((string-equal name "CATEGORIES")
                                                   (format nil
                                                           "CATEGORIES:~{~a~^,~}"
                                                           (sort (ical-texts value) #'string<)))
                                                  (t (property-line p)))))))
        #'string< :key (lambda (x) (or x ""))))

(defun same-events-p (a b)
  "True when A and B, lists of events, say the same."
  (equal (remove nil (said-lines a)) (remove nil (said-lines b))))

;;; A sync

(define-record (calendar-pass (:constructor make-calendar-pass (url name directory &optional account)))
  "What one sync did with the calendar at web address (URL), called NAME, of the account called ACCOUNT, whose
state is in DIRECTORY."
  (url nil :documentation "The web address of the calendar CALENDAR-PASS synced.")
  (name nil :documentation "The name of the calendar CALENDAR-PASS synced.")
  (account nil :documentation "The name of the account of the calendar CALENDAR-PASS synced, or NIL.")
  (directory nil :documentation "The directory the state of the calendar CALENDAR-PASS synced is kept in.")
  (incoming nil
            :documentation "The events CALENDAR-PASS writes into the calendar's entries, each (UID TEXT), TEXT the
entry as EVENT-ENTRY writes it.")
  (renewed nil
           :documentation "The entries whose event's times CALENDAR-PASS wrote out again before they run out, each (UID
TEXT) as in INCOMING: only their times are written.")
  (times (make-hash-table :test 'equal)
         :documentation "The event's of the timestamps in each entry CALENDAR-PASS read whose times were written out,
by its UID (EVENT-TIMES): the others there are yours.")
  (section nil
           :documentation "The calendar's heading in the calendars' file as CALENDAR-PASS read it (CALENDAR-SECTIONS),
NIL when it has none.")
  (conflicts (make-hash-table :test 'equal)
             :documentation "The unique identifiers (UID) of the entries changed here and on the server too, so that
CALENDAR-PASS sent nothing of them.")
  (unheaded nil
            :documentation "True when the calendar of CALENDAR-PASS holds no event and has no heading yet in the
calendars' file.")
  (gone nil :documentation "The unique identifiers (UID) of the events deleted on the server.")
  (cancelled nil
             :documentation "The unique identifiers (UID) of the entries cancelled here whose events were deleted
there.")
  (new-uids nil
            :documentation "The entries CALENDAR-PASS sent as new events, the last first, each (ENTRY UID): the entry as
read and the UID it was sent with.")
  (unclaimed nil
             :documentation "The unique identifiers (UID) of the events CALENDAR-PASS sent as new whose entries were
not found again when what it did was written into the calendars' file: the next sync fetches them as new.")
  (token-read nil :documentation "The sync token the calendar's state held when CALENDAR-PASS began.")
  (token nil :documentation "The sync token of the state CALENDAR-PASS leaves once written.")
  (events nil :documentation "The events, a list of AGREED, of the state CALENDAR-PASS leaves once written.")
  (ctag nil :documentation "The calendar's tag of its contents (ctag) in the state CALENDAR-PASS leaves.")
  (kept nil :documentation "True when the state CALENDAR-PASS leaves differs from what the state held.")
  (sent 0 :documentation "How many events CALENDAR-PASS sent to the server.")
  (fetched 0 :documentation "How many events CALENDAR-PASS fetched from the server.")
  (missing 0 :documentation "How many events of CALENDAR-PASS have no entry any more, deleted here.")
  (failed nil :documentation "What the server refused in CALENDAR-PASS, in words.")
  (whole nil :documentation "True when CALENDAR-PASS ended whole, neither failing nor stopped part way."))

(defun calendar-pass-edits-p (pass)
  "True when PASS has something to write into the calendars' file."
  (or (calendar-pass-incoming pass) (calendar-pass-renewed pass) (calendar-pass-gone pass)
      (calendar-pass-cancelled pass) (calendar-pass-new-uids pass) (calendar-pass-unheaded pass)))

(defun calendar-pass-state (pass)
  "The state the calendar PASS synced leaves: its sync token, its events, a
list of AGREED, and its tag of its contents (ctag). When events PASS sent as
new found no entry (UNCLAIMED), they are left out and the token and ctag are
those the pass began with, so that the next sync fetches them."
  (let ((unclaimed (calendar-pass-unclaimed pass)))
    (if unclaimed
        (values (calendar-pass-token-read pass)
                (remove-if (lambda (a) (member (agreed-uid a) unclaimed :test #'equal)) (calendar-pass-events pass))
                nil)
        (values (calendar-pass-token pass) (calendar-pass-events pass) (calendar-pass-ctag pass)))))

(defun keep-calendar-state (pass)
  "Keep what the calendar PASS synced now agrees with its server, when that
changed (CALENDAR-PASS-STATE)."
  (when (calendar-pass-kept pass)
    (multiple-value-bind (token events ctag) (calendar-pass-state pass)
      (write-calendar-state (calendar-pass-directory pass) token events ctag)
      (dolist (a (calendar-pass-events pass))
        (when (member (agreed-uid a) (calendar-pass-unclaimed pass) :test #'equal)
          (ignore-errors (remove-file (path-join (calendar-pass-directory pass) (agreed-file a)))))))))

(defun cancelled-entry-p (entry)
  "True when ENTRY was cancelled here: its keyword one of *ORG-CANCEL-KEYWORDS*."
  (let ((keyword (agenda-entry-get entry :todo)))
    (and keyword (member keyword *org-cancel-keywords* :test #'string=) t)))

(defun copy-chosen (entries hash lines)
  "Which of ENTRIES, several of one unique identifier (UID), is its event's: of
those not cancelled, when there are any, the one whose text has the hash HASH, as
it did not change since it was agreed; else the one that says most of LINES, the
event's as agreed (WRITTEN-LINES), the title, the first of them, counting twice;
the first of several alike."
  (let ((best nil) (most -1))
    (dolist (entry (or (remove-if #'cancelled-entry-p entries) entries) best)
      (when (eql hash (string-hash (entry-text entry))) (return entry))
      (let* ((said (nth-value 3 (entry-own-lines entry :task (entry-task-p entry))))
             (alike (+ (count-if (lambda (line) (member line lines :test #'string=)) said)
                       (if (equal (first said) (first lines)) 1 0))))
        (when (> alike most) (setf most alike best entry))))))

(defun entry-heading-line (entry)
  "ENTRY's first line."
  (let ((text (entry-text entry))) (subseq text 0 (or (position #\Newline text) (length text)))))

(defun event-url (calendar-url uid)
  "The address a new event of unique identifier (UID) is put at in the calendar
at CALENDAR-URL."
  (format nil "~a~:[/~;~]~a.ics" calendar-url (uiop:string-suffix-p calendar-url "/") (safe-name uid)))

(defun address-table (pairs)
  "A table from the addresses of PAIRS, each (ADDRESS . ETAG), to their entity
tags (ETAG), to look them up in one step."
  (let ((table (make-hash-table :test 'equal)))
    (loop for (url . etag) in pairs do (setf (gethash url table) etag))
    table))

(defun uid-table (list key)
  "A table of the unique identifiers (UID) KEY gives of each of LIST, to look
them up in one step."
  (let ((table (make-hash-table :test 'equal)))
    (dolist (x list table) (setf (gethash (funcall key x) table) t))))

(defvar *times-looked-at* (make-hash-table :test 'equal :synchronized t)
  "The day number on which the times written out of each entry were last looked
at, by its calendar's address and its unique identifier (UID): once a day is
enough (TIMES-RUN-OUT-P).")

(defun times-to-renew-p (entry url uid today)
  "True when the times written out of ENTRY, of unique identifier (UID) UID in
the calendar at URL, may run out (TIMES-RUN-OUT-P) and were not looked at
today, the day number TODAY, yet."
  (and (entry-property entry *rule-property*)
       (let ((key (cons url uid)))
         (unless (eql (gethash key *times-looked-at*) today)
           (setf (gethash key *times-looked-at*) today)
           (times-run-out-p entry today)))))

(defparameter *most-fetched* 2000
  "The most events of one calendar a sync fetches; the next sync fetches the rest.")

(defun calendar-pass-for (calendar &optional account)
  "A CALENDAR-PASS for syncing CALENDAR, a plist of ACCOUNT-CALENDARS, of
ACCOUNT, that has done nothing yet."
  (let ((url (getf calendar :url)))
    (make-calendar-pass url (getf calendar :name) (calendar-directory url) (getf account :name))))

(defun sync-calendar (account calendar section &key (zone (system-time-zone)) (now (get-universal-time))
                                                    (pass (calendar-pass-for calendar account)))
  "Sync CALENDAR, a plist of ACCOUNT-CALENDARS, with SECTION, its heading in the
calendars' file read when the sync began (or NIL): send what changed here,
fetch what changed there, and write each event fetched as its entry, noting
it in PASS, a CALENDAR-PASS, which is returned. An entry the server refuses
is noted in the pass and the others go on. Should the sync fail or be
stopped part way, PASS still holds what the server agreed to until then,
the sync token as it was, so that the next sync asks again from there. Each
time zone the events hold is read once (*VTIMEZONES-READ*)."
  (let ((*vtimezones-read* (make-hash-table :test 'equal)))
    (with-steps-together
      (sync-calendar-pass account calendar section pass zone now))
    pass))

(defun sync-calendar-pass (account calendar section pass zone now)
  "Do the work of SYNC-CALENDAR, noting what was done in PASS."
  (let ((url (getf calendar :url))
        (directory (calendar-pass-directory pass)))
    (multiple-value-bind (token agreed ctag) (read-calendar-state directory)
      (setf (calendar-pass-section pass) section (calendar-pass-token-read pass) token)
      (let ((by-url (make-hash-table :test 'equal)) (by-uid (make-hash-table :test 'equal))
            (conflicts (calendar-pass-conflicts pass))
            (today (floor (zone-local-time zone now) 86400))
            ;; the server says nothing changed there since the state was kept
            (unchanged (and ctag (equal ctag (getf calendar :ctag))))
            (cut nil)
            ;; the events agreed whose tags the server named and did not give
            (untagged '())
            ;; the token and tag agreed once the pass ends: the old ones, unless it ends whole
            (token-after token) (ctag-after ctag))
        (dolist (a agreed)
          ;; one of an older caldav, which did not say: taken to be in today's zone
          (when (and (null (agreed-zone a)) (zone-tzid zone))
            (setf (agreed-zone a) (zone-tzid zone) (calendar-pass-kept pass) t))
          (setf (gethash (agreed-url a) by-url) a (gethash (agreed-uid a) by-uid) a))
        (labels ((zone-of (a)
                   ;; the zone the entry agreed as A, or NIL, was written in: its times stand on that clock
                   (or (and a (agreed-zone a) (not (equal (agreed-zone a) (zone-tzid zone)))
                            (time-zone-named (agreed-zone a)))
                       zone))
                 (keep (url etag text uid &optional hash (tzid (zone-tzid zone)))
                   ;; what the server has now for URL, as agreed, its entry in the zone named TZID
                   (let* ((was (gethash url by-url))
                          (file (if was (agreed-file was) (format nil "~a.ics" (random-name)))))
                     (replace-file (path-join directory file) text :mode #o600)
                     (let ((a (make-agreed url etag file uid hash tzid)))
                       (setf (gethash url by-url) a (gethash uid by-uid) a (calendar-pass-kept pass) t))))
                 (forget (url)
                   (let ((was (gethash url by-url)))
                     (when was
                       (remhash url by-url)
                       ;; the event may be at another address now, its UID kept for that one
                       (when (eq (gethash (agreed-uid was) by-uid) was) (remhash (agreed-uid was) by-uid))
                       (setf (calendar-pass-kept pass) t)
                       (ignore-errors (remove-file (path-join directory (agreed-file was)))))))
                 (refused (entry what status)
                   (push (format nil "~a refused ~a ~a (~a)" (getf calendar :name) what (agenda-entry-get entry :title)
                                 status)
                         (calendar-pass-failed pass)))
                 (said (entry &rest arguments)
                   ;; the events ENTRY says, or NIL, noted, when it cannot be read as any: the others go on
                   (handler-case (apply #'entry-components entry
                                        :zone (zone-of (gethash (entry-property entry *uid-property*) by-uid))
                                        :now now arguments)
                     (error (e)
                       (push (format nil "~a: ~a could not be read as an event (~a)" (getf calendar :name)
                                     (agenda-entry-get entry :title) (unread-words e))
                             (calendar-pass-failed pass))
                       nil)))
                 (read-event (url copy &optional (zone zone))
                   ;; the calendar COPY, the event at URL (its text, or read already), holds, its event's UID and
                   ;; the entry written for it on ZONE's clock; NIL when it holds no event, and when it cannot be
                   ;; read, which is noted: the others go on
                   (handler-case
                       (let ((read (if (stringp copy) (first (icalendar-read copy)) copy)))
                         (unless read (error 'icalendar-error :text "nothing in it"))
                         ;; the event, and the entry's other times it holds
                         (multiple-value-bind (members others) (entry-groups read)
                           (when members
                             (values read (or (ical-value-of (first members) "UID") "")
                                     (event-entry members read :level 2 :zone zone :now now :others others)))))
                     (error (e)
                       (push (format nil "~a: the event at ~a could not be read (~a)" (getf calendar :name) url
                                     (unread-words e))
                             (calendar-pass-failed pass))
                       nil)))
                 (note (control &rest arguments)
                   ;; words about an entry, after the calendar's name
                   (push (format nil "~a: ~?" (getf calendar :name) control arguments) (calendar-pass-failed pass)))
                 (note-times (entry uid a)
                   ;; which of the timestamps of ENTRY, agreed as A, its times written out, are its event's
                   (let ((copy (and a (entry-property entry *rule-property*) (agreed-calendar directory a))))
                     (when copy
                       (setf (gethash uid (calendar-pass-times pass))
                             (event-times (written-times (entry-text entry)) copy (zone-of a))))))
                 (renew (entry uid a)
                   ;; ENTRY, agreed as A, its times written out near their end: they are written again with those after
                   (let ((copy (agreed-calendar directory a)) (until (written-until (entry-text entry))))
                     (when (and copy (note-times entry uid a))
                       (let* ((written (nth-value 2 (read-event (agreed-url a) copy)))
                              (new-until (and written (written-until written))))
                         ;; only when it holds later ones, or the last there are
                         (when (cond ((null written) nil)
                                     (new-until (or (null until) (> new-until until)))
                                     (t (or until
                                            (> (last-day-written written) (last-day-written (entry-text entry))))))
                           (setf (agreed-zone a) (zone-tzid zone) (calendar-pass-kept pass) t)
                           (push (list uid written) (calendar-pass-renewed pass)))))))
                 (renew-due (entry uid a changed gone)
                   ;; ENTRY, agreed as A, saying what its event does: its times renewed when due today, unless its
                   ;; event is among those CHANGED or GONE there, tables by address
                   (when (and (not (gethash (agreed-url a) changed)) (not (gethash (agreed-url a) gone))
                              (times-to-renew-p entry url uid today))
                     (renew entry uid a)))
                 (send-new (entry uid)
                   ;; ENTRY, of UID or none yet, sent as a new event, when it says a time
                   (let* ((new (or uid (new-uid)))
                          (components (said entry :uid new))
                          (target (event-url url new)))
                     (when components
                       (let ((text (icalendar-write (components-calendar components nil))))
                         (multiple-value-bind (outcome etag) (put-event account target text nil)
                           (case outcome
                             (:done (keep target etag text new)
                              (unless uid (push (list entry new) (calendar-pass-new-uids pass)))
                              (incf (calendar-pass-sent pass)))
                             (:changed (refused entry "the new event" "an event is at its address already"))
                             (t (refused entry "the new event" etag)))))))))
          (settle-copies section (lambda (uid entries)
                                   (let* ((a (gethash uid by-uid)) (copy (and a (agreed-calendar directory a)))
                                          (written (and copy
                                                        (nth-value 2 (read-event (agreed-url a) copy (zone-of a))))))
                                     (copy-chosen entries (and a (agreed-hash a))
                                                  (and written (written-lines written))))))
          ;; what changed there since the last sync
          (unwind-protect
              (multiple-value-bind (changed gone new-token)
                  (if unchanged (values '() '() token) (calendar-changes account calendar token))
                ;; every event there is listed when asked without a token, or by a server that keeps none: those
                ;; agreed and not among them are gone
                (let ((listed (and (null token) (not unchanged))))
                  (if (eq new-token :none)
                      (setf changed (calendar-etags account calendar) new-token nil listed t)
                      ;; a listing that names no event while some are agreed is asked again of a listing that
                      ;; names the calendar too, which fails when it names nothing
                      (when (and listed (null changed) agreed)
                        (setf changed (calendar-etags account calendar))))
                  (when listed
                    (let ((there (address-table changed)))
                      (setf gone (loop for a in agreed
                                       unless (nth-value 1 (gethash (agreed-url a) there))
                                         collect (agreed-url a))))))
                (setf changed
                      (remove-if (lambda (c)
                                   (let ((a (gethash (car c) by-url)))
                                     (cond ((null a) nil)
                                           ((cdr c) (equal (agreed-etag a) (cdr c)))
                                           ;; one whose tag the server could not give is asked for again next time
                                           (t (setf new-token token cut t)
                                              (push (list (car c)) untagged)))))
                                 changed))
                (when untagged
                  (push (format nil "~a: ~:d event~:p not given by the server (no tag of ~:*~[them~;it~:;them~])"
                                (getf calendar :name) (length untagged))
                        (calendar-pass-failed pass)))
                ;; a sync fetches so many at most: the token stays, and the next sync fetches the rest
                (when (> (length changed) *most-fetched*)
                  (setf changed (subseq changed 0 *most-fetched*)
                        gone '()
                        new-token token
                        cut t))
                (job-check-stop)
                ;; what changed here, sent unless it changed there too
                (let ((changed-urls (address-table changed)) (gone-urls (uid-table gone #'identity))
                      ;; the UIDs of the events fetched, once they are
                      (incoming nil)
                      ;; entries with a UID this machine never agreed: sent once what is there is fetched
                      (unknown '()))
                  (dolist (entry (and section (getf section :events)))
                    (let* ((uid (entry-property entry *uid-property*))
                           (a (and uid (gethash uid by-uid))))
                      (unless (and (null a) (or (set-aside-p entry)
                                                ;; cancelled before it was ever sent: nothing to send
                                                (cancelled-entry-p entry)))
                        (job-check-stop)
                        (cond
                          ((set-aside-p entry)
                           ;; its event is on the server: the tag is no mark of a sync, but a category an older
                           ;; caldav wrote as a tag, or one given by hand
                           (when (eq entry (entry-of-uid section uid))
                             (note "~a is not synced, as it is tagged ~a, though its event is on the server (take the ~
                                    tag off to sync it)" (agenda-entry-get entry :title) (set-aside-p entry))))
                          ;; a copy of an entry, its UID copied too: one of them alone is the event's
                          ((and uid (not (eq entry (entry-of-uid section uid))))
                           (note "~a is not synced, as it has the UID of the entry ~a (take its :~a: line out to ~
                                  make it an event of its own)" (agenda-entry-get entry :title)
                                 (agenda-entry-get (entry-of-uid section uid) :title) *uid-property*))
                          ((and a (cancelled-entry-p entry))
                           ;; cancelled here: its event deleted there, unless it changed there too
                           (if (gethash (agreed-url a) changed-urls)
                               (setf (gethash uid conflicts) t)
                               (multiple-value-bind (outcome status)
                                   (delete-event account (agreed-url a) (agreed-etag a))
                                 (case outcome
                                   (:done (push uid (calendar-pass-cancelled pass))
                                    (forget (agreed-url a))
                                    (incf (calendar-pass-sent pass)))
                                   (:changed (setf (gethash uid conflicts) t
                                                   (gethash (agreed-url a) changed-urls) t))
                                   (t (refused entry "the deletion of" status))))))
                          ;; an entry with a UID the state does not know, its file shared with another machine
                          ((null a) (if uid (push entry unknown) (send-new entry nil)))
                          ;; an entry unchanged since it last agreed with its event: nothing to send
                          ((eql (agreed-hash a) (string-hash (entry-text entry)))
                           (renew-due entry uid a changed-urls gone-urls))
                          (t
                           (let* ((hash (string-hash (entry-text entry)))
                                  (was (agreed-calendar directory a))
                                  (now-components (said entry :agreed was)))
                             (when (cancelled-by-category-p entry (first (agreed-members was uid)))
                               (note "~a is tagged cancelled for a category of its event of that name, and is not ~
                                      cancelled (take the tag off; give it the keyword CANCELLED to cancel it)"
                                     (agenda-entry-get entry :title)))
                             (cond
                               ((and now-components (same-events-p now-components (and was (calendar-events was))))
                                ;; changed in what is yours alone
                                (setf (agreed-hash a) hash (calendar-pass-kept pass) t)
                                (renew-due entry uid a changed-urls gone-urls))
                               ((or (gethash (agreed-url a) changed-urls) (gethash (agreed-url a) gone-urls))
                                (setf (gethash uid conflicts) t))
                               ;; an entry saying no event at all sends nothing: the calendar's stands
                               ((null now-components))
                               (t
                                (let ((text (icalendar-write (components-calendar now-components was))))
                                  (multiple-value-bind (outcome etag)
                                      (put-event account (agreed-url a) text (agreed-etag a))
                                    (case outcome
                                      (:done (keep (agreed-url a) etag text uid hash (agreed-zone a))
                                       ;; a repeating task done moved on to its next time: written so here too
                                       (when (and (string= (symbol-name (agenda-entry-get entry :todo-type)) "DONE")
                                                  (entry-property entry *rule-property*))
                                         (let ((written (nth-value 2 (read-event (agreed-url a) text (zone-of a)))))
                                           (when written (push (list uid written) (calendar-pass-incoming pass)))))
                                       ;; sent, its times are renewed when due as those of an entry unchanged are
                                       (renew-due entry uid (gethash uid by-uid) changed-urls gone-urls)
                                       (incf (calendar-pass-sent pass)))
                                      (:changed (setf (gethash uid conflicts) t
                                                      (gethash (agreed-url a) changed-urls) t))
                                      (t (refused entry "the change of" etag)))))))))))))
                  ;; what changed there, fetched and written as entries here, in the background
                  (dolist (event (multiple-value-bind (events refused)
                                     (fetch-events account calendar
                                                   (loop for url being the hash-keys of changed-urls collect url))
                                   ;; what the server would not give is asked for again: the token stays
                                   (when refused
                                     (setf new-token token cut t)
                                     (push (format nil "~a: ~:d event~:p not given by the server (~{~a~^, ~})"
                                                   (getf calendar :name) (length refused)
                                                   (remove-duplicates
                                                    (mapcar (lambda (r) (or (cdr r) "no answer for it")) refused)
                                                    :test #'equal))
                                           (calendar-pass-failed pass)))
                                   events))
                    (job-check-stop)
                    (destructuring-bind (event-url etag text) event
                      (multiple-value-bind (read uid written) (read-event event-url text)
                        (when read
                          (let ((entry (and section (entry-of-uid section uid))))
                            ;; a conflict where both now say the same is none
                            (when (and entry (gethash uid conflicts)
                                       (same-events-p (said entry :agreed read) (calendar-events read)))
                              (remhash uid conflicts))
                            (when entry (note-times entry uid (gethash uid by-uid)))
                            (keep event-url etag text uid)
                            (push (list uid written) (calendar-pass-incoming pass))
                            (incf (calendar-pass-fetched pass)))))))
                  ;; known on no server fetched from, sent as new; else the fetched event is written into it
                  (dolist (entry (nreverse unknown))
                    (job-check-stop)
                    (let ((uid (entry-property entry *uid-property*)))
                      (unless (gethash uid by-uid) (send-new entry uid))))
                  ;; deleted there, or moved there to another address, where it was fetched from
                  (setf incoming (uid-table (calendar-pass-incoming pass) #'first))
                  (dolist (gone-url gone)
                    (let ((a (gethash gone-url by-url)))
                      (when a
                        (unless (gethash (agreed-uid a) incoming)
                          (let ((entry (and section (entry-of-uid section (agreed-uid a)))))
                            (when entry (note-times entry (agreed-uid a) a)))
                          (push (agreed-uid a) (calendar-pass-gone pass)))
                        (forget gone-url))))
                  (setf token-after new-token
                        ;; the rest of what changed there is fetched next time, whatever the ctag says
                        ctag-after (and (not cut) (getf calendar :ctag))
                        (calendar-pass-whole pass) t)))
            ;; however the pass ended, what the server took and gave until then is agreed
            (setf (calendar-pass-token pass) token-after
                  (calendar-pass-ctag pass) ctag-after
                  (calendar-pass-kept pass) (or (calendar-pass-kept pass) (not (equal token-after token))
                                                (not (equal ctag ctag-after)))
                  (calendar-pass-events pass) (loop for a being the hash-values of by-url collect a)
                  (calendar-pass-unheaded pass) (and (null section) (calendar-pass-whole pass)
                                                     (zerop (hash-table-count by-url)))
                  ;; deleted here: agreed, but no entry, nothing coming to make one and not just sent from an
                  ;; entry whose UID is still to be written in
                  (calendar-pass-missing pass)
                  (let ((incoming (uid-table (calendar-pass-incoming pass) #'first))
                        (new (uid-table (calendar-pass-new-uids pass) #'second)))
                    (count-if (lambda (a) (and section (not (entry-of-uid section (agreed-uid a)))
                                               (not (gethash (agreed-uid a) incoming))
                                               (not (gethash (agreed-uid a) new))))
                              (calendar-pass-events pass))))))))))

;;; Written into the file

(defun section-heading (pass taken)
  "The heading of the calendar PASS synced, for a file that has none yet, and
its title as a second value: the calendar's name, with its account's name after
it, \"Personal (Work)\", when TAKEN, a table of the titles of the file's top
headings, holds the name already."
  (let* ((name (heading-words (calendar-pass-name pass)))
         (title (if (and (gethash name taken) (calendar-pass-account pass))
                    (heading-words (format nil "~a (~a)" (calendar-pass-name pass) (calendar-pass-account pass)))
                    name)))
    (values (format nil "* ~a~%:PROPERTIES:~%:~a: ~a~%:END:~%" title *calendar-property*
                    (property-words (calendar-pass-url pass)))
            title)))

(defun on-new-line (text at)
  "A line break when the place AT of TEXT is not at a line's start, else nothing."
  (if (and (plusp at) (char/= (char text (1- at)) #\Newline)) (string #\Newline) ""))

(defun entry-tree-end (entry)
  "Where ENTRY ends in its file's text with the headings under it: at the next
heading of its level or above, or the text's end."
  (let ((text (agenda-entry-get entry :text)))
    (or (cl-ppcre:scan (format nil "(?m)^\\*{1,~d}[ \\t]" (agenda-entry-get entry :level)) text
                       :start (agenda-entry-get entry :end))
        (length text))))

(defun entry-task-p (entry)
  "True when ENTRY is a task's: it has a keyword and no timestamp but those of its
planning line."
  (and (agenda-entry-get entry :todo-type)
       (null (agenda-entry-get entry :stamps)) (null (agenda-entry-get entry :ranges))))

(defun changed-here-p (pass uid entry &key task (times :all))
  "True when ENTRY, the entry of unique identifier (UID) UID in the calendars'
file as it stands, says something of its event that PASS did not send: it
changed on both sides, was edited since PASS read the file, or was not there
then. TASK and TIMES are as OWN-LINES takes them."
  (or (gethash uid (calendar-pass-conflicts pass))
      (let ((read (and (calendar-pass-section pass) (entry-of-uid (calendar-pass-section pass) uid))))
        (not (and read (equal (nth-value 3 (entry-own-lines read :task task :times times))
                              (nth-value 3 (entry-own-lines entry :task task :times times))))))))

(defun entries-without-uid (section)
  "The entries of SECTION's events that have no unique identifier (UID) yet, in order."
  (and section (remove-if (lambda (e) (entry-property e *uid-property*)) (getf section :events))))

(defun new-entries-found (pass section)
  "The entries of SECTION, the calendar's heading as it stands, that PASS sent
as new events, each (ENTRY UID), each entry found once and only when it is
certain: by its text, or by its title and times together, both as they were.
An entry that was there and not sent is none of them. The unique identifiers
\(UID) of those not found, deleted or changed past knowing, are the second
value: their events stay on the server."
  (let* ((now (entries-without-uid section)) (then (entries-without-uid (calendar-pass-section pass)))
         (sent (reverse (calendar-pass-new-uids pass)))
         (others (make-hash-table :test 'equal)) (free (make-hash-table :test 'eq)) (found '()))
    (dolist (e then)
      (unless (find e sent :key #'first) (push e (gethash (entry-text e) others))))
    ;; those not sent, as they were, are none of the sent: one each
    (dolist (e now)
      (unless (pop (gethash (entry-text e) others)) (setf (gethash e free) t)))
    (labels ((table (key)
               (let ((table (make-hash-table :test 'equal)))
                 (dolist (e (reverse now) table)
                   (when (gethash e free) (push e (gethash (funcall key e) table))))))
             (look (key)
               ;; SENT without those found by KEY, the same of the entry sent and the first entry not yet taken
               (let ((table (table key)) (left '()))
                 (loop for (read uid) in sent
                       for entry = (find-if (lambda (e) (gethash e free)) (gethash (funcall key read) table))
                       do (cond (entry (remhash entry free) (push (list entry uid) found))
                                (t (push (list read uid) left))))
                 (setf sent (nreverse left)))))
      (look #'entry-text)
      (look (lambda (e) (list (agenda-entry-get e :title) (agenda-entry-get e :stamps) (agenda-entry-get e :ranges)
                              (agenda-entry-get e :deadline) (agenda-entry-get e :scheduled)))))
    (values found (mapcar #'second sent))))

(defun merged-text (text passes)
  "TEXT, the calendars' file as it stands, with what PASSES fetched written
in. Each event's entry is replaced, your own lines in it kept, or added
under its calendar. The entries of events deleted there are deleted, or kept
as REMOVED-ENTRY says when they hold lines of yours, headings under them or
something not sent (CHANGED-HERE-P), and so are copies of them with their UID.
The entries cancelled here whose events were deleted there are tagged removed;
one no longer cancelled loses its UID, to be sent as new. Of an entry whose times
were written out again only those change. Your copy of an entry that changed on
both sides, or while PASSES ran, is put after it and the headings under it,
tagged conflict. New events' UIDs go in their entries, and each calendar that
has no heading gets one, named as SECTION-HEADING names it, unless it only
lost it.
The entries' texts are made by the sync; here they are only put in place."
  (let* ((entries (file-entries text))
         (sections (calendar-sections text entries))
         (taken (let ((table (make-hash-table :test 'equal)))
                  (dolist (e entries table)
                    (when (= 1 (agenda-entry-get e :level))
                      (setf (gethash (agenda-entry-get e :title) table) t)))))
         (edits '()) (appended '()))
    (flet ((edit (start end replacement) (push (list start end replacement) edits)))
      (dolist (pass passes)
        (let ((section (section-of sections (calendar-pass-url pass)))
              (added '()))
          (settle-copies section
                         (lambda (uid entries)
                           ;; the one PASS took for the event's, as it was or under its heading
                           (let* ((then (calendar-pass-section pass)) (read (and then (entry-of-uid then uid))))
                             (or (and read
                                      (or (find (entry-text read) entries :key #'entry-text :test #'string=)
                                          (find (entry-heading-line read) entries :key #'entry-heading-line
                                                                                  :test #'string=)))
                                 (first entries)))))
          (loop for (uid written) in (reverse (calendar-pass-incoming pass))
                do (let ((entry (and section (entry-of-uid section uid))))
                     (if entry
                         (let* ((task (and (task-text-p written) t))
                                (known (gethash uid (calendar-pass-times pass) :all))
                                ;; yours stay beside times written out: elsewhere a timestamp is the event's
                                (written-out (and (listp known) (written-out-p written)))
                                (times (if written-out known :all)))
                           (multiple-value-bind (props logbook body event own)
                               (entry-own-lines entry :task task :times times)
                             (edit (agenda-entry-get entry :position) (agenda-entry-get entry :end)
                                   (with-own-lines written props logbook body own))
                             (when (and (or (changed-here-p pass uid entry :task task :times times)
                                            (and (listp known) (not written-out)
                                                 (set-difference (written-times (entry-text entry)) known
                                                                 :test #'string=)))
                                        (not (equal event (written-lines written))))
                               (let* ((copy (ensure-final-newline (without-uid (entry-text entry))))
                                      (line-end (position #\Newline copy))
                                      (at (entry-tree-end entry)))
                                 (edit at at (concatenate 'string
                                                          (heading-tagged (subseq copy 0 line-end) *conflict-tag*)
                                                          (subseq copy line-end)))))))
                         (push written added))))
          (loop for (uid written) in (calendar-pass-renewed pass)
                for entry = (and section (entry-of-uid section uid))
                ;; one deleted since stays deleted
                when (and entry (entry-property entry *rule-property*))
                  do (edit (agenda-entry-get entry :position) (agenda-entry-get entry :end)
                           (with-times-renewed (entry-text entry) written (gethash uid (calendar-pass-times pass)))))
          (dolist (uid (calendar-pass-gone pass))
            (let ((entry (and section (entry-of-uid section uid))))
              (dolist (e (and section (entries-of-uid section uid)))
                (let ((times (gethash uid (calendar-pass-times pass) :all)))
                  (multiple-value-bind (props logbook body event own)
                      (entry-own-lines e :task (entry-task-p e) :times times)
                    (declare (ignore event))
                    (edit (agenda-entry-get e :position) (agenda-entry-get e :end)
                          (if (or props logbook body own (not (eq e entry))
                                  (< (agenda-entry-get e :end) (entry-tree-end e))
                                  (changed-here-p pass uid e :task (entry-task-p e) :times times))
                              (removed-entry (entry-text e))
                              "")))))))
          ;; cancelled here and deleted there: tagged, its times left, so that the agenda shows it cancelled
          (dolist (uid (calendar-pass-cancelled pass))
            (dolist (entry (and section (entries-of-uid section uid)))
              (if (cancelled-entry-p entry)
                  (let ((line (entry-heading-line entry)))
                    (edit (agenda-entry-get entry :position) (+ (agenda-entry-get entry :position) (length line))
                          (heading-tagged line *removed-tag*)))
                  (edit (agenda-entry-get entry :position) (agenda-entry-get entry :end)
                        (without-uid (entry-text entry))))))
          (multiple-value-bind (found unclaimed) (new-entries-found pass section)
            (setf (calendar-pass-unclaimed pass) unclaimed)
            (loop for (entry uid) in found
                  do (edit (agenda-entry-get entry :position) (agenda-entry-get entry :end)
                           (with-uid (entry-text entry) uid))))
          (when (or added (and (null section) (calendar-pass-unheaded pass)))
            (let ((events (format nil "~{~a~}" (nreverse added))))
              (if section
                  (edit (getf section :end) (getf section :end) events)
                  (multiple-value-bind (heading title) (section-heading pass taken)
                    (setf (gethash title taken) t)
                    (push (concatenate 'string heading events) appended))))))))
    (text-edited text (nreverse edits) (nreverse appended))))

(defun text-edited (text edits appended)
  "TEXT with EDITS, each (START END REPLACEMENT), made in one pass in the order
of their places, what is put in at a place (START the same as END) before what
replaces the text from it, and one that begins inside the one before left out;
then the texts APPENDED. What is put in or appended begins on a line of its
own."
  (with-output-to-string (out)
    (let ((at 0) (last #\Newline))
      (labels ((put (string &optional (start 0) (end (length string)))
                 (when (< start end)
                   (write-string string out :start start :end end)
                   (setf last (char string (1- end)))))
               (put-in (string)
                 (when (and (plusp (length string)) (char/= last #\Newline)) (put (string #\Newline)))
                 (put string)))
        (loop for (start end replacement) in (stable-sort edits (lambda (a b)
                                                                  (or (< (first a) (first b))
                                                                      (and (= (first a) (first b))
                                                                           (< (second a) (second b))))))
              when (>= start at)
                do (put text at start)
                   (if (= start end) (put-in replacement) (put replacement))
                   (setf at end))
        (put text at)
        (mapc #'put-in appended)))))

;;; Subscriptions

(defparameter *subscription-minutes* 60
  "How often a sync on its own asks for each subscription at most, in minutes:
a calendar of holidays changes a few times a year. A sync asked for asks for
each.")

(defvar *subscriptions-asked* (make-hash-table :test 'equal :synchronized t)
  "When each subscription was last asked for while Tuatara runs, a universal
time, by its address.")

(defun subscription-due-p (subscription &optional (now (get-universal-time)))
  "True when a sync on its own asks for SUBSCRIPTION, a plist of
*CALDAV-SUBSCRIPTIONS*: never asked for while Tuatara runs, or not for
*SUBSCRIPTION-MINUTES*."
  (let ((asked (gethash (getf subscription :url) *subscriptions-asked*)))
    (or (null asked) (>= (- now asked) (* 60 *subscription-minutes*)))))

(defun subscription-answer (subscription)
  "What SUBSCRIPTION's server said of the copy written in its Org file, a plist:
:ETAG, its entity tag, :MODIFIED, when it last changed, as the server wrote
them, :COUNT, how many events it holds, and :WRITTEN, the day number it was
written on. NIL when nothing is kept of it at its address, or its Org file is
not there."
  (let ((text (ignore-errors (file-text (subscription-file subscription "answer") :limit 4096))))
    (when (and text (ignore-errors (path-kind (subscription-file subscription "org"))))
      (let ((answer '()))
        (dolist (line (uiop:split-string text :separator (string #\Newline)))
          (let ((tab (position #\Tab line)))
            (when tab
              (let ((key (subseq line 0 tab)) (value (subseq line (1+ tab))))
                (cond ((string= key "url") (setf (getf answer :url) value))
                      ((string= key "etag") (setf (getf answer :etag) value))
                      ((string= key "modified") (setf (getf answer :modified) value))
                      ((string= key "written") (setf (getf answer :written) (whole-number value :most-digits 9)))
                      ((string= key "count") (setf (getf answer :count) (parse-integer value :junk-allowed t))))))))
        (and (equal (getf answer :url) (field (getf subscription :url))) (getf answer :count) answer)))))

(defparameter *subscription-written-days* 30
  "How many days a subscription's file is kept as written while its server says
it did not change: then it is fetched and written again, as the times written
out of its events are those of the days around its writing.")

(defun subscription-answer-text (subscription etag modified count written)
  "The text of the answer file (SUBSCRIPTION-FILE) of SUBSCRIPTION whose server gave the
entity tag ETAG and the time of its last change MODIFIED (or NIL), holding
COUNT events, written on the day number WRITTEN."
  (with-output-to-string (out)
    (loop for (key value) on (list "url" (getf subscription :url) "etag" etag "modified" modified "count" count
                                    "written" written)
            by #'cddr
          when value do (format out "~a~c~a~%" key #\Tab (field (princ-to-string value))))))

(defun fetch-subscription (subscription &key (zone (system-time-zone)) (now (get-universal-time)))
  "Fetch SUBSCRIPTION, a calendar file at an address, and write it as its Org
file in the cache (SUBSCRIPTION-FILE); how many events it holds. Its server is
asked whether it changed since the copy written (If-None-Match,
If-Modified-Since): unchanged, nothing is fetched or written; changed, or
*SUBSCRIPTION-WRITTEN-DAYS* old, its file is written when its text differs."
  (let* ((today (floor (zone-local-time zone now) 86400))
         (answered (subscription-answer subscription))
         (kept (and answered (getf answered :written)
                    (< (- today (getf answered :written)) *subscription-written-days*)
                    answered))
         (asked (append (and (getf kept :etag) (list (cons "If-None-Match" (getf kept :etag))))
                        (and (getf kept :modified) (list (cons "If-Modified-Since" (getf kept :modified)))))))
    (multiple-value-bind (status headers text) (request '() "GET" (getf subscription :url) :headers asked)
      (cond
        ((and kept (eql status 304)) (getf kept :count))
        ((not (ok-status-p status)) (caldav-fail "~a answered ~a" (getf subscription :url) status))
        (t
         (let* ((count 0)
                ;; the calendars of one file share one bound on the steps their rules take
                (entries (with-steps-together
                           (with-output-to-string (out)
                             (dolist (c (icalendar-read text))
                               (multiple-value-bind (written n) (calendar-entries c :level 2 :zone zone :now now)
                                 (write-string written out)
                                 (incf count n))))))
                (path (subscription-file subscription "org"))
                (org (format nil
                             "#+title: ~a~%~
                              # Made by caldav from ~a: written again when it changes, so changed here only until ~
                              then.~%* ~a~%~a"
                             (heading-words (getf subscription :name)) (field (getf subscription :url))
                             (heading-words (getf subscription :name)) entries))
                (answer (subscription-answer-text subscription (cdr (assoc "etag" headers :test #'string=))
                                                  (cdr (assoc "last-modified" headers :test #'string=)) count today)))
           (unless (equal org (ignore-errors (file-text path :limit (* 4 *icalendar-largest*))))
             (replace-file path org))
           (unless (equal answer (ignore-errors (file-text (subscription-file subscription "answer") :limit 4096)))
             (replace-file (subscription-file subscription "answer") answer))
           count))))))
