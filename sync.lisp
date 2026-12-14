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
;;;; Nothing is deleted unasked: an event deleted on the server leaves its
;;;; entry, tagged removed; an entry deleted here is deleted on the server
;;;; only when asked (CALDAV-DELETED). When an event changed both here
;;;; and on the server, the server's stands in the entry and yours is kept
;;;; beside it, tagged conflict.

(in-package #:caldav)

(defparameter *calendar-property* "CALENDAR"
  "The property of a calendar's heading that holds the calendar's address.")

(defparameter *removed-tag* "removed"
  "The tag of an entry whose event was deleted on the server.")

(defparameter *conflict-tag* "conflict"
  "The tag of your copy of an entry whose event changed on the server too.")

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
  (let ((name (map 'string (lambda (c) (if (or (char<= #\a c #\z) (char<= #\A c #\Z) (char<= #\0 c #\9) (find c ".-"))
                                           c
                                           #\_))
                   text)))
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

(define-record (agreed (:constructor make-agreed (url etag file uid &optional hash)))
  "An event as its calendar last agreed with the server."
  (url nil :documentation "The web address of the event AGREED holds.")
  (etag nil :documentation "The entity tag of the event AGREED holds, as the server gave it.")
  (file nil :documentation "The file the copy of the event AGREED holds is kept in.")
  (uid nil :documentation "The unique identifier (UID) of the event AGREED holds.")
  (hash nil
        :documentation "The hash (STRING-HASH) of the event's entry text as it stood when AGREED was made, or NIL
when that is not known."))

(defun read-calendar-state (directory)
  "What the calendar kept in DIRECTORY last agreed with its server, three
values: its sync token (NIL for none), its events, a list of AGREED, and the
calendar's tag of its contents (ctag) then, or NIL. An event whose file is
not one of the names the state is written with (letters and digits, then
.ics) is left out, so that no file outside DIRECTORY is read, written or
removed for it."
  (let ((text (ignore-errors (file-text (path-join directory "state") :limit *icalendar-largest*)))
        (token nil) (events '()) (ctag nil))
    (when text
      (dolist (line (uiop:split-string text :separator (string #\Newline)))
        (let ((fields (uiop:split-string line :separator (string #\Tab))))
          (cond ((and (member (first fields) '("token" "ctag") :test #'string=)
                      (second fields) (plusp (length (second fields))))
                 (if (string= (first fields) "token")
                     (setf token (second fields))
                     (setf ctag (second fields))))
                ((and (string= (first fields) "event") (<= 5 (length fields) 6)
                      (cl-ppcre:scan "^[0-9A-Za-z]+\\.ics\\z" (fourth fields)))
                 (destructuring-bind (url etag file uid &optional hash) (rest fields)
                   (push (make-agreed url (and (plusp (length etag)) etag) file uid
                                      (and hash (parse-integer hash :radix 36 :junk-allowed t)))
                         events)))))))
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

(defun calendar-sections (text entries)
  "The calendars of TEXT, whose ENTRIES are given: each a plist, :URL, :ENTRY
\(its heading's), :END (where its headings end in TEXT), :EVENTS (the
entries of its events, the headings right under it) and :BY-UID (a table of
them by their unique identifier (UID))."
  (let ((tops (remove-if-not (lambda (e) (= 1 (agenda-entry-get e :level))) entries)))
    (loop for (top next) on tops
          for url = (entry-property top *calendar-property*)
          for end = (if next (agenda-entry-get next :position) (length text))
          when url
            collect (let ((events (remove-if-not (lambda (e) (and (= 2 (agenda-entry-get e :level))
                                                                  (< (agenda-entry-get top :position)
                                                                     (agenda-entry-get e :position)
                                                                     end)))
                                                 entries))
                          (by-uid (make-hash-table :test 'equal)))
                      (dolist (e events)
                        (let ((uid (entry-property e *uid-property*)))
                          (when (and uid (not (gethash uid by-uid))) (setf (gethash uid by-uid) e))))
                      (list :url url :entry top :end end :events events :by-uid by-uid)))))

(defun section-of (sections url)
  "The calendar of SECTIONS whose address is web address (URL), or NIL."
  (find url sections :key (lambda (s) (getf s :url)) :test #'string=))

(defun entry-of-uid (section uid)
  "The entry of SECTION's events whose unique identifier (UID) is UID, or NIL."
  (gethash uid (getf section :by-uid)))

;;; Your lines in an entry, kept when the server's version is written

(defparameter *event-property-scanner*
  (cl-ppcre:create-scanner (format nil "(?i)^:(~a|LOCATION|~a):" *uid-property* *rule-property*))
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

(defun own-lines (own)
  "The lines of OWN, an entry's own text, that are yours rather than its
event's, as three lists: the properties, the logbook's lines other than the
notes of times cancelled and moved, and the rest of its text."
  (let ((lines (uiop:split-string (string-right-trim '(#\Newline) own) :separator (string #\Newline)))
        (props '()) (logbook '()) (body '()) (in nil) (first t))
    (dolist (line lines)
      (let ((trimmed (string-trim '(#\Space #\Tab) line)))
        (cond (first (setf first nil))
              ((eq in :description) (when (cl-ppcre:scan "(?i)^#\\+end_example" trimmed) (setf in nil)))
              ((string-equal trimmed ":PROPERTIES:") (setf in :props))
              ((string-equal trimmed ":LOGBOOK:") (setf in :logbook))
              ((and in (string-equal trimmed ":END:")) (setf in nil))
              ((eq in :props)
               (unless (cl-ppcre:scan *event-property-scanner* trimmed)
                 (push line props)))
              ((eq in :logbook)
               (unless (cl-ppcre:scan "^- State \"(CANCELLED|MOVED)\"" trimmed) (push line logbook)))
              ((and (null body) (null props) (null logbook) (org-planning-line-p trimmed)))
              ((timestamp-line-p line))
              ((cl-ppcre:scan *description-name-scanner* trimmed)
               (setf in :name))
              ((and (eq in :name) (cl-ppcre:scan "(?i)^#\\+begin_example" trimmed)) (setf in :description))
              (t (setf in nil) (push line body)))))
    (values (nreverse props) (nreverse logbook) (nreverse body))))

(defun with-own-lines (text props logbook body)
  "TEXT, an entry as EVENT-ENTRY writes it, with your PROPS in its property
drawer, your LOGBOOK lines in its logbook, and the rest of your BODY after
its times, before its description."
  (if (and (null props) (null logbook) (null body))
      text
      (let ((lines (uiop:split-string (string-right-trim '(#\Newline) text) :separator (string #\Newline)))
            (out '()) (in nil) (logbook-done nil) (body-done nil))
        (flet ((put (line) (push line out))
               (body-here () (unless body-done (setf body-done t) (dolist (l body) (push l out)))))
          (dolist (line lines)
            (let ((trimmed (string-trim '(#\Space #\Tab) line)))
              (cond ((string-equal trimmed ":PROPERTIES:") (setf in :props) (put line))
                    ((string-equal trimmed ":LOGBOOK:") (setf in :logbook) (put line))
                    ((and (eq in :props) (string-equal trimmed ":END:"))
                     (dolist (p props) (put p)) (put line) (setf in nil)
                     (when (and logbook (not (search (format nil "~%:LOGBOOK:") text)))
                       (put ":LOGBOOK:") (dolist (l logbook) (put l)) (put ":END:") (setf logbook-done t)))
                    ((and (eq in :logbook) (string-equal trimmed ":END:"))
                     (unless logbook-done (dolist (l logbook) (put l)) (setf logbook-done t))
                     (put line) (setf in nil))
                    ((cl-ppcre:scan *description-name-scanner* trimmed)
                     (body-here) (put line))
                    (t (put line)))))
          (body-here))
        (format nil "~{~a~%~}" (nreverse out)))))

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
  (cl-ppcre:regex-replace-all "(?mi)^[ \\t]*:PROPERTIES:[ \\t]*\\n[ \\t]*:END:[ \\t]*\\n"
                          (cl-ppcre:regex-replace-all *uid-line-scanner* text "")
                          ""))

(defun with-uid (text uid)
  "TEXT, an entry, with the unique identifier (UID) UID as its UID property, in
its first property drawer, made after its heading and planning when it has
none."
  (multiple-value-bind (start end) (cl-ppcre:scan "(?mi)^[ \\t]*:PROPERTIES:[ \\t]*$" text)
    (declare (ignore start))
    (if end
        (format nil "~a~%:~a: ~a~a" (subseq text 0 end) *uid-property* (field uid) (subseq text end))
        (let* ((first-end (or (position #\Newline text) (length text)))
               (after (min (length text) (1+ first-end)))
               (planning-end (if (org-planning-line-p text
                                                      :start after
                                                      :end (or (position #\Newline text :start after) (length text)))
                                 (min (length text) (1+ (or (position #\Newline text :start after) (1- (length text)))))
                                 after)))
          (format nil "~a~@[~%~*~]:PROPERTIES:~%:~a: ~a~%:END:~%~a"
                  (subseq text 0 planning-end) (and (= planning-end (length text)) (not (ends-with-newline-p text)))
                  *uid-property* (field uid) (subseq text planning-end))))))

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
            :documentation "The events CALENDAR-PASS writes into the calendar's entries, each (UID TEXT CONFLICT),
TEXT the entry as EVENT-ENTRY writes it and CONFLICT your copy of the entry when it changed here too.")
  (gone nil :documentation "The unique identifiers (UID) of the events deleted on the server.")
  (cancelled nil
             :documentation "The unique identifiers (UID) of the entries cancelled here whose events were deleted
there.")
  (new-uids nil
            :documentation "The entries CALENDAR-PASS sent as new events, the last first, each (HEADING HASH UID):
the entry's first line, the hash (STRING-HASH) of its text and the UID it was sent with.")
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
  (or (calendar-pass-incoming pass) (calendar-pass-gone pass) (calendar-pass-cancelled pass)
      (calendar-pass-new-uids pass)))

(defun keep-calendar-state (pass)
  "Keep what the calendar PASS synced now agrees with its server, when that
changed."
  (when (calendar-pass-kept pass)
    (write-calendar-state (calendar-pass-directory pass) (calendar-pass-token pass) (calendar-pass-events pass)
                          (calendar-pass-ctag pass))))

(defun cancelled-entry-p (entry)
  "True when ENTRY was cancelled here: its keyword one of *ORG-CANCEL-KEYWORDS*."
  (let ((keyword (agenda-entry-get entry :todo)))
    (and keyword (member keyword *org-cancel-keywords* :test #'string=) t)))

(defun entry-text (entry)
  "ENTRY's own text."
  (subseq (agenda-entry-get entry :text) (agenda-entry-get entry :position) (agenda-entry-get entry :end)))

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
      (let ((by-url (make-hash-table :test 'equal)) (by-uid (make-hash-table :test 'equal))
            ;; the server says nothing changed there since the state was kept
            (unchanged (and ctag (equal ctag (getf calendar :ctag))))
            (cut nil)
            ;; the token and tag agreed once the pass ends: the old ones, unless it ends whole
            (token-after token) (ctag-after ctag))
        (dolist (a agreed) (setf (gethash (agreed-url a) by-url) a (gethash (agreed-uid a) by-uid) a))
        (labels ((keep (url etag text uid &optional hash)
                   ;; what the server has now for URL, as agreed
                   (let* ((was (gethash url by-url))
                          (file (if was (agreed-file was) (format nil "~a.ics" (random-name)))))
                     (replace-file (path-join directory file) text :mode #o600)
                     (let ((a (make-agreed url etag file uid hash)))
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
                   (handler-case (apply #'entry-components entry :zone zone :now now arguments)
                     (error (e)
                       (push (format nil "~a: ~a could not be read as an event (~a)" (getf calendar :name)
                                     (agenda-entry-get entry :title)
                                     (if (typep e 'entry-error) (entry-error-text e) (string-downcase (type-of e))))
                             (calendar-pass-failed pass))
                       nil)))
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
                              (unless uid
                                (push (list (entry-heading-line entry) (string-hash (entry-text entry)) new)
                                      (calendar-pass-new-uids pass)))
                              (incf (calendar-pass-sent pass)))
                             (:changed (refused entry "the new event" "an event is at its address already"))
                             (t (refused entry "the new event" etag)))))))))
          ;; what changed there since the last sync
          (unwind-protect
              (multiple-value-bind (changed gone new-token)
                  (if unchanged (values '() '() token) (calendar-changes account calendar token))
                (when (eq new-token :none)
                  (let ((now-there (address-table (calendar-etags account calendar))))
                    (setf changed (loop for url being the hash-keys of now-there using (hash-value etag)
                                        collect (cons url etag))
                          gone
                          (loop for a in agreed
                                unless (gethash (agreed-url a) now-there)
                                  collect (agreed-url a))
                          new-token nil)))
                ;; asked without a token, the answer lists every event there: those agreed and not in it are gone
                (when (and (null token) (null gone) (not unchanged))
                  (let ((there (address-table changed)))
                    (setf gone
                          (loop for a in agreed
                                unless (gethash (agreed-url a) there)
                                  collect (agreed-url a)))))
                (setf changed
                      (remove-if (lambda (c)
                                   (let ((a (gethash (car c) by-url))) (and a (equal (agreed-etag a) (cdr c)))))
                                 changed))
                ;; a sync fetches so many at most: the token stays, and the next sync fetches the rest
                (when (> (length changed) *most-fetched*)
                  (setf changed (subseq changed 0 *most-fetched*)
                        gone '()
                        new-token token
                        cut t))
                (job-check-stop)
                ;; what changed here, sent unless it changed there too
                (let ((changed-urls (address-table changed))
                      (conflicts (make-hash-table :test 'equal))
                      ;; the UIDs of the events fetched, once they are
                      (incoming nil)
                      ;; entries with a UID this machine never agreed: sent once what is there is fetched
                      (unknown '()))
                  (dolist (entry (and section (getf section :events)))
                    (let* ((uid (entry-property entry *uid-property*))
                           (local-tags (agenda-entry-get entry :local-tags))
                           (a (and uid (gethash uid by-uid))))
                      (unless (or (member *removed-tag* local-tags :test #'string=)
                                  (member *conflict-tag* local-tags :test #'string=)
                                  ;; cancelled before it was ever sent: nothing to send
                                  (and (null a) (cancelled-entry-p entry)))
                        (job-check-stop)
                        (cond
                          ((and a (cancelled-entry-p entry))
                           ;; cancelled here: its event deleted there, unless it changed there too
                           (if (gethash (agreed-url a) changed-urls)
                               (setf (gethash uid conflicts) (entry-text entry))
                               (multiple-value-bind (outcome status)
                                   (delete-event account (agreed-url a) (agreed-etag a))
                                 (case outcome
                                   (:done (push uid (calendar-pass-cancelled pass))
                                    (forget (agreed-url a))
                                    (incf (calendar-pass-sent pass)))
                                   (:changed (setf (gethash uid conflicts) (entry-text entry))
                                    (setf (gethash (agreed-url a) changed-urls) t))
                                   (t (refused entry "the deletion of" status))))))
                          ;; an entry with a UID the state does not know, its file shared with another machine
                          ((null a) (if uid (push entry unknown) (send-new entry nil)))
                          ;; an entry unchanged since it last agreed with its event: nothing to send
                          ((eql (agreed-hash a) (string-hash (entry-text entry))))
                          (t
                           (let* ((hash (string-hash (entry-text entry)))
                                  (was (agreed-calendar directory a))
                                  (now-components (said entry :agreed was)))
                             (cond
                               ;; an entry saying no event at all sends nothing: the calendar's stands
                               ((null now-components))
                               ((same-events-p now-components (and was (calendar-events was)))
                                (setf (agreed-hash a) hash (calendar-pass-kept pass) t))
                               ((gethash (agreed-url a) changed-urls)
                                (setf (gethash uid conflicts) (entry-text entry)))
                               (t
                                (let ((text (icalendar-write (components-calendar now-components was))))
                                  (multiple-value-bind (outcome etag)
                                      (put-event account (agreed-url a) text (agreed-etag a))
                                    (case outcome
                                      (:done (keep (agreed-url a) etag text uid hash)
                                       (incf (calendar-pass-sent pass)))
                                      (:changed (setf (gethash uid conflicts) (entry-text entry))
                                       (setf (gethash (agreed-url a) changed-urls) t))
                                      (t (refused entry "the change of" etag)))))))))))))
                  ;; what changed there, fetched and written as entries here, in the background
                  (dolist (event (fetch-events account calendar
                                               (loop for url being the hash-keys of changed-urls collect url)))
                    (job-check-stop)
                    (destructuring-bind (event-url etag text) event
                      (let ((read (ignore-errors (first (icalendar-read text)))))
                        ;; the event, and the entry's other times it holds
                        (multiple-value-bind (members others) (and read (entry-groups read))
                          (when members
                            (let* ((uid (or (ical-value-of (first members) "UID") ""))
                                   (mine (gethash uid conflicts))
                                   (entry (and section (entry-of-uid section uid))))
                              ;; a conflict where both now say the same is none
                              (when (and mine entry
                                         (same-events-p (said entry :agreed read) (calendar-events read)))
                                (setf mine nil))
                              (keep event-url etag text uid)
                              (push (list uid
                                          (event-entry members read :level 2 :zone zone :now now :others others)
                                          mine)
                                    (calendar-pass-incoming pass))
                              (incf (calendar-pass-fetched pass))))))))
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
                  ;; deleted here: agreed, but no entry, nothing coming to make one and not just sent from an
                  ;; entry whose UID is still to be written in
                  (calendar-pass-missing pass)
                  (let ((incoming (uid-table (calendar-pass-incoming pass) #'first))
                        (new (uid-table (calendar-pass-new-uids pass) #'third)))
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

(defun merged-text (text passes)
  "TEXT, the calendars' file as it stands, with what PASSES fetched written
in. Each event's entry is replaced, your own lines in it kept, or added
under its calendar. The entries of events deleted there are deleted, or kept
with lines of yours in them as REMOVED-ENTRY says. The entries cancelled here
whose events were deleted there are tagged removed. Your copy of an entry that
changed on both sides is put beside it, tagged conflict. New events' UIDs go
in their entries, and each calendar that has no heading gets one, named as
SECTION-HEADING names it.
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
          (dolist (in (reverse (calendar-pass-incoming pass)))
            (destructuring-bind (uid written mine) in
              (let ((entry (and section (entry-of-uid section uid))))
                (if entry
                    (multiple-value-bind (props logbook body) (own-lines (entry-text entry))
                      (edit (agenda-entry-get entry :position) (agenda-entry-get entry :end)
                            (concatenate 'string (with-own-lines written props logbook body)
                                         (if mine
                                             (let* ((copy (without-uid mine))
                                                    (line-end (or (position #\Newline copy) (length copy))))
                                               (format nil
                                                       "~a~a~:[~%~;~]"
                                                       (heading-tagged (subseq copy 0 line-end) *conflict-tag*)
                                                       (subseq copy line-end) (ends-with-newline-p copy)))
                                             ""))))
                    (push written added)))))
          (dolist (uid (calendar-pass-gone pass))
            (let ((entry (and section (entry-of-uid section uid))))
              (when entry
                (multiple-value-bind (props logbook body) (own-lines (entry-text entry))
                  (edit (agenda-entry-get entry :position) (agenda-entry-get entry :end)
                        (if (or props logbook body) (removed-entry (entry-text entry)) ""))))))
          ;; cancelled here and deleted there: tagged, its times left, so that the agenda shows it cancelled
          (dolist (uid (calendar-pass-cancelled pass))
            (let ((entry (and section (entry-of-uid section uid))))
              (when entry
                (let ((line (entry-heading-line entry)))
                  (edit (agenda-entry-get entry :position) (+ (agenda-entry-get entry :position) (length line))
                        (heading-tagged line *removed-tag*))))))
          ;; each new entry found once: by its first line and its text, else the first of that line not yet found
          (let ((without-uid (make-hash-table :test 'equal)))
            (when (and section (calendar-pass-new-uids pass))
              (dolist (e (reverse (getf section :events)))
                (unless (entry-property e *uid-property*)
                  (push e (gethash (entry-heading-line e) without-uid)))))
            (dolist (new (reverse (calendar-pass-new-uids pass)))
              (destructuring-bind (heading hash uid) new
                (let* ((candidates (gethash heading without-uid))
                       (entry (or (find hash candidates :key (lambda (e) (string-hash (entry-text e))))
                                  (first candidates))))
                  (when entry
                    (setf (gethash heading without-uid) (remove entry candidates :count 1))
                    (edit (agenda-entry-get entry :position) (agenda-entry-get entry :end)
                          (with-uid (entry-text entry) uid)))))))
          (when added
            (let ((events (format nil "~{~a~}" (nreverse added))))
              (if section
                  (edit (getf section :end)
                        (getf section :end)
                        (concatenate 'string (on-new-line text (getf section :end)) events))
                  (multiple-value-bind (heading title) (section-heading pass taken)
                    (setf (gethash title taken) t)
                    (push (concatenate 'string heading events) appended))))))))
    ;; one pass over the text, the edits in their order, one that begins inside the one before left out
    (with-output-to-string (out)
      (let ((at 0))
        (dolist (e (stable-sort (nreverse edits) #'< :key #'first))
          (destructuring-bind (start end replacement) e
            (when (>= start at)
              (write-string text out :start at :end start)
              (write-string replacement out)
              (setf at end))))
        (write-string text out :start at)
        (when appended
          (write-string (on-new-line text (length text)) out)
          (dolist (a (nreverse appended)) (write-string a out)))))))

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
them, and :COUNT, how many events it holds. NIL when nothing is kept of it
at its address, or its Org file is not there."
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
                      ((string= key "count") (setf (getf answer :count) (parse-integer value :junk-allowed t))))))))
        (and (equal (getf answer :url) (field (getf subscription :url))) (getf answer :count) answer)))))

(defun subscription-answer-text (subscription etag modified count)
  "The text of the answer file (SUBSCRIPTION-FILE) of SUBSCRIPTION whose server gave the
entity tag ETAG and the time of its last change MODIFIED (or NIL), holding
COUNT events."
  (with-output-to-string (out)
    (loop for (key value) on (list "url" (getf subscription :url) "etag" etag "modified" modified "count" count)
            by #'cddr
          when value do (format out "~a~c~a~%" key #\Tab (field (princ-to-string value))))))

(defun fetch-subscription (subscription &key (zone (system-time-zone)) (now (get-universal-time)))
  "Fetch SUBSCRIPTION, a calendar file at an address, and write it as its Org
file in the cache (SUBSCRIPTION-FILE); how many events it holds. Its server is
asked whether it changed since the copy written (If-None-Match,
If-Modified-Since): unchanged, nothing is fetched or written; changed, its
file is written only when its text differs."
  (let* ((kept (subscription-answer subscription))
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
                                                  (cdr (assoc "last-modified" headers :test #'string=)) count)))
           (unless (equal org (ignore-errors (file-text path :limit (* 4 *icalendar-largest*))))
             (replace-file path org))
           (unless (equal answer (ignore-errors (file-text (subscription-file subscription "answer") :limit 4096)))
             (replace-file (subscription-file subscription "answer") answer))
           count))))))
