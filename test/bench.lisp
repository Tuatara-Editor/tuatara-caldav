;;;; test/bench.lisp --- caldav's speed benchmarks on a large calendar, run by Tuatara's speed harness.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; Run with the package loaded and Tuatara's test system, by the speed
;;;; harness (speed-env.sh TREE REPOSITORY), which gives the SPEED-...
;;;; functions used here. No server is asked: the package's own stand-in
;;;; server of the tests (test.lisp) holds a generated calendar of 20,000
;;;; events, a third of them repeating, and the calendars' file is written
;;;; in the speed harness's work directory alone. One session, 160 x 50: the
;;;; calendar fetched in the background, keys typed meanwhile; the same sync
;;;; again with nothing changed; one event changed there; the calendars' file
;;;; moved through; the week, month and year of the agenda drawn and moved
;;;; through; the calendar drawn and moved through; the processor at rest.
;;;; Each figure is printed on a SPEED line beside its budget, with OVER when
;;;; it is past it.

(in-package #:tuatara.tests)

(load (merge-pathnames "../test.lisp" *load-truename*))

(defparameter *caldav-bench-events* 20000
  "How many events the stand-in server holds.")

(defparameter *caldav-bench-directory*
  (format nil "~a/caldav-bench/" (uiop:getenv "TUATARA_SPEED_WORK"))
  "The directory the calendars' file of the benchmark is written in.")

(defvar *caldav-bench-server* nil
  "The stand-in server holding the large calendar.")

(defvar *caldav-bench-time* 0
  "When the phase being timed began, monotonic seconds.")

(defvar *caldav-bench-server-time* 0
  "Seconds the stand-in server has spent answering since it was last reset.")

(defvar *caldav-bench-done* nil
  "When the editor's thread last put a sync's changes into the calendars' file, monotonic seconds.")

(defvar *caldav-bench-trace* '()
  "The calls the file system was asked in on the editor's thread during a timed
key, each a few of the functions that made it, the latest first.")

(defvar *caldav-bench-job* nil
  "The sync last started.")

(defvar *caldav-bench-stages* '()
  "How long the stages of a sync took on its thread, the latest first: (NAME SECONDS KIB).")

(defvar *caldav-bench-take-in* '()
  "Each time the editor's thread put a sync's changes into the calendars' file: (MS KIB).")

(defun caldav-bench-event (i)
  "The text of event number I of the large calendar: every seventh a weekly
repeat, every eleventh a yearly one, every fifth all day, the rest timed in
a zone; spread over three years."
  (let* ((day (+ (mod (* i 37) 1100) (tuatara.dates:day-number 2025 1 1)))
         (date (multiple-value-bind (y m d) (tuatara.dates:day-date day) (format nil "~4,'0d~2,'0d~2,'0d" y m d)))
         (hour (+ 8 (mod i 9))))
    (apply #'cs-event-text
           (append (list (format nil "UID:bench-~d@example.org" i) (format nil "SUMMARY:Bench event ~d" i)
                         (format nil "DESCRIPTION:Meeting ~d about the garden\\, in room ~d" i (mod i 40)))
                   (if (zerop (mod i 5))
                       (list (format nil "DTSTART;VALUE=DATE:~a" date))
                       (list (format nil "DTSTART;TZID=Europe/Stockholm:~aT~2,'0d0000" date hour)
                             (format nil "DTEND;TZID=Europe/Stockholm:~aT~2,'0d0000" date (1+ hour))))
                   (cond ((zerop (mod i 7)) (list "RRULE:FREQ=WEEKLY;COUNT=60"))
                         ((zerop (mod i 11)) (list "RRULE:FREQ=YEARLY")))))))

(defun caldav-bench-fill-server ()
  "Make the stand-in server hold the large calendar."
  (let ((server (make-cs-server)))
    (dotimes (i *caldav-bench-events*)
      (cs-server-put server (format nil "/kiwi/home/bench-~d.ics" i) (caldav-bench-event i)))
    (setf (cs-server-requests server) '())
    server))

(defun caldav-bench-settle (test &optional (seconds 900))
  "Take in the jobs that end until TEST, a function of none, is true; SECONDS at
most. True when it came true."
  (loop with until = (+ (tuatara.bench::monotonic-seconds) seconds)
        until (funcall test)
        while (< (tuatara.bench::monotonic-seconds) until)
        do (sleep 0.005) (tuatara.runtime:take-in-jobs))
  (tuatara.runtime:take-in-jobs)
  (funcall test))

(defun caldav-bench-quiet-p ()
  "True when no job runs."
  (notany #'tuatara.runtime:job-running-p tuatara.runtime:*jobs*))

(defun caldav-bench-sync-done-p ()
  "True when no sync runs."
  (not (and caldav::*sync-job* (tuatara.runtime:job-running-p caldav::*sync-job*))))

(defun caldav-bench-verdict (figure budget)
  "OVER when FIGURE is past BUDGET, else empty."
  (if (> figure budget) "  OVER" ""))

(defun caldav-bench-keys (label box ms-budget &key (p95-budget ms-budget) (kib-budget 64))
  "Print the keys timed in BOX under LABEL with their budgets: the slowest key
in MS-BUDGET, the 95th percentile in P95-BUDGET, KiB a key in KIB-BUDGET, and
no wait on the editor's thread."
  (destructuring-bind (&key count max p95 kib waits &allow-other-keys) (speed-summary (car box))
    (speed-report (format nil "caldav ~a" label) (car box))
    (format t "~&SPEED   budget: max ~d ms~a, p95 ~d ms~a, ~d KiB~a, no wait~a~@[ (only ~d keys)~]~%"
            ms-budget (caldav-bench-verdict max ms-budget) p95-budget (caldav-bench-verdict p95 p95-budget)
            kib-budget (caldav-bench-verdict kib kib-budget) (if waits "  OVER" "") (and (< count 3) count))))

(defun caldav-bench-failures (label)
  "Say what went wrong in the last sync, LABEL its words, when anything did."
  (let ((failed (and *caldav-bench-job* (caldav::caldav-job-failed *caldav-bench-job*))))
    (when failed (format t "~&SPEED caldav ~a FAILED: ~{~a~^; ~}~%" label failed))))

(defun caldav-bench-file-text ()
  "The text of the calendars' file as its buffer holds it."
  (tuatara.buffer:buffer-string (caldav::calendars-buffer)))

(defun caldav-bench-lines-changed (before after)
  "The lines of AFTER that are not lines of BEFORE, texts of the calendars' file."
  (unless (string= before after)
    (let ((had (make-hash-table :test 'equal)))
      (dolist (line (uiop:split-string before :separator '(#\Newline))) (setf (gethash line had) t))
      (remove-if (lambda (line) (gethash line had)) (uiop:split-string after :separator '(#\Newline))))))

(defun caldav-bench-stages (label)
  "Print the stages of the sync just made, LABEL its words, and what it fetched and sent."
  (let ((passes (and *caldav-bench-job* (caldav::caldav-job-passes *caldav-bench-job*))))
    (format t "~&SPEED caldav ~a: fetched ~:d, sent ~:d; on its thread: ~{~{~a ~,2f s ~:d KiB~}~^; ~}~%" label
            (loop for p in passes sum (caldav::calendar-pass-fetched p))
            (loop for p in passes sum (caldav::calendar-pass-sent p))
            (reverse *caldav-bench-stages*))
    (setf *caldav-bench-stages* '())))

(defun caldav-bench-fetched ()
  "How many events the last sync fetched."
  (loop for p in (and *caldav-bench-job* (caldav::caldav-job-passes *caldav-bench-job*))
        sum (caldav::calendar-pass-fetched p)))

(defun caldav-bench-sync (label)
  "Start a sync on its own thread, as the command does, wait for it and its
being put into the calendars' file, and print how long it took, how much of
that the stand-in server took, and what the editor's thread spent putting its
changes in (budget 16 ms)."
  (let ((before (caldav-bench-file-text)))
    (setf *caldav-bench-take-in* '()
          *caldav-bench-server-time* 0
          *caldav-bench-time* (tuatara.bench::monotonic-seconds))
    (caldav::start-sync nil)
    (caldav-bench-settle #'caldav-bench-sync-done-p)
    (let ((worst (reduce #'max *caldav-bench-take-in* :key #'first :initial-value 0))
          (total (/ (speed-ms *caldav-bench-time*) 1000)))
      (let ((changed (caldav-bench-lines-changed before (caldav-bench-file-text))))
        (format t "~&SPEED caldav ~a: ~,1f s, of which the stand-in server ~,1f s; the editor's thread put it in ~a~a; ~
                   ~:d lines of the file changed~%"
                label total *caldav-bench-server-time*
                (if *caldav-bench-take-in* (format nil "~,1f ms" worst) "not at all")
                (caldav-bench-verdict worst 16) (length changed))
        (caldav-bench-stages label))
      (caldav-bench-failures label))))

(defun caldav-bench-start ()
  "Note the time a view is asked for."
  (setf *caldav-bench-time* (tuatara.bench::monotonic-seconds)))

(defun caldav-bench-shown (label)
  "Wait for the jobs the view asked for just now, LABEL, to end and print how
long it took to be there and what it shows: its buffer and its lines."
  (caldav-bench-settle #'caldav-bench-quiet-p)
  (let ((buffer (tuatara.command:current-buffer)))
    (format t "~&SPEED caldav ~a shown in ~,1f ms: ~a, ~:d lines~%" label (speed-ms *caldav-bench-time*)
            (tuatara.buffer:buffer-name buffer) (tuatara.buffer:buffer-line-count buffer))))

(defun caldav-bench-steps ()
  "The steps of the session (RUN-KEYS), each phase printing its SPEED lines."
  (let ((sync-keys (list nil)) (file-lines (list nil)) (file-pages (list nil))
        (agenda-open (list nil)) (agenda-lines (list nil)) (agenda-pages (list nil)) (agenda-spans (list nil))
        (month-open (list nil)) (month-lines (list nil)) (year-open (list nil)) (year-lines (list nil))
        (calendar-open (list nil)) (calendar-days (list nil)) (calendar-months (list nil)))
    (flet ((work (function) (list function :tick))
           (alternate (n a b) (loop for k below n collect (if (evenp k) a b))))
      (append
       ;; the large calendar fetched in the background, keys typed meanwhile
       (work (lambda ()
               (setf *caldav-bench-take-in* '()
                     *caldav-bench-server-time* 0
                     *caldav-bench-done* nil
                     *caldav-bench-time* (tuatara.bench::monotonic-seconds))
               (caldav::start-sync nil)))
       (speed-key-steps (alternate 3000 "C-n" "C-p") sync-keys
                        :pause 0.03 :collect nil
                        :before (lambda ()
                                  (or (not (caldav-bench-sync-done-p)) (null *caldav-bench-done*))))
       (work (lambda ()
               (caldav-bench-settle #'caldav-bench-sync-done-p)
               (caldav-bench-failures "the first sync")
               (caldav-bench-stages "the first sync")
               (let ((worst (reduce #'max *caldav-bench-take-in* :key #'first :initial-value 0)))
                 (format t "~&SPEED caldav first sync: the stand-in server ~,1f s; the editor's thread put ~
                            what was fetched in ~,1f ms (~:d KiB)~a; the file holds ~:d lines~%"
                         *caldav-bench-server-time* worst
                         (reduce #'+ *caldav-bench-take-in* :key #'second)
                         (caldav-bench-verdict worst 16)
                         (tuatara.buffer:buffer-line-count (tuatara.command:current-buffer))))
               (caldav-bench-keys "keys while the calendar is fetched" sync-keys 16 :p95-budget 8)))
       ;; the same sync again, nothing changed; then one event changed there
       (work (lambda ()
               (loop for n from 1 to 30
                     do (caldav-bench-sync (format nil "sync ~d, the rest of the calendar" n))
                     until (zerop (caldav-bench-fetched)))))
       (work (lambda () (caldav-bench-sync "sync again, nothing changed")))
       (work (lambda ()
               (cs-server-put *caldav-bench-server* "/kiwi/home/bench-3.ics"
                              (cs-event-text "UID:bench-3@example.org" "SUMMARY:Changed there"
                                             "DTSTART;VALUE=DATE:20261215"))
               (caldav-bench-sync "sync, one event changed there")))
       (work (lambda () (caldav-bench-sync "sync again, nothing changed (second)")))
       ;; the calendars' file moved through
       (list "M-<" :tick)
       (speed-key-steps (alternate 200 "C-n" "C-p") file-lines)
       (speed-key-steps (alternate 40 "C-v" "M-v") file-pages)
       (work (lambda ()
               (caldav-bench-keys "file frames (C-n C-p)" file-lines 8)
               (caldav-bench-keys "file frames (C-v M-v)" file-pages 8 :kib-budget 200)))
       ;; the agenda: its week, the span moved, month and year
       (work #'caldav-bench-start)
       (speed-key-steps '("C-x a a a") agenda-open)
       (work (lambda () (caldav-bench-shown "agenda week")))
       (speed-key-steps (alternate 200 "C-n" "C-p") agenda-lines)
       (speed-key-steps (alternate 40 "C-v" "M-v") agenda-pages)
       (speed-key-steps (alternate 20 "C-f" "C-b") agenda-spans)
       (work #'caldav-bench-start)
       (speed-key-steps '("C-c M") month-open)
       (work (lambda () (caldav-bench-shown "agenda month")))
       (speed-key-steps (alternate 100 "C-n" "C-p") month-lines)
       (work #'caldav-bench-start)
       (speed-key-steps '("C-c Y") year-open)
       (work (lambda () (caldav-bench-shown "agenda year")))
       (speed-key-steps (alternate 100 "C-n" "C-p") year-lines)
       (work (lambda ()
               (caldav-bench-keys "agenda week frames (C-n C-p)" agenda-lines 8)
               (caldav-bench-keys "agenda week frames (C-v M-v)" agenda-pages 8 :kib-budget 200)
               (caldav-bench-keys "agenda week moved (C-f C-b)" agenda-spans 16)
               (caldav-bench-keys "agenda month opened" month-open 16)
               (caldav-bench-keys "agenda month frames (C-n C-p)" month-lines 8)
               (caldav-bench-keys "agenda year opened" year-open 16)
               (caldav-bench-keys "agenda year frames (C-n C-p)" year-lines 8)))
       ;; the calendar
       (work #'caldav-bench-start)
       (speed-key-steps '("M-x c a l e n d a r RET") calendar-open)
       (work (lambda () (caldav-bench-shown "calendar")))
       (speed-key-steps (alternate 100 "<right>" "<left>") calendar-days)
       (speed-key-steps (alternate 60 "M-}" "M-{") calendar-months)
       (work (lambda ()
               (caldav-bench-keys "calendar opened" calendar-open 16)
               (caldav-bench-keys "calendar frames (<right> <left>)" calendar-days 8)
               (caldav-bench-keys "calendar months (M-} M-{)" calendar-months 16)))
       ;; the processor at rest
       (work (lambda ()
               (caldav-bench-settle #'caldav-bench-quiet-p)
               (sleep 2)
               (multiple-value-bind (rows total) (speed-cpu-at-rest 10)
                 (format t "~&SPEED caldav at rest over 10 s: ~,2f % of a processor~a~%" total
                         (caldav-bench-verdict total 0))
                 (loop for (name tid percent) in rows repeat 8
                       do (format t "~&SPEED   ~a (~d) ~,2f %~%" name tid percent)))
               (format t "~&SPEED caldav file system calls on the editor's thread:~{~%SPEED   ~a~}~%"
                       *caldav-bench-trace*)))))))

(defun caldav-bench-set-up ()
  "Make the stand-in server hold the large calendar, point caldav at it and at
an empty calendars' file of its own, and time what its sync puts into the file."
  (setf *caldav-bench-server* (caldav-bench-fill-server))
  (ensure-directories-exist *caldav-bench-directory*)
  (let ((file (format nil "~aagenda-caldav.org" *caldav-bench-directory*)))
    (with-open-file (out file :direction :output :if-exists :supersede)
      (format out "#+title: Calendars~%"))
    (setf (symbol-value (find-symbol "*ORG-AGENDA-FILES*" :tuatara.defaults)) (list file))
    (setf caldav::*caldav-file* file
          caldav::*caldav-minutes* 1
          caldav::*caldav-accounts* (list '(:name "Home" :url "https://cal.example.org/" :user "kiwi" :password "p\"w"))
          caldav::*transport* (let ((answer (cs-transport *caldav-bench-server*)))
                                (lambda (&rest arguments)
                                  (let ((t0 (tuatara.bench::monotonic-seconds)))
                                    (multiple-value-prog1 (apply answer arguments)
                                      (incf *caldav-bench-server-time*
                                            (- (tuatara.bench::monotonic-seconds) t0)))))))
    (sb-int:encapsulate 'caldav::start-sync 'bench
                        (lambda (function &rest arguments)
                          (let ((job (apply function arguments)))
                            (when job (setf *caldav-bench-job* job))
                            job)))
    ;; the password the stand-in server wants, in place of one from the keyring
    (sb-int:encapsulate 'caldav::signed-in 'bench
                        (lambda (function account)
                          (declare (ignore function))
                          (list* :password (copy-seq "p\"w") account)))
    (dolist (name '(caldav::sync-work caldav::prepare-calendars-change caldav::merged-text caldav::sync-calendar
                    caldav::fetch-events caldav::calendar-changes caldav::read-calendar-state))
      (let ((name name))
        (sb-int:encapsulate name 'stage
                            (lambda (function &rest arguments)
                              (let ((t0 (tuatara.bench::monotonic-seconds)) (b0 (tuatara.bench::bytes-consed)))
                                (multiple-value-prog1 (apply function arguments)
                                  (push (list (string-downcase (symbol-name name)) (/ (speed-ms t0) 1000)
                                              (round (- (tuatara.bench::bytes-consed) b0) 1024))
                                        *caldav-bench-stages*)))))))
    (dolist (name '(caldav::put-text-by-lines caldav::save-buffer-with-care caldav::keep-calendar-state
                    caldav::sync-taken-in))
      (let ((name name))
        (sb-int:encapsulate name 'bench
                            (lambda (function &rest arguments)
                              (let ((t0 (tuatara.bench::monotonic-seconds)))
                                (multiple-value-prog1 (apply function arguments)
                                  (format t "~&SPEED caldav   ~:[in a job~;on the editor's thread~], ~(~a~): ~,1f ms~%"
                                          (eq sb-thread:*current-thread* sb-thread:*main-thread*) name
                                          (speed-ms t0))))))))
    (sb-int:encapsulate 'caldav::put-calendars-edits 'bench
                        (lambda (function &rest arguments)
                          (let ((t0 (tuatara.bench::monotonic-seconds)) (b0 (tuatara.bench::bytes-consed)))
                            (multiple-value-prog1 (apply function arguments)
                              (setf *caldav-bench-done* (tuatara.bench::monotonic-seconds))
                              (push (list (speed-ms t0) (round (- (tuatara.bench::bytes-consed) b0) 1024))
                                    *caldav-bench-take-in*)))))
    (sb-int:encapsulate 'tuatara.io::path-stamp 'trace
                        (lambda (function &rest arguments)
                          (when (eq sb-thread:*current-thread* *speed-editor-thread*)
                            (pushnew (let ((*print-length* 3) (*print-level* 2))
                                       (format nil "~{~a~^ < ~}"
                                               (loop for frame in (cdr (sb-debug:list-backtrace :count 9))
                                                     collect (car frame))))
                                     *caldav-bench-trace* :test #'string=))
                          (apply function arguments)))
    file))

(let ((*print-right-margin* 100000)
      (file (caldav-bench-set-up)))
  (run-keys (caldav-bench-steps) :file file :width 160 :height 50 :keep-history nil))
