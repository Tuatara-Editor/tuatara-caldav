;;;; server.lisp --- Calendars on a CalDAV server: found, their changes fetched, events sent and deleted.
;;;; Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
;;;;
;;;; RFC 4791 (CalDAV), RFC 6578 (changes since a sync token), RFC 6764 (the
;;;; calendars found from the server's address). Every request goes through
;;;; curl, the password given on its standard input, never on its command
;;;; line; https, or http to this machine alone (etesync-dav). Redirects are
;;;; followed here, each address checked again. What a server answers is
;;;; untrusted: its size and the time it takes are bounded, and its XML read
;;;; as data.

(in-package #:caldav)

(defparameter *request-seconds* 60
  "The most seconds one request to a server may take.")

(defparameter *largest-answer* (* 32 1024 1024)
  "The most octets a server's answer to one request may hold.")

(defparameter *most-redirects* 5
  "The most redirects one request follows.")

(defparameter *multiget-size* 100
  "How many events one request fetches at most.")

(define-condition caldav-error (error)
  ((text :initarg :text :reader caldav-error-text))
  (:report (lambda (condition stream) (write-string (caldav-error-text condition) stream)))
  (:documentation "A server not reached, refusing, or answering what is no Calendaring Extensions to
WebDAV (CalDAV): what went wrong, in words."))

(setf (documentation 'caldav-error-text 'function) "What went wrong with a server, in words.")

(defun caldav-fail (control &rest arguments)
  "Signal a CALDAV-ERROR saying CONTROL with ARGUMENTS, as FORMAT says them."
  (error 'caldav-error :text (apply #'format nil control arguments)))

;;; Addresses

(defun url-parts (url)
  "The scheme (http or https, in small letters), the host with its port, and
the rest (its path, at least /), as three values; NIL when it is no web address,
and when it names a user before its host (https://name@host/), whose host one
program could read one way and another another."
  (multiple-value-bind (match groups)
      (cl-ppcre:scan-to-strings "^(?i)(https?)://([^/?#@\\s]+)((?:[/?#][^\\s]*)?)$" url)
    (and match (values (string-downcase (aref groups 0)) (aref groups 1)
                       (if (plusp (length (aref groups 2))) (aref groups 2) "/")))))

(defun ipv4-number (text)
  "TEXT, an Internet Protocol version 4 (IPv4) address as the system reads
one, as a number: one to four parts apart by dots, each decimal, octal after
a 0 or hexadecimal after 0x, the last filling the octets left
\(127.1 is 127.0.0.1). NIL when it is none."
  (let ((parts (uiop:split-string text :separator ".")))
    (when (<= 1 (length parts) 4)
      (let ((numbers (loop for part in parts
                           for n = (cond ((zerop (length part)) nil)
                                         ((and (> (length part) 2) (string-equal "0x" part :end2 2))
                                          (whole-number part :start 2 :radix 16 :most-digits 8))
                                         ((and (> (length part) 1) (char= (char part 0) #\0))
                                          (whole-number part :start 1 :radix 8 :most-digits 11))
                                         ((every #'digit-char-p part) (whole-number part :most-digits 10)))
                           unless (and n (>= n 0)) return nil
                           collect n)))
        (when (and numbers
                   (every (lambda (n) (< n 256)) (butlast numbers))
                   (< (car (last numbers)) (expt 256 (- 5 (length numbers)))))
          (+ (loop for n in (butlast numbers) for shift downfrom 24 by 8 sum (ash n shift))
             (car (last numbers))))))))

(defun ipv6-groups (text)
  "TEXT, an Internet Protocol version 6 (IPv6) address without its brackets,
as a list of its eight groups, numbers; :: and an IPv4 address at its end
read as the address says. NIL when it is none."
  (let* ((text (subseq text 0 (position #\% text)))
         (gap (search "::" text))
         (ends (if gap (list (subseq text 0 gap) (subseq text (+ gap 2))) (list text))))
    (flet ((groups (part)
             ;; the groups of PART, a run of them apart by colons, or :BAD
             (if (zerop (length part))
                 '()
                 (loop for (word . more) on (uiop:split-string part :separator ":")
                       for v4 = (and (null more) (find #\. word) (ipv4-number word))
                       if v4 append (list (ash v4 -16) (logand v4 #xffff))
                       else if (and (<= 1 (length word) 4) (every (lambda (c) (digit-char-p c 16)) word))
                              collect (parse-integer word :radix 16)
                       else do (return :bad)))))
      (let ((parts (mapcar #'groups ends)))
        (unless (or (member :bad parts) (search "::" text :start2 (if gap (+ gap 2) 0)))
          (let ((count (reduce #'+ parts :key #'length)))
            (cond ((and gap (< count 8))
                   (append (first parts) (make-list (- 8 count) :initial-element 0) (second parts)))
                  ((and (not gap) (= count 8)) (first parts)))))))))

(defun own-machine-p (host)
  "True when HOST, a host and maybe its port, names this machine, however it
is spelled: localhost and names ending in .localhost, with or without a last
dot; any address 127.x.x.x or 0.x.x.x, in any form the system reads; and the
addresses ::1 and :: and those of IPv4 within IPv6 (::ffff:127.0.0.1)."
  (let ((name (string-downcase (cl-ppcre:regex-replace-all "(?<=[^:\\]]):\\d+$|(?<=\\]):\\d+$" host ""))))
    (if (and (> (length name) 1) (char= (char name 0) #\[) (char= (char name (1- (length name))) #\]))
        (let ((groups (ipv6-groups (subseq name 1 (1- (length name))))))
          (and groups
               (every #'zerop (subseq groups 0 5))
               (or (and (zerop (sixth groups)) (zerop (seventh groups)) (<= (eighth groups) 1))
                   (and (= (sixth groups) #xffff) (member (ash (seventh groups) -8) '(0 127))))
               t))
        (let* ((name (string-right-trim "." name))
               (number (ipv4-number name)))
          (or (string= name "localhost")
              (uiop:string-suffix-p name ".localhost")
              (and number (member (ash number -24) '(0 127)) t))))))

(defun url-allowed-p (url)
  "True when the web address (URL) may be reached: https, or http to this
machine alone."
  (multiple-value-bind (scheme host) (url-parts url)
    (and scheme (or (string= scheme "https") (own-machine-p host)))))

(defun redirect-allowed-p (from to)
  "True when an answer from the web address FROM may send a request on to TO,
by a redirect or by an address it names: by the same scheme, and to this
machine only from this machine, so that a server elsewhere cannot have a
request sent to a service here."
  (multiple-value-bind (scheme host) (url-parts from)
    (multiple-value-bind (to-scheme to-host) (url-parts to)
      (and scheme to-scheme (string= scheme to-scheme)
           (eq (not (own-machine-p host)) (not (own-machine-p to-host)))))))

(defun url-joined (base href)
  "The hypertext reference (HREF), an address a server gave in answer to BASE,
made whole: as it is when it has a scheme, on BASE's host when it begins with /,
else beside BASE's path."
  (cond ((cl-ppcre:scan "^[A-Za-z][A-Za-z0-9+.-]*:" href) href)
        (t (multiple-value-bind (scheme host path) (url-parts base)
             (if (uiop:string-prefix-p "/" href)
                 (format nil "~a://~a~a" scheme host href)
                 (format nil
                         "~a://~a~a~a"
                         scheme
                         host
                         (subseq path 0 (1+ (or (position #\/ path :from-end t) -1)))
                         href))))))

(defun url-path (url)
  "The path of the web address (URL), as a server names its resources."
  (nth-value 2 (url-parts url)))

;;; Requests

(defvar *transport* 'curl-request
  "The function a request to a server is made with: of a method, an address
and :HEADERS, :BODY, :USER and :PASSWORD, giving the answer's status, its
headers (an alist, names in small letters) and its body, three values.")

(defun curl-user-line (user password)
  "The line of curl's configuration giving USER and PASSWORD, user =
\"USER:PASSWORD\" with a backslash before each \\ and \" in them, made in one
string and no other, for it to be wiped once curl has read it."
  (let* ((text (concatenate 'string user ":" (or password "")))
         (line (make-string (+ (length "user = \"\"") 1 (length text) (count-if (lambda (c) (find c "\\\"")) text))))
         (at 0))
    (flet ((put (c) (setf (char line at) c) (incf at)))
      (map nil #'put "user = \"")
      (loop for c across text
            do (when (find c "\\\"") (put #\\))
               (put c))
      (put #\") (put #\Newline))
    (fill text #\Nul)
    line))

(defun curl-headers (text)
  "The headers of the last answer in TEXT, curl's record of them: an alist,
names in small letters."
  (let* ((plain (string-right-trim '(#\Newline) (remove #\Return text)))
         (gap (search (format nil "~%~%") plain :from-end t))
         (last (if gap (subseq plain (+ gap 2)) plain)))
    (loop for line in (rest (uiop:split-string last :separator (string #\Newline)))
          for colon = (position #\: line)
          when colon collect (cons (string-downcase (string-trim " " (subseq line 0 colon)))
                                   (string-trim '(#\Space #\Tab #\Return) (subseq line (1+ colon)))))))

(defun curl-request (method url &key headers body user password)
  "Make the request METHOD to web address (URL) with curl, HEADERS (an alist)
and BODY (text, or NIL) with it, signed in as USER with PASSWORD, given on
curl's standard input: three values, the answer's status, its headers and its
body. An answer of more than *LARGEST-ANSWER* octets stops curl, whether or
not the server says its length first. A request to this machine goes to it
straight, never through a proxy."
  (let ((curl (find-program "curl")))
    (unless curl (caldav-fail "curl is not installed: syncing calendars needs it"))
    ;; a line break would end curl's line of the name and password and begin another
    (when (flet ((line-break-p (c) (member c '(#\Newline #\Return #\Nul))))
            ;; each looked at where it is: a copy of the password would be one more to wipe
            (or (find-if #'line-break-p (or user "")) (find-if #'line-break-p (or password ""))))
      (caldav-fail "The name or password for ~a holds a line break: not sent" url))
    (let ((directory (new-private-directory (private-cache-directory "caldav/requests/") :hold nil))
          (input (if user (curl-user-line user password) "")))
      (unwind-protect
           (let ((body-file (path-join directory "body"))
                 (head-file (path-join directory "head")))
             (when body (replace-file body-file body :mode #o600))
             (multiple-value-bind (said ok)
                 (program-output (append (list curl "--disable" "--silent" "--show-error" "--globoff"
                                               "--proto" "=https,http" "--max-time" (princ-to-string *request-seconds*)
                                               "--max-filesize" (princ-to-string *largest-answer*)
                                               "--request" method "--dump-header" head-file
                                               "--write-out" (format nil "~%%{http_code}~%%{errormsg}")
                                               "--config" "-")
                                         ;; a proxy the environment names may be on another machine
                                         (and (own-machine-p (nth-value 1 (url-parts url))) (list "--noproxy" "*"))
                                         (loop for (name . value) in headers
                                               append (list "--header" (format nil "~a: ~a" name (one-line value))))
                                         (and body (list "--data-binary" (concatenate 'string "@" body-file)))
                                         (list "--" url))
                                 :input input
                                 :seconds (+ 10 *request-seconds*)
                                 :most (+ *largest-answer* 4096))
               (multiple-value-bind (answer status why) (curl-written said)
                 (unless (and ok status (plusp status))
                   (caldav-fail "~a not reached: ~a" url
                                (cond ((plusp (length why)) why)
                                      (said "no answer")
                                      (t (format nil "curl gave no answer of at most ~:d octets in ~d seconds"
                                                 *largest-answer* (+ 10 *request-seconds*))))))
                 (values status
                         (curl-headers (or (ignore-errors (file-text head-file :limit *largest-answer*)) ""))
                         answer))))
        (fill input #\Nul)
        (ignore-errors (delete-tree directory))))))

(defun curl-written (said)
  "What curl wrote out, SAID: the answer's body, then its status and why it
failed on lines of their own after it. Three values: the body, the status (a
number, or NIL) and why."
  (let* ((said (or said ""))
         (last (or (position #\Newline said :from-end t) 0))
         (before (or (position #\Newline said :from-end t :end last) 0)))
    (values (subseq said 0 before)
            (ignore-errors (parse-integer (string-trim " " (subseq said (min (length said) (1+ before)) last))))
            (one-line (subseq said (min (length said) (1+ last)))))))

(defun host-and-port (url)
  "The host of the web address (URL) and its port, two values: the port a
number, the scheme's own (443 for https, 80 for http) when URL names none, or
as written when it is no number. NIL when URL is no web address."
  (multiple-value-bind (scheme host) (url-parts url)
    (when scheme
      (let ((colon (position #\: host :from-end t)))
        (if (and colon (not (find #\] host :start colon)))
            (let ((port (subseq host (1+ colon))))
              (values (subseq host 0 colon)
                      (cond ((zerop (length port)) (if (string= scheme "https") 443 80))
                            ((whole-number port :digits-only t :most-digits 5))
                            (t port))))
            (values host (if (string= scheme "https") 443 80)))))))

(defun on-account-server-p (account url)
  "True when the web address (URL) is on the server of ACCOUNT's address: the
same host, in any case, and the same port, said or the scheme's own."
  (multiple-value-bind (host port) (host-and-port url)
    (multiple-value-bind (account-host account-port) (host-and-port (getf account :url))
      (and host account-host (equalp host account-host) (equalp port account-port)))))

(defun request (account method url &key headers body (redirects *most-redirects*))
  "Make the request METHOD to web address (URL) for ACCOUNT, as *TRANSPORT*
does, following redirects to addresses that may be reached by the same scheme,
to this machine only from it (REDIRECT-ALLOWED-P), and with ACCOUNT's password
only to its own server: three values, the answer's status, its headers and its
body, and the address answering as a fourth. URL is held to the rule of a
redirect from ACCOUNT's own address, since it may be one its server named."
  (unless (url-allowed-p url)
    (caldav-fail (if (url-parts url)
                     "~a is not https, nor on this machine: not reached"
                     "~a is no address of the form https://host/path: not reached")
                 url))
  (let ((home (getf account :url)))
    (when (and home (not (redirect-allowed-p home url)))
      (caldav-fail "~a is not where the server of ~a may send a request: not reached" url (getf account :name))))
  ;; an account's password goes to its own server alone, whatever an answer names
  (when (and (getf account :user) (getf account :url) (not (on-account-server-p account url)))
    (caldav-fail "~a is not on the server of ~a: not reached with its password" url (getf account :name)))
  (multiple-value-bind (status answer-headers answer)
      (funcall *transport* method url :headers headers :body body
                                      :user (getf account :user) :password (getf account :password))
    (let ((location (cdr (assoc "location" answer-headers :test #'string=))))
      (if (and (member status '(301 302 303 307 308)) location)
          (let ((target (url-joined url location)))
            (cond ((not (plusp redirects)) (caldav-fail "~a redirects too many times" url))
                  ((not (redirect-allowed-p url target)) (caldav-fail "~a sends the request on to ~a: not followed"
                                                                      url target))
                  (t (request account (if (= status 303) "GET" method) target
                              :headers headers :body (and (/= status 303) body) :redirects (1- redirects)))))
          (values status answer-headers answer url)))))

(defun ok-status-p (status)
  "True when STATUS says a request went well."
  (and status (<= 200 status 299)))

;;; Answers

(defun element-text (element)
  "The text of the Extensible Markup Language (XML) ELEMENT and all under it,
blanks about it left out."
  (string-trim '(#\Space #\Newline #\Tab #\Return) (xml-all-text element)))

(defun multistatus-responses (text)
  "The responses of TEXT, a server's multistatus answer, each a plist: :HREF,
:STATUS (the response's own, a number, or NIL), and :PROPS, an alist of each
property found (its local name) and its element, those of a propstat whose
status is not 2xx left out, and :FAILED, the status of the first propstat left
out, or NIL; a response naming no address is left out too. The answer's root
element is a second value. An answer cut short is a CALDAV-ERROR, as what it
does not name is not known to be gone."
  (let* ((tree (ignore-errors (xml-parse text)))
         (root (and tree (xml-root tree))))
    (unless (and root (equal (xml-local-name root) "multistatus"))
      (caldav-fail "the server's answer is no CalDAV multistatus"))
    (unless (cl-ppcre:scan "</(?:[^\\s<>/:]+:)?multistatus\\s*>|<(?:[^\\s<>/:]+:)?multistatus(?:\\s[^<>]*)?/>" text)
      (caldav-fail "the server's answer was cut short"))
    (values
     (loop for response in (xml-local-children root "response")
           for href = (first (xml-local-children response "href"))
           when href
             collect (flet ((status-of (element)
                              (let ((status (first (xml-local-children element "status"))))
                                (and status (status-number (xml-all-text status))))))
                       (let ((props '()) (failed nil))
                         (dolist (propstat (xml-local-children response "propstat"))
                           (let ((code (status-of propstat)))
                             (if (ok-status-p code)
                                 (dolist (prop (xml-local-children propstat "prop"))
                                   (dolist (child (xml-children prop))
                                     (when (consp child) (push (cons (xml-local-name child) child) props))))
                                 (setf failed (or failed code)))))
                         (list :href (element-text href) :status (status-of response)
                               :props (nreverse props) :failed failed))))
     root)))

(defun status-number (line)
  "The number of LINE, a Hypertext Transfer Protocol (HTTP) status line
\(HTTP/1.1 200 OK), or NIL."
  (let ((match (nth-value 1 (cl-ppcre:scan-to-strings "\\s(\\d{3})(\\s|$)" (concatenate 'string " " line)))))
    (and match (parse-integer (aref match 0)))))

(defun prop (response name)
  "The element of RESPONSE's property NAME (its local name), or NIL."
  (cdr (assoc name (getf response :props) :test #'string=)))

(defun prop-text (response name)
  "The text of RESPONSE's property NAME, blanks about it left out, or NIL."
  (let ((element (prop response name)))
    (and element (element-text element))))

(defun prop-href (response name)
  "The address inside RESPONSE's property NAME (current-user-principal,
calendar-home-set), or NIL."
  (let* ((element (prop response name))
         (href (and element (first (xml-find-all element "href" :local t)))))
    (and href (element-text href))))

;;; Finding the calendars

(defparameter *propfind-principal*
  "<?xml version=\"1.0\" encoding=\"utf-8\"?>
<d:propfind xmlns:d=\"DAV:\"><d:prop><d:current-user-principal/></d:prop></d:propfind>"
  "The request for whom the account signs in as.")

(defparameter *propfind-home*
  "<?xml version=\"1.0\" encoding=\"utf-8\"?>
<d:propfind xmlns:d=\"DAV:\" xmlns:c=\"urn:ietf:params:xml:ns:caldav\">
<d:prop><c:calendar-home-set/></d:prop></d:propfind>"
  "The request for where an account's calendars are.")

(defparameter *propfind-calendars*
  "<?xml version=\"1.0\" encoding=\"utf-8\"?>
<d:propfind xmlns:d=\"DAV:\" xmlns:c=\"urn:ietf:params:xml:ns:caldav\" xmlns:cs=\"http://calendarserver.org/ns/\">
<d:prop><d:resourcetype/><d:displayname/><c:supported-calendar-component-set/><cs:getctag/><d:sync-token/>
</d:prop></d:propfind>"
  "The request for the calendars in a directory, their names and what they hold.")

(defun propfind (account url body depth)
  "The responses to a property find (PROPFIND) of BODY at web address (URL),
DEPTH deep (0 or 1), for ACCOUNT, and the address that answered."
  (multiple-value-bind (status headers answer at)
      (request account "PROPFIND" url :headers `(("Depth" . ,(princ-to-string depth))
                                                 ("Content-Type" . "application/xml; charset=utf-8"))
                                      :body body)
    (declare (ignore headers))
    (cond ((eql status 401) (caldav-fail "~a refused the name and password" url))
          ((not (eql status 207)) (caldav-fail "~a answered ~a, not as a CalDAV server" url status)))
    (values (multistatus-responses answer) at)))

(defun account-home (account)
  "The address of ACCOUNT's calendars, as its server says (Request for Comments
\(RFC) 6764): its principal from the account's address, or from
/.well-known/caldav, then the principal's calendar home."
  (let ((url (getf account :url)))
    (flet ((principal (from)
             (multiple-value-bind (responses at) (ignore-errors (propfind account from *propfind-principal* 0))
               (let ((href (and responses (prop-href (first responses) "current-user-principal"))))
                 (and href (url-joined at href))))))
      (let ((principal (or (principal url)
                           (multiple-value-bind (scheme host) (url-parts url)
                             (principal (format nil "~a://~a/.well-known/caldav" scheme host))))))
        (unless principal
          ;; to say why: the account's own address asked again, its error let through
          (propfind account url *propfind-principal* 0)
          (caldav-fail "~a says no principal for ~a" url (getf account :user)))
        (multiple-value-bind (responses at) (propfind account principal *propfind-home* 0)
          (let ((home (and responses (prop-href (first responses) "calendar-home-set"))))
            (unless home (caldav-fail "~a says no calendars for ~a" principal (getf account :user)))
            (url-joined at home)))))))

(defvar *account-homes* (make-hash-table :test 'equal :synchronized t)
  "The address of each account's calendars as its server said it, by the
account's address and user, kept while Tuatara runs (ACCOUNT-CALENDARS).")

(defun account-calendars (account)
  "ACCOUNT's calendars of events or tasks, each a plist: :URL, :NAME (its
name, or the last part of its address), :CTAG and :SYNC-TOKEN as the server
gave them. Where they are is asked once (ACCOUNT-HOME, *ACCOUNT-HOMES*), and
again only when that address fails."
  (let* ((key (list (getf account :url) (getf account :user)))
         (kept (gethash key *account-homes*)))
    (or (and kept (handler-case (calendars-at account kept)
                    (caldav-error () (remhash key *account-homes*) nil)))
        (calendars-at account (setf (gethash key *account-homes*) (account-home account))))))

(defun calendars-at (account home)
  "The calendars of ACCOUNT in HOME, the address of its calendars, as
ACCOUNT-CALENDARS gives them."
  (multiple-value-bind (responses at) (propfind account home *propfind-calendars* 1)
    (loop for response in responses
          for type = (prop response "resourcetype")
          for components = (let ((set (prop response "supported-calendar-component-set")))
                             (and set (loop for c in (xml-find-all set "comp" :local t)
                                            collect (string-upcase (or (xml-attribute c "name") "")))))
          when (and type (xml-find-all type "calendar" :local t)
                    (or (null components) (intersection components *event-kinds* :test #'string=)))
            collect (let* ((url (url-joined at (getf response :href)))
                           (path (string-right-trim "/" (url-path url))))
                      (list :url url
                            :name (or (let ((name (prop-text response "displayname")))
                                        (and name (plusp (length name)) (one-line name)))
                                      (subseq path (1+ (or (position #\/ path :from-end t) -1))))
                            :ctag (prop-text response "getctag")
                            :sync-token (prop-text response "sync-token"))))))

;;; What changed

(defun sync-collection-body (token)
  "The request for what changed in a calendar since TOKEN (NIL for all), Request
for Comments (RFC) 6578."
  (format nil "<?xml version=\"1.0\" encoding=\"utf-8\"?>
<d:sync-collection xmlns:d=\"DAV:\"><d:sync-token>~@[~a~]</d:sync-token><d:sync-level>1</d:sync-level>
<d:prop><d:getetag/><d:resourcetype/></d:prop></d:sync-collection>"
          (and token (xml-escape token))))

(defun gone-status-p (status)
  "True when STATUS says that what was asked for is not there (any more)."
  (member status '(404 410)))

(defun address-key (url)
  "The path of web address (URL) to compare addresses by: an answer may write one
another way than it was asked for (%40 for @)."
  (string-right-trim "/" (percent-decoded (or (url-path url) url))))

(defun event-tags (calendar responses)
  "What RESPONSES, a multistatus answer's, say of the events of CALENDAR, a
plist of ACCOUNT-CALENDARS: each (ADDRESS . ETAG) of an address and its entity
tag (ETAG), :GONE for one that is not there, or NIL when the server names the
event but could not give its tag: it is there all the same. The calendar itself
and directories in it are left out."
  (loop with own = (address-key (getf calendar :url))
        for response in responses
        for url = (url-joined (getf calendar :url) (getf response :href))
        for type = (prop response "resourcetype")
        unless (or (string= (address-key url) own)
                   (and type (xml-find-all type "collection" :local t)))
          collect (cons url (if (gone-status-p (getf response :status)) :gone (prop-text response "getetag")))))

(defun truncated-p (responses)
  "True when RESPONSES, a multistatus answer's, say the server gave only part
of what was asked: one has the status 507 (Insufficient Storage)."
  (find 507 responses :key (lambda (response) (getf response :status))))

(defun calendar-changes (account calendar token)
  "What changed in CALENDAR (a plist of ACCOUNT-CALENDARS) since TOKEN, a sync
token, NIL for everything: three values, the events there now or changed, each
\(ADDRESS . ETAG) of an address and its entity tag (ETAG), or NIL for a tag the
server could not give (EVENT-TAGS); the addresses of events gone; and the new
token. A server may answer with part of it and a token to go on from (Request
for Comments (RFC) 6578, section 3.6): the rest is asked for until it is whole.
NIL for the first two and :NONE for the token when the server keeps no tokens,
refuses one, or gives a part that names no event not named before, as it might
do so for ever; NIL for the token when the server gives an empty one."
  ;; what each address is last said to be, an ETAG or :GONE, and the addresses, the last said first
  (let ((said (make-hash-table :test 'equal)) (urls '()))
    (loop
      (multiple-value-bind (tags new-token truncated) (calendar-changes-part account calendar token)
        (let ((before (hash-table-count said)))
          (loop for (url . now) in tags
                do (unless (nth-value 1 (gethash url said)) (push url urls))
                   (setf (gethash url said) now))
          (when (or (eq new-token :none)
                    (and truncated (or (null new-token) (= before (hash-table-count said)))))
            (return (values '() '() :none)))
          (unless truncated
            (return (loop for url in (reverse urls)
                          for now = (gethash url said)
                          if (eq now :gone) collect url into all-gone
                            else collect (cons url now) into all-changed
                          finally (return (values all-changed all-gone new-token))))))
        (job-check-stop)
        (setf token new-token)))))

(defun calendar-changes-part (account calendar token)
  "One answer to what changed in CALENDAR since TOKEN: what it says of each
event (EVENT-TAGS), the new token as CALENDAR-CHANGES gives it, and true as a
third value when the server says it is only part."
  (multiple-value-bind (status headers answer)
      (request account "REPORT" (getf calendar :url)
               :headers '(("Depth" . "1") ("Content-Type" . "application/xml; charset=utf-8"))
               :body (sync-collection-body token))
    (declare (ignore headers))
    (if (eql status 207)
        (multiple-value-bind (responses root) (multistatus-responses answer)
          (let ((element (first (xml-local-children root "sync-token"))))
            (values (event-tags calendar responses)
                    (if element (unless-blank (element-text element)) :none)
                    (truncated-p responses))))
        (values '() :none nil))))

(defun calendar-etags (account calendar)
  "Every event of CALENDAR now, each (ADDRESS . ETAG) of an address and its
entity tag (ETAG), or NIL for a tag the server could not give (EVENT-TAGS), by a
property find (PROPFIND): for a server that keeps no sync tokens. A
CALDAV-ERROR when the server gives only part of them, as the others would be
taken for deleted."
  (let ((responses (propfind account (getf calendar :url)
                             "<?xml version=\"1.0\" encoding=\"utf-8\"?>
<d:propfind xmlns:d=\"DAV:\"><d:prop><d:getetag/><d:resourcetype/></d:prop></d:propfind>" 1)))
    ;; the calendar itself is among them, so that an answer naming nothing is no whole one
    (when (or (null responses) (truncated-p responses))
      (caldav-fail "~a lists only part of its events" (getf calendar :url)))
    (remove :gone (event-tags calendar responses) :key #'cdr)))

(defun multiget-body (urls)
  "The request for the calendar data of the events at URLS."
  (format nil "<?xml version=\"1.0\" encoding=\"utf-8\"?>
<c:calendar-multiget xmlns:d=\"DAV:\" xmlns:c=\"urn:ietf:params:xml:ns:caldav\">
<d:prop><d:getetag/><c:calendar-data/></d:prop>~{<d:href>~a</d:href>~}</c:calendar-multiget>"
          (mapcar (lambda (url) (xml-escape (url-path url))) urls)))

(defun fetch-events (account calendar urls)
  "The events at URLS in CALENDAR, each (ADDRESS ETAG TEXT) of an address, its
entity tag (ETAG) and TEXT, the calendar file as the server keeps it: fetched
*MULTIGET-SIZE* at a time, or one by one from a server that will not. Those of
URLS it neither gave nor said are gone are a second value, each (ADDRESS .
STATUS), STATUS the server's for it, or NIL when it gave none or a good one."
  (let ((events '()) (refused '()))
    (flet ((given (url etag text status)
             (cond (text (push (list url etag text) events))
                   ((not (gone-status-p status)) (push (cons url (if (ok-status-p status) nil status)) refused)))))
      (loop for rest on urls by (lambda (l) (nthcdr *multiget-size* l))
            for batch = (subseq rest 0 (min *multiget-size* (length rest)))
            do (multiple-value-bind (status headers answer)
                   (request account "REPORT" (getf calendar :url)
                            :headers '(("Depth" . "1") ("Content-Type" . "application/xml; charset=utf-8"))
                            :body (multiget-body batch))
                 (declare (ignore headers))
                 (if (eql status 207)
                     (let ((answered (make-hash-table :test 'equal)))
                       (dolist (response (multistatus-responses answer))
                         (setf (gethash (address-key (url-joined (getf calendar :url) (getf response :href))) answered)
                               response))
                       (dolist (url batch)
                         (let ((response (gethash (address-key url) answered)))
                           (given url (prop-text response "getetag") (prop-text response "calendar-data")
                                  (or (getf response :status) (getf response :failed))))))
                     (dolist (url batch)
                       (multiple-value-bind (status headers answer) (request account "GET" url)
                         (given url (cdr (assoc "etag" headers :test #'string=)) (and (ok-status-p status) answer)
                                status)))))))
    (values (nreverse events) (nreverse refused))))

;;; Sending

(defun put-event (account url text etag)
  "Put TEXT, a calendar file of one event, at web address (URL) for ACCOUNT: in
place of the copy entity tag (ETAG) names, or as a new event when ETAG is NIL.
Two values: :DONE and the new ETAG (NIL when the server says none), :CHANGED
when the server's copy changed since, or :REFUSED and the status."
  (multiple-value-bind (status headers)
      (request account "PUT" url
               :headers (append '(("Content-Type" . "text/calendar; charset=utf-8"))
                                (if etag `(("If-Match" . ,etag)) '(("If-None-Match" . "*"))))
               :body text)
    (cond ((ok-status-p status) (values :done (cdr (assoc "etag" headers :test #'string=))))
          ((eql status 412) (values :changed nil))
          (t (values :refused status)))))

(defun delete-event (account url etag)
  "Delete the event at web address (URL) for ACCOUNT, if its copy is still the
one entity tag (ETAG) names: :DONE (gone already too), :CHANGED, or :REFUSED and
the status."
  (let ((status (request account "DELETE" url :headers (and etag `(("If-Match" . ,etag))))))
    (cond ((or (ok-status-p status) (eql status 404)) :done)
          ((eql status 412) :changed)
          (t (values :refused status)))))

;;; The password

(defun account-password (account)
  "ACCOUNT's password from the desktop's keyring (secret-tool), kept there by
the label service tuatara-caldav and user its :USER; NIL when there is none."
  (let ((tool (find-program "secret-tool")))
    (unless tool (caldav-fail "secret-tool is not installed: the password of ~a is kept by it" (getf account :name)))
    (multiple-value-bind (said ok)
        (program-output (list tool "lookup" "service" "tuatara-caldav" "user" (getf account :user)) :seconds 30)
      (let ((end (and ok said (position-if-not (lambda (c) (member c '(#\Newline #\Return))) said :from-end t))))
        (prog1 (and end (subseq said 0 (1+ end)))
          (when said (fill said #\Nul)))))))
