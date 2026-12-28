;;;; web.lisp - the same things as the desktop app, in a browser
;;;; SPDX-License-Identifier: AGPL-3.0-or-later
;;;; SPDX-FileCopyrightText: 2026 Glenn Thompson

;;; Off until a person sets a password. It then listens on this computer only, or on
;;; its Tailscale address as well. It is never offered on other networks, because the
;;; page itself is not encrypted there.
;;;
;;; There are no cookies. A browser sends a cookie for "localhost" to every program on
;;; that computer, whatever its port. The page keeps its key in storage that only this
;;; address and port can read, and sends it in a header, so another site cannot use it.

(defpackage #:samefold/web
  (:use #:cl #:samefold)
  (:local-nicknames (#:json #:com.inuoe.jzon) (#:http #:hunchentoot))
  (:import-from #:samefold/service #:object #:items #:get-text #:locked #:web #:save-settings #:need-folder #:with-replica
                #:running-p #:watchers #:latest #:note-change #:complain #:disk)
  (:import-from #:samefold #:refuse #:random-bytes #:unix-time #:holding #:visible-content #:safe-name-p)
  (:import-from #:samefold/control #:handle)
  (:export #:open-web #:close-web #:set-web #:web-status #:*web-port*))
(in-package #:samefold/web)

(defparameter *web-port* 21521)

;;; ------------------------------------------------------------ passwords and keys

(defun hex (octets) (ironclad:byte-array-to-hex-string octets))
(defun utf-8 (text) (coerce (sb-ext:string-to-octets text :external-format :utf-8) 'octets))

(defun password-hash (password salt)
  (hex (ironclad:derive-key (ironclad:make-kdf :scrypt-kdf :n 32768 :r 8 :p 1) (utf-8 password)
                            (ironclad:hex-string-to-byte-array salt) 0 32)))

(defun same-text-p (a b)
  "Compare without showing by the time taken how much was right."
  (ironclad:constant-time-equal (utf-8 a) (utf-8 b)))

(defclass web-settings ()
  ((on :initarg :on :initform nil :accessor on)
   (reach :initarg :reach :initform "here" :accessor reach :documentation "\"here\", or \"tailscale\" for that network too.")
   (salt :initarg :salt :initform "" :accessor salt)
   (hash :initarg :hash :initform "" :accessor hash)
   (keys :initarg :keys :initform '() :accessor keys :documentation "(HASH-OF-KEY . EXPIRES) for each browser that is logged in.")
   (failures :initform 0 :accessor failures)
   (next-try :initform 0 :accessor next-try)
   (gate :initform (sb-thread:make-mutex :name "login") :reader gate)
   (acceptors :initform '() :accessor acceptors)))

(defun web-settings (service) (or (web service) (setf (web service) (make-instance 'web-settings))))

(defmethod samefold/service:web-to-save ((web web-settings))
  (object "on" (and (on web) t) "reach" (reach web) "salt" (salt web) "hash" (hash web)
          "keys" (items (loop for (key . expires) in (keys web) collect (object "key" key "expires" expires)))))

(defun load-web (service saved)
  (when (hash-table-p saved)
    (setf (web service)
          (make-instance 'web-settings
                         :on (eq t (gethash "on" saved)) :salt (get-text saved "salt") :hash (get-text saved "hash")
                         :reach (if (string= "tailscale" (get-text saved "reach")) "tailscale" "here")
                         :keys (loop for key across (let ((keys (gethash "keys" saved))) (if (simple-vector-p keys) keys #()))
                                     when (integerp (gethash "expires" key))
                                       collect (cons (get-text key "key") (gethash "expires" key)))))))

(defparameter *key-days* 30)

(defun key-hash (key) (hex (ironclad:digest-sequence :sha256 (utf-8 key))))

(defun log-in (service password)
  "A new key for a browser, or NIL. Passwords are tried one at a time, and after a few
wrong ones each further try has to wait."
  (let ((web (web-settings service)))
    (sb-thread:with-mutex ((gate web))
      (when (< (unix-time) (next-try web))
        (refuse 'samefold-error "Too many tries. Wait ~D second~:P." (- (next-try web) (unix-time))))
      (cond ((and (string/= "" (hash web)) (<= (length password) 1000)
                  (same-text-p (hash web) (password-hash password (salt web))))
             (setf (failures web) 0)
             (let ((key (hex (random-bytes 32))))
               (locked (service)
                 (setf (keys web) (cons (cons (key-hash key) (+ (unix-time) (* *key-days* 86400)))
                                        (let ((live (remove-if (lambda (key) (< (cdr key) (unix-time))) (keys web))))
                                          (subseq live 0 (min 19 (length live)))))))
               (save-settings service)
               key))
            (t (when (> (incf (failures web)) 4)
                 (setf (next-try web) (+ (unix-time) (min 60 (expt 2 (- (failures web) 4))))))
               nil)))))

(defun key-in-request ()
  (let ((header (or (http:header-in* :authorization) "")))
    (and (uiop:string-prefix-p "Bearer " header) (subseq header 7))))

(defun logged-in-p (service)
  (let* ((key (key-in-request)) (hash (and key (<= (length key) 200) (key-hash key))))
    (and hash (loop for (known . expires) in (keys (web-settings service))
                    thereis (and (same-text-p hash known) (> expires (unix-time)))))))

(defun log-out (service)
  (let ((hash (key-hash (or (key-in-request) ""))) (web (web-settings service)))
    (locked (service) (setf (keys web) (remove hash (keys web) :key #'car :test #'string=)))
    (save-settings service)))

;;; ------------------------------------------------------------ the page's own files

(defparameter *files*
  (loop for (path file type) in '(("/" "web/index.html" "text/html; charset=utf-8")
                                  ("/app.js" "web/app.js" "text/javascript; charset=utf-8")
                                  ("/app.css" "web/app.css" "text/css; charset=utf-8")
                                  ("/logo.svg" "brand/samefold-dark.svg" "image/svg+xml")
                                  ("/icon.svg" "brand/mark.svg" "image/svg+xml")
                                  ("/manrope.woff2" "desktop/src/fonts/manrope.woff2" "font/woff2")
                                  ("/space-grotesk.woff2" "desktop/src/fonts/space-grotesk.woff2" "font/woff2")
                                  ("/ibm-plex-mono.woff2" "desktop/src/fonts/ibm-plex-mono.woff2" "font/woff2"))
        collect (list path type (samefold::read-file (sb-ext:native-namestring (asdf:system-relative-pathname "samefold" file)))))
  "Read when the program is built, and kept inside it.")

;;; ------------------------------------------------------------ answering

(defclass page (http:acceptor)
  ((service :initarg :service :reader page-service))
  (:default-initargs :access-log-destination nil :message-log-destination nil :read-timeout 30 :write-timeout 30
                     :taskmaster (make-instance 'http:one-thread-per-connection-taskmaster
                                                :max-thread-count 40 :max-accept-count 60)))

(defun known-host-p (host)
  "True if HOST, as a browser sent it, is a name for this computer. A web site can have
its own name lead here, but then the browser sends that name."
  (let ((name (string-right-trim "." (string-downcase (subseq host 0 (position #\: host :from-end t))))))
    (or (member name '("localhost" "127.0.0.1") :test #'string=)
        (string= "Tailscale" (samefold/service::way name))
        (uiop:string-suffix-p name ".ts.net")
        ;; A name with no dot can only come from this network, not from the internet.
        (and (plusp (length name)) (not (find #\. name)) (every (lambda (char) (or (alphanumericp char) (char= char #\-))) name)))))

(defun own-origin-p ()
  (let ((origin (http:header-in* :origin)))
    (or (null origin) (string= origin (format nil "http://~A" (http:host))))))

(defun reply (value &optional (status 200))
  (setf (http:return-code*) status (http:content-type*) "application/json")
  (utf-8 (json:stringify value)))

(defun read-request ()
  "The JSON object in the request, which must be a short one."
  (let ((length (ignore-errors (parse-integer (or (http:header-in* :content-length) "")))))
    (unless (and length (<= length 65536) (uiop:string-prefix-p "application/json" (or (http:header-in* :content-type) "")))
      (refuse 'samefold-error "That is not a request."))
    (let ((value (handler-case (json:parse (http:raw-post-data :force-text t :external-format :utf-8))
                   (error () nil))))
      (if (hash-table-p value) value (refuse 'samefold-error "That is not a request.")))))

(defparameter *not-from-a-browser* '("web" "follow") "Requests that only a program on this computer can make.")

(defun send-states (service)
  "Send the state, and again each time it changes, one on each line. An empty line now
and then shows that the connection still works."
  (setf (http:content-type*) "application/x-ndjson" (http:header-out :x-accel-buffering) "no")
  (locked (service)
    (when (> (watchers service) 20) (refuse 'samefold-error "Too many pages are open."))
    (incf (watchers service)))
  (unwind-protect
       (let ((stream (http:send-headers)) (sent nil) (quiet 0) (key (key-in-request)))
         (declare (ignorable key))
         (note-change service)
         (loop while (and (running-p service) (on (web-settings service)) (logged-in-p service))
               do (let ((text (latest service)))
                    (cond ((and text (not (eq text sent)))
                           (write-sequence (utf-8 text) stream) (write-byte 10 stream) (force-output stream)
                           (setf sent text quiet 0))
                          ((> (incf quiet) 60) (write-byte 10 stream) (force-output stream) (setf quiet 0))))
                  (sleep .25)))
    (locked (service) (decf (watchers service)))))

(defparameter *pictures* '(("jpg" . "image/jpeg") ("jpeg" . "image/jpeg") ("png" . "image/png") ("webp" . "image/webp") ("gif" . "image/gif")))

(defun send-content (service)
  "A shared file, or one of its versions. Only pictures are given their own type, so
nothing in a shared folder can act as part of this page."
  (let* ((name (or (http:get-parameter "name") "")) (folder (need-folder service (or (http:get-parameter "folder") "")))
         (dot (position #\. name :from-end t))
         (type (cdr (assoc (and dot (subseq name (1+ dot))) *pictures* :test #'equalp))))
    (unless (safe-name-p name) (refuse 'samefold-error "That is not a file in the folder."))
    (let ((content (with-replica (replica service folder)
                     (holding (replica)
                       (samefold/control::need-shared-file replica name)
                       (visible-content (disk folder) name)))))
      (unless content (refuse 'samefold-error "That file is not there."))
      (setf (http:content-type*) (or type "application/octet-stream")
            (http:header-out :content-disposition) "attachment")
      content)))

(defun answer (service)
  (let ((path (http:script-name*)) (method (http:request-method*)))
    (flet ((is (wanted-method wanted) (and (eq method wanted-method) (string= path wanted))))
      (cond ((not (known-host-p (or (http:host) ""))) (reply (object "error" "This page is not served under that name.") 421))
            ((not (own-origin-p)) (reply (object "error" "Another site may not use this page.") 403))
            ((and (eq method :get) (assoc path *files* :test #'string=))
             (destructuring-bind (type content) (rest (assoc path *files* :test #'string=))
               (setf (http:content-type*) type)
               content))
            ((is :post "/log-in")
             (let ((key (log-in service (get-text (read-request) "password"))))
               (if key (reply (object "key" key)) (reply (object "error" "That is not the password.") 401))))
            ((not (member path '("/ask" "/states" "/content" "/log-out") :test #'string=)) (reply (object "error" "There is nothing here.") 404))
            ((not (logged-in-p service)) (reply (object "error" "Log in first.") 401))
            ((is :post "/ask")
             (let ((request (read-request)))
               (if (member (gethash "do" request) *not-from-a-browser* :test #'equal)
                   (reply (object "error" "That can only be done on the computer itself.") 403)
                   (reply (handle service request)))))
            ((is :get "/states") (send-states service))
            ((is :get "/content") (send-content service))
            ((is :post "/log-out") (log-out service) (reply (object)))
            (t (reply (object "error" "That is not how to ask.") 405))))))

(defmethod http:acceptor-dispatch-request ((page page) request)
  (loop for (name value)
          on '(:content-security-policy "default-src 'none'; script-src 'self'; style-src 'self'; font-src 'self'; img-src 'self' blob:; connect-src 'self'; frame-ancestors 'none'; base-uri 'none'; form-action 'none'"
               :x-content-type-options "nosniff" :referrer-policy "no-referrer" :cache-control "no-store"
               :cross-origin-resource-policy "same-origin" :cross-origin-opener-policy "same-origin")
            by #'cddr
        do (setf (http:header-out name) value))
  (handler-case (answer (page-service page))
    (samefold-error (condition) (reply (object "error" (princ-to-string condition)) 400))))

(defmethod http:acceptor-status-message ((page page) code &key &allow-other-keys)
  "Say nothing about the program when something goes wrong."
  (declare (ignore code))
  nil)

;;; ------------------------------------------------------------ on and off

(defun tailscale-address ()
  (let ((text (ignore-errors (uiop:run-program '("timeout" "3" "tailscale" "ip" "-4") :output '(:string :stripped t)))))
    (and text (string= "Tailscale" (samefold/service::way text)) text)))

(defun open-web (service)
  "Start to answer browsers, if a person has turned that on."
  (let ((web (web-settings service)))
    (when (and (on web) (string/= "" (hash web)))
      (dolist (address (list* "127.0.0.1" (when (string= "tailscale" (reach web)) (remove nil (list (tailscale-address))))))
        (let ((page (make-instance 'page :service service :address address
                                         :port (+ (samefold/service::port service) (- *web-port* samefold/service:*port*)))))
          (setf (http:acceptor-name page) address)
          (handler-case (progn (http:start page) (push page (acceptors web)))
            (error (condition) (complain "The web page could not start on ~A: ~A" address condition))))))))

(defun close-web (service)
  (let ((web (web service)))
    (when web
      (dolist (page (shiftf (acceptors web) '())) (ignore-errors (http:stop page))))))

(defun web-status (service)
  (let ((web (web-settings service)))
    (object "on" (and (acceptors web) t) "wanted" (and (on web) t) "password" (string/= "" (hash web)) "reach" (reach web)
            "addresses" (items (loop for page in (reverse (acceptors web))
                                     collect (format nil "http://~A:~D/" (if (string= "127.0.0.1" (http:acceptor-address page)) "localhost" (http:acceptor-address page))
                                                     (http:acceptor-port page)))))))

(defun set-web (service &key (on nil on-p) password reach)
  "Change the settings. A new password logs every browser out."
  (let ((web (web-settings service)))
    (when password
      (when (< (length password) 10) (refuse 'samefold-error "Use at least ten characters."))
      (let ((salt (hex (random-bytes 16))))
        (setf (salt web) salt (hash web) (password-hash password salt) (keys web) '() (failures web) 0 (next-try web) 0)))
    (when reach (setf (reach web) (if (string= reach "tailscale") "tailscale" "here")))
    (when on-p
      (when (and on (string= "" (hash web))) (refuse 'samefold-error "Set a password first."))
      (setf (on web) (and on t)))
    (save-settings service)
    (close-web service)
    (open-web service)
    (when (and (on web) (null (acceptors web))) (refuse 'samefold-error "The web page could not start. Is its port in use?"))
    (web-status service)))
