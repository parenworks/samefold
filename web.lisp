;;;; web.lisp - the same things as the desktop app, in a browser
;;;; SPDX-License-Identifier: AGPL-3.0-or-later
;;;; SPDX-FileCopyrightText: 2026 Glenn Thompson

;;; A Fluxion application. This file is the door in front of it: the password, the
;;; keys of browsers that are logged in, and what each request must look like before
;;; Fluxion sees it. The pages themselves are in web-pages.lisp.
;;;
;;; Off until a person sets a password. It then listens on this computer only, or on
;;; its Tailscale address as well. It is never offered on other networks, because the
;;; page itself is not encrypted there.
;;;
;;; A browser that is logged in has a key in a cookie that scripts cannot read and that
;;; other sites cannot make it send. Browsers do send a cookie for "localhost" to every
;;; program on that computer, whatever its port.

(defpackage #:samefold/web
  (:use #:cl #:samefold)
  (:local-nicknames (#:json #:com.inuoe.jzon) (#:fx #:fluxion))
  (:import-from #:samefold/service #:object #:items #:get-text #:get-items #:locked #:web #:save-settings #:need-folder #:with-replica
                #:running-p #:watchers #:complain #:disk)
  (:import-from #:samefold #:refuse #:random-bytes #:unix-time #:holding #:visible-content #:safe-name-p)
  (:import-from #:samefold/control #:handle)
  (:import-from #:samefold/web-script #:page-script)
  (:export #:open-web #:close-web #:set-web #:web-status #:*web-port* #:publish))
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
   (keys :initarg :keys :initform '() :accessor keys
         :documentation "(HASH-OF-KEY EXPIRES LOOK) for each browser that is logged in. LOOK is light, dark or empty.")
   (failures :initform 0 :accessor failures)
   (next-try :initform 0 :accessor next-try)
   (gate :initform (sb-thread:make-mutex :name "login") :reader gate)
   (current :initform (fx:make-cell nil :name "state") :reader current :documentation "The state, for the pages that are open.")
   (apps :initform '() :accessor apps :documentation "(ADDRESS . FLUXION-APP) for each address that answers.")))

(defun web-settings (service) (or (web service) (setf (web service) (make-instance 'web-settings))))

(defmethod samefold/service:web-to-save ((web web-settings))
  (object "on" (and (on web) t) "reach" (reach web) "salt" (salt web) "hash" (hash web)
          "keys" (items (loop for (key expires look) in (keys web) collect (object "key" key "expires" expires "look" look)))))

(defun load-web (service saved)
  (when (hash-table-p saved)
    (setf (web service)
          (make-instance 'web-settings
                         :on (eq t (gethash "on" saved)) :salt (get-text saved "salt") :hash (get-text saved "hash")
                         :reach (if (string= "tailscale" (get-text saved "reach")) "tailscale" "here")
                         :keys (loop for key across (let ((keys (gethash "keys" saved))) (if (simple-vector-p keys) keys #()))
                                     when (integerp (gethash "expires" key))
                                       collect (list (get-text key "key") (gethash "expires" key) (get-text key "look")))))))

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
                 (setf (keys web) (cons (list (key-hash key) (+ (unix-time) (* *key-days* 86400)) "")
                                        (let ((live (remove-if (lambda (key) (< (second key) (unix-time))) (keys web))))
                                          (subseq live 0 (min 19 (length live)))))))
               (save-settings service)
               key))
            (t (when (> (incf (failures web)) 4)
                 (setf (next-try web) (+ (unix-time) (min 60 (expt 2 (- (failures web) 4))))))
               nil)))))

(defun find-key (service hash)
  "The browser whose key has this HASH, if it is still logged in."
  (and hash (find-if (lambda (known) (and (same-text-p hash (first known)) (> (second known) (unix-time))))
                     (keys (web-settings service)))))

(defun log-out (service hash)
  (let ((web (web-settings service)))
    (locked (service) (setf (keys web) (remove hash (keys web) :key #'first :test #'string=)))
    (save-settings service)))

(defun set-look (service hash look)
  (let ((known (find-key service hash)))
    (when (and known (member look '("light" "dark") :test #'string=))
      (locked (service) (setf (third known) look))
      (save-settings service))))

;;; ------------------------------------------------------------ requests

(defun header (env name) (let ((headers (getf env :headers))) (and headers (gethash name headers))))
(defun query (env)
  (let ((text (getf env :query-string)))
    (and text (string/= text "") (quri:url-decode-params text :lenient t))))
(defun field (name fields) (let ((value (cdr (assoc name fields :test #'equal)))) (if (stringp value) value "")))

(defun cookie-name (service) (format nil "samefold-key-~D" (web-port service)))

(defun cookie (env name)
  (loop for pair in (uiop:split-string (or (header env "cookie") "") :separator ";")
        for trimmed = (string-trim " " pair)
        when (uiop:string-prefix-p (concatenate 'string name "=") trimmed)
          return (subseq trimmed (1+ (length name)))))

(defun login-in-request (service env)
  "The hash of the key that ENV has, if that browser is logged in."
  (let* ((key (cookie env (cookie-name service))) (hash (and key (<= 1 (length key) 200) (key-hash key))))
    (and (find-key service hash) hash)))

(defun known-host-p (host)
  "True if HOST, as a browser sent it, is a name for this computer. A web site can have
its own name lead here, but then the browser sends that name."
  (let ((name (string-right-trim "." (string-downcase (subseq host 0 (position #\: host :from-end t))))))
    (or (member name '("localhost" "127.0.0.1") :test #'string=)
        (string= "Tailscale" (samefold/service::way name))
        (uiop:string-suffix-p name ".ts.net")
        ;; A name with no dot can only come from this network, not from the internet.
        (and (plusp (length name)) (not (find #\. name)) (every (lambda (char) (or (alphanumericp char) (char= char #\-))) name)))))

(defun own-origin-p (env)
  (let ((origin (header env "origin")))
    (or (null origin) (string= origin (format nil "http://~A" (header env "host"))))))

(defun short-body-p (env)
  (let ((length (getf env :content-length)))
    (and (integerp length) (<= 0 length 65536))))

(defun plain (status text) (list status '(:content-type "text/plain; charset=utf-8") (list text)))
(defun go-to (path &rest headers) (list 303 (list* :location path :content-type "text/plain" headers) '("")))

(defparameter *guards*
  '(:content-security-policy "default-src 'none'; script-src 'self'; style-src 'self'; font-src 'self'; img-src 'self'; connect-src 'self'; frame-ancestors 'none'; base-uri 'none'; form-action 'self'"
    :x-content-type-options "nosniff" :referrer-policy "same-origin" :cache-control "no-store"
    :cross-origin-resource-policy "same-origin" :cross-origin-opener-policy "same-origin"))

(defun guarded (response)
  "RESPONSE with the headers that every answer has."
  (flet ((headers (given)
           (append *guards* (loop for (name value) on given by #'cddr
                                  unless (or (member name *guards*) (eq name :access-control-allow-origin))
                                    append (list name value)))))
    (if (functionp response)
        (lambda (responder)
          (funcall response (lambda (head) (funcall responder (list* (first head) (headers (second head)) (cddr head))))))
        (list* (first response) (headers (second response)) (cddr response)))))

;;; ------------------------------------------------------------ files

(defparameter *files*
  (append
   (loop for (path file type) in '(("/app.css" "web/app.css" "text/css; charset=utf-8")
                                   ("/logo.svg" "brand/samefold-dark.svg" "image/svg+xml")
                                   ("/icon.svg" "brand/mark.svg" "image/svg+xml")
                                   ("/manrope.woff2" "desktop/src/fonts/manrope.woff2" "font/woff2")
                                   ("/space-grotesk.woff2" "desktop/src/fonts/space-grotesk.woff2" "font/woff2")
                                   ("/ibm-plex-mono.woff2" "desktop/src/fonts/ibm-plex-mono.woff2" "font/woff2"))
         collect (list path type (samefold::read-file (sb-ext:native-namestring (asdf:system-relative-pathname "samefold" file)))))
   (list (list "/fluxion.js" "text/javascript; charset=utf-8" (utf-8 (fluxion.client:client-js-string)))
         (list "/page.js" "text/javascript; charset=utf-8" (utf-8 (page-script)))))
  "Read when the program is built, and kept inside it.")

(defparameter *pictures* '(("jpg" . "image/jpeg") ("jpeg" . "image/jpeg") ("png" . "image/png") ("webp" . "image/webp") ("gif" . "image/gif")))

(defun picture-type (name)
  (let ((dot (position #\. name :from-end t)))
    (cdr (assoc (and dot (subseq name (1+ dot))) *pictures* :test #'equalp))))

(defun send-content (service env)
  "A shared file, or one of its versions. Only pictures are given their own type, so
nothing in a shared folder can act as part of this page."
  (let* ((fields (query env)) (name (field "name" fields)) (folder (need-folder service (field "folder" fields))))
    (unless (safe-name-p name) (refuse 'samefold-error "That is not a file in the folder."))
    (let ((content (with-replica (replica service folder)
                     (holding (replica)
                       (samefold/control::need-shared-file replica name)
                       (visible-content (disk folder) name)))))
      (unless content (refuse 'samefold-error "That file is not there."))
      (list 200 (list :content-type (or (picture-type name) "application/octet-stream")
                      :content-disposition (format nil "attachment; filename*=UTF-8''~A"
                                                   (quri:url-encode (subseq name (1+ (or (position #\/ name :from-end t) -1))))))
            content))))

;;; ------------------------------------------------------------ the door

(defvar *login* nil "The hash of the key of the browser that is asking.")
(defvar *stream-page* nil "While a page opens its stream: a function to call with its desk. It returns a function to call at the end.")

(defun enter-stream (handler env)
  "Open the stream of updates for one page, and know when it closes."
  (let* ((left nil)
         (address (header env "referer"))
         (path (and address (ignore-errors (let ((uri (quri:uri address))) (page-path (quri:uri-path uri) (quri:uri-query uri))))))
         (response (let ((*stream-page* (lambda (desk) (setf left (enter-page desk path))))) (funcall handler env))))
    (if (functionp response)
        (lambda (responder) (unwind-protect (funcall response responder) (when left (funcall left))))
        response)))

(defun answer (service handler env)
  (let* ((method (getf env :request-method)) (path (getf env :path-info)) (file (assoc path *files* :test #'string=))
         (*login* (login-in-request service env)))
    (cond ((not (known-host-p (or (header env "host") ""))) (plain 421 "This page is not served under that name."))
          ((not (own-origin-p env)) (plain 403 "Another site may not use this page."))
          ((not (member method '(:get :post))) (plain 405 "That is not how to ask."))
          ((and (eq method :post) (not (short-body-p env))) (plain 413 "That is too long."))
          ((and file (eq method :get)) (list 200 (list :content-type (second file)) (third file)))
          ((string= path "/log-in")
           (if (eq method :get)
               (if *login* (go-to "/") (login-page))
               (handler-case
                   (let ((key (log-in service (field "password" (fluxion.server:parse-form-body env)))))
                     (if key
                         (go-to "/" :set-cookie (format nil "~A=~A; Path=/; HttpOnly; SameSite=Strict; Max-Age=~D"
                                                        (cookie-name service) key (* *key-days* 86400)))
                         (login-page "That is not the password." 401)))
                 (samefold-error (condition) (login-page (princ-to-string condition) 429)))))
          ((not *login*)
           (cond ((string= path "/sse") ; Fluxion's own way to say that a page has to be loaded again.
                  (list 200 '(:content-type "text/event-stream")
                        (list (format nil "event: fluxion-expired~%data: {\"reason\":\"expired\"}~2%"))))
                 ((eq method :get) (go-to "/log-in"))
                 (t (plain 401 "Log in first."))))
          ((string= path "/content") (if (eq method :get) (send-content service env) (plain 405 "That is not how to ask.")))
          ((and (string= path "/sse") (eq method :get)) (enter-stream handler env))
          (t (funcall handler env)))))

(defun door (service)
  "What stands in front of the Fluxion application, as Fluxion middleware."
  (lambda (handler)
    (lambda (env)
      (let ((*print-pretty* nil))
        (guarded (handler-case (answer service handler env)
                   (samefold-error (condition) (plain 400 (princ-to-string condition)))
                   (error (condition) (complain "Web page: ~A" condition) (plain 500 "Something went wrong."))))))))

;;; ------------------------------------------------------------ on and off

(defun tailscale-address ()
  (let ((text (ignore-errors (uiop:run-program '("timeout" "3" "tailscale" "ip" "-4") :output '(:string :stripped t)))))
    (and text (string= "Tailscale" (samefold/service::way text)) text)))

(defun web-port (service) (+ (samefold/service::port service) (- *web-port* samefold/service:*port*)))

(defun make-app (service)
  (let ((app (fx:make-fluxion-app :port (web-port service) :server :hunchentoot :listen-backlog 32
                                  :max-streams 20 :max-thread-count 40 :max-accept-count 60
                                  :session-cookie-name (format nil "samefold-view-~D" (web-port service))
                                  :parameter-keys :string :reactive-scope :session :request-log nil)))
    (fx:add-middleware app (door service) :name :door)
    (fx:register-component-factory app "desk" (lambda () (make-instance 'desk :id "desk" :service service)))
    app))

(defun open-web (service)
  "Start to answer browsers, if a person has turned that on."
  (let ((web (web-settings service)))
    (when (and (on web) (string/= "" (hash web)))
      (dolist (address (list* "127.0.0.1" (when (string= "tailscale" (reach web)) (remove nil (list (tailscale-address))))))
        (let ((app (make-app service)))
          (handler-case (let ((*standard-output* (make-broadcast-stream)))
                          (fx:start app #'show-page :address address :debug nil)
                          (push (cons address app) (apps web)))
            (error (condition) (complain "The web page could not start on ~A: ~A" address condition))))))))

(defun close-web (service)
  (let ((web (web service)))
    (when web
      (loop for (nil . app) in (shiftf (apps web) '())
            do (handler-case (fx:stop app)
                 (error (condition) (complain "The web page did not stop as it should: ~A" condition)))))))

(defun web-status (service)
  (let ((web (web-settings service)))
    (object "on" (and (apps web) t) "wanted" (and (on web) t) "password" (and (string/= "" (hash web)) t) "reach" (reach web)
            "addresses" (items (loop for (address) in (reverse (apps web))
                                     collect (format nil "http://~A:~D/" (if (string= "127.0.0.1" address) "localhost" address)
                                                     (web-port service)))))))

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
    (when (and (on web) (null (apps web))) (refuse 'samefold-error "The web page could not start. Is its port in use?"))
    (web-status service)))
