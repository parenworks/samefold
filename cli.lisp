;;;; cli.lisp - the command line
;;;; SPDX-License-Identifier: AGPL-3.0-or-later
;;;; SPDX-FileCopyrightText: 2026 Glenn Thompson

(defpackage #:samefold/cli
  (:use #:cl #:samefold)
  (:local-nicknames (#:json #:com.inuoe.jzon))
  (:import-from #:samefold/service #:object #:start-service #:stop-service)
  (:export #:main))
(in-package #:samefold/cli)

(defun say (control &rest arguments) (format t "~?~%" control arguments) (finish-output))
(defun fail (control &rest arguments) (error 'samefold-error :reason (apply #'format nil control arguments)))

(defun home-directory ()
  (uiop:ensure-directory-pathname (or (uiop:getenvp "SAMEFOLD_HOME")
                                      (merge-pathnames ".local/share/samefold/" (user-homedir-pathname)))))

(defvar *stream*)

(defun ask (&rest request)
  (write-line (json:stringify (apply #'object request)) *stream*)
  (finish-output *stream*)
  (let ((reply (json:parse (or (read-line *stream* nil) (fail "Samefold stopped.")))))
    (when (gethash "error" reply) (fail "~A" (gethash "error" reply)))
    reply))

(defun call-with-service (function)
  (let ((socket (make-instance 'sb-bsd-sockets:local-socket :type :stream)))
    (handler-case (sb-bsd-sockets:socket-connect socket (samefold/control:socket-path (home-directory)))
      (error () (fail "Samefold is not running. Start it with \"samefold service\".")))
    (let ((*stream* (sb-bsd-sockets:socket-make-stream socket :input t :output t :external-format :utf-8 :buffering :full)))
      (unwind-protect (funcall function) (close *stream*)))))

(defun find-named (kind name)
  "The folder or device called NAME in the service's state."
  (let ((found (remove-if-not (lambda (item) (or (string-equal name (gethash "name" item)) (string= name (gethash "id" item))))
                              (gethash kind (ask "do" "state")))))
    (case (length found)
      (0 (fail "There is no ~A called ~A." (string-right-trim "s" kind) name))
      (1 (gethash "id" (aref found 0)))
      (t (fail "More than one is called ~A. Use its ID." name)))))

(defun size-text (bytes)
  (loop for unit in '("bytes" "KB" "MB" "GB" "TB") for size = bytes then (/ size 1000)
        when (< size 1000) return (format nil "~:[~,1F~;~D~] ~A" (integerp size) size unit)))

(defun status ()
  (let* ((state (ask "do" "state")) (devices (gethash "devices" state)))
    (flet ((name (id) (let ((device (find id devices :key (lambda (device) (gethash "id" device)) :test #'string=)))
                        (if device (gethash "name" device) "a removed device"))))
      (say "~A~:[~; (paused)~]" (gethash "name" (gethash "device" state)) (eq t (gethash "paused" state)))
      (loop for device across devices
            do (say "  ~A: ~:[not connected~@[, ~A~]~;connected over ~A~]~:[~;, but not answering~]" (gethash "name" device) (eq t (gethash "on" device))
                    (if (eq t (gethash "on" device)) (gethash "way" device)
                        (and (string/= "" (gethash "trouble" device)) (gethash "trouble" device)))
                    (eq t (gethash "silent" device))))
      (loop for folder across (gethash "folders" state)
            do (say "  ~A, ~A: ~D file~:P, ~A~@[, with ~{~A~^, ~}~]" (gethash "name" folder) (gethash "path" folder)
                    (gethash "files" folder) (size-text (gethash "bytes" folder)) (map 'list #'name (gethash "devices" folder)))
               (when (plusp (length (gethash "skipped" folder)))
                 (say "    can't be shared: ~{~A~^, ~}" (map 'list (lambda (group) (gethash "title" group)) (gethash "skipped" folder))))
               (when (string/= "" (gethash "problem" folder)) (say "    ~A" (gethash "problem" folder)))
               (loop for held across (gethash "held" folder)
                     do (say "    ~A deleted ~D files. Answer in the desktop app." (name (gethash "device" held)) (gethash "count" held))))
      (loop for offer across (gethash "offers" state)
            do (say "  ~A offers ~A. To take it: samefold accept ~S PLACE" (name (gethash "device" offer)) (gethash "name" offer) (gethash "name" offer)))
      (loop for conflict across (gethash "conflicts" state) do (say "  ~A has more than one version." (gethash "name" conflict))))))

(defun pair (where)
  (ask "do" "pair" "address" (or where 'null))
  (unless where (say "Waiting. On the other device, choose \"Add a device\" and give this one's address."))
  (let ((finished nil))
    (unwind-protect
         (loop with asked = nil
               do (let* ((pairing (gethash "pairing" (ask "do" "state")))
                         (phase (if (hash-table-p pairing) (gethash "phase" pairing) "failed")))
                    (cond ((string= phase "failed")
                           (setf finished t)
                           (fail "~A" (if (hash-table-p pairing) (gethash "problem" pairing) "Stopped.")))
                          ((string= phase "done") (say "Added ~A." (gethash "name" pairing)) (return))
                          ((and (string= phase "compare") (not asked))
                           (setf asked t)
                           (let ((code (gethash "code" pairing)))
                             (say "~A wants to connect. This device shows   ~A ~A" (gethash "name" pairing) (subseq code 0 3) (subseq code 3)))
                           (format t "Does the other device show the same digits? [y/N] ")
                           (finish-output)
                           (ask "do" "pair-answer" "match" (and (member (read-line *standard-input* nil "") '("y" "yes") :test #'string-equal) t)))
                          (t (sleep .3)))))
      (ignore-errors (ask "do" "pair-stop")))
    finished))

(defun read-password (prompt)
  "Read a line without showing it."
  (flet ((echo (how) (ignore-errors (uiop:run-program (list "stty" how) :input :interactive :error-output nil))))
    (format t "~A" prompt)
    (finish-output)
    (echo "-echo")
    (unwind-protect (or (read-line *standard-input* nil) (fail "No password was given."))
      (echo "echo")
      (terpri))))

(defun new-password ()
  (let ((password (read-password "New password for the web page, at least ten characters: ")))
    (unless (string= password (read-password "Once more: ")) (fail "Those were not the same."))
    password))

(defun web (&optional what)
  (let ((status (ask "do" "web")))
    (setf status
          (cond ((null what) status)
                ((string= what "off") (ask "do" "web" "on" nil))
                ((string= what "password") (ask "do" "web" "password" (new-password)))
                ((member what '("on" "tailscale") :test #'string=)
                 (apply #'ask "do" "web" "on" t "reach" (if (string= what "on") "here" "tailscale")
                        (unless (eq t (gethash "password" status)) (list "password" (new-password)))))
                (t (fail "Use web on, off, tailscale or password."))))
    (if (eq t (gethash "on" status))
        (say "The web page is at ~{~A~^ and ~}" (coerce (gethash "addresses" status) 'list))
        (say "The web page is off."))))

(defun accept-offer (name place)
  (let ((offer (find name (gethash "offers" (ask "do" "state")) :key (lambda (offer) (gethash "name" offer)) :test #'string-equal)))
    (unless offer (fail "No device offers a folder called ~A." name))
    (ask "do" "accept" "folder" (gethash "folder" offer) "device" (gethash "device" offer) "path" (absolute place))))

(defun absolute (path)
  (cond ((string= "" path) (fail "Give a folder."))
        ((find (char path 0) "/~") path)
        (t (format nil "~A/~A" (string-right-trim "/" (or (uiop:getenvp "SAMEFOLD_FROM") (sb-posix:getcwd))) path))))

(defun run-service (port)
  (let ((service (start-service (home-directory) :port port)) (stop (sb-thread:make-semaphore)))
    (flet ((stop (signal info context) (declare (ignore signal info context)) (sb-thread:signal-semaphore stop)))
      (sb-sys:enable-interrupt sb-unix:sigterm #'stop)
      (sb-sys:enable-interrupt sb-unix:sigint #'stop))
    (say "Samefold is running on port ~D." (samefold/service::port service))
    (sb-thread:wait-on-semaphore stop)
    (stop-service service)))

(defparameter *help* "Keep folders the same across your own devices. Early software: use test files only.

  samefold service [PORT]          the background program. Everything else talks to it
  samefold status                  what is shared, and with which devices
  samefold share FOLDER [NAME]     share a folder
  samefold add                     wait for a new device, then compare six digits
  samefold add ADDRESS             the same, from the other device
  samefold give FOLDER DEVICE      let a device have a folder
  samefold take-back FOLDER DEVICE stop sending it changes
  samefold accept FOLDER PLACE     take a folder another device offers, and where to put it
  samefold leave-out FOLDER [LINE] what a folder leaves out, or leave out one thing more
  samefold name NAME               what other devices call this one
  samefold web                     where to open the web page, if it is on
  samefold web on | off            turn it on, for this computer only. Asks for a password
  samefold web tailscale           the same, for your Tailscale network too
  samefold web password            choose a new one, and log every browser out
  samefold tell-me on | off        a desktop notice when something needs you
  samefold pause | resume

ADDRESS is HOST or HOST:PORT.")

(defun dispatch (command &optional first second)
  (flet ((is (name count) (and (string= command name) (>= (count nil (list first second) :test-not #'eq) count))))
    (cond ((or (is "help" 0) (is "--help" 0)) (say "~A" *help*))
          ((is "service" 0) (run-service (and first (parse-integer first))))
          (t (call-with-service
              (lambda ()
                (cond ((is "status" 0) (status))
                      ((is "share" 1) (ask "do" "share" "path" (absolute first) "name" (or second 'null)) (say "Shared."))
                      ((is "add" 0) (pair first))
                      ((is "give" 2) (ask "do" "give" "folder" (find-named "folders" first) "device" (find-named "devices" second) "on" t)
                       (say "~A can have it. Accept it there." second))
                      ((is "take-back" 2) (ask "do" "give" "folder" (find-named "folders" first) "device" (find-named "devices" second) "on" nil)
                       (say "New changes no longer go to ~A. It keeps the files it has." second))
                      ((is "accept" 2) (accept-offer first second) (say "Accepted."))
                      ((is "leave-out" 1)
                       (let ((rules (if second
                                        (ask "do" "leave-out" "folder" (find-named "folders" first) "add" (list second))
                                        (ask "do" "rules" "folder" (find-named "folders" first)))))
                         (loop for group across (gethash "groups" rules)
                               when (eq t (gethash "on" group)) do (say "  ~A" (gethash "name" group)))
                         (loop for line across (gethash "lines" rules) do (say "  ~A" line))
                         (say "Left out here now: ~D" (gethash "count" rules))
                         (loop repeat 20 for left across (gethash "left" rules) do (say "    ~A" (gethash "name" left)))))
                      ((is "tell-me" 1)
                       (unless (member first '("on" "off") :test #'string=) (fail "Use tell-me on or tell-me off."))
                       (ask "do" "tell-me" "on" (string= first "on")) (say "Notices are ~A." first))
                      ((is "web" 0) (web first))
                      ((is "name" 1) (ask "do" "rename" "name" first) (say "This device is now ~A." first))
                      ((is "pause" 0) (ask "do" "pause" "on" t) (say "Paused."))
                      ((is "resume" 0) (ask "do" "pause" "on" nil) (say "Running."))
                      (t (fail "Unknown command. Try \"samefold help\".")))))))))

(defun main (arguments)
  (handler-case (progn (apply #'dispatch (or arguments '("status"))) (finish-output) (sb-ext:exit :code 0 :abort t))
    (sb-sys:interactive-interrupt () (sb-ext:exit :code 130 :abort t))
    (error (condition) (format *error-output* "~A~%" condition) (finish-output *error-output*) (sb-ext:exit :code 1 :abort t))))
