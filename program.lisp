;;;; program.lisp - one shared folder between two computers, from the command line
;;;; SPDX-License-Identifier: AGPL-3.0-or-later
;;;; SPDX-FileCopyrightText: 2026 Glenn Thompson

(defpackage #:samefold/program
  (:use #:cl #:samefold)
  (:export #:main #:say #:describe-change #:run-and-exit))
(in-package #:samefold/program)

(defparameter *port* 21520)

(defun say (control &rest arguments) (format t "~?~%" control arguments) (finish-output))

(defun describe-change (&optional who)
  (lambda (what entry &aux (name (samefold::entry-name entry)))
    (say "  ~@[~7A ~]~A" who (ecase what
                               (:changed-here (format nil "you changed ~A" name))
                               (:deleted-here (format nil "you deleted ~A" name))
                               (:received (format nil "received ~A" name))
                               (:deleted (format nil "removed ~A, and kept a copy" name))
                               (:conflict (format nil "found two versions of ~A, and kept both" name))))))

(defun run-and-exit (function)
  (handler-case (uiop:quit (if (funcall function) 0 1))
    (sb-sys:interactive-interrupt () (say "Stopped.") (uiop:quit 0))
    (error (condition) (say "~A" condition) (uiop:quit 1))))

;;; ------------------------------------------------------------ what this device remembers

(defun home (&optional (name ""))
  (merge-pathnames name (uiop:ensure-directory-pathname
                         (or (uiop:getenvp "SAMEFOLD_HOME")
                             (merge-pathnames ".local/share/samefold/" (user-homedir-pathname))))))

(defun lines (name) (and (probe-file (home name)) (uiop:read-file-lines (home name) :external-format :utf-8)))

(defun this-device ()
  (unless (probe-file (home "device.key"))
    (error 'samefold-error :reason "Run \"samefold setup FOLDER\" first."))
  (open-device (home)))

(defun approved () (mapcar #'parse-id (lines "approved")))
(defun approved-p (id) (member id (approved) :test #'equalp))

(defun approve (id)
  (unless (approved-p id)
    (with-open-file (out (home "approved") :direction :output :if-exists :append :if-does-not-exist :create)
      (write-line (id-string id) out))))

(defun setup (folder)
  (when (lines "folder") (error 'samefold-error :reason "This computer already shares a folder."))
  (unless (probe-file (home "device.key")) (make-device (home)))
  (let ((root (if (shared-p folder)
                  (sb-ext:native-namestring (uiop:ensure-directory-pathname folder))
                  (share-folder folder))))
    (with-open-file (out (home "folder") :direction :output :external-format :utf-8) (write-line root out))
    (say "Sharing ~A" root)
    (say "This device is ~A" (id-string (device-id (this-device))))
    t))

;;; ------------------------------------------------------------ the shared folder

(defvar *folder* nil "The open folder, as (DISK . REPLICA).")

(defun open-folder ()
  (or *folder*
      (let ((disk (open-disk (or (first (lines "folder"))
                                 (error 'samefold-error :reason "Run \"samefold setup FOLDER\" first.")))))
        (handler-bind ((error (lambda (condition) (declare (ignore condition)) (close-disk disk))))
          (setf *folder* (cons disk (open-replica disk :report (describe-change))))))))

(defun close-folder ()
  (when *folder* (close-disk (car (shiftf *folder* nil)))))

(defvar *said* nil)

(defun exchange-over (link allow-deletions)
  "Return true if this side dealt with every change. After an error the folder is
opened again, which finishes or undoes whatever was interrupted."
  (let ((good nil))
    (unwind-protect
         (destructuring-bind (disk . replica) (open-folder)
           (let ((complete (exchange link replica :allow-deletions allow-deletions))
                 (skipped (loop for name being the hash-keys of (skipped disk) using (hash-value why)
                                collect (format nil "~A: ~A" name why))))
             (setf good t)
             (unless complete (say "  Some files could not be brought in. They will be tried again."))
             (unless (equal skipped *said*)
               (dolist (line (setf *said* skipped)) (say "  not shared: ~A" line)))
             complete))
      (unless good (close-folder)))))

;;; ------------------------------------------------------------ meeting the other device

(defun address (text)
  "The host and port in HOST or HOST:PORT."
  (let ((colon (position #\: text :from-end t)))
    (if (and colon (= 1 (count #\: text)))
        (values (subseq text 0 colon)
                (or (ignore-errors (parse-integer text :start (1+ colon)))
                    (error 'samefold-error :reason "The port must be a number.")))
        (values (string-trim "[]" text) *port*))))

(defmacro with-link ((link open) &body body)
  `(let ((,link ,open)) (unwind-protect (progn ,@body) (close-link ,link))))

(defun compare-codes (link)
  (let ((code (pairing-code link)))
    (say "This screen shows   ~A ~A" (subseq code 0 3) (subseq code 3))
    (format t "Does the other device show the same digits? [y/N] ")
    (finish-output)
    (cond ((member (read-line *standard-input* nil "") '("y" "yes") :test #'string-equal)
           (approve (link-peer link))
           (say "Approved ~A" (id-string (link-peer link)))
           t)
          (t (say "Not approved.") nil))))

(defun call-with-listener (where function)
  (multiple-value-bind (host port) (address where)
    (let ((listener (usocket:socket-listen host port :element-type '(unsigned-byte 8) :reuse-address t)))
      (unwind-protect (progn (say "Listening on ~A port ~D." host port) (funcall function listener))
        (usocket:socket-close listener)))))

(defun listen-for-one (where)
  (let ((device (this-device)))
    (call-with-listener where (lambda (listener)
                                (with-link (link (accept listener device (constantly t)))
                                  (compare-codes link))))))

(defun listen-always (where)
  (let ((device (this-device)))
    (open-folder)
    (call-with-listener
     where
     (lambda (listener)
       (loop (handler-case (with-link (link (accept listener device #'approved-p)) (exchange-over link nil))
               (folder-missing (condition) (error condition))
               (error (condition) (say "  Stopped: ~A" condition))))))))

(defun reach (where)
  (multiple-value-bind (host port) (address where) (connect host port (this-device) #'approved-p)))

(defun pair-with (where)
  (multiple-value-bind (host port) (address where)
    (with-link (link (connect host port (this-device) (constantly t))) (compare-codes link))))

(defun sync-once (where allow-deletions)
  (let ((complete (with-link (link (reach where)) (exchange-over link allow-deletions))))
    (when complete (say "This folder has everything the other device had."))
    complete))

(defun watch (where)
  (open-folder)
  (say "Keeping this folder the same as the one on ~A. Press Ctrl-C to stop." where)
  (let ((trouble nil))
    (loop
      (handler-case (progn (with-link (link (reach where)) (exchange-over link nil))
                           (when trouble (say "  Connected again."))
                           (setf trouble nil))
        (folder-missing (condition) (error condition))
        (error (condition)
          (let ((text (princ-to-string condition)))
            (unless (equal text trouble) (say "  ~A" (setf trouble text))))))
      (sleep (if trouble 10 3)))))

(defun main (&optional (command "") argument &rest options)
  (run-and-exit
   (lambda ()
     (flet ((option (name) (member name options :test #'string=)))
       (cond ((and (equal command "setup") argument) (setup argument))
             ((equal command "id") (say "~A" (id-string (device-id (this-device)))) t)
             ((and (equal command "listen") argument) (if (option "--pair") (listen-for-one argument) (listen-always argument)))
             ((and (equal command "pair") argument) (pair-with argument))
             ((and (equal command "sync") argument) (sync-once argument (option "--allow-deletions")))
             ((and (equal command "watch") argument) (watch argument))
             (t (say "Commands: setup FOLDER, id, listen ADDRESS [--pair], pair ADDRESS, sync ADDRESS, watch ADDRESS")
                nil))))))
