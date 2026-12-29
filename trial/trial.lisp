;;;; trial.lisp - two shared folders on one computer, to try things out by hand
;;;; SPDX-License-Identifier: AGPL-3.0-or-later
;;;; SPDX-FileCopyrightText: 2026 Glenn Thompson

(defpackage #:samefold/trial (:use #:cl #:samefold)
  (:export #:main))
(in-package #:samefold/trial)

(defparameter *names* '("Desktop" "Laptop"))
(defvar *said* nil "What was last said about files that cannot be shared.")

(defun below (directory name)
  (concatenate 'string (sb-ext:native-namestring (uiop:ensure-directory-pathname directory)) name "/"))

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

(defun both (devices function)
  "Connect the two devices over TLS on this computer and run FUNCTION on both ends."
  (let ((listener (usocket:socket-listen "127.0.0.1" 0 :element-type '(unsigned-byte 8))))
    (flet ((only (device) (lambda (id) (equalp id (device-id device))))
           (run (link index) (unwind-protect (funcall function link index) (close-link link))))
      (unwind-protect
           (destructuring-bind (first second) devices
             (let* ((port (usocket:get-local-port listener))
                    (other (sb-thread:make-thread
                            (lambda () (handler-case (run (accept listener second (only first)) 1)
                                         (error (condition) condition)))))
                    (here (handler-case (run (connect "127.0.0.1" port first (only second)) 0)
                            (error (condition) condition)))
                    (there (sb-thread:join-thread other)))
               (list here there)))
        (usocket:socket-close listener)))))

(defun devices (directory)
  (loop for name in *names* collect (open-device (below directory (format nil ".devices/~A" name)))))

(defun setup (directory)
  (dolist (name *names*)
    (make-device (below directory (format nil ".devices/~A" name)))
    (share-folder (below directory name)))
  (let ((codes (both (devices directory) (lambda (link index) (declare (ignore index)) (pairing-code link)))))
    (say "Desktop shows ~A and Laptop shows ~A.~:[ They differ. Stop here.~; They match.~]"
         (first codes) (second codes) (equal (first codes) (second codes)))))

(defun sync (directory allow-deletions)
  "Bring the two folders together once. Return true if it all went well."
  (let ((disks '()))
    (unwind-protect
         (let* ((replicas (loop for name in *names*
                                for disk = (open-disk (below directory name))
                                do (push disk disks)
                                collect (open-replica disk :report (describe-change name))))
                (results (both (devices directory)
                               (lambda (link index)
                                 (exchange link (nth index replicas) :allow-deletions allow-deletions))))
                (skipped (loop for disk in disks for name in (reverse *names*)
                               nconc (loop for file being the hash-keys of (skipped disk) using (hash-value why)
                                           collect (format nil "~A/~A (~(~A~))" name file why)))))
           (let ((problem (or (find-if (lambda (r) (typep r 'many-deletions)) results)
                              (find-if (lambda (r) (typep r 'error)) results))))
             (when problem (say "  Stopped: ~A" problem))
             (when (and (null problem) (member nil results))
               (say "  Some files could not be brought in. They will be tried again next time."))
             (unless (equal skipped *said*)
               (dolist (line (setf *said* skipped)) (say "  not shared: ~A" line)))
             (and (null problem) (every #'identity results))))
      (mapc #'close-disk disks))))

(defun main (command directory &rest options)
  (run-and-exit
   (lambda ()
     (cond ((equal command "setup") (setup directory) t)
           ((equal command "sync")
            (let ((good (sync directory (member "--allow-deletions" options :test #'string=))))
              (say (if good "The folders are the same." "The folders may still differ."))
              good))
           ((equal command "watch")
            (say "Keeping the two folders the same. Press Ctrl-C to stop.")
            (loop (sync directory nil) (sleep 2)))
           (t (say "Unknown command ~A" command) nil)))))
