;;;; tests.lisp - every connection here is on this machine, with throwaway keys
;;;; SPDX-License-Identifier: AGPL-3.0-or-later
;;;; SPDX-FileCopyrightText: 2026 Glenn Thompson

(defpackage #:samefold/tests (:use #:cl #:samefold #:fiveam))
(in-package #:samefold/tests)

(def-suite :samefold)
(in-suite :samefold)

(defvar *directory*)

(defun fresh (name) (make-device (merge-pathnames (format nil "~A/" name) *directory*)))

(defmacro with-devices ((&rest names) &body body)
  `(let ((*directory* (uiop:ensure-directory-pathname
                       (format nil "~Asamefold-test-~36R/" (uiop:temporary-directory)
                               (random (expt 36 10) (make-random-state t))))))
     (unwind-protect
          (let ,(loop for name in names collect `(,name (fresh ,(string-downcase name)))) ,@body)
       (uiop:delete-directory-tree *directory* :validate t :if-does-not-exist :ignore))))

(defun only (&rest devices)
  "An approval list holding DEVICES."
  (lambda (id) (member id (mapcar #'device-id devices) :test #'equalp)))

(defun outcome (function)
  (handler-case (funcall function) (error (condition) condition)))

(defun in-thread (function)
  (bordeaux-threads:make-thread (lambda () (outcome function))))

(defmacro with-listener ((listener port) &body body)
  `(let* ((,listener (usocket:socket-listen "127.0.0.1" 0 :element-type '(unsigned-byte 8)
                                                          :reuse-address t))
          (,port (usocket:get-local-port ,listener)))
     (declare (ignorable ,port))
     (unwind-protect (progn ,@body) (usocket:socket-close ,listener))))

(defun meet (here there here-approves there-approves here-does there-does)
  "Connect HERE to THERE. Return what each side's function returned or signalled."
  (with-listener (listener port)
    (flet ((side (open does)
             (let ((link (funcall open)))
               (unwind-protect (funcall does link) (close-link link)))))
      (let* ((server (in-thread (lambda () (side (lambda () (accept listener there there-approves))
                                             there-does))))
             (client (outcome (lambda () (side (lambda () (connect "127.0.0.1" port here here-approves))
                                           here-does)))))
        (values client (bordeaux-threads:join-thread server))))))

(defun text (string) (map 'octets #'char-code string))

(test an-id-survives-being-typed
  (with-devices (a)
    (let ((shown (id-string (device-id a))))
      (is (= 64 (length shown)))
      (is (equalp (device-id a) (parse-id shown)))
      (is (equalp (device-id a)
                  (parse-id (substitute #\O #\0 (string-upcase (remove #\- shown))))))
      (signals samefold-error (parse-id (subseq shown 1)))
      (signals samefold-error (parse-id (substitute #\u (char shown 0) shown))))))

(test a-key-is-private-and-never-replaced
  (with-devices (a)
    (declare (ignore a))
    (let ((directory (merge-pathnames "a/" *directory*)))
      (is (= #o600 (logand #o777 (sb-posix:stat-mode
                                  (sb-posix:stat (namestring (merge-pathnames "device.key" directory)))))))
      (signals samefold-error (make-device directory)))))

(test approved-devices-talk
  (with-devices (a b)
    (multiple-value-bind (client server)
        (meet a b (only b) (only a)
              (lambda (link)
                (send-message link 7 (text "hello"))
                (list (link-peer link) (multiple-value-list (receive-message link))
                      (cffi:foreign-funcall "SSL_get_version"
                                            :pointer (cl+ssl::ssl-stream-handle (samefold::link-stream link))
                                            :string)))
              (lambda (link)
                (multiple-value-bind (type content) (receive-message link)
                  (send-message link (1+ type) (reverse content)))
                (link-peer link)))
      (is (equalp (list (device-id b) (list 8 (text "olleh")) "TLSv1.3") client))
      (is (equalp (device-id a) server)))))

(test either-side-can-refuse
  (with-devices (a b other)
    (let ((read 0))
      (flet ((talk (link) (send-message link 1 (text "secret")) (receive-message link))
             (listen-in (link) (receive-message link) (incf read)))
        (multiple-value-bind (client server) (meet a b (only b) (only other) #'talk #'listen-in)
          (is (typep server 'peer-refused))
          (is (typep client 'error)))
        (multiple-value-bind (client server) (meet a b (only other) (only a) #'talk #'listen-in)
          (is (typep client 'peer-refused))
          (is (typep server 'error)))
        (is (zerop read) "nothing was read from a device that was not approved")))))

(defun openssl-client (port &rest arguments)
  (uiop:run-program (list* "timeout" "5" "openssl" "s_client" "-connect" (format nil "127.0.0.1:~D" port)
                           arguments)
                    :input nil :output nil :error-output nil :ignore-error-status t))

(test only-tls-1.3-with-an-ed25519-key-gets-in
  (with-devices (a b)
    (uiop:run-program (list "openssl" "req" "-x509" "-newkey" "rsa:2048" "-noenc" "-subj" "/CN=x"
                            "-keyout" (namestring (merge-pathnames "rsa.key" *directory*))
                            "-out" (namestring (merge-pathnames "rsa.pem" *directory*))))
    (flet ((try (&rest arguments)
             (with-listener (listener port)
               (let ((server (in-thread (lambda () (accept listener b (constantly t))))))
                 (apply #'openssl-client port arguments)
                 (bordeaux-threads:join-thread server))))
           (file (name) (namestring (merge-pathnames name *directory*))))
      (is (typep (try) 'error) "no certificate")
      (is (typep (try "-tls1_2" "-cert" (samefold::certificate-file a) "-key" (samefold::key-file a))
                 'error)
          "TLS 1.2")
      (is (typep (try "-cert" (file "rsa.pem") "-key" (file "rsa.key")) 'peer-refused) "an RSA key")
      (is (typep (try "-cert" (samefold::certificate-file a) "-key" (samefold::key-file a)) 'link)
          "the same client is let in with a proper key, so the refusals mean something"))))

(test a-message-length-is-checked-first
  (with-devices (a b)
    (multiple-value-bind (client server)
        (meet a b (only b) (only a)
              (lambda (link)
                (let ((stream (samefold::link-stream link)))
                  (dotimes (i 4) (write-byte 255 stream))
                  (finish-output stream)
                  (ignore-errors (receive-message link))))
              #'receive-message)
      (declare (ignore client))
      (is (typep server 'bad-message)))))

(test both-screens-show-the-same-code
  (with-devices (a b)
    (let ((codes (loop repeat 3 collect
                   (multiple-value-list (meet a b (constantly t) (constantly t)
                                              #'pairing-code #'pairing-code)))))
      (loop for (here there) in codes
            do (is (stringp here)) (is (= 6 (length here))) (is (equal here there)))
      (is (< 1 (length (remove-duplicates codes :test #'equal))) "and a new one each time"))))

(test someone-in-the-middle-is-visible
  ;; The two devices meet M instead of each other. M can pass their messages on,
  ;; or pair with each of them separately.
  (with-devices (a b m)
    (flet ((attack (in-the-middle)
             (with-listener (for-a port-a)
               (with-listener (for-b port-b)
                 (let* ((yes (constantly t))
                        (b-side (in-thread (lambda () (pairing-code (accept for-b b yes)))))
                        (middle (in-thread (lambda ()
                                             (let ((from-a (accept for-a m yes))
                                                   (to-b (connect "127.0.0.1" port-b m yes)))
                                               (unwind-protect (funcall in-the-middle from-a to-b)
                                                 (close-link from-a) (close-link to-b))))))
                        (a-side (outcome (lambda () (pairing-code (connect "127.0.0.1" port-a a yes))))))
                   (bordeaux-threads:join-thread middle)
                   (values a-side (bordeaux-threads:join-thread b-side)))))))
      (multiple-value-bind (a-code b-code)
          (attack (lambda (from-a to-b)
                    (flet ((relay (from to) (multiple-value-call #'send-message to (receive-message from))))
                      (relay from-a to-b) (relay to-b from-a) (relay from-a to-b))))
        (is (stringp a-code))
        (is (typep b-code 'pairing-failed) "passing messages on breaks the commitment"))
      (multiple-value-bind (a-code b-code)
          (attack (lambda (from-a to-b) (pairing-code from-a) (pairing-code to-b)))
        (is (stringp a-code)) (is (stringp b-code))
        (is (not (equal a-code b-code)) "one in a million runs may match by chance")))))
