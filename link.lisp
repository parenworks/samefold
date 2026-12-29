;;;; link.lisp - an encrypted connection between two devices that know each other
;;;; SPDX-License-Identifier: AGPL-3.0-or-later
;;;; SPDX-FileCopyrightText: 2026 Glenn Thompson

(in-package #:samefold)

(defclass link ()
  ((stream :initarg :stream :reader link-stream)
   (own :initarg :own :reader link-own)
   (peer :initarg :peer :reader link-peer :documentation "The other device's ID, proved by TLS.")
   (socket :initarg :socket :reader link-socket)
   (lock :initform (sb-thread:make-mutex :name "link") :reader link-lock)
   (open-p :initform t :accessor link-open-p)
   (host :initarg :host :initform nil :reader link-host :documentation "The other end's address, as text.")
   (initiator-p :initarg :initiator-p :reader link-initiator-p)))

(defparameter *greeting-limit* 15 "Seconds to finish connecting.")
(defparameter *silence-limit* 300 "Seconds to wait for a message. The other device may be reading a large folder.")
(defparameter *message-limit* 60 "Seconds for the rest of a message, or for one to be sent.")

(define-condition too-slow (samefold-error) ())
(define-condition cut-off (samefold-error) ())

(defmacro within ((seconds) &body body)
  `(handler-case (sb-sys:with-deadline (:seconds ,seconds :override t) ,@body)
     (sb-sys:deadline-timeout () (refuse 'too-slow "The other device stopped answering."))
     ((or cl+ssl::cl+ssl-error stream-error) () (refuse 'cut-off "The connection was lost."))))

;; TLS still proves that the peer holds the private key for the certificate it
;; shows. This only skips the check that a public authority issued it: Samefold
;; compares the key with its own list instead, in SECURE.
(cffi:defcallback accept-self-signed :int ((ok :int) (store :pointer))
  (declare (ignore ok store))
  1)

(defun peer-host (socket)
  (let ((address (ignore-errors (usocket:get-peer-address socket))))
    (typecase address
      (string address)
      (vector (if (= 4 (length address)) (format nil "~{~D~^.~}" (coerce address 'list)) (usocket:host-to-hostname address))))))

;;; Some networks lose large packets and say nothing, most often a private network inside
;;; another one. Small messages still cross, so a connection opens and then stands still.
;;; This keeps every packet small, in both directions, for about 1% more to send. It has to
;;; be set before the connection opens, and USOCKET leaves no other moment for it.

(defparameter *packet* 1100 "The most bytes to put in one packet.")
(defconstant +tcp+ 6)

(defun use-small-packets (socket)
  (cffi:with-foreign-object (size :int)
    (setf (cffi:mem-ref size :int) *packet*)
    (cffi:foreign-funcall "setsockopt" :int (sb-bsd-sockets:socket-file-descriptor socket) :int +tcp+ :int 2 ; TCP_MAXSEG
                                       :pointer size :uint 4 :int)))

(defvar *connecting* nil)
(defmethod sb-bsd-sockets:socket-connect :before ((socket sb-bsd-sockets:inet-socket) &rest where)
  (declare (ignore where))
  (when *connecting* (use-small-packets socket)))

(defun socket-facts (link)
  "What Linux knows about the connection, as numbers, or NIL. See struct tcp_info."
  (sb-thread:with-mutex ((link-lock link))
    (when (link-open-p link)
      (cffi:with-foreign-objects ((facts :uint32 26) (size :uint32))
        (setf (cffi:mem-ref size :uint32) 104)
        (when (zerop (cffi:foreign-funcall "getsockopt" :int (sb-bsd-sockets:socket-file-descriptor (usocket:socket (link-socket link)))
                                                        :int +tcp+ :int 11 :pointer facts :pointer size :int)) ; TCP_INFO
          (loop for i below 26 collect (cffi:mem-aref facts :uint32 i)))))))

(defun quiet-for (link)
  "Seconds since anything arrived from the other device, even word that it got something."
  (let ((facts (socket-facts link)))
    (if facts (floor (min (nth 13 facts) (nth 14 facts)) 1000) 0)))

(defun secure (whole device initiator-p approved-p &aux (socket (usocket:socket-stream whole)))
  (let ((context (cl+ssl:make-context
                  :min-proto-version cl+ssl::+tls1-3-version+
                  :session-cache-mode cl+ssl:+ssl-sess-cache-off+
                  :verify-location nil
                  :verify-mode (logior cl+ssl:+ssl-verify-peer+
                                       cl+ssl:+ssl-verify-fail-if-no-peer-cert+)
                  :verify-callback 'accept-self-signed
                  :certificate-chain-file (certificate-file device)
                  :private-key-file (key-file device)))
        (stream nil) (ready nil))
    (unwind-protect
         (within (*greeting-limit*)
           (cl+ssl:with-global-context (context :auto-free-p t)
             (setf stream (if initiator-p
                              (cl+ssl:make-ssl-client-stream socket :verify nil)
                              (cl+ssl:make-ssl-server-stream socket)))
             (let* ((x509 (cl+ssl:ssl-stream-x509-certificate stream))
                    (peer (unwind-protect (certificate-id x509) (cl+ssl:x509-free x509))))
               (when (equalp peer (device-id device))
                 (refuse 'peer-refused "That is this device."))
               (unless (funcall approved-p peer)
                 (refuse 'peer-refused "Device ~A is not approved." (id-string peer)))
               (setf ready t)
               (make-instance 'link :stream stream :socket whole :host (peer-host whole) :own (device-id device)
                                    :peer peer :initiator-p initiator-p))))
      (unless ready
        (ignore-errors (close (or stream socket) :abort t))))))

(defun connect (host port device approved-p)
  "Connect to HOST:PORT as DEVICE and return a link.
APPROVED-P is called with the other device's ID before any message is read or
sent, and the connection closes unless it returns true."
  (secure (handler-case (let ((*connecting* t)) (usocket:socket-connect host port :element-type '(unsigned-byte 8) :timeout 10))
            ((or usocket:socket-condition usocket:ns-condition) ()
              (refuse 'cut-off "No answer from ~A port ~D." host port)))
          device t approved-p))

(defun accept (listener device approved-p)
  "Wait for a connection on the usocket LISTENER. Otherwise like CONNECT."
  (welcome (usocket:socket-accept listener :element-type '(unsigned-byte 8)) device approved-p))

(defun welcome (socket device approved-p)
  "Turn SOCKET, a connection that has just come in, into a link."
  (secure socket device nil approved-p))

(defun close-link (link)
  "Only the thread that uses LINK may call this."
  (sb-thread:with-mutex ((link-lock link)) (setf (link-open-p link) nil))
  (ignore-errors (close (link-stream link))))

(defun interrupt-link (link)
  "End LINK from another thread. Whoever is using it finds the connection lost.
Closing it here instead would free memory that OpenSSL is still reading."
  (sb-thread:with-mutex ((link-lock link))
    (when (link-open-p link)
      (ignore-errors (sb-bsd-sockets:socket-shutdown (usocket:socket (link-socket link)) :direction :io)))))

;;; A message is a four-byte length, a one-byte type and its content.

(defparameter *largest-message* (* 1024 1024))

(defun send-message (link type content)
  (let ((size (1+ (length content))) (stream (link-stream link)))
    (when (> size *largest-message*) (refuse 'bad-message "Message too large to send."))
    (within (*message-limit*)
      (loop for shift in '(24 16 8 0) do (write-byte (ldb (byte 8 shift) size) stream))
      (write-byte type stream)
      (write-sequence content stream)
      (finish-output stream))))

(defun receive-message (link)
  "Return the next message's type and content. The length is checked before
anything is allocated for it."
  (let* ((stream (link-stream link)) (size 0))
    (flet ((next () (or (read-byte stream nil) (refuse 'cut-off "The connection was lost."))))
      (setf size (within (*silence-limit*) (next)))
      (dotimes (i 3) (setf size (+ (ash size 8) (within (*message-limit*) (next)))))
      (unless (<= 1 size *largest-message*)
        (refuse 'bad-message "Message length ~D is out of range." size))
      (within (*message-limit*)
        (let ((type (next)) (content (make-array (1- size) :element-type '(unsigned-byte 8))))
          (unless (= (read-sequence content stream) (1- size))
            (refuse 'cut-off "The connection was lost."))
          (values type content))))))
