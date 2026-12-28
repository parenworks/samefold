;;;; device.lisp - a device's own key, and the ID made from it
;;;; SPDX-License-Identifier: AGPL-3.0-or-later
;;;; SPDX-FileCopyrightText: 2026 Glenn Thompson

(defpackage #:samefold
  (:use #:cl)
  (:export #:octets #:make-device #:open-device #:device-id #:id-string #:parse-id
           #:link #:link-peer #:link-initiator-p #:connect #:accept #:close-link
           #:send-message #:receive-message #:pairing-code
           #:share-folder #:shared-p #:open-disk #:close-disk #:open-replica #:exchange #:scan #:skipped
           #:samefold-error #:folder-missing #:many-deletions #:peer-refused #:bad-message #:pairing-failed))
(in-package #:samefold)

(deftype octets () '(simple-array (unsigned-byte 8) (*)))

(define-condition samefold-error (error)
  ((reason :initarg :reason :reader reason))
  (:report (lambda (condition stream) (write-string (reason condition) stream))))
(define-condition peer-refused (samefold-error) ())
(define-condition bad-message (samefold-error) ())
(define-condition pairing-failed (samefold-error) ())

(defun refuse (type control &rest arguments)
  (error type :reason (apply #'format nil control arguments)))

(defun random-bytes (count)
  "Fresh random bytes from the system. A generator kept in memory would be saved
with a built program, and every start would then repeat the same numbers."
  (with-open-file (in "/dev/urandom" :element-type '(unsigned-byte 8))
    (let ((bytes (make-array count :element-type '(unsigned-byte 8))))
      (unless (= count (read-sequence bytes in)) (refuse 'samefold-error "No random numbers available."))
      bytes)))

(defun unix-time () (- (get-universal-time) 2208988800))

(defun random-name () (ironclad:byte-array-to-hex-string (random-bytes 12)))

(defclass device ()
  ((certificate :initarg :certificate :reader certificate-file)
   (key :initarg :key :reader key-file)
   (id :initarg :id :reader device-id :documentation "SHA-256 of the Ed25519 public key."))
  (:documentation "This device: its private key, and the self-signed certificate TLS needs to carry the public one."))

(defconstant +ed25519+ 1087 "OpenSSL's number for an Ed25519 key.")

(defun certificate-id (x509)
  "The device ID in the certificate X509: SHA-256 of its raw Ed25519 public key.
The key decides the ID, not the certificate, so a certificate can be replaced.
Any other kind of key is refused."
  (let ((key (cffi:foreign-funcall "X509_get0_pubkey" :pointer x509 :pointer)))
    (unless (and (not (cffi:null-pointer-p key))
                 (= +ed25519+ (cffi:foreign-funcall "EVP_PKEY_get_id" :pointer key :int)))
      (refuse 'peer-refused "The other device did not present an Ed25519 key.")))
  (let ((digest (make-array 32 :element-type '(unsigned-byte 8))))
    (cffi:with-foreign-objects ((buffer :unsigned-char 64) (size :unsigned-int))
      (unless (and (= 1 (cffi:foreign-funcall "X509_pubkey_digest" :pointer x509
                                              :pointer (cffi:foreign-funcall "EVP_sha256" :pointer)
                                              :pointer buffer :pointer size :int))
                   (= 32 (cffi:mem-ref size :unsigned-int)))
        (refuse 'peer-refused "The other device's key could not be read."))
      (dotimes (i 32 digest)
        (setf (aref digest i) (cffi:mem-aref buffer :unsigned-char i))))))

(defun open-device (directory)
  "Read the device kept in DIRECTORY."
  (let* ((certificate (namestring (merge-pathnames "device.pem" directory)))
         (x509 (cl+ssl::x509-cert-from-pem (uiop:read-file-string certificate))))
    (unwind-protect
         (make-instance 'device :certificate certificate
                                  :key (namestring (merge-pathnames "device.key" directory))
                                  :id (certificate-id x509))
      (cl+ssl:x509-free x509))))

(defun make-device (directory)
  "Make a new key in DIRECTORY, readable only by its owner, and return the device.
An existing key is never replaced: that would make this a different device."
  (ensure-directories-exist directory)
  (let ((key (namestring (merge-pathnames "device.key" directory)))
        (certificate (namestring (merge-pathnames "device.pem" directory))))
    (when (or (probe-file key) (probe-file certificate))
      (refuse 'samefold-error "~A already holds a device key." directory))
    (sb-posix:chmod (namestring directory) #o700)
    (uiop:run-program (list "openssl" "req" "-x509" "-newkey" "ed25519" "-noenc" "-days" "36500"
                            "-subj" "/CN=samefold" "-keyout" key "-out" certificate)
                      :output nil :error-output nil)
    (sb-posix:chmod key #o600)
    (open-device directory)))

;;; Crockford's base 32 leaves out the letters easily mistaken for others.
(defparameter *alphabet* "0123456789abcdefghjkmnpqrstvwxyz")

(defun id-string (id)
  "The device ID as text to show and copy: 13 groups of four."
  (let ((number (ash (ironclad:octets-to-integer id) 4)))
    (with-output-to-string (out)
      (loop for i from 51 downto 0
            do (write-char (char *alphabet* (ldb (byte 5 (* 5 i)) number)) out)
               (when (and (plusp i) (zerop (mod i 4))) (write-char #\- out))))))

(defun parse-id (text)
  "Read a device ID as a person might type it, or refuse it."
  (let ((number 0) (count 0))
    (loop for char across (string-downcase text)
          for value = (position (case char (#\o #\0) ((#\i #\l) #\1) (t char)) *alphabet*)
          do (cond (value (setf number (+ (ash number 5) value)) (incf count))
                   ((find char "- ") nil)
                   (t (refuse 'samefold-error "~S is not part of a device ID." char))))
    (unless (and (= count 52) (zerop (ldb (byte 4 0) number)))
      (refuse 'samefold-error "That is not a complete device ID."))
    (ironclad:integer-to-octets (ash number -4) :n-bits 256)))
