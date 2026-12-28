;;;; pairing.lisp - the code two people compare before approving a device
;;;; SPDX-License-Identifier: AGPL-3.0-or-later
;;;; SPDX-FileCopyrightText: 2026 Glenn Thompson

;;; A short code computed from the two keys alone is not safe. Someone in the
;;; middle can make keys until the codes on both screens match. So each side adds
;;; a random number, and the side that connected fixes its number before it sees
;;; the other. Someone in the middle then gets one guess in a million, and a
;;; failed guess shows two different codes.

(in-package #:samefold)

(defconstant +commitment+ 1)
(defconstant +reply+ 2)
(defconstant +opening+ 3)

(defun digest (label &rest parts)
  (apply #'ironclad:digest-sequence
         (list :sha256 (apply #'concatenate 'octets
                              (map 'octets #'char-code label) parts))))

(defun commitment (first second number) (digest "samefold 0 commitment" first second number))

(defun code (first second number-1 number-2)
  (format nil "~6,'0D" (mod (ironclad:octets-to-integer
                             (digest "samefold 0 pairing code" first second number-1 number-2))
                            1000000)))

(defun pairing-code (link)
  "Exchange random numbers over LINK and return the six digits to show.
People on both devices must see the same digits before either approves."
  (flet ((expect (wanted)
           (multiple-value-bind (type content) (receive-message link)
             (unless (and (= type wanted) (= (length content) 32))
               (refuse 'pairing-failed "Unexpected message while pairing."))
             content)))
    (let ((mine (ironclad:random-data 32)) (own (link-own link)) (peer (link-peer link)))
      (if (link-initiator-p link)
          (progn
            (send-message link +commitment+ (commitment own peer mine))
            (let ((theirs (expect +reply+)))
              (send-message link +opening+ mine)
              (code own peer mine theirs)))
          (let ((promised (expect +commitment+)))
            (send-message link +reply+ mine)
            (let ((theirs (expect +opening+)))
              (unless (equalp promised (commitment peer own theirs))
                (refuse 'pairing-failed "The other device changed its number. Do not approve it."))
              (code peer own theirs mine)))))))
