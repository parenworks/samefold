;;;; encoding.lisp - numbers, text, bytes and lists as bytes, and back
;;;; SPDX-License-Identifier: AGPL-3.0-or-later
;;;; SPDX-FileCopyrightText: 2026 Glenn Thompson

;;; A value is a tag byte and a number in base 128, low digits first. For text,
;;; bytes and lists the number is the length, and the content follows. The Lisp
;;; reader is never used on data from a disk record or another device.

(in-package #:samefold)

(defconstant +number+ 0)
(defconstant +text+ 1)
(defconstant +bytes+ 2)
(defconstant +list+ 3)

(defun encode (value)
  (let ((out (make-array 256 :element-type '(unsigned-byte 8) :adjustable t :fill-pointer 0)))
    (labels ((head (tag number)
               (vector-push-extend tag out)
               (loop (multiple-value-bind (rest digit) (floor number 128)
                       (vector-push-extend (if (zerop rest) digit (+ digit 128)) out)
                       (when (zerop rest) (return))
                       (setf number rest))))
             (append-bytes (bytes)
               (let* ((start (fill-pointer out)) (end (+ start (length bytes))))
                 (when (> end (array-dimension out 0)) (setf out (adjust-array out (* 2 end))))
                 (setf (fill-pointer out) end)
                 (replace out bytes :start1 start)))
             (put (value)
               (etypecase value
                 ((integer 0) (head +number+ value))
                 (string (let ((bytes (sb-ext:string-to-octets value :external-format :utf-8)))
                           (head +text+ (length bytes))
                           (append-bytes bytes)))
                 (octets (head +bytes+ (length value)) (append-bytes value))
                 (list (head +list+ (length value)) (mapc #'put value)))))
      (put value))
    (coerce out 'octets)))

(defun decode (bytes)
  "The value in BYTES, which must hold one value and nothing more."
  (let ((at 0) (end (length bytes)))
    (labels ((bad () (refuse 'bad-message "Data that does not follow the format."))
             (next () (if (< at end) (prog1 (aref bytes at) (incf at)) (bad)))
             (digits ()
               (loop with number = 0
                     for shift from 0 to 63 by 7
                     for byte = (next)
                     do (setf number (logior number (ash (logand byte 127) shift)))
                        (when (< byte 128)
                          (when (and (zerop byte) (plusp shift)) (bad))
                          (return number))
                     finally (bad)))
             (part (length)
               (when (> length (- end at)) (bad))
               (prog1 (subseq bytes at (+ at length)) (incf at length)))
             (get-value (depth)
               (let ((tag (next)) (number (digits)))
                 (cond ((= tag +number+) number)
                       ((= tag +text+)
                        (handler-case (sb-ext:octets-to-string (part number) :external-format :utf-8)
                          (sb-int:character-decoding-error () (bad))))
                       ((= tag +bytes+) (part number))
                       ((and (= tag +list+) (< depth 6) (<= number (- end at)))
                        (loop repeat number collect (get-value (1+ depth))))
                       (t (bad))))))
      (prog1 (get-value 0) (unless (= at end) (bad))))))

(defun entry-list (entry)
  (list (entry-name entry) (or (entry-hash entry) "") (entry-time entry) (entry-size entry) (entry-by entry)
        (loop for (device . count) in (entry-edits entry) collect (list device count))))

(defun list-entry (list)
  "The entry in LIST, or a refusal if any part of it is not what it should be."
  (flet ((check (true) (unless true (refuse 'bad-message "A file entry that is not valid."))))
    (check (and (listp list) (= 6 (length list))))
    (destructuring-bind (name hash time size by edits) list
      (check (and (stringp name) (<= (length name) 1000) (safe-name-p name)))
      (check (and (stringp hash)
                  (or (string= hash "")
                      (and (= 64 (length hash)) (every (lambda (c) (find c "0123456789abcdef")) hash)))))
      (check (and (typep size '(integer 0 #.(ash 1 60))) (stringp by) (<= (length by) 64)))
      (check (and (typep time '(integer 0 #.(ash 1 40))) (consp edits) (<= (length edits) 1000)))
      (loop for (edit . rest) on edits
            do (check (and (listp edit) (= 2 (length edit)) (stringp (first edit))
                           (<= 1 (length (first edit)) 64)
                           (typep (second edit) '(integer 1 #.(ash 1 60)))
                           (or (null rest)
                               (and (listp (first rest)) (stringp (first (first rest)))
                                    (string< (first edit) (first (first rest))))))))
      (make-entry :name name :hash (if (string= hash "") nil hash) :time time :size size :by by
                  :edits (loop for (device count) in edits collect (cons device count))))))
