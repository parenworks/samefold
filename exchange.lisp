;;;; exchange.lisp - bringing two folders together over a link
;;;; SPDX-License-Identifier: AGPL-3.0-or-later
;;;; SPDX-FileCopyrightText: 2026 Glenn Thompson

;;; The side that connected asks first, then answers. Only the asking side
;;; changes its files, so the two never wait for each other.

(in-package #:samefold)

(defconstant +ask+ 10)
(defconstant +changes+ 11)
(defconstant +want+ 12)
(defconstant +block+ 13)
(defconstant +your-turn+ 14)

(defparameter *block-size* (* 512 1024))
(defparameter *batch-size* 500 "Entries in one message.")

(defun send-value (link type value) (send-message link type (encode value)))

(defun receive-value (link wanted)
  (multiple-value-bind (type content) (receive-message link)
    (unless (= type wanted) (refuse 'bad-message "Message ~D came when ~D was expected." type wanted))
    (decode content)))

(defun check-shape (value &rest types)
  (unless (and (listp value) (= (length value) (length types)) (every #'typep value types))
    (refuse 'bad-message "A message with the wrong parts."))
  value)

(defun ask-changes (link position)
  (send-value link +ask+ (if position (list (car position) (cdr position)) (list "" 0)))
  (loop with entries = '()
        for (more id number items) = (check-shape (receive-value link +changes+) 'integer 'string 'integer 'list)
        do (setf entries (nconc entries (mapcar #'list-entry items)))
           (when (> (length entries) 1000000) (refuse 'bad-message "Too many files."))
        while (= more 1)
        finally (unless (<= 1 (length id) 64) (refuse 'bad-message "A record with no ID."))
                (return (values entries (cons id number)))))

(defun fetch-content (link hash)
  "The content for HASH, or NIL if the other device no longer has it."
  (let ((content nil) (at 0))
    (loop
      (send-value link +want+ (list hash at))
      (destructuring-bind (found size part)
          (check-shape (receive-value link +block+) 'integer 'integer 'octets)
        (when (zerop found) (return nil))
        (unless content
          (when (> size *largest-file*) (refuse 'bad-message "A file larger than allowed."))
          (setf content (make-array size :element-type '(unsigned-byte 8))))
        (when (or (/= size (length content)) (> (+ at (length part)) size)
                  (and (zerop (length part)) (< at size)))
          (refuse 'bad-message "A block that does not fit its file."))
        (replace content part :start1 at)
        (incf at (length part))
        (when (= at size) (return content))))))

(defun answer (link replica)
  "Answer the other device until it says it is this one's turn."
  (let ((held-hash nil) (held nil))
    (loop
      (multiple-value-bind (type content) (receive-message link)
        (let ((value (decode content)))
          (cond ((= type +your-turn+) (return))
                ((= type +ask+)
                 (destructuring-bind (id number) (check-shape value 'string 'integer)
                   (scan replica)
                   (multiple-value-bind (entries position) (changes-since replica (cons id number))
                     (loop for items = (loop repeat *batch-size* while entries collect (entry-list (pop entries)))
                           do (send-value link +changes+ (list (if entries 1 0) (car position) (cdr position) items))
                           while entries))))
                ((= type +want+)
                 (destructuring-bind (hash at) (check-shape value 'string 'integer)
                   (unless (equal hash held-hash)
                     (setf held (content-of replica hash) held-hash (and held hash)))
                   (send-value link +block+
                               (if (and held (<= at (length held)))
                                   (list 1 (length held) (subseq held at (min (length held) (+ at *block-size*))))
                                   (list 0 0 (make-array 0 :element-type '(unsigned-byte 8)))))))
                (t (refuse 'bad-message "Message ~D is not known." type))))))))

(defun exchange (link replica &key allow-deletions)
  "Bring both folders together. Return true if this side dealt with every change."
  (let ((peer (id-string (link-peer link))) (complete nil))
    (flet ((bring-in ()
             (setf complete (pull replica peer (lambda (position) (ask-changes link position))
                                  (lambda (hash) (fetch-content link hash))
                                  :allow-deletions allow-deletions))
             (send-value link +your-turn+ '())))
      (cond ((link-initiator-p link) (bring-in) (answer link replica))
            (t (answer link replica) (bring-in))))
    complete))
