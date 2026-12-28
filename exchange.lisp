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
(defconstant +trouble+ 15)

(define-condition trouble-there (samefold-error) ())

(deftype link-trouble () "Conditions after which the connection cannot be used."
  '(or cut-off too-slow bad-message peer-refused))

(defparameter *block-size* (* 512 1024))
(defparameter *batch-size* 500 "Entries in one message.")

(defvar *moved* nil "A function told how many bytes of files have just crossed.")
(defun moved (part) (when *moved* (funcall *moved* (length part))))

(defun send-value (link type value) (send-message link type (encode value)))

(defun receive-value (link wanted)
  (multiple-value-bind (type content) (receive-message link)
    (unless (= type wanted) (refuse 'bad-message "Message ~D came when ~D was expected." type wanted))
    (decode content)))

(defun check-shape (value &rest types)
  (unless (and (listp value) (= (length value) (length types)) (every #'typep value types))
    (refuse 'bad-message "A message with the wrong parts."))
  value)

(defun receive-changes (link)
  (multiple-value-bind (type content) (receive-message link)
    (cond ((= type +changes+) (decode content))
          ((= type +trouble+) (refuse 'trouble-there "The other device cannot use this folder just now."))
          (t (refuse 'bad-message "Message ~D came when changes were expected." type)))))

(defun ask-changes (link position)
  (send-value link +ask+ (if position (list (car position) (cdr position)) (list "" 0)))
  (loop with entries = '()
        for (more id number items) = (check-shape (receive-changes link) 'integer 'string 'integer 'list)
        do (setf entries (nconc entries (mapcar #'list-entry items)))
           (when (> (length entries) 1000000) (refuse 'bad-message "Too many files."))
        while (= more 1)
        finally (unless (<= 1 (length id) 64) (refuse 'bad-message "A record with no ID."))
                (return (values entries (cons id number)))))

(defparameter *blocks-ahead* 8 "Blocks of one large file asked for at once.")

(defun fetch-contents (link hashes)
  "The content for each of HASHES, or NIL where the other device no longer has it.
Every first block is asked for before any is read, so a slow connection waits once
for all of them. The other device answers in the order it was asked."
  (let ((sizes '()) (contents '()))
    (flet ((ask (hash at) (send-value link +want+ (list hash at)))
           (next-block (hash at)
             (destructuring-bind (found size part)
                 (check-shape (receive-value link +block+) 'integer 'integer 'octets)
               (unless (or (zerop found)
                           (and (<= (+ at (length part)) size)
                                (= (length part) (min *block-size* (- size at)))))
                 (refuse 'bad-message "A block that does not fit its file, ~A." hash))
               (moved part)
               (values (and (plusp found) part) size))))
      (dolist (hash hashes) (ask hash 0))
      (dolist (hash hashes)
        (multiple-value-bind (part size) (next-block hash 0) (push part contents) (push size sizes)))
      (loop for hash in hashes for first in (nreverse contents) for size in (nreverse sizes)
            collect
            (cond ((or (null first) (= (length first) size)) first)
                  ((> size *largest-file*) (refuse 'bad-message "A file larger than allowed."))
                  (t (let ((content (replace (make-array size :element-type '(unsigned-byte 8)) first))
                           (asked *block-size*) (read *block-size*) (whole t))
                       (loop while (< read size)
                             do (loop while (and (< asked size) (< (- asked read) (* *blocks-ahead* *block-size*)))
                                      do (ask hash asked) (incf asked *block-size*))
                                (multiple-value-bind (part now) (next-block hash read)
                                  (if (and part (= now size)) (replace content part :start1 read) (setf whole nil)))
                                (incf read *block-size*))
                       (and whole content))))))))

(defun answer (link replica problem)
  "Answer the other device until it says it is this one's turn. PROBLEM is called
with an error that only concerns this folder."
  (let ((held-hash nil) (held nil))
    (loop
      (multiple-value-bind (type content) (receive-message link)
        (let ((value (decode content)))
          (cond ((= type +your-turn+) (return))
                ((= type +ask+)
                 (destructuring-bind (id number) (check-shape value 'string 'integer)
                   (multiple-value-bind (entries position)
                       (handler-case (holding (replica) (scan replica) (changes-since replica (cons id number)))
                         (error (condition)
                           (funcall problem condition)
                           (values :trouble nil)))
                     (if (eq entries :trouble)
                         (send-value link +trouble+ '())
                      (loop for items = (loop repeat *batch-size* while entries collect (entry-list (pop entries)))
                           do (send-value link +changes+ (list (if entries 1 0) (car position) (cdr position) items))
                           while entries)))))
                ((= type +want+)
                 (destructuring-bind (hash at) (check-shape value 'string 'integer)
                   (unless (equal hash held-hash)
                     (setf held (holding (replica) (content-of replica hash)) held-hash (and held hash)))
                   (send-value link +block+
                               (if (and held (<= at (length held)))
                                   (let ((part (subseq held at (min (length held) (+ at *block-size*)))))
                                     (moved part)
                                     (list 1 (length held) part))
                                   (list 0 0 (make-array 0 :element-type '(unsigned-byte 8)))))))
                (t (refuse 'bad-message "Message ~D is not known." type))))))))

(defun exchange (link replica &key allow-deletions problem)
  "Bring both folders together. Return true if this side dealt with every change. If
PROBLEM is given, it is called with an error that only concerns this folder, and the
link can still be used for others."
  (let ((peer (id-string (link-peer link))) (complete nil))
    (flet ((bring-in ()
             (handler-bind ((error (lambda (condition)
                                     (unless (or (null problem) (typep condition 'link-trouble))
                                       (funcall problem condition)
                                       (return-from bring-in (send-value link +your-turn+ '()))))))
               (setf complete (pull replica peer (lambda (position) (ask-changes link position))
                                    (lambda (hashes) (fetch-contents link hashes))
                                    :allow-deletions allow-deletions)))
             (send-value link +your-turn+ '()))
           (answer-first () (answer link replica (or problem #'error))))
      (cond ((link-initiator-p link) (bring-in) (answer-first))
            (t (answer-first) (bring-in))))
    complete))
