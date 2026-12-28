;;;; simulator.lisp - several devices, careless people and bad luck, in memory
;;;; SPDX-License-Identifier: AGPL-3.0-or-later
;;;; SPDX-FileCopyrightText: 2026 Glenn Thompson

;;; The devices run the real rules over a store that lives in memory. Before any
;;; step of the store, a person may change a file or the program may stop. A run
;;; is decided by its seed, so a failure can be repeated exactly.
;;;
;;; When the people stop and every device can reach the others, two things must
;;; hold. All devices show the same files. Anything a person wrote is still
;;; there, unless a person who could see it replaced or deleted it.

(defpackage #:samefold/simulator
  (:use #:cl #:samefold)
  (:import-from #:samefold #:entry-name #:entry-hash #:hash-content
                #:visible-names #:visible-hash #:visible-content #:put-slot #:slots #:slot-hash
                #:drop-slot #:keep-slot #:place #:swap #:take #:load-record #:save-record #:make-durable #:make-files-durable #:*in-group*
                #:plan-slot #:open-replica #:scan #:pull #:changes-since #:entries)
  (:export #:simulate #:simulation-failed))
(in-package #:samefold/simulator)

(define-condition simulation-failed (error)
  ((seed :initarg :seed) (problem :initarg :problem) (story :initarg :story))
  (:report (lambda (condition stream)
             (with-slots (seed problem story) condition
               (format stream "Seed ~D: ~A~%~{  ~A~%~}" seed problem story)))))
(define-condition stopped (error) ())
(define-condition cut-off (error) ())

(defvar *random*)
(defvar *story*)
(defvar *written* nil "Everything a person wrote.")
(defvar *superseded* nil "Content a person replaced or deleted where they could see it.")
(defvar *trouble* nil "True while people are active and things can go wrong.")
(defvar *counter*)
(defvar *rules-change* nil "True if people change which files are left out.")

(defun chance (percent) (< (random 100 *random*) percent))
(defun pick (sequence) (elt sequence (random (length sequence) *random*)))
(defun story (control &rest arguments) (push (apply #'format nil control arguments) *story*))
(defun bytes (text) (map 'octets #'char-code text))
(defun text (content) (map 'string #'code-char content))

(defclass machine ()
  ((id :initarg :id :accessor id)
   (clock :initarg :clock :accessor clock)
   (files :initform (make-hash-table :test #'equal) :reader files :documentation "Name to (CONTENT . TIME).")
   (slots :initform (make-hash-table :test #'equal) :reader slot-table)
   (kept :initform '() :accessor kept)
   (saved :initform (make-hash-table :test #'equal) :reader saved)
   (plans :initform '() :accessor plans)
   (saved-positions :initform '() :accessor saved-positions)
   (unsaved :initform '() :accessor unsaved :documentation "Saves that a crash may lose, newest first.")
   (undo :initform '() :accessor undo
         :documentation "How to take back the file steps that a loss of power may undo, newest first.")
   (replica :initform nil :accessor replica)))

;;; People

(defparameter *names* '("a.txt" "b.org" "photos/c.png" "d.txt" "e.txt"))

(defun person-acts (machine)
  (let* ((files (files machine))
         (visible (remove samefold::*ignore-file* (loop for name being the hash-keys of files collect name)
                          :test #'string=))
         (name (if (and visible (chance 60)) (pick (sort visible #'string<)) (pick *names*)))
         (old (car (gethash name files))))
    (incf (clock machine) (random 50 *random*))
    ;; A person's own unsaved work is not ours to answer for, so after this only a
    ;; stop of the program is simulated, until the disk has caught up.
    (setf (undo machine) '())
    (when old (setf (gethash (text old) *superseded*) t))
    (when (and *rules-change* (chance 12))
      (let ((new (pick '("d.txt" "photos/" "" "*.txt" "!a.txt
*.txt" "b.*" "# nothing"))))
        (setf (gethash samefold::*ignore-file* files) (cons (bytes new) (clock machine)))
        (story "~A: person leaves out ~S" (id machine) new))
      (return-from person-acts))
    (cond ((and old (chance 30))
           (remhash name files)
           (story "~A: person deletes ~A" (id machine) name))
          (t (let ((new (if (chance 12) "common" (format nil "text-~D" (incf *counter*)))))
               (setf (gethash name files) (cons (bytes new) (clock machine))
                     (gethash new *written*) t)
               (story "~A: person writes ~S in ~A" (id machine) new name))))))

(defun step-of (machine what)
  (when *trouble*
    (when (chance 4) (person-acts machine))
    (when (chance 2)
      (story "~A: stops before ~A" (id machine) what)
      (error 'stopped))))

;;; The store

(defmacro define-step (name (machine &rest arguments) &body body)
  `(defmethod ,name ((,machine machine) ,@arguments)
     (step-of ,machine ',name)
     ,@body))

(define-step visible-names (m leave-out)
  (sort (loop for name being the hash-keys of (files m) unless (funcall leave-out name nil) collect name) #'string<))
(define-step visible-hash (m name)
  (let ((file (gethash name (files m)))) (and file (values (hash-content (car file)) (cdr file) (length (car file))))))
(define-step visible-content (m name) (car (gethash name (files m))))
(defun may-undo (machine function) (when *in-group* (push function (undo machine))))
(define-step make-files-durable (m) (setf (undo m) '()))
(define-step put-slot (m slot content time)
  (setf (gethash slot (slot-table m)) (cons content time))
  (may-undo m (lambda ()
                (if (chance 50)
                    (remhash slot (slot-table m))
                    (setf (gethash slot (slot-table m)) (cons (bytes "half a fi") time))))))
(define-step slots (m) (loop for slot being the hash-keys of (slot-table m) collect slot))
(define-step slot-hash (m slot)
  (let ((file (gethash slot (slot-table m)))) (and file (hash-content (car file)))))
(define-step drop-slot (m slot) (remhash slot (slot-table m)))
(define-step keep-slot (m slot name)
  (push (cons name (text (car (gethash slot (slot-table m))))) (kept m))
  (remhash slot (slot-table m)))
(define-step place (m slot name)
  (unless (gethash name (files m))
    (setf (gethash name (files m)) (gethash slot (slot-table m)))
    (remhash slot (slot-table m))
    (may-undo m (lambda ()
                  (setf (gethash slot (slot-table m)) (gethash name (files m)))
                  (remhash name (files m))))
    t))
(define-step swap (m slot name)
  (when (gethash name (files m))
    (rotatef (gethash name (files m)) (gethash slot (slot-table m)))
    t))
(define-step take (m name slot)
  (when (gethash name (files m))
    (setf (gethash slot (slot-table m)) (gethash name (files m)))
    (remhash name (files m))
    t))
(define-step load-record (m)
  (values (id m) (loop for saved being the hash-values of (saved m) collect saved)
          (plans m) (saved-positions m)))
(defun commit (machine)
  (mapc #'funcall (reverse (unsaved machine)))
  (setf (unsaved machine) '()))
(define-step make-durable (m) (commit m))
(define-step save-record (m &key entry number plan done position)
  (push (lambda ()
          (when entry (setf (gethash (entry-name entry) (saved m)) (cons entry number)))
          (when plan (push plan (plans m)))
          (when done (setf (plans m) (remove done (plans m) :key #'plan-slot :test #'equal)))
          (when position
            (setf (saved-positions m)
                  (acons (car position) (cdr position)
                         (remove (car position) (saved-positions m) :key #'car :test #'equal)))))
        (unsaved m))
  (when (and (or plan done) (not *in-group*)) (commit m)))

(defun crash (machine)
  "Stop the program. Of the saves that were not yet safe, only the older ones may survive."
  (setf (replica machine) nil
        (unsaved machine) (nthcdr (random (1+ (length (unsaved machine))) *random*) (unsaved machine)))
  (commit machine)
  (when (and (undo machine) (chance 60))
    (story "~A: and the power fails" (id machine))
    (loop repeat (random (1+ (length (undo machine))) *random*) do (funcall (pop (undo machine)))))
  (setf (undo machine) '()))

;;; A run

(defun visible (machine)
  (sort (loop for name being the hash-keys of (files machine) using (hash-value file)
              collect (cons name (text (car file))))
        #'string< :key #'car))

(defun shared (machine)
  "What is visible and not left out."
  (let ((rules (samefold::parse-rules (car (gethash samefold::*ignore-file* (files machine))))))
    (remove-if (lambda (file) (and (string/= (car file) samefold::*ignore-file*) (samefold::left-out-by rules (car file))))
               (visible machine))))

(defun running (machine)
  (or (replica machine)
      (setf (replica machine)
            (open-replica machine :report (lambda (what entry) (story "~A: ~(~A~) ~A" (id machine) what (entry-name entry)))))))

(defvar *meeting* nil "A function that has some other two devices meet.")

(defun meet (here there)
  "HERE brings in changes from THERE. Return true if everything was dealt with.
While HERE waits for THERE, either may be busy with another device."
  (let ((mine (running here)) (theirs (running there)))
    (flet ((unreliable ()
             (when *trouble*
               (when (and *meeting* (chance 8))
                 (let ((meet *meeting*) (*meeting* nil)) (story "(meanwhile") (funcall meet) (story ")")))
               (when (chance 6) (story "connection lost") (error 'cut-off)))))
      (pull mine (id there)
            (lambda (position) (unreliable) (scan theirs) (changes-since theirs position))
            (lambda (hashes) (loop for hash in hashes do (unreliable) collect (samefold::content-of theirs hash)))
            :allow-deletions t))))

(defun lose-record (machine)
  "The device forgets everything it recorded, but its files are still there."
  (story "~A: loses its record" (id machine))
  (clrhash (saved machine))
  (setf (plans machine) '() (saved-positions machine) '() (unsaved machine) '() (undo machine) '() (replica machine) nil
        (id machine) (format nil "~A'" (id machine)))
  (clrhash (slot-table machine)))

(defun simulate (seed &key (devices 3) (steps 40) chain rules)
  "Run one story. In a CHAIN each device only ever meets its neighbours. With RULES,
people also change which files are left out. Return how many files, conflict copies and stops it had, or
signal SIMULATION-FAILED."
  (let* ((*random* (sb-ext:seed-random-state seed)) (samefold::*slot-names* (lambda () (format nil "~36R" (random (expt 36 20) *random*))))
         (*story* '()) (*counter* 0) (*rules-change* rules) (*trouble* t) (stops 0)
         (*written* (make-hash-table :test #'equal)) (*superseded* (make-hash-table :test #'equal))
         (machines (loop for i below devices
                         collect (make-instance 'machine :id (string (code-char (+ 65 i)))
                                                         :clock (+ 1000 (random 400 *random*))))))
    (labels ((others (here)
             (let ((at (position here machines)))
               (loop for there in machines for i from 0
                     when (if chain (= 1 (abs (- i at))) (/= i at)) collect there)))
           (fail (control &rest arguments)
             (error 'simulation-failed :seed seed :problem (apply #'format nil control arguments)
                                       :story (reverse *story*)))
           (attempt (here there)
             (handler-case
                 (let ((*meeting* (lambda ()
                                    (let ((one (pick machines)))
                                      (handler-case (meet one (pick (others one))) (cut-off () nil))))))
                   (meet here there))
               (cut-off () nil)
               ;; Any of them may have stopped. Restarting the rest too is harmless.
               (stopped () (incf stops) (mapc #'crash machines)))))
      (loop repeat steps
            for here = (pick machines) for there = (pick (others here))
            do (cond ((chance 45) (person-acts here))
                     ((and (chance 3) (null (plans here))) (lose-record here))
                     (t (when (chance 5) (setf (clock here) (random 3000 *random*)))
                        (attempt here there))))
      ;; Everyone goes home, and the devices can all reach each other.
      (setf *trouble* nil)
      (loop for round from 1 to (* 4 devices)
            do (dolist (here machines)
                 (dolist (there (others here))
                   ;; Until all have the same list of files to leave out, one may be asked
                   ;; for a file it no longer looks at.
                   (unless (or (meet here there) (and rules (<= round (* 2 devices)))) (fail "~A could not finish with ~A" (id here) (id there))))))
      (let ((shown (shared (first machines))) (anywhere (loop for machine in machines append (visible machine))))
        (dolist (machine (rest machines))
          (unless (equal shown (shared machine))
            (fail "devices differ:~%    ~A ~S~%    ~A ~S" (id (first machines)) shown (id machine) (shared machine))))
        (dolist (machine machines)
          (when (or (plans machine) (plusp (hash-table-count (slot-table machine))))
            (fail "~A has unfinished work" (id machine))))
        (loop for text being the hash-keys of *written*
              unless (or (gethash text *superseded*) (find text anywhere :key #'cdr :test #'string=))
                do (fail "~S was lost. Files: ~S" text shown))
        (values (length shown) (count-if (lambda (file) (search "(conflict " (car file))) shown) stops)))))
