;;;; replica.lisp - one device's copy of a folder, and how a change is applied
;;;; SPDX-License-Identifier: AGPL-3.0-or-later
;;;; SPDX-FileCopyrightText: 2026 Glenn Thompson

;;; A STORE holds the visible files, some private slots beside them, and a
;;; record that survives a crash. Each generic function below is one step that
;;; either happens or does not. People may change files between any two steps,
;;; and the program may stop between any two steps. Disk folders and the
;;; simulator both implement these steps, so they run the same code from here on.

(in-package #:samefold)

(defgeneric visible-names (store))
(defgeneric visible-hash (store name) (:documentation "The content's hash and its time, or NIL."))
(defgeneric visible-content (store name))
(defgeneric put-slot (store slot content time) (:documentation "Write CONTENT to a private slot."))
(defgeneric slots (store))
(defgeneric slot-hash (store slot))
(defgeneric drop-slot (store slot))
(defgeneric keep-slot (store slot name) (:documentation "Move the slot to the kept versions of NAME."))
(defgeneric place (store slot name) (:documentation "Move the slot to NAME. NIL if NAME is taken."))
(defgeneric swap (store slot name) (:documentation "Exchange the slot and NAME. NIL if NAME is gone."))
(defgeneric take (store name slot) (:documentation "Move NAME to the slot. NIL if NAME is gone."))
(defgeneric load-record (store)
  (:documentation "The record's own ID, then lists of (ENTRY . NUMBER), plans and
(PEER . POSITION), as last saved. A new record gets a new random ID."))
(defgeneric save-record (store &key entry number plan done position)
  (:documentation "Save all of these or none: an entry with its number, a new
plan, a finished plan's slot, and a position as (PEER . POSITION). Later saves
never survive a crash that earlier ones do not. A plan, or finishing one, is safe
on disk before this returns. The rest may wait for MAKE-DURABLE."))
(defgeneric make-durable (store))

(defstruct (plan (:copier nil))
  "What an unfinished change was going to do. EXPECTED is the hash being replaced."
  slot entry expected)

(defclass replica ()
  ((store :initarg :store :reader replica-store)
   (id :initarg :id :reader replica-id
       :documentation "Names this device in edit counts. It belongs to the record,
not the device: if the record is lost, counting starts again under a new ID, so
old counts are never mistaken for new ones.")
   (entries :initform (make-hash-table :test #'equal) :reader entries)
   (numbers :initform (make-hash-table :test #'equal) :reader numbers
            :documentation "When each name last changed, for peers catching up.")
   (last-number :initform 0 :accessor last-number)
   (by-hash :initform (make-hash-table :test #'equal) :reader by-hash
            :documentation "The names that hold each content.")
   (positions :initform (make-hash-table :test #'equal) :reader positions)
   (report :initarg :report :initform nil :reader replica-report)))

(defun tell (replica what name)
  (when (replica-report replica) (funcall (replica-report replica) what name)))

(defun entry-for (replica name) (gethash name (entries replica)))

(defun note-entry (replica entry number)
  (let* ((name (entry-name entry)) (old (entry-for replica name)) (by-hash (by-hash replica)))
    (when (and old (entry-hash old))
      (unless (setf (gethash (entry-hash old) by-hash)
                    (remove name (gethash (entry-hash old) by-hash) :test #'string=))
        (remhash (entry-hash old) by-hash)))
    (when (entry-hash entry) (push name (gethash (entry-hash entry) by-hash)))
    (setf (gethash name (entries replica)) entry
          (gethash name (numbers replica)) number
          (last-number replica) (max number (last-number replica)))))

(defun save-entry (replica entry &optional done)
  (let ((number (1+ (last-number replica))))
    (save-record (replica-store replica) :entry entry :number number :done done)
    (note-entry replica entry number)))

(defun open-replica (store &key report)
  "Read what STORE has recorded, and finish or undo whatever a crash interrupted."
  (multiple-value-bind (id entries plans positions) (load-record store)
    (let ((replica (make-instance 'replica :store store :id id :report report)))
      (loop for (entry . number) in entries do (note-entry replica entry number))
      (loop for (peer . position) in positions do (setf (gethash peer (positions replica)) position))
      (dolist (plan plans) (settle replica plan))
      ;; A slot with no plan was being written when the program stopped.
      (dolist (slot (slots store)) (drop-slot store slot))
      replica)))

;;; ------------------------------------------------------------ local changes

(defun notice (replica name)
  "Record any change a person has made to NAME, and return its current entry."
  (multiple-value-bind (hash time) (visible-hash (replica-store replica) name)
    (let ((known (entry-for replica name)))
      (unless (equal hash (and known (entry-hash known)))
        (setf known (make-entry :name name :hash hash :time (or time 0)
                                :edits (add-edit (replica-id replica)
                                                 (and known (entry-edits known)))))
        (save-entry replica known)
        (tell replica (if hash :changed-here :deleted-here) name))
      known)))

(defun scan (replica)
  "Notice every local change."
  (let ((names (make-hash-table :test #'equal)))
    (dolist (name (visible-names (replica-store replica))) (setf (gethash name names) t))
    (loop for name being the hash-keys of (entries replica) using (hash-value entry)
          when (entry-hash entry) do (setf (gethash name names) t))
    (loop for name being the hash-keys of names do (notice replica name))))

;;; ------------------------------------------------------------ applying a change

(defvar *slot-names* #'random-name "The simulator replaces this to make a run repeatable.")
(defun new-slot () (funcall *slot-names*))

(defun rescue (store slot name)
  "Give the unexpected content in SLOT a visible name of its own."
  (let ((hash (slot-hash store slot)))
    (loop for number = nil then (1+ (or number 1))
          until (place store slot (conflict-name name hash number)))))

(defun settle (replica plan)
  "Finish PLAN if its change reached the visible file, or clear it away if not.
Return true if it finished. What is in the slot shows which: a change swaps the
old content into the slot, so the old content is never without a place."
  (let* ((store (replica-store replica)) (entry (plan-entry plan)) (name (entry-name entry))
         (slot (plan-slot plan)) (expected (plan-expected plan)) (held (slot-hash store slot)))
    (flet ((finish () (save-entry replica entry slot) t)
           (abandon () (save-record store :done slot) nil))
      (cond ((and (entry-hash entry) (equal held (entry-hash entry)))
             ;; Forget the plan first. An empty slot with a plan means it finished.
             (abandon)
             (drop-slot store slot)
             nil)
            ((and held (equal held expected))
             (keep-slot store slot name)
             (finish))
            ((and held (entry-hash entry))
             ;; Someone saved the file in the moment before the swap.
             (rescue store slot name)
             (finish))
            (held
             (or (place store slot name) (rescue store slot name))
             (abandon))
            ((or (entry-hash entry) (null (visible-hash store name))) (finish))
            (t (abandon))))))

(defun change-file (replica entry expected content)
  "Make the visible file match ENTRY, where EXPECTED is the hash of the content
it replaces. Return NIL, leaving everything as it was, if a person changed the
file first."
  (let* ((store (replica-store replica)) (name (entry-name entry))
         (plan (make-plan :slot (new-slot) :entry entry :expected expected)))
    (when (entry-hash entry) (put-slot store (plan-slot plan) content (entry-time entry)))
    (save-record store :plan plan)
    (cond ((null (entry-hash entry)) (take store name (plan-slot plan)))
          (expected (swap store (plan-slot plan) name))
          (t (place store (plan-slot plan) name)))
    (settle replica plan)))

;;; ------------------------------------------------------------ changes from others

(defun content-of (replica hash)
  "Content this device can see that matches HASH."
  (loop for name in (gethash hash (by-hash replica))
        for content = (visible-content (replica-store replica) name)
        when (and content (equal hash (hash-content content))) return content))

(defun receive (replica theirs fetch)
  "Take account of THEIRS, a version from another device. FETCH returns the
content for a hash, or NIL. Return true once nothing more needs doing. NIL means
try again later: the content was not available or the file kept changing."
  (flet ((get-content (hash)
           (when hash
             (or (content-of replica hash)
                 (let ((content (funcall fetch hash)))
                   (and content (equal hash (hash-content content)) content))))))
    (loop repeat 3 do
      (let* ((name (entry-name theirs)) (mine (notice replica name))
             (order (if mine (compare-edits (entry-edits theirs) (entry-edits mine)) :after)))
        (flet ((become (entry)
                 (cond ((equal (entry-hash entry) (and mine (entry-hash mine)))
                        (save-entry replica entry)
                        t)
                       (t (let ((content (get-content (entry-hash entry))))
                            (when (and (entry-hash entry) (null content)) (return nil))
                            (when (change-file replica entry (and mine (entry-hash mine)) content)
                              (tell replica (if (entry-hash entry) :received :deleted) name)
                              t))))))
          (cond ((and mine (same-content-p mine theirs))
                 (case order
                   (:after (save-entry replica theirs))
                   (:apart (save-entry replica (joined theirs mine))))
                 (return t))
                ((eq order :before) (return t))
                ((eq order :after) (when (become theirs) (return t)))
                ;; Changed separately, or the counts match but the content does not.
                (t (multiple-value-bind (winner loser)
                       (if (wins-p mine theirs) (values mine theirs) (values theirs mine))
                     (let ((copied (or (null (entry-hash loser))
                                       (let ((content (get-content (entry-hash loser))))
                                         (and content
                                              (or (eq winner mine) (get-content (entry-hash winner)))
                                              (receive replica (conflict-copy loser)
                                                       (constantly content)))))))
                       (unless copied (return nil))
                       (when (entry-hash loser) (tell replica :conflict name))
                       (when (become (joined winner loser)) (return t)))))))))))

(defun changes-since (replica position)
  "Entries that changed after POSITION, oldest first, and the position to use next
time. A position is NIL or (ID . NUMBER), and means nothing to a different record."
  ;; A number that another device has seen must never be used again for something
  ;; else, so it has to survive a crash before it is sent.
  (make-durable (replica-store replica))
  (let ((after (if (equal (car position) (replica-id replica)) (cdr position) 0)))
    (values (mapcar (lambda (name) (entry-for replica name))
                    (sort (loop for name being the hash-keys of (numbers replica) using (hash-value number)
                                when (> number after) collect name)
                          #'< :key (lambda (name) (gethash name (numbers replica)))))
            (cons (replica-id replica) (last-number replica)))))

(define-condition many-deletions (samefold-error) ((count :initarg :count :reader deletion-count)))

(defun check-deletions (replica changes)
  "Refuse CHANGES that would delete ten files or more and over half of the folder."
  (let ((live (loop for entry being the hash-values of (entries replica) count (entry-hash entry)))
        (gone (loop for theirs in changes
                    for mine = (entry-for replica (entry-name theirs))
                    count (and mine (entry-hash mine) (null (entry-hash theirs))
                               (eq :after (compare-edits (entry-edits theirs) (entry-edits mine)))))))
    (when (and (>= gone 10) (> (* 2 gone) live))
      (error 'many-deletions :count gone
                             :reason (format nil "The other device deleted ~D of ~D files. Nothing was changed here."
                                             gone live)))))

(defun pull (replica peer ask fetch &key allow-deletions)
  "Bring in PEER's changes. ASK takes a position and returns entries and the next
position. The position moves on only when every change has been dealt with."
  (scan replica)
  (multiple-value-bind (changes position) (funcall ask (gethash peer (positions replica)))
    (dolist (entry changes)
      (unless (safe-name-p (entry-name entry))
        (refuse 'bad-message "The other device sent a file name that is not allowed.")))
    (unless allow-deletions (check-deletions replica changes))
    (let ((complete t))
      (dolist (entry changes) (unless (receive replica entry fetch) (setf complete nil)))
      (when complete
        (save-record (replica-store replica) :position (cons peer position))
        (setf (gethash peer (positions replica)) position))
      complete)))
