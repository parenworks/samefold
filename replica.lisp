;;;; replica.lisp - one device's copy of a folder, and how a change is applied
;;;; SPDX-License-Identifier: AGPL-3.0-or-later
;;;; SPDX-FileCopyrightText: 2026 Glenn Thompson

;;; A STORE holds the visible files, some private slots beside them, and a
;;; record that survives a crash. Each generic function below is one step that
;;; either happens or does not. People may change files between any two steps,
;;; and the program may stop between any two steps. Disk folders and the
;;; simulator both implement these steps, so they run the same code from here on.

(in-package #:samefold)

(defgeneric visible-names (store leave-out)
  (:documentation "The names of the files. LEAVE-OUT is called with the name of each
file and folder and whether it is a folder. If it returns true, that is passed over."))
(defgeneric visible-hash (store name) (:documentation "The content's hash, its time and its size, or NIL."))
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
(defgeneric make-files-durable (store)
  (:documentation "Wait until every file step taken so far would survive a loss of power."))

(defvar *in-group* nil
  "True while many files are handled together. The steps then do not wait for the
disk one by one: the group calls MAKE-FILES-DURABLE and MAKE-DURABLE itself.")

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
   (positions :initform (make-hash-table :test #'equal) :reader positions
              :documentation "How far each peer's changes were dealt with, for each list of
files to leave out. A new list means asking for everything once more.")
   (rules :initform '() :accessor rules)
   (rules-hash :initform nil :accessor rules-hash)
   (decided :initform (make-hash-table :test #'equal) :reader decided :documentation "Name to rule, or NIL.")
   (left-out :initform '() :accessor left-out :documentation "What the last scan passed over, as (NAME . RULE).")
   (owner :initarg :owner :initform "" :reader replica-owner :documentation "This device, as BY names it.")
   (lock :initform (sb-thread:make-mutex :name "folder") :reader replica-lock)
   (broken :initform nil :accessor replica-broken
           :documentation "True after a change failed part way. Only opening the folder again can settle it.")
   (report :initarg :report :initform nil :reader replica-report)))

(defmacro holding ((replica) &body body)
  "Run BODY while no other connection can use REPLICA. Never wait for another
device inside this: two devices could then be waiting for each other."
  `(sb-thread:with-recursive-lock ((replica-lock ,replica))
     (when (replica-broken ,replica) (refuse 'folder-broken "This folder has to be opened again."))
     ,@body))

(define-condition folder-broken (samefold-error) ())

(defmacro all-or-broken ((replica) &body body)
  (let ((whole (gensym)))
    `(let ((,whole nil))
       (unwind-protect (multiple-value-prog1 (progn ,@body) (setf ,whole t))
         (unless ,whole (setf (replica-broken ,replica) t))))))

(defun tell (replica what entry)
  (when (replica-report replica) (funcall (replica-report replica) what entry)))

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

(defun open-replica (store &key report (owner ""))
  "Read what STORE has recorded, and finish or undo whatever a crash interrupted."
  (multiple-value-bind (id entries plans positions) (load-record store)
    (let ((replica (make-instance 'replica :store store :id id :report report :owner owner)))
      (loop for (entry . number) in entries do (note-entry replica entry number))
      (loop for (peer . position) in positions do (setf (gethash peer (positions replica)) position))
      (dolist (plan plans) (settle replica plan))
      ;; A slot with no plan was being written when the program stopped.
      (dolist (slot (slots store)) (drop-slot store slot))
      replica)))

;;; ------------------------------------------------------------ local changes

(defun notice (replica name)
  "Record any change a person has made to NAME, and return its current entry."
  (multiple-value-bind (hash time size) (visible-hash (replica-store replica) name)
    (let ((known (entry-for replica name)))
      (unless (equal hash (and known (entry-hash known)))
        (setf known (make-entry :name name :hash hash :time (or time (unix-time)) :size (or size 0)
                                :by (replica-owner replica)
                                :edits (add-edit (replica-id replica)
                                                 (and known (entry-edits known)))))
        (save-entry replica known)
        (tell replica (if hash :changed-here :deleted-here) known))
      known)))

(defun read-rules (replica)
  "Use the list of files to leave out as it is now."
  (let ((hash (visible-hash (replica-store replica) *ignore-file*)))
    (unless (equal hash (rules-hash replica))
      (let ((content (and hash (visible-content (replica-store replica) *ignore-file*))))
        (setf (rules replica) (parse-rules content)
              (rules-hash replica) (and content (hash-content content)))
        (clrhash (decided replica))))))

(defun left-out-p (replica name)
  "The rule that leaves the file NAME out, or NIL. The list itself is always shared."
  (when (and (rules replica) (string/= name *ignore-file*))
    (multiple-value-bind (rule known) (gethash name (decided replica))
      (if known rule (setf (gethash name (decided replica)) (left-out-by (rules replica) name))))))

(defun position-key (replica peer) (format nil "~A ~@[~A~]" peer (rules-hash replica)))

(defun scan (replica)
  "Notice every local change. Files that are left out are not looked at, so they are
never taken for deleted."
  (read-rules replica)
  (let ((names (make-hash-table :test #'equal)) (passed '())
        (exceptions (some #'rule-keep (rules replica))))
    (dolist (name (visible-names (replica-store replica)
                                 (lambda (name folder-p)
                                   (let ((rule (if folder-p
                                                   ;; Something inside may have to be kept.
                                                   (and (not exceptions) (left-out-by (rules replica) name t))
                                                   (left-out-p replica name))))
                                     (when rule (push (cons (if folder-p (concatenate 'string name "/") name) rule) passed))
                                     rule))))
      (setf (gethash name names) t))
    (setf (left-out replica) (nreverse passed))
    (loop for name being the hash-keys of (entries replica) using (hash-value entry)
          when (and (entry-hash entry) (not (left-out-p replica name))) do (setf (gethash name names) t))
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
             ;; Forget the plan first, and be sure of it even within a group. An
             ;; empty slot with a plan would mean that it finished.
             (abandon)
             (make-durable store)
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
    (all-or-broken (replica)
      (when (entry-hash entry) (put-slot store (plan-slot plan) content (entry-time entry)))
      (save-record store :plan plan)
      (cond ((null (entry-hash entry)) (take store name (plan-slot plan)))
            (expected (swap store (plan-slot plan) name))
            (t (place store (plan-slot plan) name)))
      (settle replica plan))))

;;; ------------------------------------------------------------ changes from others

(defun content-of (replica hash)
  "Content this device can see that matches HASH."
  (loop for name in (gethash hash (by-hash replica))
        for content = (visible-content (replica-store replica) name)
        when (and content (equal hash (hash-content content))) return content))

(defun receive (replica theirs fetch)
  "Take account of THEIRS, a version from another device. FETCH takes a list
of hashes and returns their contents, or NIL for any it cannot get. Return true once
nothing more needs doing. NIL means try again later: the content was not available or
the file kept changing."
  (flet ((get-content (hash)
           (when hash
             (or (content-of replica hash)
                 (let ((content (first (funcall fetch (list hash)))))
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
                              (tell replica (if (entry-hash entry) :received :deleted) entry)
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
                                                       (constantly (list content))))))))
                       (unless copied (return nil))
                       (when (entry-hash loser) (tell replica :conflict loser))
                       (when (become (joined winner loser)) (return t)))))))))))

(defparameter *group-files* 256)
(defparameter *window* 32 "Contents asked for at once.")

(defun new-here-p (replica theirs)
  (and (entry-hash theirs) (null (entry-for replica (entry-name theirs)))))

(defun receive-group (replica entries fetch)
  "Bring in ENTRIES that are all new here, waiting for the disk a few times in all
and not a few times each. Return the ones that still need RECEIVE."
  (let ((store (replica-store replica)) (plans '()) (left '()) (*in-group* t))
   (all-or-broken (replica)
    (loop while entries
          for some = (loop repeat *window* while entries collect (pop entries))
          do (let* ((new (remove-if (lambda (entry) (notice replica (entry-name entry))) some))
                    (contents (loop for entry in new collect (content-of replica (entry-hash entry))))
                    (wanted (loop for entry in new for content in contents
                                  unless content collect (entry-hash entry)))
                    (fetched (and wanted (funcall fetch wanted))))
               (setf left (append (set-difference some new) left))
               (loop for entry in new for local in contents
                     for content = (or local (pop fetched))
                     do (cond ((and content (or local (equal (entry-hash entry) (hash-content content))))
                               (let ((slot (new-slot)))
                                 (put-slot store slot content (entry-time entry))
                                 (push (make-plan :slot slot :entry entry) plans)))
                              (t (push entry left))))))
    (when plans
      ;; The contents first, then the plans, then the files, then that it is done.
      ;; Each has to be safe before the next begins.
      (make-files-durable store)
      (dolist (plan plans) (save-record store :plan plan))
      (make-durable store)
      (dolist (plan plans) (place store (plan-slot plan) (entry-name (plan-entry plan))))
      (make-files-durable store)
      (dolist (plan plans)
        (cond ((settle replica plan) (tell replica :received (plan-entry plan)))
              (t (push (plan-entry plan) left))))
      (make-durable store)))
    left))

(defun receive-new (replica changes fetch)
  "Bring in what is new here, in groups. Return the changes that are left."
  (let ((left '()) (group '()))
    (flet ((flush ()
             (setf left (append (if (rest group) (receive-group replica (reverse group) fetch) group) left)
                   group '())))
      (dolist (entry changes)
        (cond ((new-here-p replica entry)
               (push entry group)
               (when (= (length group) *group-files*) (flush)))
              (t (push entry left))))
      (flush))
    (let ((order (make-hash-table :test #'eq)))
      (loop for entry in changes for i from 0 do (setf (gethash entry order) i))
      (sort left #'< :key (lambda (entry) (gethash entry order))))))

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

(define-condition many-deletions (samefold-error)
  ((deletions :initarg :deletions :reader deletions :documentation "Their entries.")))

(defun check-deletions (replica changes)
  "Refuse CHANGES that would delete ten files or more and over half of the folder.
A file that has only moved is not counted: its content is in CHANGES under a new name."
  (let* ((arriving (let ((hashes (make-hash-table :test #'equal)))
                    (dolist (entry changes hashes)
                      (when (entry-hash entry) (setf (gethash (entry-hash entry) hashes) t)))))
        (live (loop for entry being the hash-values of (entries replica)
                    count (and (entry-hash entry) (not (left-out-p replica (entry-name entry))))))
        (gone (loop for theirs in changes
                    for mine = (entry-for replica (entry-name theirs))
                    when (and mine (entry-hash mine) (null (entry-hash theirs))
                               (not (gethash (entry-hash mine) arriving))
                               (eq :after (compare-edits (entry-edits theirs) (entry-edits mine))))
                      collect theirs)))
    (when (and (>= (length gone) 10) (> (* 2 (length gone)) live))
      (error 'many-deletions :deletions gone
                             :reason (format nil "The other device deleted ~D of ~D files. Nothing was changed here."
                                             (length gone) live)))))

(defparameter *fetch-bytes* (* 32 1024 1024) "Stop to use what has arrived after this much.")

(defun bring-in-some (replica changes fetch)
  "Deal with CHANGES, and return those that have to wait. The rules run with the
folder held, using only contents that are already here, and note what they lack.
Those are then fetched with the folder free, and the rules run again."
  (let ((here (make-hash-table :test #'equal)) (asked (make-hash-table :test #'equal)) (wanted '())
        (sizes (make-hash-table :test #'equal)))
    (dolist (entry changes) (setf (gethash (entry-hash entry) sizes) (entry-size entry)))
    (flet ((find-here (hashes)
             (loop for hash in hashes for content = (gethash hash here)
                   unless (or content (gethash hash asked)) do (pushnew hash wanted :test #'string=)
                   collect content)))
      (loop
        (setf wanted '())
        (holding (replica)
          (setf changes (remove-if (lambda (entry) (receive replica entry #'find-here))
                                   (receive-new replica changes #'find-here))))
        (when (or (null changes) (null wanted)) (return changes))
        (let ((needed (make-hash-table :test #'equal)))
          (dolist (entry changes) (setf (gethash (entry-hash entry) needed) t))
          (loop for hash being the hash-keys of here unless (gethash hash needed) do (remhash hash here)))
        (setf wanted (nreverse wanted))
        (loop with bytes = 0
              while (and wanted (< bytes *fetch-bytes*))
              do (let ((some (loop repeat *window* while wanted
                                      collect (first wanted)
                                      sum (gethash (pop wanted) sizes 0) into expected
                                      until (> expected *fetch-bytes*))))
                   (loop for hash in some for content in (funcall fetch some)
                         do (setf (gethash hash asked) t)
                            (when (and content (equal hash (hash-content content)))
                              (setf (gethash hash here) content)
                              (incf bytes (length content))))))))))

(defvar *progress* nil "A function told how many changes are still to be dealt with.")

(defun bring-in (replica changes fetch)
  "Deal with CHANGES a group at a time. Return those that have to wait."
  (let ((left (loop while changes
                    do (when *progress* (funcall *progress* (length changes)))
                    append (bring-in-some replica (loop repeat *group-files* while changes collect (pop changes))
                                          fetch))))
    ;; A file cannot take the place of a folder, or a folder of a file, until the
    ;; old one has gone. So go round again for as long as that helps.
    (loop while left
          do (let ((after (bring-in-some replica left fetch)))
               (when (= (length after) (length left)) (return))
               (setf left after)))
    left))

(defun pull (replica peer ask fetch &key allow-deletions)
  "Bring in PEER's changes. ASK takes a position and returns entries and the next
position. The position moves on only when every change has been dealt with."
  (let ((key nil) (from nil) (same-list nil) (complete t))
    (holding (replica)
      (scan replica)
      (setf key (position-key replica peer) from (gethash key (positions replica))))
    (multiple-value-bind (changes position) (funcall ask from)
      (dolist (entry changes)
        (unless (safe-name-p (entry-name entry))
          (refuse 'bad-message "The other device sent a file name that is not allowed.")))
      ;; The list of files to leave out comes first, because it decides about the rest.
      (let ((list (find *ignore-file* changes :key #'entry-name :test #'string=)))
        (when list
          (setf changes (remove list changes))
          (when (bring-in replica (list list) fetch) (setf complete nil))))
      (holding (replica)
        (read-rules replica)
        ;; FROM belongs to the list as it was then. If this is another one, what came
        ;; before FROM may have been left out until now, so it has to be asked for again.
        (setf same-list (equal key (position-key replica peer))
              changes (remove-if (lambda (entry) (left-out-p replica (entry-name entry))) changes))
        (unless allow-deletions (check-deletions replica changes)))
      (when (bring-in replica changes fetch) (setf complete nil))
      (when (and complete same-list (not (equal position from)))
        (holding (replica)
          (save-record (replica-store replica) :position (cons key position))
          (setf (gethash key (positions replica)) position)))
      complete)))

;;; ------------------------------------------------------------ what a person asks for here

(define-condition changed-since (samefold-error) ())

(defun put-here (replica name content &key (expected nil expected-p))
  "Make CONTENT the current version of NAME, or delete NAME if CONTENT is NIL. The
version it replaces is kept. EXPECTED is the hash the person was looking at: if the
file has changed since, refuse."
  (holding (replica)
    (let* ((mine (notice replica name)) (hash (and mine (entry-hash mine)))
           (wanted (and content (hash-content content))))
      (when (and expected-p (not (equal hash expected)))
        (refuse 'changed-since "~A has changed since you looked. Nothing was done." name))
      (unless (equal hash wanted)
        (let ((entry (make-entry :name name :hash wanted :size (length content) :by (replica-owner replica)
                                 :time (unix-time)
                                 :edits (add-edit (replica-id replica) (and mine (entry-edits mine))))))
          (unless (change-file replica entry hash content)
            (refuse 'changed-since "~A could not be changed just now." name)))))))

(defun keep-mine (replica deletions)
  "Answer DELETIONS made elsewhere by insisting on the files that are still here."
  (holding (replica)
    (dolist (theirs deletions)
      (let ((mine (notice replica (entry-name theirs))))
        (when (and mine (entry-hash mine))
          (save-entry replica
                      (make-entry :name (entry-name mine) :hash (entry-hash mine) :size (entry-size mine)
                                  :by (entry-by mine) :time (entry-time mine)
                                  :edits (add-edit (replica-id replica)
                                                   (join-edits (entry-edits mine) (entry-edits theirs))))))))))
