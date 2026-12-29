;;;; disk.lisp - a shared folder on a Linux disk
;;;; SPDX-License-Identifier: AGPL-3.0-or-later
;;;; SPDX-FileCopyrightText: 2026 Glenn Thompson

;;; Inside the folder, .samefold holds the record, the private slots and the kept
;;; versions. They have to be on the same disk as the files, because a file moves
;;; between them in one step: there is no moment when it is half there.

(in-package #:samefold)

(defclass disk ()
  ((root :initarg :root :reader root :documentation "The folder, ending in a slash.")
   (lock :initform nil :accessor lock)
   (record :initform nil :accessor record-stream)
   (hashes :initform (make-hash-table :test #'equal) :reader hashes
           :documentation "Name to (SIZE CHANGED INODE HASH), so unchanged files are read once.")
   (skipped :initform (make-hash-table :test #'equal) :accessor skipped
            :documentation "What cannot be shared: a name to :LINK, :LARGE, :NAME or :SPECIAL.")))

(defparameter *largest-file* (* 256 1024 1024) "Files are held in memory for now, so larger ones are left alone.")

(define-condition folder-missing (samefold-error) ())

;;; ------------------------------------------------------------ system calls

(sb-alien:define-alien-routine ("renameat2" %renameat2) sb-alien:int
  (from-directory sb-alien:int) (from (sb-alien:c-string :external-format :utf-8))
  (to-directory sb-alien:int) (to (sb-alien:c-string :external-format :utf-8))
  (flags sb-alien:unsigned-int))
(sb-alien:define-alien-routine ("flock" %flock) sb-alien:int (fd sb-alien:int) (operation sb-alien:int))

(defconstant +no-replace+ 1)
(defconstant +exchange+ 2)

(defun move (from to flags &rest expected)
  "Rename in one step. Return true, or NIL for an error listed in EXPECTED."
  (cond ((zerop (%renameat2 -100 from -100 to flags)) t)
        ((member (sb-alien:get-errno) expected) nil)
        (t (let ((code (sb-alien:get-errno)))
             (refuse 'samefold-error "Could not move ~A: ~A" from (sb-int:strerror code))))))

(defun file-status (path)
  "The status of PATH itself, not of anything it links to. NIL if there is nothing."
  (handler-case (sb-posix:lstat path)
    (sb-posix:syscall-error (condition)
      (if (member (sb-posix:syscall-errno condition) (list sb-posix:enoent sb-posix:enotdir))
          nil
          (error condition)))))

(defun kind (status)
  (let ((mode (logand (sb-posix:stat-mode status) sb-posix:s-ifmt)))
    (cond ((= mode sb-posix:s-ifreg) :file) ((= mode sb-posix:s-ifdir) :folder)
          ((= mode sb-posix:s-iflnk) :link) (t :special))))

(defun sync-path (path)
  (let ((fd (sb-posix:open path sb-posix:o-rdonly)))
    (unwind-protect (sb-posix:fsync fd) (sb-posix:close fd))))

(defun parent (path) (subseq path 0 (1+ (position #\/ path :from-end t :end (1- (length path))))))

(defun native (path) (sb-ext:parse-native-namestring path))

(defun read-file (path)
  (with-open-file (in (native path) :element-type '(unsigned-byte 8))
    (let* ((content (make-array (file-length in) :element-type '(unsigned-byte 8)))
           (end (read-sequence content in)))
      (if (= end (length content)) content (subseq content 0 end)))))

(defun write-file (path content &key (mode #o644))
  "Write a new file. Unless it is one of a group, wait until it is safe on the disk."
  (let ((fd (sb-posix:open path (logior sb-posix:o-wronly sb-posix:o-creat sb-posix:o-excl) mode)))
    (with-open-stream (out (sb-sys:make-fd-stream fd :output t :element-type '(unsigned-byte 8)
                                                     :buffering :full))
      (write-sequence content out)
      (finish-output out)
      (unless *in-group* (sb-posix:fsync fd)))))

;;; ------------------------------------------------------------ opening

(defun private (disk &rest parts) (format nil "~A.samefold/~{~A~}" (root disk) parts))

(defun folder-root (folder)
  (let ((path (sb-ext:native-namestring (uiop:ensure-directory-pathname folder))))
    (unless (and (plusp (length path)) (char= (char path 0) #\/))
      (refuse 'samefold-error "Give the folder's full path."))
    path))

(defun shared-p (folder)
  (and (file-status (private (make-instance 'disk :root (folder-root folder)) "record")) t))

(defun share-folder (folder)
  "Prepare FOLDER for sharing. Its files are not changed."
  (let ((disk (make-instance 'disk :root (folder-root folder))))
    (unless (file-status (root disk)) (refuse 'folder-missing "There is no folder ~A" (root disk)))
    (when (file-status (private disk)) (refuse 'samefold-error "~A is already shared." (root disk)))
    (sb-posix:mkdir (private disk) #o700)
    (dolist (name '("slots/" "kept/")) (sb-posix:mkdir (private disk name) #o700))
    ;; Better to find out now that this disk cannot exchange two files in one step.
    (let ((one (private disk "slots/one")) (two (private disk "slots/two")))
      (write-file one (encode 1)) (write-file two (encode 2))
      (move one two +exchange+)
      (sb-posix:unlink one) (sb-posix:unlink two))
    (write-file (private disk "record")
                (frame (encode (list "samefold" 1 (random-name))))
                :mode #o600)
    (sync-path (private disk)) (sync-path (root disk))
    (root disk)))

(defun open-disk (folder)
  "Open a shared FOLDER. It must already have its record: if the disk is not
plugged in, an empty folder must not look like one where everything was deleted."
  (let ((disk (make-instance 'disk :root (folder-root folder))))
    (unless (file-status (private disk "record"))
      (refuse 'folder-missing "~A is missing, or is not a shared folder." (root disk)))
    (setf (lock disk) (sb-posix:open (private disk "lock") (logior sb-posix:o-rdwr sb-posix:o-creat) #o600))
    (unless (zerop (%flock (lock disk) 6))
      (sb-posix:close (lock disk))
      (refuse 'samefold-error "~A is already in use by another Samefold." (root disk)))
    disk))

(defun close-disk (disk)
  (when (record-stream disk) (close (record-stream disk)) (setf (record-stream disk) nil))
  (when (lock disk) (sb-posix:close (lock disk)) (setf (lock disk) nil)))

;;; ------------------------------------------------------------ the record

;;; The record only ever grows while the folder is open. Each save is a length, a
;;; SHA-256 and the content. A save that was cut short fails its check, and it and
;;; anything after it are ignored.

(defun frame (payload)
  (let ((size (length payload)))
    (concatenate 'octets (loop for shift in '(24 16 8 0) collect (ldb (byte 8 shift) size))
                 (ironclad:digest-sequence :sha256 payload) payload)))

(defun saves (bytes)
  "The complete saves in BYTES, and where the last one ends."
  (let ((at 0) (saves '()))
    (loop
      (when (> (+ at 36) (length bytes)) (return))
      (let* ((size (loop with size = 0 for i from at below (+ at 4)
                         do (setf size (+ (ash size 8) (aref bytes i))) finally (return size)))
             (start (+ at 36)) (end (+ start size)))
        (when (or (> end (length bytes))
                  (mismatch bytes (ironclad:digest-sequence :sha256 bytes :start start :end end)
                            :start1 (+ at 4) :end1 start))
          (return))
        (push (decode (subseq bytes start end)) saves)
        (setf at end)))
    (values (nreverse saves) at)))

(defun save-frame (&key entry number plan done position)
  (frame (encode (list (and entry (entry-list entry)) (or number 0)
                       (and plan (list (plan-slot plan) (entry-list (plan-entry plan)) (or (plan-expected plan) "")))
                       (and done (list done))
                       (and position (destructuring-bind (peer id . number) position (list peer id number)))))))

(defun rewrite-record (disk id entries positions)
  "Write a record that holds only what is still true, then put it in place."
  (let ((new (private disk "record.new")) (path (private disk "record")))
    (when (file-status new) (sb-posix:unlink new))
    (let ((fd (sb-posix:open new (logior sb-posix:o-wronly sb-posix:o-creat sb-posix:o-excl) #o600)))
      (with-open-stream (out (sb-sys:make-fd-stream fd :output t :element-type '(unsigned-byte 8) :buffering :full))
        (write-sequence (frame (encode (list "samefold" 1 id))) out)
        (loop for (entry . number) being the hash-values of entries
              do (write-sequence (save-frame :entry entry :number number) out))
        (loop for peer being the hash-keys of positions using (hash-value position)
              do (write-sequence (save-frame :position (cons peer position)) out))
        (finish-output out)
        (sb-posix:fsync fd)))
    (sb-posix:rename new path)
    (sync-path (private disk))))

(defmethod load-record ((disk disk))
  (let ((path (private disk "record")) (entries (make-hash-table :test #'equal))
        (plans '()) (positions (make-hash-table :test #'equal)))
    (multiple-value-bind (saves end) (saves (read-file path))
      (let ((first (first saves)))
        (unless (and (equal "samefold" (first first)) (eql 1 (second first)))
          (refuse 'samefold-error "~A cannot be read by this version." path))
        (loop for (entry number plan done position) in (rest saves)
              do (when entry (setf (gethash (first entry) entries) (cons (list-entry entry) number)))
                 (when plan
                   (destructuring-bind (slot entry expected) plan
                     (push (make-plan :slot slot :entry (list-entry entry)
                                      :expected (if (equal expected "") nil expected))
                           plans)))
                 (when done (setf plans (remove (first done) plans :key #'plan-slot :test #'equal)))
                 (when position (setf (gethash (first position) positions) (cons (second position) (third position)))))
        (when (< end (sb-posix:stat-size (sb-posix:stat path))) (sb-posix:truncate path end))
        (when (and (null plans) (> (length saves) (+ 1000 (* 2 (hash-table-count entries)))))
          (rewrite-record disk (third first) entries positions))
        (setf (record-stream disk) (open (native path) :direction :output :if-exists :append
                                                       :element-type '(unsigned-byte 8)))
        (values (third first)
                (loop for saved being the hash-values of entries collect saved)
                plans
                (loop for peer being the hash-keys of positions using (hash-value position)
                      collect (cons peer position)))))))

(defmethod make-durable ((disk disk))
  (finish-output (record-stream disk))
  (sb-posix:fdatasync (sb-sys:fd-stream-fd (record-stream disk))))

(defmethod save-record ((disk disk) &rest saved &key plan done &allow-other-keys)
  (write-sequence (apply #'save-frame saved) (record-stream disk))
  (when (and (or plan done) (not *in-group*)) (make-durable disk)))

(sb-alien:define-alien-routine ("syncfs" %syncfs) sb-alien:int (fd sb-alien:int))

(defmethod make-files-durable ((disk disk))
  (unless (zerop (%syncfs (lock disk)))
    (refuse 'samefold-error "The disk could not save: ~A" (sb-int:strerror (sb-alien:get-errno)))))

;;; ------------------------------------------------------------ files

(defun path-of (disk name) (concatenate 'string (root disk) name))
(defun slot-path (disk slot) (private disk "slots/" slot))

(defun map-folder (function path)
  "Call FUNCTION with each name in the folder PATH."
  (let ((folder (sb-posix:opendir path)))
    (unwind-protect
         (loop for item = (sb-posix:readdir folder)
               until (sb-alien:null-alien item)
               do (let ((name (handler-case (sb-posix:dirent-name item) (error () nil))))
                    (unless (member name '("." ".." nil) :test #'equal) (funcall function name))))
      (sb-posix:closedir folder))))

(defmethod visible-names ((disk disk) leave-out)
  (unless (file-status (private disk "record"))
    (refuse 'folder-missing "~A has gone. Nothing was changed." (root disk)))
  (let ((names '()) (skipped (make-hash-table :test #'equal)))
    (labels ((skip (name why) (setf (gethash name skipped) why))
             (look (prefix)
               (map-folder
                (lambda (part)
                  (let* ((name (concatenate 'string prefix part))
                         (status (file-status (path-of disk name))))
                    (cond ((null status))
                          ((string= name ".samefold"))
                          ((not (safe-name-p name)) (skip name :name))
                          ((funcall leave-out name (eq (kind status) :folder)))
                          ((eq (kind status) :folder) (look (concatenate 'string name "/")))
                          ((not (eq (kind status) :file)) (skip name (kind status)))
                          ((> (sb-posix:stat-size status) *largest-file*) (skip name :large))
                          (t (push name names)))))
                (path-of disk prefix))))
      (look ""))
    (setf (skipped disk) skipped)
    (sort names #'string<)))

(defun stamp (status)
  (list (sb-posix:stat-size status) (sb-posix:stat-mtime status) (sb-posix:stat-ctime status)
        (sb-posix:stat-ino status)))

(defmethod visible-hash ((disk disk) name)
  (let* ((path (path-of disk name)) (status (file-status path)))
    (when (and status (eq (kind status) :file))
      (let* ((stamp (stamp status)) (known (gethash name (hashes disk))))
        (values
         (if (equal stamp (car known))
             (cdr known)
             (let ((hash (handler-case (hash-content (read-file path))
                           (file-error (condition)
                             (if (file-status path) (error condition) (return-from visible-hash nil))))))
               ;; Times are in whole seconds, so a file changed just now could
               ;; change again without looking different.
               (when (< (max (second stamp) (third stamp)) (- (unix-time) 2))
                 (setf (gethash name (hashes disk)) (cons stamp hash)))
               hash))
         (max 0 (sb-posix:stat-mtime status))
         (sb-posix:stat-size status))))))

(defmethod visible-content ((disk disk) name)
  (let* ((path (path-of disk name)) (status (file-status path)))
    (when (and status (eq (kind status) :file) (<= (sb-posix:stat-size status) *largest-file*))
      (handler-case (read-file path) (file-error () nil)))))

(defmethod put-slot ((disk disk) slot content time)
  (let ((path (slot-path disk slot)))
    (write-file path content)
    (sb-posix:utime path time time)))

(defmethod slots ((disk disk))
  (let ((slots '())) (map-folder (lambda (name) (push name slots)) (private disk "slots/")) slots))

(defmethod slot-hash ((disk disk) slot)
  (let* ((path (slot-path disk slot)) (status (file-status path)))
    (cond ((null status) nil)
          ((eq (kind status) :file) (hash-content (read-file path)))
          (t "not-an-ordinary-file"))))

(defmethod drop-slot ((disk disk) slot)
  (when (file-status (slot-path disk slot)) (sb-posix:unlink (slot-path disk slot))))

(defun make-parents (disk name &optional (base (root disk)))
  "Make the folders that NAME needs under BASE. NIL if something else is in the
way, such as a file or a link that could lead outside."
  (loop for end = (position #\/ name) then (position #\/ name :start (1+ end))
        while end
        do (let* ((path (concatenate 'string base (subseq name 0 end))) (status (file-status path)))
             (cond ((null status) (sb-posix:mkdir path #o755) (unless *in-group* (sync-path (parent path))))
                   ((not (eq (kind status) :folder)) (return nil))))
        finally (return t)))

(defmethod keep-slot ((disk disk) slot name)
  (let ((kept (format nil "~A.~D.~A" name (unix-time) slot))
        (base (private disk "kept/")))
    (unless (make-parents disk kept base)
      (setf kept (format nil "~A.~D.~A" (substitute #\_ #\/ name) (unix-time) slot)))
    (let ((path (concatenate 'string base kept)))
      (loop until (move (slot-path disk slot) path +no-replace+ sb-posix:eexist)
            do (setf path (concatenate 'string path "x")))
      (sync-path (parent path)) (sync-path (private disk "slots/")))))

(defun sync-both (disk name)
  (remhash name (hashes disk))
  (unless *in-group*
    (sync-path (parent (path-of disk name)))
    (sync-path (private disk "slots/"))))

(defmethod place ((disk disk) slot name)
  (when (and (make-parents disk name)
             (move (slot-path disk slot) (path-of disk name) +no-replace+
                   sb-posix:eexist sb-posix:enotdir sb-posix:enoent))
    (sync-both disk name)
    t))

(defmethod swap ((disk disk) slot name)
  (let ((status (file-status (path-of disk name))))
    (when (and status (eq (kind status) :file) (make-parents disk name))
      ;; The replaced file's permissions are this device's business, so keep them.
      (sb-posix:chmod (slot-path disk slot) (logand #o777 (sb-posix:stat-mode status)))
      (when (move (slot-path disk slot) (path-of disk name) +exchange+ sb-posix:enoent sb-posix:enotdir)
        (sync-both disk name)
        t))))

(defmethod take ((disk disk) name slot)
  (when (and (make-parents disk name)
             (move (path-of disk name) (slot-path disk slot) +no-replace+ sb-posix:enoent sb-posix:enotdir))
    (sync-both disk name)
    ;; Remove folders this left empty. rmdir refuses if anything is in them.
    (loop for end = (position #\/ name :from-end t) then (position #\/ name :from-end t :end end)
          while end
          do (handler-case (sb-posix:rmdir (path-of disk (subseq name 0 end)))
               (sb-posix:syscall-error () (return))))
    t))

;;; ------------------------------------------------------------ versions that were kept

(defparameter *keep-days* 30)

(defun kept-parts (file)
  "For NAME.TIME.SLOT, return NAME and TIME, or NIL if FILE is not named like that."
  (let* ((slot (position #\. file :from-end t))
         (time (and slot (position #\. file :from-end t :end slot))))
    (when (and time (plusp time) (<= 25 (- (length file) slot))
               (< (1+ time) slot) (every #'digit-char-p (subseq file (1+ time) slot)))
      (values (subseq file 0 time) (parse-integer file :start (1+ time) :end slot)))))

(defun kept-versions (disk name)
  "The versions of NAME kept here, newest first, as (FILE TIME SIZE). They include
conflict copies of it, so a version that was not chosen can be found again."
  (let* ((slash (position #\/ name :from-end t)) (folder (if slash (subseq name 0 (1+ slash)) ""))
         (base (private disk "kept/")) (versions '()))
    (when (let ((status (file-status (concatenate 'string base folder)))) (and status (eq (kind status) :folder)))
      (map-folder (lambda (file)
                    (multiple-value-bind (of time) (kept-parts file)
                      (let ((status (and of (member (subseq name (length folder)) (list of (conflict-original of)) :test #'equal)
                                         (file-status (concatenate 'string base folder file)))))
                        (when (and status (eq (kind status) :file))
                          (push (list file time (sb-posix:stat-size status)) versions)))))
                  (concatenate 'string base folder)))
    (sort versions #'> :key #'second)))

(defun kept-content (disk name file)
  "The content of the kept version FILE of NAME."
  (unless (find file (kept-versions disk name) :key #'first :test #'string=)
    (refuse 'samefold-error "That version is no longer kept."))
  (let ((slash (position #\/ name :from-end t)))
    (read-file (concatenate 'string (private disk "kept/") (if slash (subseq name 0 (1+ slash)) "") file))))

(defun clear-kept (disk)
  "Delete kept versions that were set aside more than *KEEP-DAYS* ago. Both the time
in the name and the time the file was moved there have to say so."
  (let ((oldest (- (unix-time) (* *keep-days* 86400))) (count 0))
    (labels ((look (path)
               (map-folder
                (lambda (file)
                  (let* ((full (concatenate 'string path file)) (status (file-status full)))
                    (cond ((null status))
                          ((eq (kind status) :folder)
                           (look (concatenate 'string full "/"))
                           (handler-case (sb-posix:rmdir full) (sb-posix:syscall-error () nil)))
                          ((and (eq (kind status) :file)
                                (< (or (nth-value 1 (kept-parts file)) oldest) oldest)
                                (< (sb-posix:stat-ctime status) oldest))
                           (sb-posix:unlink full)
                           (incf count)))))
                path)))
      (look (private disk "kept/")))
    count))
