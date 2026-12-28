;;;; rules.lisp - which version of a file wins. Nothing here touches a file.
;;;; SPDX-License-Identifier: AGPL-3.0-or-later
;;;; SPDX-FileCopyrightText: 2026 Glenn Thompson

(in-package #:samefold)

(defun hash-content (content)
  "The SHA-256 of CONTENT as text. OpenSSL does this more than ten times as fast as Lisp."
  (declare (type octets content))
  (let ((digest (make-array 32 :element-type '(unsigned-byte 8))))
    (sb-sys:with-pinned-objects (content digest)
      (unless (= 1 (cffi:foreign-funcall "EVP_Digest" :pointer (sb-sys:vector-sap content) :size (length content)
                                                      :pointer (sb-sys:vector-sap digest) :pointer (cffi:null-pointer)
                                                      :pointer (cffi:foreign-funcall "EVP_sha256" :pointer)
                                                      :pointer (cffi:null-pointer) :int))
        (refuse 'samefold-error "OpenSSL could not work out a checksum.")))
    (ironclad:byte-array-to-hex-string digest)))

(defstruct (entry (:copier nil))
  "One version of one file. HASH is NIL when this version is a deletion. EDITS
counts the changes made on each device, as an alist sorted by device. BY is the
device that made this version. It is only for people to read, and decides nothing."
  (name "" :type string :read-only t)
  (hash nil :type (or null string) :read-only t)
  (time 0 :type (integer 0) :read-only t)
  (size 0 :type (integer 0) :read-only t)
  (by "" :type string :read-only t)
  (edits '() :type list :read-only t))

(defun edits-on (device edits) (or (cdr (assoc device edits :test #'string=)) 0))

(defun join-edits (a b)
  "The larger count for each device."
  (sort (loop for device in (union (mapcar #'car a) (mapcar #'car b) :test #'string=)
              collect (cons device (max (edits-on device a) (edits-on device b))))
        #'string< :key #'car))

(defun add-edit (device edits)
  (join-edits edits (list (cons device (1+ (edits-on device edits))))))

(defun compare-edits (a b)
  "How A stands to B: :SAME, :AFTER, :BEFORE, or :APART when each has an edit
that the other had not seen."
  (let ((ahead (loop for (device . count) in a thereis (> count (edits-on device b))))
        (behind (loop for (device . count) in b thereis (> count (edits-on device a)))))
    (cond ((and ahead behind) :apart) (ahead :after) (behind :before) (t :same))))

(defun same-content-p (a b) (equal (entry-hash a) (entry-hash b)))

(defun wins-p (a b)
  "True when A keeps the name. A file beats a deletion, then the later time wins,
then the hash decides. Every device gets the same answer from the same two
versions, whatever its own clock says."
  (cond ((null (entry-hash b)) t)
        ((null (entry-hash a)) nil)
        ((/= (entry-time a) (entry-time b)) (> (entry-time a) (entry-time b)))
        (t (string>= (entry-hash a) (entry-hash b)))))

(defun joined (winner other)
  "WINNER, now also recorded as having seen OTHER."
  (make-entry :name (entry-name winner) :hash (entry-hash winner)
              :size (entry-size winner) :by (entry-by winner)
              :time (if (same-content-p winner other)
                        (max (entry-time winner) (entry-time other))
                        (entry-time winner))
              :edits (join-edits (entry-edits winner) (entry-edits other))))

(defun conflict-name (name hash &optional number)
  "The name for a second version of NAME. It comes from the content, so devices
that find the same conflict separately choose the same name."
  (let* ((start (1+ (or (position #\/ name :from-end t) -1)))
         (dot (position #\. name :from-end t :start start))
         (end (if (and dot (> dot start)) dot (length name))))
    (format nil "~A (conflict ~A~@[-~D~])~A" (subseq name 0 end) (subseq hash 0 8) number
            (subseq name end))))

(defun conflict-original (name)
  "The name that NAME is a conflict copy of, or NIL."
  (let* ((at (search " (conflict " name :from-end t))
         (end (and at (position #\) name :start at))))
    (when (and end (find (- end at 11) '(8 10 11))
               (loop for i from (+ at 11) below (+ at 19) always (digit-char-p (char name i) 16)))
      (concatenate 'string (subseq name 0 at) (subseq name (1+ end))))))

(defun origin (entry)
  "A name for exactly this version, the same on every device."
  (format nil "=~A" (subseq (hash-content
                             (map 'octets #'char-code
                                  (format nil "~A~{ ~A~}" (entry-hash entry)
                                          (loop for (device . count) in (entry-edits entry)
                                                collect device collect count))))
                            0 24)))

(defun conflict-copy (loser)
  "LOSER under a name of its own. The edits of the original say nothing about the
copy, so it starts with one count that names the version it came from. Devices
that find the same conflict separately then make the same copy, and one that finds
it late does not undo what people have since done to the copy."
  (make-entry :name (conflict-name (entry-name loser) (entry-hash loser))
              :hash (entry-hash loser) :time (entry-time loser)
              :size (entry-size loser) :by (entry-by loser)
              :edits (list (cons (origin loser) 1))))

(defun safe-name-p (name)
  "True when NAME can only mean a file inside the shared folder."
  (and (plusp (length name))
       (notany (lambda (char) (or (char< char #\Space) (char= char #\\) (char= char #\Rubout))) name)
       (loop for start = 0 then (1+ end)
             for end = (position #\/ name :start start)
             for part = (subseq name start end)
             never (or (member part '("" "." "..") :test #'string=)
                       (string-equal part ".samefold"))
             while end)))
