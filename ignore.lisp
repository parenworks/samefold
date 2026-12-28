;;;; ignore.lisp - which files a folder leaves out
;;;; SPDX-License-Identifier: AGPL-3.0-or-later
;;;; SPDX-FileCopyrightText: 2026 Glenn Thompson

;;; The list is an ordinary file in the shared folder, so every device gets the same
;;; one, and it can be edited with anything. Each line is one of these:
;;;
;;;   name        a file or folder with this name, anywhere. * is any text, ? any letter
;;;   a/b         this path from the top of the folder. ** is any number of folders
;;;   name/       only a folder, and everything in it
;;;   !name       never leave this out, whatever the other lines say
;;;   # text      a comment. Write \# or \! for a name that starts with # or !
;;;
;;; Leaving a file out is not deleting it. Every device keeps the copy it has, and
;;; stops looking at it.

(in-package #:samefold)

(defparameter *ignore-file* ".samefoldignore")

(defstruct (rule (:copier nil))
  (line "" :read-only t) (parts '() :read-only t) (anywhere nil :read-only t)
  (folder nil :read-only t) (keep nil :read-only t))

(defun glob (pattern)
  "PATTERN as a list of characters, :ANY for * and :ONE for ?. A backslash makes the
next character ordinary."
  (loop with i = 0
        while (< i (length pattern))
        collect (let ((char (char pattern i)))
                  (incf i)
                  (case char
                    (#\* :any)
                    (#\? :one)
                    (#\\ (if (< i (length pattern)) (prog1 (char pattern i) (incf i)) char))
                    (t char)))))

(defun glob-match-p (glob text)
  ;; Only the last * ever has to be tried again, so this cannot take very long.
  (let ((at 0) (rest glob) (star nil) (star-at nil))
    (loop
      (cond ((and rest (eq (first rest) :any)) (setf star (rest rest) star-at at rest star))
            ((and (= at (length text)) (null rest)) (return t))
            ((and rest (< at (length text)) (or (eq (first rest) :one) (eql (first rest) (char text at))))
             (pop rest) (incf at))
            ((and star-at (< star-at (length text))) (incf star-at) (setf at star-at rest star))
            (t (return nil))))))

(defun split-path (path)
  (loop for start = 0 then (1+ end)
        for end = (position #\/ path :start start)
        for part = (subseq path start end)
        unless (string= part "") collect part
        while end))

(defun parse-rule (line)
  "The rule in LINE, or NIL for a comment or an empty line."
  (let* ((text (string-trim '(#\Space #\Tab #\Return) line)) (keep (and (plusp (length text)) (char= #\! (char text 0))))
         (pattern (if keep (string-left-trim " " (subseq text 1)) text)) (parts (split-path pattern)))
    (unless (or (null parts) (char= #\# (char text 0)))
      (make-rule :line text :keep keep
                 :parts (mapcar (lambda (part) (if (string= part "**") :folders (glob part))) parts)
                 :anywhere (null (find #\/ (string-right-trim "/" pattern)))
                 :folder (char= #\/ (char pattern (1- (length pattern))))))))

(defun parse-rules (content)
  (when content
    (when (> (length content) 65536) (refuse 'samefold-error "~A is too long." *ignore-file*))
    (let ((text (handler-case (sb-ext:octets-to-string content :external-format :utf-8)
                  (sb-int:character-decoding-error () (refuse 'samefold-error "~A is not plain text." *ignore-file*)))))
      (remove nil (mapcar #'parse-rule (uiop:split-string text :separator '(#\Newline)))))))

(defun path-match-p (parts path)
  (cond ((null parts) (null path))
        ((eq (first parts) :folders) (loop for rest on path thereis (path-match-p (rest parts) rest)))
        (t (and path (glob-match-p (first parts) (first path)) (path-match-p (rest parts) (rest path))))))

(defun left-out-by (rules name &optional folder-p)
  "The rule that leaves NAME out, or NIL. A rule that matches a folder covers all that
is in it, and a rule to keep something wins over every other."
  (let ((found nil))
    (loop with parts = (split-path name)
          for count from 1 to (length parts)
          for path = (subseq parts 0 count)
          for folder = (or folder-p (< count (length parts)))
          do (dolist (rule rules)
               (when (and (or folder (not (rule-folder rule)))
                          (if (rule-anywhere rule)
                              (glob-match-p (first (rule-parts rule)) (first (last path)))
                              (path-match-p (rule-parts rule) path)))
                 (if (rule-keep rule) (return-from left-out-by nil) (unless found (setf found rule))))))
    found))
