;;;; notices.lisp - what needs a person, and telling them on their desktop
;;;; SPDX-License-Identifier: AGPL-3.0-or-later
;;;; SPDX-FileCopyrightText: 2026 Glenn Thompson

(in-package #:samefold/control)

(defun last-of (name) (subseq name (1+ (or (position #\/ name :from-end t) -1))))

(defun device-called (service id)
  (let ((device (find-device service id))) (if device (known-name device) "Another device")))

(defun needs (service summaries)
  "What is waiting for a person, as objects. Each has a KEY that stays the same for as
long as the same thing is waiting."
  (append
   (loop for (device folder name) in (offers service)
         collect (object "key" (format nil "offer ~A ~A" device folder) "kind" "offer" "folder" folder "name" name
                         "title" (format nil "~A would like to share ~A" (device-called service device) name)
                         "text" "Open Samefold to choose where to keep it."))
   (loop for (folder) in summaries
         append (loop for (device . entries) in (held folder)
                      collect (object "key" (format nil "deletion ~A ~A" device (shared-id folder)) "kind" "deletion"
                                      "folder" (shared-id folder) "name" (shared-name folder)
                                      "title" (format nil "~A deleted ~D files from ~A" (device-called service device) (length entries) (shared-name folder))
                                      "text" "Nothing has been deleted here yet. Open Samefold to answer.")))
   (loop for (folder nil nil nil conflicts) in summaries
         append (loop for (name . copies) in conflicts
                      collect (object "key" (format nil "versions ~A ~A ~{~A~^ ~}" (shared-id folder) name copies) "kind" "versions"
                                      "folder" (shared-id folder) "name" name
                                      "title" (format nil "~A was changed on two devices" (last-of name))
                                      "text" "Both versions are safe. Open Samefold to choose one.")))))

(defun grouped (needs)
  "NEEDS as (TITLE TEXT), with several files that have two versions in one."
  (let ((files (remove "versions" needs :key (lambda (need) (gethash "kind" need)) :test-not #'string=))
        (others (remove "versions" needs :key (lambda (need) (gethash "kind" need)) :test #'string=)))
    (append (loop for need in others collect (list (gethash "title" need) (gethash "text" need)))
            (cond ((null files) '())
                  ((null (rest files)) (list (list (gethash "title" (first files)) (gethash "text" (first files)))))
                  (t (list (list (format nil "~D files were changed on two devices" (length files))
                                 "Every version is safe. Open Samefold to choose.")))))))

(defun escape-markup (text)
  (with-output-to-string (out)
    (loop for char across text
          do (case char (#\& (write-string "&amp;" out)) (#\< (write-string "&lt;" out)) (#\> (write-string "&gt;" out)) (t (write-char char out))))))

(defvar *show* 'show-on-desktop "A function of a title and a text. Tests replace it.")

(defun show-on-desktop (title text)
  "Show a notice if this computer has a desktop that takes them. Without one, do nothing."
  (flet ((run (&rest command)
           (ignore-errors (uiop:run-program (list* "timeout" "5" command) :output :string :ignore-error-status nil))))
    (let ((abilities (run "busctl" "--user" "call" "org.freedesktop.Notifications" "/org/freedesktop/Notifications"
                          "org.freedesktop.Notifications" "GetCapabilities")))
      (when abilities
        (run "notify-send" "--app-name=Samefold" "--icon=samefold-desktop" "--" title
             (if (search "\"body-markup\"" abilities) (escape-markup text) text))))))

(defun noticed-file (service) (merge-pathnames "noticed" (home service)))

(defun tell-person (service)
  "Tell the person here about anything that has started to wait for them. What they have
been told is kept in a file, so that a restart does not say it again."
  (let* ((summaries (locked (service) (loop for folder in (folders service) collect (cons folder (fresh-summary folder)))))
         (needs (locked (service) (needs service summaries)))
         (keys (loop for need in needs collect (gethash "key" need)))
         ;; Nothing is known about a folder that has not been opened yet.
         (unknown (loop for (folder number) in summaries unless number collect (shared-id folder)))
         (told (if (eq :unread (told service))
                   (setf (told service) (and (probe-file (noticed-file service))
                                             (uiop:read-file-lines (noticed-file service) :external-format :utf-8)))
                   (told service)))
         (new (remove-if (lambda (need) (member (gethash "key" need) told :test #'string=)) needs))
         (kept (remove-if-not (lambda (key) (or (member key keys :test #'string=) (some (lambda (id) (search id key)) unknown))) told)))
    (cond ((and new (not (equal keys (last-needs service))))
           ;; More may be on its way, so wait until it has been quiet for a moment.
           (setf (last-needs service) keys))
          ((or new (/= (length kept) (length told)))
           (setf (last-needs service) keys
                 (told service) (append kept (loop for need in new collect (gethash "key" need))))
           (with-open-file (out (noticed-file service) :direction :output :if-exists :supersede :external-format :utf-8)
             (dolist (key (told service)) (write-line (substitute #\Space #\Newline key) out)))
           (when (and new (tells service))
             (loop for (title text) in (grouped new) do (funcall *show* title text)))))))

(define-request "tell-me" (service (on :any))
  (setf (tells service) (eq on t))
  (save-settings service))
