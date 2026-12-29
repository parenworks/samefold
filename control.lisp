;;;; control.lisp - how the desktop app and the command line talk to the service
;;;; SPDX-License-Identifier: AGPL-3.0-or-later
;;;; SPDX-FileCopyrightText: 2026 Glenn Thompson

;;; A Unix socket in the service's own directory, which only its owner can enter.
;;; Each line is one JSON object. A request has "do" and an "id" that comes back in
;;; the reply. After "follow", the whole state is sent each time it changes.

(defpackage #:samefold/control
  (:use #:cl #:samefold #:samefold/service)
  (:local-nicknames (#:json #:com.inuoe.jzon))
  (:export #:open-control #:close-control #:state #:handle #:socket-path))
(in-package #:samefold/control)

;; This file is the other half of the service, so it uses the service's own names.
(eval-when (:compile-toplevel :load-toplevel :execute)
  (do-symbols (symbol (find-package '#:samefold/service))
    (when (and (member (symbol-package symbol) (list (find-package '#:samefold/service) (find-package '#:samefold)))
               (not (find-symbol (symbol-name symbol) '#:samefold/control)))
      (import symbol '#:samefold/control))))

;;; ------------------------------------------------------------ what a folder holds

(defparameter *most-shown* 200 "The longest list to send. What is left out is counted, so that nothing is hidden without a word.")

(defun conflicts (replica)
  "Files with more than one version, as (NAME . COPIES)."
  (let ((found (make-hash-table :test #'equal)))
    (loop for entry being the hash-values of (entries replica)
          for original = (and (entry-hash entry) (conflict-original (entry-name entry)))
          when (and original (not (left-out-p replica (entry-name entry)))) do (push (entry-name entry) (gethash original found)))
    (loop for original being the hash-keys of found using (hash-value copies)
          collect (cons original (sort copies #'string<)))))

(defun summarise (replica number)
  (let ((files 0) (bytes 0) (gone '()) (here '()))
    (loop for entry being the hash-values of (entries replica)
          do (cond ((left-out-p replica (entry-name entry)))
                   ((string= *ignore-file* (entry-name entry)))
                   ((entry-hash entry) (incf files) (incf bytes (entry-size entry)) (push entry here))
                   (t (push entry gone))))
    (list number files bytes (sort (conflicts replica) #'string< :key #'car)
          (sort gone #'> :key #'entry-time) here)))

(defun summary-key (replica) (list (last-number replica) (samefold::rules-hash replica)))

(defun fresh-summary (folder)
  "What FOLDER holds. If it is in use just now, what it held a moment ago."
  (let ((replica (replica folder)))
    (when (and replica (not (equal (first (summary folder)) (summary-key replica)))
               (sb-thread:grab-mutex (samefold::replica-lock replica) :waitp nil))
      (unwind-protect (setf (summary folder) (summarise replica (summary-key replica)))
        (sb-thread:release-mutex (samefold::replica-lock replica))))
    (or (summary folder) (list nil 0 0 '() '() '()))))

(defun state (service)
  (locked (service)
    (let ((summaries (loop for folder in (folders service) collect (cons folder (fresh-summary folder)))))
      (object
       "device" (object "id" (own-id service) "name" (own-name service) "kind" (own-kind service) "port" (port service))
       "home" (sb-ext:native-namestring (user-homedir-pathname))
       "paused" (and (paused service) t) "tell" (and (tells service) t)
       "needs" (items (needs service summaries))
       "folders" (items (loop for (folder nil files bytes nil gone) in summaries
                              collect (object "id" (shared-id folder) "name" (shared-name folder) "path" (shared-path folder)
                                              "files" files "bytes" bytes "gone" (length gone) "devices" (items (members folder))
                                              "problem" (or (problem folder) "") "looking" (and (looking folder) (null (summary folder)))
                                              "left" (if (replica folder) (length (left-out (replica folder))) 0)
                                              "skipped" (items (when (disk folder) (skipped-groups (disk folder))))
                                              "held" (items (loop for (device . entries) in (held folder)
                                                                  collect (object "device" device "count" (length entries)))))))
       "devices" (items (loop for device in (devices service)
                              for session = (find-session service (known-id device))
                              collect (object "id" (known-id device) "name" (known-name device) "kind" (known-kind device)
                                              "address" (known-address device) "last" (last-address device)
                                              "on" (and session t) "seen" (if session 0 (seen device))
                                              "met" (and session (met session)) "has" (items (if (and session (met session)) (common session) (had device)))
                                              "way" (if session (way (link-host (session-link session))) "")
                                              "host" (or (and session (link-host (session-link session))) "")
                                              "rate" (if session (rate session) 0) "waiting" (if session (waiting session) 0)
                                              "silent" (and session (silent-p session))
                                              "trouble" (or (and (null session) (trouble device)) ""))))
       "offers" (items (loop for (device id name) in (offers service)
                             collect (object "device" device "folder" id "name" name "have" (and (find-folder service id) t))))
       "conflicts" (items (loop for (folder nil nil nil conflicts) in summaries
                                nconc (loop for (name . copies) in conflicts
                                            collect (object "folder" (shared-id folder) "name" name "copies" (length copies)))))
       "removed" (items (loop for (folder nil nil nil nil gone) in summaries
                              nconc (loop for entry in gone repeat *most-shown*
                                          collect (object "folder" (shared-id folder) "name" (entry-name entry)
                                                          "by" (entry-by entry) "time" (entry-time entry)))))
       "changes" (items (recent-changes service))
       "pairing" (let ((pairing (pairing service)))
                   (if pairing
                       (object "phase" (pairing-phase pairing) "code" (code pairing) "name" (pairing-name pairing)
                               "kind" (pairing-kind pairing) "id" (pairing-id pairing) "problem" (problem pairing))
                       'null))))))

(defun skipped-groups (disk)
  "What cannot be shared, a group for each reason, in words for a person."
  (let ((groups (list (list :large) (list :link) (list :name) (list :special))) (limit (round samefold::*largest-file* (* 1024 1024))))
    (loop for name being the hash-keys of (skipped disk) using (hash-value why) do (push name (cdr (assoc why groups))))
    (loop for (why . names) in groups for count = (length names)
          when names
            collect (flet ((title (one many) (format nil "~:D ~A" count (if (= count 1) one many))))
                      (setf names (sort names #'string<))
                      (object "count" count "names" (items (loop for name in names repeat 3 collect (plain-name name 200)))
                              "title" (ecase why
                                        (:large (title (format nil "file over ~D MB" limit) (format nil "files over ~D MB" limit)))
                                        (:link (title "link" "links")) (:name (title "item with a name that can't be used" "items with names that can't be used"))
                                        (:special (title "special file" "special files")))
                              "why" (ecase why
                                      (:large "Samefold can't share files this big yet.")
                                      (:link "A link only points to something kept elsewhere, so there is no file here to share.")
                                      (:name "The name has characters that other computers may not allow. Rename it to share it.")
                                      (:special "These only mean something to programs running on this computer.")))))))

(defun recent-changes (service)
  "The newest change to each file, newest first. A large batch is one change with a COUNT,
and its name is the folder that all its files are in."
  (let ((seen (make-hash-table :test #'equal)) (shown 0) (changes '()))
    (loop for (number folder name what by time count) in (gather (sb-thread:with-mutex ((events-lock service)) (events service)))
          while (< shown *most-shown*)
          unless (or (null (find-folder service folder)) (and (not count) (or (gethash (cons folder name) seen) (conflict-original name))))
            do (unless count (setf (gethash (cons folder name) seen) t))
               (incf shown)
               (push (object "number" number "folder" folder "name" name "what" what "by" by "time" time "count" (or count 0)) changes))
    (nreverse changes)))

;;; ------------------------------------------------------------ finding a file

(defun find-files (service text only)
  "Files, in the folder with the ID ONLY or in all, that have every word of TEXT somewhere in
their name or the folders they are in. Those with it in the name itself come first."
  (let ((words (remove "" (uiop:split-string (string-downcase text) :separator " ") :test #'string=)) (here '()) (gone '()) (looking '()))
    (flet ((match (name)
             (let ((name (string-downcase name)))
               (when (every (lambda (word) (search word name)) words)
                 (let ((start (1+ (or (position #\/ name :from-end t) -1))))
                   (if (every (lambda (word) (search word name :start2 start)) words) 0 1)))))
           (reply (found)
             (items (loop for (nil folder entry) in found repeat *most-shown*
                          collect (object "folder" (shared-id folder) "name" (entry-name entry) "by" (entry-by entry) "time" (entry-time entry))))))
      (when words
        (loop for (folder nil nil nil nil removed present)
                in (locked (service) (loop for folder in (folders service)
                                           when (or (null only) (string= only (shared-id folder)))
                                             collect (cons folder (fresh-summary folder))))
              do (unless (summary folder) (push (shared-name folder) looking))
                 (dolist (entry present)
                   (let ((rank (and (not (conflict-original (entry-name entry))) (match (entry-name entry))))) (when rank (push (list rank folder entry) here))))
                 (dolist (entry removed) (when (match (entry-name entry)) (push (list 0 folder entry) gone)))))
      (setf here (sort here (lambda (a b) (if (= (first a) (first b)) (string< (entry-name (third a)) (entry-name (third b))) (< (first a) (first b)))))
            gone (sort gone #'> :key (lambda (one) (entry-time (third one)))))
      (object "files" (reply here) "count" (length here) "removed" (reply gone) "removed-count" (length gone) "looking" (items (nreverse looking))))))

;;; ------------------------------------------------------------ comparing versions

(defun text-lines (content)
  "The lines of CONTENT if it is a text short enough to show, or :NONE."
  (if (or (null content) (> (length content) 262144) (find 0 content))
      :none
      (handler-case
          (let ((lines (uiop:split-string (string-right-trim '(#\Newline #\Return)
                                                             (sb-ext:octets-to-string content :external-format :utf-8))
                                          :separator '(#\Newline))))
            (if (> (length lines) 2000) :none (mapcar (lambda (line) (string-right-trim '(#\Return) line)) lines)))
        (sb-int:character-decoding-error () :none))))

(defun differing (lines others)
  "For each of LINES, true if it is not among the lines both share in order."
  (let* ((a (coerce lines 'vector)) (b (coerce others 'vector)) (n (length a)) (m (length b))
         (table (make-array (list (1+ n) (1+ m)) :element-type '(unsigned-byte 16) :initial-element 0)))
    (loop for i from (1- n) downto 0
          do (loop for j from (1- m) downto 0
                   do (setf (aref table i j)
                            (if (string= (aref a i) (aref b j))
                                (1+ (aref table (1+ i) (1+ j)))
                                (max (aref table (1+ i) j) (aref table i (1+ j)))))))
    (let ((i 0) (j 0) (marks (make-array n :initial-element t)))
      (loop while (and (< i n) (< j m))
            do (cond ((string= (aref a i) (aref b j)) (setf (aref marks i) nil) (incf i) (incf j))
                     ((>= (aref table (1+ i) j) (aref table i (1+ j))) (incf i))
                     (t (incf j))))
      (coerce marks 'list))))

(defparameter *lines-shown* 14)

(defun shown-lines (lines marks)
  "Enough of LINES to see the differences: those marked, and one on each side."
  (let ((near (loop for (mark . rest) on marks for before = nil then this for this = mark
                    collect (or mark before (first rest))))
        (count 0) (gap nil) (shown '()))
    (unless (some #'identity marks) (setf near (mapcar (constantly t) marks)))
    (loop for line in lines for mark in marks for close in near
          do (cond ((>= count *lines-shown*) (setf gap t) (return))
                   (close (when gap (push (object "text" "" "gap" t "changed" nil) shown))
                          (setf gap nil)
                          (incf count)
                          (push (object "text" (plain-name line 200) "gap" nil "changed" (and mark t)) shown))
                   (t (setf gap t))))
    (when gap (push (object "text" "" "gap" t "changed" nil) shown))
    (nreverse shown)))

(defun versions (folder replica name)
  "Every version of NAME that is visible now, the one that has the name first."
  (let* ((copies (cdr (assoc name (conflicts replica) :test #'string=)))
         (entries (remove nil (mapcar (lambda (name) (let ((entry (entry-for replica name))) (and entry (entry-hash entry) entry)))
                                      (cons name copies))))
         (texts (mapcar (lambda (entry) (text-lines (visible-content (disk folder) (entry-name entry)))) entries))
         (textual (and (rest texts) (notany (lambda (lines) (eq lines :none)) texts))))
    (loop for entry in entries for lines in texts for first = t then nil
          collect (object "name" (entry-name entry) "hash" (entry-hash entry) "time" (entry-time entry)
                          "size" (entry-size entry) "by" (entry-by entry) "path" (path-of (disk folder) (entry-name entry))
                          "text" (and textual t)
                          "lines" (items (when textual
                                           (shown-lines lines (differing lines (if first (second texts) (first texts))))))))))

;;; ------------------------------------------------------------ requests

(defvar *requests* (make-hash-table :test #'equal))

(defmacro define-request (name (service &rest keys) &body body)
  "Each of KEYS is a text the request must have, or (KEY :any) for any value.
REQUEST-TABLE is the request itself."
  (let ((request (intern "REQUEST-TABLE" '#:samefold/control)))
    `(setf (gethash ,name *requests*)
           (lambda (,service ,request)
             (declare (ignorable ,service ,request))
             (let ,(loop for key in keys
                         for (symbol any) = (if (consp key) key (list key nil))
                         for text = (string-downcase symbol)
                         collect `(,symbol ,(if any `(gethash ,text ,request) `(need-text ,request ,text))))
               ,@body)))))

(defun need-text (request key)
  (let ((value (gethash key request)))
    (unless (stringp value) (refuse 'samefold-error "The request has no ~A." key))
    value))

(defun handle (service request)
  "Carry out REQUEST and return the object to reply with."
  (let ((reply (handler-case
                   (let* ((name (need-text request "do"))
                          (function (or (gethash name *requests*) (refuse 'samefold-error "~A is not known." name)))
                          (value (funcall function service request)))
                     (if (hash-table-p value) value (object)))
                 (samefold-error (condition) (object "error" (princ-to-string condition)))
                 (error (condition)
                   (complain "~A: ~A" (gethash "do" request) condition)
                   (object "error" (format nil "That did not work: ~A" condition))))))
    (setf (gethash "id" reply) (gethash "id" request 'null))
    reply))

(define-request "state" (service) (state service))
(define-request "find" (service text (folder :any)) (find-files service text (and (stringp folder) folder)))

;;; Folders

(defun full-path (text)
  (let ((text (if (and (plusp (length text)) (char= #\~ (char text 0)) (or (= 1 (length text)) (char= #\/ (char text 1))))
                  (concatenate 'string (string-right-trim "/" (sb-ext:native-namestring (user-homedir-pathname))) (subseq text 1))
                  text)))
    (unless (and (plusp (length text)) (char= #\/ (char text 0)))
      (refuse 'samefold-error "Give the folder's full path."))
    (when (search "/../" (concatenate 'string text "/")) (refuse 'samefold-error "Give the folder's full path."))
    (let ((path (concatenate 'string (string-right-trim "/" text) "/")))
      ;; A link would make the same folder look like two.
      (if (file-status path)
          (concatenate 'string (string-right-trim "/" (sb-ext:native-namestring (truename (sb-ext:parse-native-namestring path)))) "/")
          path))))

(defun check-place (service path)
  "Refuse a folder that should not be shared."
  (when (member path (list "/" (full-path "~")) :test #'string=)
    (refuse 'samefold-error "Choose a folder inside your home folder, not all of it."))
  (dolist (folder (folders service))
    (let ((other (shared-path folder)))
      (when (string= path other) (refuse 'samefold-error "~A is already shared." (shared-name folder)))
      (when (or (uiop:string-prefix-p path other) (uiop:string-prefix-p other path))
        (refuse 'samefold-error "That overlaps with ~A, which is already shared." (shared-name folder)))))
  (loop for end = (position #\/ path :from-end t) then (position #\/ path :from-end t :end end)
        while end
        do (when (file-status (concatenate 'string (subseq path 0 end) "/.stfolder"))
             (refuse 'samefold-error "Syncthing looks after this folder. Two programs syncing the same files can undo each other's work."))))

(defun add-folder (service id name path members)
  (locked (service)
    (check-place service path)
    (unless (file-status path) (refuse 'samefold-error "There is no folder ~A" path))
    (unless (shared-p path) (share-folder path))
    (let ((folder (make-instance 'shared :id id :name name :path path :members members)) (list (concatenate 'string path *ignore-file*)))
      ;; Someone who starts to share a folder gets the usual list. Someone who takes
      ;; one gets the list that comes with it.
      (unless (or members (file-status list)) (write-file list (list-text (usual-rules))))
      (setf (folders service) (append (folders service) (list folder)))
      (save-settings service)
      folder)))

(defun last-part (path)
  (let ((end (1- (length path)))) (subseq path (1+ (or (position #\/ path :from-end t :end end) -1)) end)))

(define-request "share" (service path (name :any))
  (let* ((path (full-path path))
         (folder (add-folder service (random-name)
                             (plain-name (if (and (stringp name) (string/= "" name)) name (last-part path)) 80) path '())))
    (object "folder" (shared-id folder))))

(define-request "unshare" (service folder)
  (let ((shared (need-folder service folder)))
    (locked (service)
      (setf (folders service) (remove shared (folders service)))
      (save-settings service))
    (run-thread service "close folder"
                (lambda ()
                  (loop until (zerop (users shared)) do (nudge service) (sleep .2))
                  (sb-thread:with-mutex ((samefold/service::lock shared)) (close-shared shared))))))

(define-request "give" (service folder device (on :any))
  (let ((shared (need-folder service folder)))
    (need-device service device)
    (locked (service)
      (setf (members shared) (remove device (members shared) :test #'string=)
            (held shared) (remove device (held shared) :key #'car :test #'string=))
      (when (eq on t) (push device (members shared)))
      (save-settings service))
    (nudge service)))

(define-request "accept" (service folder device (path :any))
  (let ((offer (or (find-if (lambda (offer) (and (string= device (first offer)) (string= folder (second offer)))) (offers service))
                   (refuse 'samefold-error "That folder is no longer on offer.")))
        (shared (find-folder service folder)))
    (cond (shared (locked (service)
                    (pushnew device (members shared) :test #'string=)
                    (save-settings service)))
          (t (let ((path (full-path (if (stringp path) path ""))))
               (locked (service) (check-place service path))
               (ensure-directories-exist (sb-ext:parse-native-namestring path))
               (add-folder service folder (third offer) path (list device)))))
    (locked (service) (setf (offers service) (remove offer (offers service))) (save-settings service))
    (nudge service)
    (object "folder" folder)))

(define-request "decline" (service folder)
  (locked (service)
    (pushnew folder (declined service) :test #'string=)
    (setf (offers service) (remove folder (offers service) :key #'second :test #'string=))
    (save-settings service)))

(define-request "answer-deletion" (service folder device (accept :any))
  (let* ((shared (need-folder service folder)) (held (assoc device (held shared) :test #'string=)))
    (when held
      (if (eq accept t)
          (locked (service) (pushnew device (allowed shared) :test #'string=))
          (with-replica (replica service shared) (keep-mine replica (cdr held))))
      (locked (service) (setf (held shared) (remove held (held shared))))
      (note-change service)
      (nudge service))))

;;; Devices

(define-request "pair" (service (address :any)) (start-pairing service (and (stringp address) (string/= "" address) address)))
(define-request "pair-answer" (service (match :any))
  (let ((pairing (pairing service)))
    (when (and pairing (string= "compare" (pairing-phase pairing)))
      (setf (answer pairing) (eq match t))
      (sb-thread:signal-semaphore (answered pairing)))))
(define-request "pair-stop" (service) (end-pairing service))

(define-request "forget" (service device)
  (let ((known (need-device service device)) (session (find-session service device)))
    (locked (service)
      (setf (devices service) (remove known (devices service))
            (offers service) (remove device (offers service) :key #'first :test #'string=))
      (dolist (folder (folders service))
        (setf (members folder) (remove device (members folder) :test #'string=)
              (held folder) (remove device (held folder) :key #'car :test #'string=)))
      (save-settings service))
    (when session (stop-session session))))

(define-request "set-address" (service device address)
  (let ((known (need-device service device)))
    (when (string/= "" (string-trim " " address)) (address address))
    (setf (known-address known) (string-trim " " address))
    (save-settings service)
    (nudge service)))

(define-request "rename" (service name (device :any))
  (let ((name (plain-name name)))
    (when (string= "" name) (refuse 'samefold-error "Give it a name."))
    (if (stringp device)
        (setf (known-name (need-device service device)) name)
        (setf (own-name service) name))
    (save-settings service)))

(define-request "pause" (service (on :any))
  (locked (service)
    (setf (paused service) (eq on t))
    (when (paused service) (loop for (nil . session) in (sessions service) do (stop-session session)))
    (save-settings service))
  (nudge service))

(define-request "nudge" (service) (nudge service))

(define-request "web" (service (on :any) (password :any) (reach :any))
  (let ((changes (append (when (member on '(t nil)) (when (nth-value 1 (gethash "on" request-table)) (list :on on)))
                         (when (stringp password) (list :password password)) (when (stringp reach) (list :reach reach)))))
    (if changes
        (apply #'uiop:symbol-call :samefold/web :set-web service changes)
        (uiop:symbol-call :samefold/web :web-status service))))

(define-request "places" (service path)
  ;; Folders inside PATH, for a page that has no file chooser.
  (let* ((path (full-path path)) (names '()))
    (unless (file-status path) (refuse 'samefold-error "There is no folder ~A" path))
    (handler-case
        (samefold::map-folder (lambda (name)
                                (when (and (char/= #\. (char name 0)) (< (length names) 2000)
                                           (let ((status (file-status (concatenate 'string path name)))) (and status (eq :folder (samefold::kind status)))))
                                  (push name names)))
                              path)
      (sb-posix:syscall-error () (refuse 'samefold-error "~A cannot be opened." path)))
    (object "path" path "up" (if (string= path "/") 'null (subseq path 0 (1+ (position #\/ path :from-end t :end (1- (length path))))))
            "folders" (items (sort names #'string-lessp)))))

(define-request "nearby" (service)
  (object "devices"
          (items
           (ignore-errors
            (let ((peers (gethash "Peer" (json:parse (uiop:run-program '("timeout" "3" "tailscale" "status" "--json") :output :string)))))
              (loop for peer being the hash-values of peers
                    when (and (eq t (gethash "Online" peer)) (plusp (length (gethash "TailscaleIPs" peer))))
                      collect (object "name" (plain-name (get-text peer "HostName")) "address" (aref (gethash "TailscaleIPs" peer) 0)
                                      "system" (get-text peer "OS"))))))))

;;; Which files are left out

(defparameter *groups*
  '(("Files the system makes" "Folder pictures and settings that mean nothing on another device." t
     (".DS_Store" "._*" "Thumbs.db" "desktop.ini" ".directory" ".Trash-*/" "$RECYCLE.BIN/" ".fuse_hidden*" ".nfs*"))
    ("Unfinished and locked files" "Downloads still under way, and the marks programs leave while a document is open." t
     ("*.part" "*.crdownload" "*.partial" "~$*" ".~lock.*#"))
    ("Editor working files" "Backups, swap and autosave files from Emacs, Vim and others." t
     ("*~" "\\#*#" ".#*" ".*.sw?"))
    ("Packages that can be fetched again" "Often thousands of small files, such as node_modules." nil
     ("node_modules/" ".venv/" "__pycache__/" "*.pyc" "*.fasl"))
    ("Git's own folders" "Two devices changing one can damage it. Use Git itself to move these." nil
     (".git/")))
  "Name, why, whether a new folder starts with it, and its lines.")

(defun usual-rules () (loop for (nil nil usual lines) in *groups* when usual append lines))

(defun list-text (lines)
  (sb-ext:string-to-octets
   (format nil "# Files Samefold leaves out of this folder, on every device. One on each line.~%~
                # name, *.ending, /path/from/here, folder/ and !never-leave-this-out~%~{~A~%~}" lines)
   :external-format :utf-8))

(defun need-shared-file (replica name)
  (samefold::read-rules replica)
  (let ((rule (left-out-p replica name)))
    (when rule (refuse 'samefold-error "~A is left out by the line ~A." name (rule-line rule)))))

(defun escaped (name)
  (with-output-to-string (out)
    (loop for char across name do (when (find char "*?\\") (write-char #\\ out)) (write-char char out))))

(defun ways-to-leave-out (name)
  "Lines that would leave NAME out, as objects with the line and what it covers."
  (let* ((slash (position #\/ name :from-end t)) (dot (position #\. name :from-end t :start (1+ (or slash -1)))))
    (loop for (what line of) in (list (list "file" (format nil "/~A" (escaped name)) (subseq name (1+ (or slash -1))))
                                      (when (and dot (> dot (1+ (or slash -1))) (< (1+ dot) (length name)))
                                        (list "ending" (format nil "*~A" (escaped (subseq name dot))) (subseq name dot)))
                                      (when slash (list "folder" (format nil "/~A/" (escaped (subseq name 0 slash))) (subseq name 0 slash))))
          for rule = (and line (parse-rule line))
          when (and rule (left-out-by (list rule) name)) collect (object "what" what "line" line "of" of))))

(defun describe-rules (replica)
  (let* ((lines (mapcar #'rule-line (rules replica))) (grouped (loop for (nil nil nil lines) in *groups* append lines))
         (left (left-out replica)))
    (object "groups" (items (loop for (name why nil group) in *groups*
                                  collect (object "name" name "why" why "lines" (items group)
                                                  "on" (and (subsetp group lines :test #'string=) t))))
            ;; A group that is only partly there is shown line by line.
            "lines" (items (remove-duplicates
                            (remove-if (lambda (line) (and (member line grouped :test #'string=)
                                                           (loop for (nil nil nil group) in *groups*
                                                                 thereis (and (member line group :test #'string=)
                                                                              (subsetp group lines :test #'string=)))))
                                       lines)
                            :test #'string=))
            "count" (length left)
            "left" (items (loop repeat 300 for (name . rule) in left
                                collect (object "name" (plain-name name 300) "line" (rule-line rule)))))))

(define-request "rules" (service folder)
  (with-replica (replica service (need-folder service folder))
    (holding (replica) (scan replica) (describe-rules replica))))

(define-request "try-rule" (service folder line)
  (let ((rule (parse-rule line)))
    (unless rule (refuse 'samefold-error "Type a name, or an ending such as *.iso."))
    (with-replica (replica service (need-folder service folder))
      (holding (replica)
        (let ((count 0) (bytes 0) (names '()) (all (cons rule (rules replica))))
          (loop for entry being the hash-values of (entries replica)
                when (and (entry-hash entry) (string/= *ignore-file* (entry-name entry))
                          (not (left-out-p replica (entry-name entry))) (left-out-by all (entry-name entry)))
                  do (incf count) (incf bytes (entry-size entry))
                     (when (<= count 3) (push (entry-name entry) names)))
          (object "keep" (rule-keep rule) "count" count "bytes" bytes "names" (items (nreverse names))))))))

(define-request "leave-out" (service folder)
  (let ((shared (need-folder service folder)) (add (get-items request-table "add")) (gone (get-items request-table "remove")))
    (unless (every (lambda (line) (and (stringp line) (< (length line) 1000) (not (find #\Newline line)) (parse-rule line))) add)
      (refuse 'samefold-error "Type a name, or an ending such as *.iso."))
    (with-replica (replica service shared)
      (prog1 (holding (replica)
               (samefold::read-rules replica)
               (let* ((content (visible-content (disk shared) *ignore-file*))
                      (text (if content (sb-ext:octets-to-string content :external-format :utf-8)
                                (sb-ext:octets-to-string (list-text '()) :external-format :utf-8)))
                      (lines (remove-if (lambda (line) (member (plain-line line) gone :test #'string=))
                                        (uiop:split-string (string-right-trim '(#\Newline) text) :separator '(#\Newline)))))
                 (dolist (line add)
                   (unless (member (plain-line line) lines :key #'plain-line :test #'string=)
                     (setf lines (append lines (list (plain-line line))))))
                 (put-here replica *ignore-file*
                           (sb-ext:string-to-octets (format nil "~{~A~%~}" lines) :external-format :utf-8)
                           :expected (and content (hash-content content)))
                 (scan replica)
                 (describe-rules replica)))
        (note-change service)
        (nudge service)))))

(defun plain-line (line) (string-trim '(#\Space #\Tab #\Return) line))

;;; Files

(define-request "file" (service folder name)
  (unless (safe-name-p name) (refuse 'samefold-error "That is not a file in the folder."))
  (let ((shared (need-folder service folder)))
    (with-replica (replica service shared)
      (holding (replica)
        (need-shared-file replica name)
        (let ((entry (samefold::notice replica name)))
          (object "folder" folder "name" name "leave" (items (ways-to-leave-out name)) "path" (path-of (disk shared) name)
                  "there" (and entry (entry-hash entry) t)
                  "hash" (or (and entry (entry-hash entry)) "") "size" (if entry (entry-size entry) 0)
                  "time" (if entry (entry-time entry) 0) "by" (if entry (entry-by entry) "")
                  "versions" (items (versions shared replica name))
                  "kept" (items (loop for (file time size) in (kept-versions (disk shared) name)
                                      collect (object "file" file "time" time "size" size)))))))))

(define-request "restore" (service folder name file hash)
  (unless (safe-name-p name) (refuse 'samefold-error "That is not a file in the folder."))
  (let ((shared (need-folder service folder)))
    (with-replica (replica service shared)
      (holding (replica) (need-shared-file replica name))
      (put-here replica name (kept-content (disk shared) name file) :expected (if (string= hash "") nil hash))))
  (nudge service))

(defun friendly-name (service replica entry original)
  "A free name for a second version that is to stay, such as \"plan (from Studio).org\"."
  (let* ((device (find-device service (entry-by entry)))
         (from (substitute #\_ #\/ (cond (device (known-name device))
                                         ((string= (own-id service) (entry-by entry)) (own-name service))
                                         (t "another device"))))
         (start (1+ (or (position #\/ original :from-end t) -1))) (dot (position #\. original :from-end t :start start))
         (end (if (and dot (> dot start)) dot (length original))))
    (loop for number from 1
          for name = (format nil "~A (from ~A~:[ ~D~;~*~])~A" (subseq original 0 end) from (= number 1) number (subseq original end))
          unless (samefold::visible-hash (replica-store replica) name) return name)))

(define-request "settle" (service folder name hash (use :any))
  ;; USE is the hash of the version to keep, or null to keep every version as a file.
  (let ((shared (need-folder service folder)))
    (with-replica (replica service shared)
      (holding (replica)
        (samefold::notice replica name)
        (let* ((copies (loop for copy in (cdr (assoc name (conflicts replica) :test #'string=))
                             for entry = (samefold::notice replica copy)
                             when (and entry (entry-hash entry)) collect entry))
               (mine (entry-for replica name)) (now (or (and mine (entry-hash mine)) "")))
          (unless (string= now hash) (refuse 'changed-since "~A has changed since you looked. Look again." name))
          (cond ((stringp use)
                 (unless (string= use now)
                   (let ((chosen (or (find use copies :key #'entry-hash :test #'string=)
                                     (refuse 'changed-since "That version has changed since you looked. Look again."))))
                     (put-here replica name (visible-content (disk shared) (entry-name chosen))
                               :expected (if (string= now "") nil now)))))
                (t (dolist (entry copies)
                     (put-here replica (friendly-name service replica entry name)
                               (visible-content (disk shared) (entry-name entry)) :expected nil))))
          (dolist (entry copies) (put-here replica (entry-name entry) nil :expected (entry-hash entry)))))))
  (nudge service))

;;; ------------------------------------------------------------ the socket

(defun socket-path (home) (sb-ext:native-namestring (merge-pathnames "control" (uiop:ensure-directory-pathname home))))

(defclass client ()
  ((out :initarg :out :reader out)
   (socket :initarg :socket :reader client-socket)
   (last :initform "" :accessor last-sent)
   (lock :initform (sb-thread:make-mutex :name "client") :reader client-lock)))

(defun send-line (client text)
  (sb-thread:with-mutex ((client-lock client))
    (within (5) (write-line text (out client)) (finish-output (out client)))))

(defun serve-client (service socket)
  (let* ((in (sb-bsd-sockets:socket-make-stream socket :input t :element-type 'character :external-format :utf-8 :buffering :full))
         (out (sb-sys:make-fd-stream (sb-posix:dup (sb-bsd-sockets:socket-file-descriptor socket))
                                     :output t :external-format :utf-8 :buffering :full))
         (client (make-instance 'client :out out :socket socket)))
    (unwind-protect
         (handler-case
             (loop for line = (read-line in nil) while line
                   do (let ((request (ignore-errors (json:parse line))))
                        (cond ((not (hash-table-p request)) (send-line client (json:stringify (object "error" "That is not a request."))))
                              ((equal "follow" (gethash "do" request))
                               (locked (service) (push client (followers service)))
                               (note-change service))
                              (t (send-line client (json:stringify (handle service request)))))))
           (error () nil))
      (locked (service) (setf (followers service) (remove client (followers service))))
      (sb-thread:with-mutex ((client-lock client)) (ignore-errors (close out :abort t)))
      (ignore-errors (sb-bsd-sockets:socket-close socket)))))

(defun tell-followers (service)
  "Send the state to those who follow it, a few times a second while it changes."
  (loop with ticks = 0
        while (running-p service)
        do (handler-case
               (progn
                 (when (zerop (mod (incf ticks) 4))
                   (loop for (nil . session) in (locked (service) (copy-list (sessions service)))
                         do (let ((rate (- (bytes-moved session) (counted session))))
                              (setf (counted session) (bytes-moved session))
                              (unless (= rate (rate session)) (setf (rate session) rate) (note-change service)))))
                 (when (and (changed-p service) (or (followers service) (plusp (watchers service))))
                   (setf (changed-p service) nil)
                   (let* ((state (state service)) (text (json:stringify (object "state" state))))
                     (when (plusp (watchers service)) (uiop:symbol-call :samefold/web :publish service state text))
                     (dolist (client (locked (service) (copy-list (followers service))))
                       (unless (string= text (last-sent client))
                         (handler-case (progn (send-line client text) (setf (last-sent client) text))
                           (error ()
                             (locked (service) (setf (followers service) (remove client (followers service))))
                             (ignore-errors (sb-bsd-sockets:socket-shutdown (client-socket client) :direction :io)))))))))
             (error (condition) (complain "~A" condition)))
           (sleep .25)))

(defun open-control (service)
  (let ((path (socket-path (home service))) (socket (make-instance 'sb-bsd-sockets:local-socket :type :stream)))
    ;; The lock on the service's directory shows that nobody else is using this.
    (when (file-status path) (sb-posix:unlink path))
    (sb-bsd-sockets:socket-bind socket path)
    (sb-posix:chmod path #o600)
    (sb-bsd-sockets:socket-listen socket 8)
    (setf (control service) socket)
    (run-thread service "control"
                (lambda ()
                  (loop while (running-p service)
                        do (let ((client (ignore-errors (sb-bsd-sockets:socket-accept socket))))
                             (if client
                                 (run-thread service "client" (lambda () (serve-client service client)))
                                 (sleep .2))))))
    (run-thread service "followers" (lambda () (tell-followers service)))))

(defun close-control (service)
  (let ((socket (shiftf (control service) nil)))
    (when socket
      (ignore-errors (sb-bsd-sockets:socket-shutdown socket :direction :io))
      (ignore-errors (sb-bsd-sockets:socket-close socket))
      (dolist (client (followers service))
        (ignore-errors (sb-bsd-sockets:socket-shutdown (client-socket client) :direction :io)))
      (ignore-errors (sb-posix:unlink (socket-path (home service)))))))
