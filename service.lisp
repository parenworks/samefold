;;;; service.lisp - the background program: several folders, several devices
;;;; SPDX-License-Identifier: AGPL-3.0-or-later
;;;; SPDX-FileCopyrightText: 2026 Glenn Thompson

;;; One service runs for each person. It answers and calls the approved devices,
;;; and the desktop app and the command line tell it what to do (see control.lisp).
;;;
;;; Locks are always taken in this order: a folder's, the service's, the events'.
;;; Nothing waits for another device while holding any of them.

(defpackage #:samefold/service
  (:use #:cl #:samefold)
  (:local-nicknames (#:json #:com.inuoe.jzon))
  (:import-from #:samefold
                #:refuse #:quiet-for #:use-small-packets #:random-name #:unix-time #:within #:interrupt-link #:link-host #:welcome #:cut-off
                #:folder-broken #:trouble-there #:link-trouble #:changed-since #:deletions #:holding
                #:send-value #:receive-value #:check-shape #:*moved* #:*progress*
                #:entries #:entry-for #:entry-name #:entry-hash #:entry-size #:entry-time #:entry-by #:entry-edits
                #:last-number #:replica-store #:replica-broken #:put-here #:keep-mine #:conflict-original
                #:visible-content #:path-of #:kept-versions #:kept-content #:clear-kept #:read-file #:write-file
                #:file-status #:safe-name-p #:hash-content #:left-out #:left-out-p #:left-out-by #:*ignore-file*
                #:rules #:rule-line #:rule-keep #:parse-rule)
  (:export #:service #:start-service #:stop-service #:*port* #:web-to-save))
(in-package #:samefold/service)

(defparameter *port* 21520)

;;; ------------------------------------------------------------ what it knows

(defclass shared ()
  ((id :initarg :id :reader shared-id)
   (name :initarg :name :accessor shared-name)
   (path :initarg :path :reader shared-path)
   (members :initarg :members :initform '() :accessor members :documentation "IDs of the devices it is shared with.")
   (lock :initform (sb-thread:make-mutex :name "shared folder") :reader lock)
   (disk :initform nil :accessor disk)
   (replica :initform nil :accessor replica)
   (users :initform 0 :accessor users)
   (problem :initform nil :accessor problem)
   (held :initform '() :accessor held :documentation "Mass deletions waiting for an answer, as (DEVICE . ENTRIES).")
   (allowed :initform '() :accessor allowed :documentation "Devices whose mass deletion a person has allowed.")
   (scanned :initform 0 :accessor scanned)
   (looking :initform nil :accessor looking)
   (summary :initform nil :accessor summary :documentation "(NUMBER . what was worked out at that number)."))
  (:documentation "A folder that is shared."))

(defclass known ()
  ((id :initarg :id :reader known-id)
   (name :initarg :name :accessor known-name)
   (kind :initarg :kind :accessor known-kind)
   (address :initarg :address :initform "" :accessor known-address :documentation "As typed by a person, or empty.")
   (last-address :initarg :last-address :initform "" :accessor last-address :documentation "Where it was last found.")
   (seen :initarg :seen :initform 0 :accessor seen)
   (had :initarg :had :initform '() :accessor had :documentation "The folders it had accepted when last met.")
   (trouble :initform nil :accessor trouble)
   (next-call :initform 0 :accessor next-call)
   (wait :initform 0 :accessor wait-time))
  (:documentation "An approved device."))

(defclass session ()
  ((device :initarg :device :reader session-device)
   (link :initarg :link :reader session-link)
   (outgoing :initarg :outgoing :reader outgoing-p)
   (wake :initform (sb-thread:make-semaphore) :reader wake)
   (moved :initform 0 :accessor bytes-moved)
   (counted :initform 0 :accessor counted)
   (rate :initform 0 :accessor rate)
   (waiting :initform 0 :accessor waiting)
   (common :initform '() :accessor common :documentation "IDs of the folders both sides have.")
   (met :initform nil :accessor met :documentation "True once every folder has been compared.")
   (busy :initform nil :accessor busy-p :documentation "True during a meeting, when something should be arriving.")
   (silent :initform nil :accessor silent-p :documentation "True if nothing has arrived for a while during a meeting.")
   (stopped :initform nil :accessor stopped-p)))

(defclass pairing ()
  ((phase :initarg :phase :accessor pairing-phase :documentation "waiting, connecting, compare, agreeing, done or failed")
   (code :initform "" :accessor code)
   (id :initform "" :accessor pairing-id)
   (name :initform "" :accessor pairing-name)
   (kind :initform "" :accessor pairing-kind)
   (problem :initform "" :accessor problem)
   (answer :initform nil :accessor answer)
   (answered :initform (sb-thread:make-semaphore) :reader answered)
   (link :initform nil :accessor pairing-link)))

(defclass service ()
  ((home :initarg :home :reader home)
   (identity :initarg :identity :reader own-identity)
   (id :initarg :id :reader own-id)
   (name :initform "" :accessor own-name)
   (kind :initform "" :accessor own-kind)
   (port :initform *port* :accessor port)
   (paused :initform nil :accessor paused)
   (folders :initform '() :accessor folders)
   (devices :initform '() :accessor devices)
   (declined :initform '() :accessor declined :documentation "Offers a person turned down, as folder IDs.")
   (offers :initform '() :accessor offers
           :documentation "(DEVICE FOLDER-ID NAME). Kept after the device has gone, so that an
answer does not have to wait until both are there.")
   (sessions :initform '() :accessor sessions)
   (greeting :initform 0 :accessor greeting :documentation "Connections that have not yet shown who they are.")
   (pairing :initform nil :accessor pairing)
   (events :initform '() :accessor events :documentation "Newest first.")
   (unsaved-events :initform '() :accessor unsaved-events)
   (events-lock :initform (sb-thread:make-mutex :name "events") :reader events-lock)
   (event-number :initform 0 :accessor event-number)
   (followers :initform '() :accessor followers)
   (watchers :initform 0 :accessor watchers :documentation "Web pages that are open.")
   (web :initform nil :accessor web)
   (tells :initform t :accessor tells :documentation "True to tell the person here when something needs them.")
   (told :initform :unread :accessor told :documentation "Keys of what they have been told.")
   (last-needs :initform '() :accessor last-needs)
   (changed :initform t :accessor changed-p)
   (running :initform t :accessor running-p)
   (lock :initform (sb-thread:make-mutex :name "service") :reader lock)
   (home-lock :initarg :home-lock :reader home-lock)
   (listener :initform nil :accessor listener)
   (control :initform nil :accessor control)
   (threads :initform '() :accessor threads)))

(defgeneric web-to-save (web) (:method ((web null)) 'null))

(defmacro locked ((service) &body body) `(sb-thread:with-recursive-lock ((lock ,service)) ,@body))

(defun note-change (service) (setf (changed-p service) t))

(defun find-device (service id) (find id (devices service) :key #'known-id :test #'string=))
(defun find-folder (service id) (find id (folders service) :key #'shared-id :test #'string=))
(defun find-session (service id) (cdr (assoc id (sessions service) :test #'string=)))

(defun need-device (service id) (or (find-device service id) (refuse 'samefold-error "There is no such device.")))
(defun need-folder (service id) (or (find-folder service id) (refuse 'samefold-error "There is no such folder.")))

(defun plain-name (text &optional (longest 40))
  "TEXT made safe to show: one line, no control characters, not too long."
  (let ((clean (string-trim " " (remove-if (lambda (char) (or (char< char #\Space) (char= char #\Rubout)
                                                              ;; Characters that reorder or hide the text around them.
                                                              (<= #x200b (char-code char) #x200f)
                                                              (<= #x202a (char-code char) #x202e)
                                                              (<= #x2060 (char-code char) #x206f)))
                                           text))))
    (subseq clean 0 (min longest (length clean)))))

(defparameter *kinds* '("laptop" "desktop" "server" "phone"))
(defun plain-kind (text) (or (find text *kinds* :test #'equal) "desktop"))

(defun run-thread (service name function)
  (locked (service)
    (setf (threads service) (remove-if-not #'sb-thread:thread-alive-p (threads service)))
    (let ((thread (sb-thread:make-thread function :name name)))
      (push thread (threads service))
      thread)))

(defun complain (control &rest arguments)
  (format *error-output* "~&~?~%" control arguments)
  (finish-output *error-output*))

;;; ------------------------------------------------------------ settings

(defun object (&rest pairs)
  "A JSON object. Lists in it become arrays."
  (let ((table (make-hash-table :test #'equal)))
    (loop for (key value) on pairs by #'cddr
          do (setf (gethash key table) (if (consp value) (coerce value 'vector) value)))
    table))
(defun items (list) (coerce list 'vector))
(defun get-text (table key &optional (default ""))
  (let ((value (gethash key table))) (if (stringp value) value default)))
(defun get-items (table key) (let ((value (gethash key table))) (if (and (vectorp value) (not (stringp value))) (coerce value 'list) '())))

(defun settings-file (service) (merge-pathnames "settings.json" (home service)))

(defun save-settings (service)
  (locked (service)
    (let* ((path (sb-ext:native-namestring (settings-file service))) (new (concatenate 'string path ".new"))
           (text (json:stringify
                  (object "name" (own-name service) "kind" (own-kind service) "port" (port service)
                          "web" (web-to-save (web service)) "tell" (and (tells service) t)
                          "paused" (and (paused service) t) "declined" (items (declined service))
                          "offers" (items (loop for (device folder name) in (offers service)
                                                collect (object "device" device "folder" folder "name" name)))
                          "folders" (items (loop for folder in (folders service)
                                                 collect (object "id" (shared-id folder) "name" (shared-name folder)
                                                                 "path" (shared-path folder)
                                                                 "devices" (items (members folder)))))
                          "devices" (items (loop for device in (devices service)
                                                 collect (object "id" (known-id device) "name" (known-name device)
                                                                 "kind" (known-kind device)
                                                                 "address" (known-address device)
                                                                 "last" (last-address device) "seen" (seen device)
                                                                 "had" (items (had device))))))
                  :pretty t)))
      (when (file-status new) (sb-posix:unlink new))
      (write-file new (sb-ext:string-to-octets text :external-format :utf-8) :mode #o600)
      (sb-posix:rename new path)
      (note-change service))))

(defun load-settings (service)
  (if (probe-file (settings-file service))
      (let ((settings (json:parse (uiop:read-file-string (settings-file service) :external-format :utf-8))))
        (setf (own-name service) (plain-name (get-text settings "name"))
              (own-kind service) (plain-kind (get-text settings "kind"))
              (port service) (let ((port (gethash "port" settings))) (if (typep port '(integer 1 65535)) port *port*))
              (paused service) (eq t (gethash "paused" settings))
              (tells service) (nth-value 0 (gethash "tell" settings t))
              (web service) (uiop:symbol-call :samefold/web :load-web service (gethash "web" settings))
              (declined service) (get-items settings "declined")
              (offers service) (loop for offer in (get-items settings "offers")
                                     collect (list (get-text offer "device") (get-text offer "folder") (get-text offer "name")))
              (devices service)
              (loop for device in (get-items settings "devices")
                    collect (make-instance 'known :id (id-string (parse-id (get-text device "id")))
                                                  :name (plain-name (get-text device "name"))
                                                  :kind (plain-kind (get-text device "kind"))
                                                  :address (get-text device "address")
                                                  :last-address (get-text device "last")
                                                  :had (get-items device "had")
                                                  :seen (let ((seen (gethash "seen" device))) (if (integerp seen) seen 0))))
              (folders service)
              (loop for folder in (get-items settings "folders")
                    collect (make-instance 'shared :id (get-text folder "id") :name (get-text folder "name")
                                                   :path (get-text folder "path") :members (get-items folder "devices")))))
      (setf (own-name service) (plain-name (machine-instance))
            (own-kind service) (if (directory "/sys/class/power_supply/BAT*/") "laptop" "desktop")))
  (when (string= "" (own-name service)) (setf (own-name service) "This device")))

;;; ------------------------------------------------------------ what happened

(defparameter *events-kept* 1000)
(defparameter *batch* 20 "This many files changed in the same way, one soon after another, are shown as one line.")
(defparameter *batch-gap* 60 "The most seconds between two changes of one batch.")

(defun shared-place (a b)
  "The folder that the places A and B are both in, without its last slash. \"\" is the top."
  (let ((end (mismatch a b)))
    (cond ((null end) a)
          ((and (= end (length a)) (char= #\/ (char b end))) a)
          ((and (= end (length b)) (char= #\/ (char a end))) b)
          (t (subseq a 0 (or (position #\/ a :end end :from-end t) 0))))))

(defun gather (events)
  "EVENTS, newest first, with each large batch as one event: its name is the folder that all
its files are in, and at the end is how many there were."
  (let ((open (make-hash-table :test #'equal)) (batches (make-hash-table :test #'eq)))
    ;; A batch is (OLDEST-TIME COUNT PLACE NAMES).
    (dolist (event events)
      (destructuring-bind (number folder name what by time &optional count) event
        (declare (ignore number))
        (let* ((place (if count name (subseq name 0 (or (position #\/ name :from-end t) 0))))
               ;; Only what is in the same folder at the top belongs together.
               (key (list folder what by (subseq place 0 (position #\/ place)))) (batch (gethash key open)))
          (unless (and batch (<= (- (first batch) time) *batch-gap*))
            (setf batch (list time 0 place (make-hash-table :test #'equal)) (gethash key open) batch))
          (setf (first batch) time (third batch) (shared-place (third batch) place) (gethash event batches) batch)
          (cond (count (incf (second batch) count))
                ((not (gethash name (fourth batch))) (setf (gethash name (fourth batch)) t) (incf (second batch)))))))
    (let ((told (make-hash-table :test #'eq)))
      (loop for event in events for batch = (gethash event batches)
            for (number folder nil what by time) = event
            if (< (second batch) *batch*) collect event
              else unless (gethash batch told)
                     collect (progn (setf (gethash batch told) t) (list number folder (third batch) what by time (second batch)))))))

(defun newest (events) (let ((events (gather events))) (subseq events 0 (min *events-kept* (length events)))))

(defun events-file (service) (merge-pathnames "history" (home service)))

(defun note-event (service folder what entry)
  "Called while the folder is held, so it only makes a note for later."
  (sb-thread:with-mutex ((events-lock service))
    (let ((event (list (incf (event-number service)) (shared-id folder) (entry-name entry)
                       (string-downcase what) (entry-by entry) (unix-time))))
      (push event (events service))
      (push event (unsaved-events service))
      (when (zerop (mod (event-number service) *events-kept*))
        (setf (events service) (newest (events service))
              (unsaved-events service) (newest (unsaved-events service))))))
  (note-change service))

(defun save-events (service)
  "Add new events to the history. Losing the last few in a crash does no harm."
  (let ((new (sb-thread:with-mutex ((events-lock service)) (reverse (shiftf (unsaved-events service) '())))))
    (when new
      (with-open-file (out (events-file service) :direction :output :if-exists :append :if-does-not-exist :create
                                                 :external-format :utf-8)
        (dolist (event new) (write-line (json:stringify (items event)) out))))))

(defun load-events (service)
  (when (probe-file (events-file service))
    (let ((lines (uiop:read-file-lines (events-file service) :external-format '(:utf-8 :replacement #\?))))
      (dolist (line lines)
        (let ((event (ignore-errors (json:parse line))))
          (when (and (typep event '(or (vector * 6) (vector * 7))) (stringp (aref event 2)) (integerp (aref event 5))
                     (or (= 6 (length event)) (typep (aref event 6) '(integer 1))))
            (setf (aref event 0) (incf (event-number service)))
            (push (coerce event 'list) (events service)))))
      (setf (events service) (newest (events service)))
      (when (> (length lines) (* 5 *events-kept*))
        (with-open-file (out (events-file service) :direction :output :if-exists :supersede :external-format :utf-8)
          (dolist (event (reverse (events service))) (write-line (json:stringify (items event)) out)))))))

;;; ------------------------------------------------------------ using a folder

(defun close-shared (folder)
  (when (disk folder) (ignore-errors (close-disk (disk folder))))
  (setf (disk folder) nil (replica folder) nil))

(defun take-up (service folder)
  "The replica of FOLDER, opened if need be, or NIL if it cannot be used now. Each
one returned has to be put down again. A broken one is opened again when nobody is
using it."
  (sb-thread:with-mutex ((lock folder))
    (when (and (replica folder) (replica-broken (replica folder)))
      (when (plusp (users folder)) (return-from take-up nil))
      (close-shared folder))
    (unless (replica folder)
      (handler-case
          (progn (setf (disk folder) (open-disk (shared-path folder))
                       (replica folder) (open-replica (disk folder)
                                                      :owner (own-id service)
                                                      :report (lambda (what entry) (note-event service folder what entry))))
                 (setf (problem folder) nil))
        (error (condition)
          (close-shared folder)
          (note-problem service folder condition)
          (return-from take-up nil))))
    (incf (users folder))
    (replica folder)))

(defun put-down (folder) (sb-thread:with-mutex ((lock folder)) (decf (users folder))))

(defun note-problem (service folder condition)
  (let ((text (if condition (princ-to-string condition) nil)))
    (unless (equal text (problem folder))
      (setf (problem folder) text)
      (when text (complain "~A: ~A" (shared-name folder) text))
      (note-change service))))

(defmacro with-replica ((replica service folder) &body body)
  (let ((shared (gensym)))
    `(let* ((,shared ,folder)
            (,replica (or (take-up ,service ,shared)
                          (refuse 'samefold-error "~A" (or (problem ,shared) "This folder is busy. Try again.")))))
       (unwind-protect (progn ,@body) (put-down ,shared)))))

(defun look-through (service folder)
  "Notice local changes in FOLDER, unless someone is already using it."
  (let ((replica (take-up service folder)))
    (when replica
      (unwind-protect
           (handler-case
               (progn (setf (looking folder) t)
                      (note-change service)
                      (let ((started (get-internal-real-time)))
                        (holding (replica) (scan replica))
                        (setf (scanned folder)
                              ;; A folder that takes long to look through is looked at less often.
                              (+ (unix-time) (min 60 (floor (* 10 (- (get-internal-real-time) started))
                                                            internal-time-units-per-second)))))
                      (note-problem service folder nil))
             (error (condition)
               (when (typep condition 'folder-missing) (setf (replica-broken replica) t))
               (note-problem service folder condition)))
        (setf (looking folder) nil)
        (note-change service)
        (put-down folder)))))

;;; ------------------------------------------------------------ talking to a device

(defconstant +hello+ 20)
(defconstant +round+ 21)
(defconstant +agree+ 22)
(defconstant +version+ 1)

(defun say-hello (service link purpose)
  (send-value link +hello+ (list +version+ purpose (own-name service) (own-kind service) (port service))))

(defun hear-hello (link)
  "The other device's purpose, name, kind and port."
  (destructuring-bind (version purpose name kind port)
      (check-shape (receive-value link +hello+) 'integer 'string 'string 'string '(integer 0 65535))
    (unless (= version +version+)
      (refuse 'bad-message "The other device runs a different version of Samefold. Update both."))
    (values purpose (plain-name name) (plain-kind kind) port)))

(defun where-from (link port)
  (let ((host (link-host link)))
    (if (and host (plusp port)) (format nil (if (find #\: host) "[~A]:~D" "~A:~D") host port) "")))

(defun our-side (service id)
  "The folders shared with the device ID that can be used now, as (FOLDER . REPLICA)."
  (loop for folder in (locked (service) (copy-list (folders service)))
        for replica = (and (member id (members folder) :test #'string=) (take-up service folder))
        when replica collect (cons folder replica)))

(defun describe-side (side) (loop for (folder) in side collect (list (shared-id folder) (shared-name folder))))

(defun check-side (value)
  (unless (and (listp value) (<= (length value) 1000)
               (every (lambda (item) (and (listp item) (= 2 (length item)) (every #'stringp item)
                                          (<= 1 (length (first item)) 64)))
                      value))
    (refuse 'bad-message "A list of folders that is not valid."))
  value)

(defun note-offers (service id theirs)
  (locked (service)
    (let ((new (loop for (folder-id name) in theirs
                     for folder = (find-folder service folder-id)
                     unless (or (and folder (member id (members folder) :test #'string=))
                                (member folder-id (declined service) :test #'string=))
                       collect (list id folder-id (plain-name name 80))))
          (old (remove id (offers service) :key #'first :test-not #'string=)))
      (unless (equal new old)
        (setf (offers service) (append (remove id (offers service) :key #'first :test #'string=) new))
        (save-settings service)))))

(defun bring-together (service session side theirs)
  "Exchange every folder that both sides have. They go through them in the same order."
  (let* ((id (session-device session)) (link (session-link session))
         (common (sort (loop for pair in side
                             when (find (shared-id (car pair)) theirs :key #'first :test #'string=) collect pair)
                       #'string< :key (lambda (pair) (shared-id (car pair)))))
         (*moved* (lambda (count) (incf (bytes-moved session) count)))
         (*progress* (lambda (count) (setf (waiting session) count) (note-change service))))
    (let ((ids (loop for (folder) in common collect (shared-id folder))))
      (unless (equal ids (common session)) (setf (common session) ids) (note-change service))
      (let ((device (find-device service id)))
        (when (and device (not (equal ids (had device))))
          (setf (had device) ids)
          (save-settings service))))
    (loop for (folder . replica) in common
          do (let* ((allowed (and (member id (allowed folder) :test #'string=) t)) (held nil) (trouble nil)
                    (complete (exchange link replica
                                        :allow-deletions allowed
                                        :problem (lambda (condition)
                                                   (typecase condition
                                                     (many-deletions (setf held (deletions condition)))
                                                     (folder-broken)
                                                     (trouble-there)
                                                     (t (when (typep condition 'folder-missing)
                                                          (setf (replica-broken replica) t))
                                                        (setf trouble condition)))))))
               (setf (waiting session) 0)
               (note-problem service folder trouble)
               (locked (service)
                 (let ((before (assoc id (held folder) :test #'string=)))
                   (when (or before held)
                     (setf (held folder) (remove id (held folder) :key #'car :test #'string=))
                     (when held (push (cons id held) (held folder)))
                     (unless (and before held) (note-change service))))
                 (when (and allowed complete)
                   (setf (allowed folder) (remove id (allowed folder) :test #'string=))))))))

(defun keep-going (service session)
  "Meet again and again until the link is lost."
  (let* ((id (session-device session)) (link (session-link session)) (calling (outgoing-p session)))
    (loop until (stopped-p session)
          do (let ((theirs nil) (side nil) (started (get-internal-real-time)) (moved (bytes-moved session)))
               (unless calling (setf theirs (check-side (receive-value link +round+))))
               (setf (busy-p session) t)
               (unwind-protect
                    (progn (setf side (our-side service id))
                           (send-value link +round+ (describe-side side))
                           (when calling (setf theirs (check-side (receive-value link +round+))))
                           (note-offers service id theirs)
                           (bring-together service session side theirs)
                           (unless (met session) (setf (met session) t) (note-change service)))
                 (loop for (folder) in side do (put-down folder)))
               (setf (busy-p session) nil)
               (let ((device (find-device service id)))
                 (when device (setf (seen device) (unix-time))))
               (when calling
                 (let ((took (/ (- (get-internal-real-time) started) internal-time-units-per-second)))
                   (sb-thread:wait-on-semaphore
                    (wake session)
                    :timeout (if (= moved (bytes-moved session)) (max 1.5 (min 30 (* 10 took))) 1))
                   (loop while (sb-thread:try-semaphore (wake session)))))))))

(defun stop-session (session)
  (setf (stopped-p session) t)
  (sb-thread:signal-semaphore (wake session))
  (interrupt-link (session-link session)))

(defun claim (service session)
  "Make SESSION the one for its device. If two devices call each other at the same
moment, both keep the call made by the one with the lower ID."
  (locked (service)
    (let* ((id (session-device session)) (old (find-session service id)))
      (when (or (paused service) (not (running-p service)) (null (find-device service id))
                (and old (not (eq (outgoing-p old) (outgoing-p session)))
                     (eq (outgoing-p old) (and (string< (own-id service) id) t))))
        (return-from claim nil))
      (when old (stop-session old))
      (setf (sessions service) (acons id session (remove id (sessions service) :key #'car :test #'string=)))
      (note-change service)
      t)))

(defun run-session (service link id outgoing)
  (let ((session (make-instance 'session :device id :link link :outgoing (and outgoing t))))
    (when (claim service session)
      (unwind-protect (keep-going service session)
        (locked (service)
          (when (eq session (find-session service id))
            (setf (sessions service) (remove session (sessions service) :key #'cdr)))
          (note-change service))))))

(defun greet (service device name kind address)
  "Remember what a device said about itself. A person's own name for it is kept."
  (locked (service)
    (when (string= "" (known-name device)) (setf (known-name device) name))
    (setf (trouble device) nil (wait-time device) 0 (known-kind device) kind)
    (when (and (string/= address "") (string/= address (last-address device)))
      (setf (last-address device) address)
      (save-settings service))))

(defun call (service device)
  "Call DEVICE and stay connected. Return after the link is lost."
  (let ((id (known-id device)) (link nil) (tried '()))
    (unwind-protect
         (progn
           (loop for where in (remove "" (list (known-address device) (last-address device)) :test #'string=)
                 until link
                 unless (member where tried :test #'string=)
                   do (push where tried)
                      (multiple-value-bind (host port) (address where)
                        (handler-case (setf link (connect host port (own-identity service)
                                                          (lambda (them) (string= id (id-string them)))))
                          (samefold-error (condition) (setf (trouble device) (princ-to-string condition))))))
           (when link
             (say-hello service link "share")
             (multiple-value-bind (purpose name kind port) (hear-hello link)
               (declare (ignore purpose))
               (greet service device name kind (where-from link port)))
             (run-session service link id t)))
      (when link (close-link link)))))

(defun near-p (host)
  "True for an address on this computer, a home network or a private one such as
Tailscale's. Samefold does not answer calls from the open internet."
  (let ((parts (ignore-errors (mapcar #'parse-integer (uiop:split-string host :separator ".")))))
    (and (= 4 (length parts))
         (destructuring-bind (a b c d) parts
           (declare (ignore c d))
           (or (= a 127) (= a 10) (and (= a 192) (= b 168)) (and (= a 172) (<= 16 b 31))
               (and (= a 169) (= b 254)) (and (= a 100) (<= 64 b 127)))))))

(defun way (host)
  (let ((parts (and host (ignore-errors (mapcar #'parse-integer (uiop:split-string host :separator "."))))))
    (cond ((null parts) "Connected")
          ((= 127 (first parts)) "This computer")
          ((and (= 100 (first parts)) (<= 64 (second parts) 127)) "Tailscale")
          ((near-p host) "Local network")
          (t "Internet"))))

(defun waiting-to-pair-p (service)
  (let ((pairing (pairing service))) (and pairing (string= "waiting" (pairing-phase pairing)))))

(defun answer-call (service socket)
  (let ((link nil))
    (unwind-protect
         (progn
           (unwind-protect
                (setf link (welcome socket (own-identity service)
                                    (lambda (id) (or (waiting-to-pair-p service) (find-device service (id-string id))))))
             (locked (service) (decf (greeting service))))
           (multiple-value-bind (purpose name kind port) (hear-hello link)
             (let* ((id (id-string (link-peer link))) (device (find-device service id)))
               (cond ((string= purpose "pair")
                      (let ((pairing (locked (service)
                                       (when (waiting-to-pair-p service)
                                         (setf (pairing-phase (pairing service)) "connecting")
                                         (pairing service)))))
                        (when pairing
                          (say-hello service link "pair")
                          (pair-over service pairing link name kind port))))
                     (device
                      (say-hello service link "share")
                      (greet service device name kind (where-from link port))
                      (run-session service link id nil))))))
      (if link (close-link link) (ignore-errors (usocket:socket-close socket))))))

(defun answer-calls (service)
  (loop while (running-p service)
        do (let ((socket (handler-case (usocket:socket-accept (listener service) :element-type '(unsigned-byte 8))
                           (error () (when (running-p service) (sleep 1)) nil))))
             (when socket
               (let ((host (ignore-errors (samefold::peer-host socket))))
                 (if (and host (near-p host)
                          (locked (service) (when (< (greeting service) 8) (incf (greeting service)))))
                     (run-thread service "answer"
                                 (lambda () (handler-case (answer-call service socket) (error () nil))))
                     (ignore-errors (usocket:socket-close socket))))))))

;;; ------------------------------------------------------------ approving a device

(defun pair-over (service pairing link name kind port)
  "Show the code, wait for the person here, and tell the other device their answer."
  (let ((id (id-string (link-peer link))) (address (where-from link port)))
    (handler-case
        (let ((digits (pairing-code link)))
          (locked (service)
            (setf (pairing-link pairing) link (code pairing) digits (pairing-id pairing) id
                  (pairing-name pairing) name (pairing-kind pairing) kind (pairing-phase pairing) "compare"))
          (note-change service)
          (let ((yes (and (sb-thread:wait-on-semaphore (answered pairing) :timeout 240) (answer pairing))))
            (when yes (setf (pairing-phase pairing) "agreeing") (note-change service))
            (send-value link +agree+ (list (if yes 1 0)))
            (destructuring-bind (theirs) (check-shape (receive-value link +agree+) '(integer 0 1))
              (cond ((and yes (= theirs 1))
                     (locked (service)
                       (let ((device (find-device service id)))
                         (if device
                             (setf (known-name device) name (known-kind device) kind (last-address device) address)
                             (setf (devices service)
                                   (append (devices service)
                                           (list (make-instance 'known :id id :name name :kind kind
                                                                       :last-address address :seen (unix-time)))))))
                       (setf (pairing-phase pairing) "done"))
                     (save-settings service))
                    (yes (fail-pairing service pairing "The other device said the numbers are different."))
                    (t (fail-pairing service pairing "Not added."))))))
      (error (condition) (fail-pairing service pairing (princ-to-string condition))))
    (setf (pairing-link pairing) nil)))

(defun fail-pairing (service pairing text)
  (setf (problem pairing) text (pairing-phase pairing) "failed")
  (note-change service))

(defun end-pairing (service)
  (locked (service)
    (let ((pairing (shiftf (pairing service) nil)))
      (when pairing
        (sb-thread:signal-semaphore (answered pairing))
        (when (pairing-link pairing) (interrupt-link (pairing-link pairing))))))
  (note-change service))

(defun start-pairing (service &optional where)
  "Wait for a new device to call, or call the one at the address WHERE."
  (end-pairing service)
  (let ((pairing (make-instance 'pairing :phase (if where "connecting" "waiting"))))
    (locked (service) (setf (pairing service) pairing))
    (note-change service)
    (when where
      (multiple-value-bind (host port) (address where)
        (run-thread service "pair"
                    (lambda ()
                      (let ((link nil) (ready nil))
                        (unwind-protect
                             (handler-case
                                 (progn
                                   (setf link (connect host port (own-identity service) (constantly t)))
                                   (say-hello service link "pair")
                                   (multiple-value-bind (purpose name kind their-port) (hear-hello link)
                                     (declare (ignore purpose))
                                     (setf ready t)
                                     (pair-over service pairing link name kind their-port)))
                               (error (condition)
                                 (fail-pairing service pairing
                                               (if (and link (not ready))
                                                   "That device isn't ready. Choose \"Add a device\" there too, then try again."
                                                   (princ-to-string condition)))))
                          (when link (close-link link))))))))
    pairing))

;;; ------------------------------------------------------------ running

(defun address (text)
  "The host and port in HOST, HOST:PORT or [HOST]:PORT."
  (let* ((text (string-trim " " text)) (end (position #\] text))
         (colon (cond (end (position #\: text :start end)) ((= 1 (count #\: text)) (position #\: text))))
         (host (string-trim "[]" (subseq text 0 colon)))
         (port (if colon (ignore-errors (parse-integer text :start (1+ colon))) *port*)))
    (unless (and (plusp (length host)) (typep port '(integer 1 65535))
                 (notany (lambda (char) (or (char<= char #\Space) (find char "/@"))) host))
      (refuse 'samefold-error "That is not an address. Try a name or a number such as 192.168.1.20."))
    (values host port)))

(defun call-devices (service)
  "Call every device that is not connected, waiting longer after each failure."
  (dolist (device (locked (service) (copy-list (devices service))))
    (when (and (not (paused service)) (<= (next-call device) (unix-time))
               (null (find-session service (known-id device)))
               (some (lambda (address) (string/= "" address)) (list (known-address device) (last-address device))))
      (setf (wait-time device) (min 60 (max 3 (* 2 (wait-time device))))
            ;; A little chance, so that two devices do not keep calling at the same moment.
            (next-call device) (+ (unix-time) (wait-time device) 12 (random 3)))
      (run-thread service "call"
                  (lambda ()
                    (handler-case (call service device)
                      (error (condition) (setf (trouble device) (princ-to-string condition))))
                    (setf (next-call device) (+ (unix-time) (wait-time device) (random 3)))
                    (note-change service))))))

(defparameter *silence* 20 "Seconds without a word during a meeting before a person is told.")

(defun notice-silence (service)
  "A connection can be open while what is sent over it is lost. So look at when something
last arrived, and do not take being connected as proof."
  (loop for (nil . session) in (locked (service) (copy-list (sessions service)))
        for silent = (and (busy-p session) (>= (quiet-for (session-link session)) *silence*))
        unless (eq silent (silent-p session)) do (setf (silent-p session) silent) (note-change service)))

(defun keep-house (service)
  (loop with cleared = 0 with turns = 0
        while (running-p service)
        do (handler-case
               (progn
                 (call-devices service)
                 (notice-silence service)
                 (dolist (folder (locked (service) (copy-list (folders service))))
                   (when (and (zerop (users folder)) (>= (unix-time) (+ 5 (scanned folder))))
                     (setf (scanned folder) (unix-time))
                     (look-through service folder)))
                 (save-events service)
                 (when (zerop (mod (incf turns) 3)) (uiop:symbol-call :samefold/control :tell-person service))
                 (when (> (unix-time) (+ cleared 86400))
                   (setf cleared (unix-time))
                   (dolist (folder (locked (service) (copy-list (folders service))))
                     (when (take-up service folder)
                       (unwind-protect (clear-kept (disk folder)) (put-down folder))))))
             (error (condition) (complain "~A" condition)))
           (sleep 1)))

(defun nudge (service)
  "Meet every device again now."
  (locked (service)
    (dolist (device (devices service)) (setf (next-call device) 0 (wait-time device) 0))
    (loop for (nil . session) in (sessions service) do (sb-thread:signal-semaphore (wake session)))))

(defun start-service (home &key port)
  "Start the service that keeps its key and settings in HOME."
  (let ((home (uiop:ensure-directory-pathname home)))
    (ensure-directories-exist home)
    (sb-posix:chmod (sb-ext:native-namestring home) #o700)
    (let ((lock (sb-posix:open (sb-ext:native-namestring (merge-pathnames "service.lock" home))
                               (logior sb-posix:o-rdwr sb-posix:o-creat) #o600)))
      (unless (zerop (samefold::%flock lock 6))
        (sb-posix:close lock)
        (refuse 'samefold-error "Samefold is already running."))
      (let* ((identity (if (probe-file (merge-pathnames "device.key" home)) (open-device home) (make-device home)))
             (service (make-instance 'service :home home :identity identity :id (id-string (device-id identity))
                                              :home-lock lock)))
        (load-settings service)
        (when port (setf (port service) port))
        (load-events service)
        (handler-bind ((error (lambda (condition) (declare (ignore condition)) (stop-service service))))
          (setf (listener service)
                (handler-case (usocket:socket-listen "0.0.0.0" (port service) :element-type '(unsigned-byte 8)
                                                                              :reuse-address t :backlog 16)
                  (usocket:address-in-use-error ()
                    (refuse 'samefold-error "Port ~D is already in use." (port service)))))
          (use-small-packets (usocket:socket (listener service)))
          (save-settings service)
          (uiop:symbol-call :samefold/control :open-control service)
          (uiop:symbol-call :samefold/web :open-web service))
        (run-thread service "listener" (lambda () (answer-calls service)))
        (run-thread service "housekeeping" (lambda () (keep-house service)))
        service))))

(defun stop-service (service)
  "Stop. A call that is still being made is not waited for long: being cut off is safe."
  (setf (running-p service) nil)
  (end-pairing service)
  (locked (service) (loop for (nil . session) in (sessions service) do (stop-session session)))
  (when (listener service)
    (ignore-errors (sb-bsd-sockets:socket-shutdown (usocket:socket (listener service)) :direction :io))
    (ignore-errors (usocket:socket-close (listener service))))
  (uiop:symbol-call :samefold/control :close-control service)
  (uiop:symbol-call :samefold/web :close-web service)
  (let ((end (+ (get-internal-real-time) (* 4 internal-time-units-per-second))))
    (dolist (thread (threads service))
      (unless (eq thread sb-thread:*current-thread*)
        (sb-thread:join-thread thread :default nil :timeout (max 0 (/ (- end (get-internal-real-time))
                                                                      internal-time-units-per-second))))))
  (ignore-errors (save-events service))
  (dolist (folder (folders service)) (when (zerop (users folder)) (close-shared folder)))
  (ignore-errors (sb-posix:close (home-lock service))))
