;;;; web-pages.lisp - what a browser shows, as Fluxion components
;;;; SPDX-License-Identifier: AGPL-3.0-or-later
;;;; SPDX-FileCopyrightText: 2026 Glenn Thompson

;;; Each browser has one DESK. Every address it opens is a PAGE on that desk. A page is
;;; worked out from the state, and worked out again when the state changes, for as long
;;; as a tab shows it. Fluxion sends the new page and changes only what differs.
;;;
;;; What a person does arrives as an action for the desk, with the page it was done on.
;;; The page changes itself, and the change is sent through the same stream as
;;; everything else, so a tab never sees an older page after a newer one.

(in-package #:samefold/web)

(defclass desk (fx:component)
  ((service :initarg :service :reader desk-service)
   (lock :initform (sb-thread:make-mutex :name "desk") :reader desk-lock)
   (count :initform 0 :accessor desk-count)
   (welcomed :initform nil :accessor welcomed)
   (flash :initform nil :accessor flash :documentation "Something to say on the next page.")))

(defclass page (fx:component)
  ((service :initarg :service :reader page-service)
   (path :initarg :path :reader path)
   (login :initarg :login :accessor login)
   (kind :initarg :kind :reader kind)
   (arguments :initarg :arguments :initform '() :reader arguments :documentation "Texts from the address, by name.")
   (lock :initform (sb-thread:make-mutex :name "page") :reader page-lock)
   (viewers :initform 0 :accessor viewers)
   (used :initform (unix-time) :accessor used)
   (state :initform nil :accessor page-state)
   (detail :initform nil :accessor detail :documentation "More about the file or folder shown, or what went wrong.")
   (looking :initform nil :accessor looking :documentation "NIL, T, or :AGAIN if it has to be looked up once more.")
   (note :initform nil :accessor note)
   (notes :initform 0 :accessor notes)
   (search :initform "" :accessor search-text)
   (typed :initform nil :accessor typed)
   (tried :initform nil :accessor tried)
   (nearby :initform '() :accessor nearby)
   (picked :initform '() :accessor picked)
   (pairing :initform nil :accessor pairing-p)))

(defmethod fx:render ((desk desk)) "<div id=\"desk\"></div>")

(defun argument (page name) (field name (arguments page)))

;;; ------------------------------------------------------------ addresses

(defun page-path (path query) (if (and query (string/= query "")) (format nil "~A?~A" path query) path))

(defun address (path &rest fields)
  (format nil "~A?~A" path (quri:url-encode-params (loop for (name value) on fields by #'cddr when value collect (cons name value)))))

(defun file-address (folder name &optional from) (address "/file" "folder" folder "name" name "from" from))

(defun kind-of-page (path)
  "The kind of page at PATH, and the ID in it. NIL if there is none."
  (let ((parts (split-path path)))
    (destructuring-bind (&optional first id more . rest) parts
      (cond (rest nil)
            ((null parts) :home)
            ((and (null more) (member first '("folder" "device") :test #'string=) id)
             (values (if (string= first "folder") :folder :device) id))
            ((and more (string= first "folder"))
             (values (cdr (assoc more '(("removed" . :folder-removed) ("rules" . :rules) ("stop" . :stop-sharing) ("who" . :who)) :test #'string=)) id))
            ((and more (string= first "device"))
             (values (cdr (assoc more '(("name" . :rename) ("address" . :address) ("remove" . :remove-device)) :test #'string=)) id))
            (id nil)
            (t (cdr (assoc first '(("needs" . :needs) ("removed" . :removed) ("changes" . :changes) ("file" . :file) ("leave-out" . :leave-out)
                                   ("settings" . :settings) ("add-folder" . :add-folder) ("add-device" . :add-device)
                                   ("accept" . :accept) ("welcome" . :welcome))
                           :test #'string=)))))))

(defun split-path (path) (remove "" (uiop:split-string path :separator "/") :test #'string=))

;;; ------------------------------------------------------------ keeping pages up to date

(defun ask (service what &rest fields)
  "Ask the program for something. Returns the answer, and what went wrong or NIL."
  (let ((reply (handle service (apply #'object "do" what fields))))
    (values reply (gethash "error" reply))))

(defun say (page text) (setf (note page) text) (incf (notes page)))

(defun change (page &optional (act (constantly nil)) again)
  "Call ACT to change PAGE, and send the page if it looks different now. With AGAIN,
send it in any case. A browser that is no longer logged in gets nothing."
  (sb-thread:with-recursive-lock ((page-lock page))
    (funcall act)
    (let ((session (fx:component-session page)))
      (when (and session (plusp (viewers page)))
        (fx:push-events session (if (find-key (page-service page) (login page))
                                    (progn (when again (fx:mark-dirty page))
                                           (fx:patch-component page))
                                    (list (fx:make-redirect-event "/log-in"))))))))

(defun look-up (page)
  "What PAGE shows that is not part of the state."
  (multiple-value-bind (reply problem)
      (case (kind page)
        ((:file :leave-out) (ask (page-service page) "file" "folder" (argument page "folder") "name" (argument page "name")))
        (:rules (ask (page-service page) "rules" "folder" (argument page "id")))
        (t (return-from look-up nil)))
    (or problem reply)))

(defun look-later (page)
  "Look up what PAGE shows without holding up the others."
  (when (member (kind page) '(:file :leave-out :rules))
    (when (sb-thread:with-recursive-lock ((page-lock page))
            (if (looking page) (progn (setf (looking page) :again) nil) (setf (looking page) t)))
      (sb-thread:make-thread
       (lambda ()
         (loop
           (let ((found (handler-case (look-up page) (error () "That cannot be shown just now."))))
             (when (eq :done (sb-thread:with-recursive-lock ((page-lock page))
                               (change page (lambda () (setf (detail page) found)))
                               (if (eq :again (looking page)) (setf (looking page) t) (progn (setf (looking page) nil) :done))))
               (return)))))
       :name "page"))))

(defun refresh (page state)
  (change page (lambda () (setf (page-state page) state)))
  (look-later page))

(defun publish (service state text)
  "The state has changed. TEXT is the same as STATE, and shows whether it really has."
  (let ((current (current (web-settings service))))
    (unless (equal text (car (fx:cell-value current)))
      (setf (fx:cell-value current) (cons text state)))))

(defun pages (desk) (sb-thread:with-recursive-lock ((desk-lock desk)) (copy-list (fx:component-children desk))))

(defmethod fx:component-mounted ((desk desk) session)
  (declare (ignore session))
  (fx:make-effect (list (current (web-settings (desk-service desk))))
                  (lambda (value)
                    (when value
                      (dolist (page (pages desk))
                        (when (plusp (viewers page))
                          (handler-case (refresh page (cdr value))
                            (error (condition) (complain "Web page: ~A" condition)))))))
                  :owner desk))

(defun find-page (desk path)
  (find path (pages desk) :key #'path :test #'equal))

(defun forget-old-pages (desk)
  (sb-thread:with-recursive-lock ((desk-lock desk))
    (let ((idle (sort (remove-if #'plusp (pages desk) :key #'viewers) #'> :key #'used)))
      (loop for page in idle for count from 1
            when (or (> count 10) (< (used page) (- (unix-time) 60)))
              do (fx:remove-child desk page) (fx:dispose page)))))

(defun open-page (desk path kind arguments)
  "The page at PATH, with everything it needs to be shown at once."
  (forget-old-pages desk)
  (let ((page (sb-thread:with-recursive-lock ((desk-lock desk))
                (or (find-page desk path)
                    (let ((page (make-instance 'page :id (format nil "page-~D" (incf (desk-count desk))) :service (desk-service desk)
                                                     :path path :kind kind :arguments arguments :login *login*)))
                      (fx:add-child desk page)
                      page)))))
    (let ((state (samefold/control:state (desk-service desk))) (found (look-up page)))
      (sb-thread:with-recursive-lock ((page-lock page))
        (setf (login page) *login* (used page) (unix-time) (page-state page) state (detail page) found
              (typed page) nil (tried page) nil (search-text page) "" (note page) nil)
        (when (flash desk) (say page (shiftf (flash desk) nil)))))
    page))

;; A tab has opened its stream. Whatever changed since the page was sent goes first.
(defmethod fx:component-connected ((desk desk) session)
  (declare (ignore session))
  (when *stream-page* (funcall *stream-page* desk)))

(defun enter-page (desk path)
  "Count one more tab that shows PATH. A browser that does not say which page it is on
is taken to show them all. Returns a function to call when the tab has gone."
  (let ((service (desk-service desk)) (shown (if path (remove path (pages desk) :key #'path :test-not #'equal) (pages desk))))
    (locked (service) (incf (watchers service)))
    (dolist (page shown)
      (sb-thread:with-recursive-lock ((page-lock page)) (incf (viewers page))))
    (let ((state (samefold/control:state service)))
      (dolist (page shown)
        (change page (lambda () (setf (page-state page) state)) t)
        (when (eq :add-device (kind page)) (start-pairing page))))
    (lambda ()
      (locked (service) (decf (watchers service)))
      (dolist (page shown)
        (sb-thread:with-recursive-lock ((page-lock page))
          (decf (viewers page))
          (setf (used page) (unix-time)))
        (when (pairing-p page) (stop-pairing-soon page))))))

;;; ------------------------------------------------------------ pairing

(defun start-pairing (page)
  (unless (shiftf (pairing-p page) t)
    (let ((service (page-service page)))
      (ask service "pair" "address" 'null)
      (sb-thread:make-thread
       (lambda ()
         (let ((found (ignore-errors (get-items (ask service "nearby") "devices"))))
           (change page (lambda () (setf (nearby page) found)))))
       :name "nearby"))))

(defun stop-pairing (page) (when (shiftf (pairing-p page) nil) (ask (page-service page) "pair-stop")))

(defun stop-pairing-soon (page)
  "The tab may only be loading again, so wait a moment."
  (sb-thread:make-thread (lambda () (sleep 6) (when (zerop (viewers page)) (stop-pairing page))) :name "pairing"))

;;; ------------------------------------------------------------ words

(defvar *page*)

(defun at (table key) (let ((value (gethash key table))) (if (eq value 'null) nil value)))
(defun st (key) (at (page-state *page*) key))
(defun each (table key) (coerce (or (at table key) #()) 'list))
(defun all (key) (each (page-state *page*) key))
(defun with-id (id list) (find id list :key (lambda (one) (at one "id")) :test #'equal))
(defun the-folder (id) (with-id id (all "folders")))
(defun the-device (id) (with-id id (all "devices")))
(defun gives-to-p (folder device) (and (member (at device "id") (each folder "devices") :test #'string=) t))

(defun own (key) (at (st "device") key))
(defun this-one ()
  (or (cdr (assoc (own "kind") '(("laptop" . "this laptop") ("server" . "this server") ("phone" . "this phone")) :test #'equal)) "this computer"))
(defun device-name (id)
  (cond ((equal id (own "id")) (this-one)) ((the-device id) (at (the-device id) "name")) (t "another device")))
(defun capital (text) (if (string= text "") text (concatenate 'string (string (char-upcase (char text 0))) (subseq text 1))))
(defun many (count one more) (if (= count 1) (format nil "1 ~A" one) (format nil "~:D ~A" count more)))
(defun size (bytes)
  (let ((unit 0) (size bytes))
    (loop while (and (>= size 1000) (< unit 4)) do (setf size (/ size 1000)) (incf unit))
    (format nil "~A ~A" (if (and (plusp unit) (< size 10)) (format nil "~,1F" size) (round size)) (nth unit '("bytes" "KB" "MB" "GB" "TB")))))

(defparameter *months* '("January" "February" "March" "April" "May" "June" "July" "August" "September" "October" "November" "December"))
(defparameter *days* '("Monday" "Tuesday" "Wednesday" "Thursday" "Friday" "Saturday" "Sunday"))

(defun day-number (day month year)
  ;; At noon in UTC, so that a change of the clocks does not matter.
  (floor (encode-universal-time 0 0 12 day month year 0) 86400))

(defun time-text (time &optional short)
  "TIME, in seconds since 1970, as a person would say it. SHORT leaves out the clock."
  (if (or (null time) (zerop time))
      ""
      (multiple-value-bind (second minute hour day month year weekday) (decode-universal-time (+ time 2208988800))
        (declare (ignore second))
        (multiple-value-bind (s m h today this-month this-year) (get-decoded-time)
          (declare (ignore s m h))
          (let ((clock (format nil "~2,'0D:~2,'0D" hour minute))
                (days (- (day-number today this-month this-year) (day-number day month year))))
            (flet ((with-clock (text) (if short text (format nil "~A ~A" text clock))))
              (cond ((= days 0) clock) ((= days 1) (with-clock "Yesterday")) ((< 1 days 7) (with-clock (nth weekday *days*)))
                    (t (format nil "~D ~A~@[ ~D~]" day (nth (1- month) *months*) (and (/= year this-year) year))))))))))

(defun lower (text) (if (uiop:string-prefix-p "Yesterday" text) (concatenate 'string "y" (subseq text 1)) text))
(defun until-text (time)
  (multiple-value-bind (s m h day month) (decode-universal-time (+ time (* 30 86400) 2208988800)) (declare (ignore s m h))
    (format nil "~D ~A" day (nth (1- month) *months*))))

(defun list-p (name) (string= name samefold::*ignore-file*))
(defun brief (name) (if (list-p name) "List of files to leave out" (subseq name (1+ (or (position #\/ name :from-end t) -1)))))
(defun tilde (path) (let ((home (st "home"))) (if (uiop:string-prefix-p home path) (concatenate 'string "~/" (subseq path (length home))) path)))
(defun away (device) (if (plusp (at device "seen")) (format nil "Last here ~A" (lower (time-text (at device "seen")))) "Not connected yet"))
(defparameter *silence* "It's connected, but nothing has come back for a while. It may be reading a large folder, or the network between you may be losing data.")
(defun way-text (device) (if (at device "silent") "Not answering" (at device "way")))
(defun shared-text (device folder)
  (let ((has (member (at folder "id") (each device "has") :test #'string=)))
    (cond ((not (gives-to-p folder device)) "Not shared")
          ((not (at device "on")) (if has "Will catch up when it comes back" "Will be asked when it comes back"))
          ((at device "silent") "Waiting for it to answer")
          ((not has) (if (at device "met") (format nil "Waiting for ~A to accept it" (at device "name")) "Comparing"))
          ((plusp (at device "waiting")) "Bringing in changes")
          (t "Has the same files"))))
(defun joined (names) (format nil "~{~#[~;~A~;~A and ~A~:;~@{~A~#[~;~; and ~:;, ~]~}~]~}" names))

;;; ------------------------------------------------------------ small parts

(defmacro html (&body body) `(spinneret:with-html ,@body))
(defmacro whole-html (&body body)
  "BODY as text, with no spaces added and with every closing tag. Spinneret leaves out
those that HTML does not need, which goes wrong where one part is put inside another."
  `(let ((*print-pretty* nil) (spinneret:*html-style* :tree)) (spinneret:with-html-string ,@body)))
(defmacro part (class &body body) `(html (:div :class ,class ,@body)))

(defparameter *glyphs*
  (let ((text (uiop:read-file-string (asdf:system-relative-pathname "samefold" "desktop/src/Glyph.qml"))) (table (make-hash-table :test #'equal)))
    (cl-ppcre:do-register-groups (name path) ("\"?([\\w-]+)\"?: \"(M[^\"]+)\"" text) (setf (gethash name table) path))
    (setf (gethash "leave" table) "M10 4H4V20H10 M15 8L19 12L15 16 M19 12H9")
    table)
  "The desktop app's own pictures, so that both look the same.")

(defun glyph (name &optional (class ""))
  (html (:raw (format nil "<svg class=\"glyph ~A\" viewBox=\"0 0 24 24\" aria-hidden=\"true\"><path d=\"~A\"/></svg>"
                      class (or (gethash name *glyphs*) (gethash "desktop" *glyphs*))))))

(defun action (name) (format nil "/action/desk/~(~A~)" name))
(defun parameters (fields)
  "FIELDS, and the page they are for, as attributes that Fluxion sends along."
  (list* :data-param-page (fx:component-id *page*)
         (loop for (name value) on fields by #'cddr
               append (list (intern (format nil "DATA-PARAM-~A" name) :keyword) (if (stringp value) value (if value "true" "false"))))))

(defun act (text name fields &key (class "button") icon label)
  "A button that does NAME."
  (html (:button :type "button" :class class :data-on-click (action name) :aria-label label :title (and (string= text "") label)
                 :attrs (parameters fields)
                 (when icon (glyph icon)) (when (string/= text "") text))))

(defun way (text address &key (class "button") icon label id)
  "A link that looks like a button."
  (html (:a :class class :href address :aria-label label :title (and (string= text "") label) :id id
            (when icon (glyph icon)) (when (string/= text "") text))))

(defun quiet (text) (html (:p :class "quiet" text)))
(defun lead (text) (html (:p :class "lead" text)))
(defun kicker (text &optional (tone "")) (html (:p :class (format nil "kicker ~A" tone) text)))
(defun strong (text) (html (:span :class "strong cut" text)))
(defun fact (label value) (html (:div (quiet label) value)))
(defun dot (on) (html (:span :class (if on "dot on" "dot") :role "img" :aria-label (if on "connected" "not connected"))))

(defun toggle (icon label detail on name fields)
  (html (:div :class (if on "line" "line off") (glyph icon)
          (:div :class "grow" (:p :class "strong" label) (quiet detail))
          (:button :type "button" :role "switch" :class "switch" :aria-checked (if on "true" "false") :aria-label label
                   :data-on-click (action name) :attrs (parameters (list* "on" (not on) fields))))))

(defmacro attention (icon heading text &body buttons)
  `(html (:div :class "card ask" (glyph ,icon "big") (:div :class "grow" (:p :class "strong" ,heading) (quiet ,text)) (:div :class "row" ,@buttons))))

(defmacro line-to (address icon heading text &body more)
  `(html (:a :class "line" :href ,address (glyph ,icon) (:span :class "grow" (strong ,heading) (quiet ,text)) ,@more (glyph "right"))))

(defmacro act-form (name fields &body body)
  `(html (:form :class "stack" :data-on-submit (action ,name) :data-form-only t :attrs (parameters ,fields) ,@body)))

(defun text-field (name label value &key live draft (focus t))
  "LIVE is an action to send the text to while it is typed. A DRAFT stays as typed when
the rest of the page changes."
  (html (:input :type "text" :id name :name name :value value :aria-label label :placeholder label :autocapitalize "none" :autocomplete "off" :spellcheck "false"
                :autofocus focus :data-fluxion-draft (and draft name) :data-on-input (and live (action live)) :data-debounce (and live "200")
                :attrs (when live (parameters nil)))))

;;; ------------------------------------------------------------ the frame

(defun files-part (key &optional folder)
  (remove-if-not (lambda (one) (or (null folder) (string= folder (at one "folder")))) (all key)))

(defun needed () (length (all "needs")))

(defun showing ()
  "Which list goes with this page: :ALL, :NEEDS or :REMOVED, and the folder it is about."
  (let ((kind (kind *page*)) (from (argument *page* "from")))
    (values (cond ((or (eq kind :needs) (string= from "needs")) :needs)
                  ((or (member kind '(:removed :folder-removed)) (string= from "removed")) :removed)
                  (t :all))
            (and (member kind '(:folder :folder-removed :rules :stop-sharing :who)) (argument *page* "id")))))

(defparameter *change-words* '(("received" "good" "Received from") ("changed-here" "good" "Changed on")
                               ("deleted-here" "muted" "Removed on") ("deleted" "muted" "Removed on")))

(defun finding-p (which) (and (not (eq which :needs)) (string/= "" (string-trim " " (search-text *page*)))))

(defun rows ()
  "The files in the list, as (FOLDER NAME TONE TEXT TIME COUNT), how many it leaves out, and
the folders that are still being looked through. COUNT is set for a batch of files."
  (multiple-value-bind (which folder) (showing)
    (let ((two (loop for one in (files-part "conflicts" folder)
                     collect (list (at one "folder") (at one "name") "gold"
                                   (if (> (at one "copies") 1) (format nil "~D versions" (1+ (at one "copies"))) "Two versions") 0))))
      (flet ((row (one tone words) (list (at one "folder") (at one "name") tone (format nil "~A ~A" words (device-name (at one "by"))) (at one "time")))
             (two-p (one) (find-if (lambda (row) (and (string= (first row) (at one "folder")) (string= (second row) (at one "name")))) two)))
        (if (finding-p which)
            (let* ((found (ask (page-service *page*) "find" "text" (search-text *page*) "folder" (or folder 'null)))
                   (gone (loop for one in (each found "removed") collect (row one "muted" "Removed on"))) (left (- (at found "removed-count") (length gone))))
              (if (eq which :removed)
                  (values gone left (each found "looking"))
                  (let ((here (loop for one in (each found "files") collect (or (two-p one) (row one "good" "Last changed on")))))
                    (values (append here gone) (+ left (- (at found "count") (length here))) (each found "looking")))))
            (ecase which
              (:needs (let ((wanted (string-downcase (search-text *page*)))) (values (remove-if-not (lambda (row) (search wanted (string-downcase (second row)))) two) 0)))
              (:removed (let ((gone (sort (loop for one in (files-part "removed" folder) collect (row one "muted" "Removed on")) #'> :key #'fifth)))
                          (values gone (- (loop for one in (all "folders") when (or (null folder) (string= folder (at one "id"))) sum (at one "gone")) (length gone)))))
              (:all (values (append two (loop for one in (files-part "changes" folder)
                                              for (tone words) = (rest (assoc (at one "what") *change-words* :test #'string=)) for batch = (plusp (at one "count"))
                                              when (and tone (or batch (not (two-p one)))) collect (append (row one tone words) (and batch (list (at one "count"))))))
                            0))))))))

(defun rail ()
  (let ((kind (kind *page*)) (id (argument *page* "id")))
    (flet ((place (text icon current address &key count dot id)
             (html (:a :class "place" :href address :aria-current (if current "true" "false") :id id
                       (glyph icon) (:span :class "grow cut" text) (when count (:span :class "mono count" count))
                       (when dot (dot (eq dot :on)))))))
      (html
        (:nav :class "rail" :aria-label "Folders and devices"
          (:img :class "logo" :src "/logo.svg" :alt "Samefold")
          (:div :class "places" :data-scroll "places"
            (place "Home" "home" (eq kind :home) "/" :id "home")
            (place "Needs you" "both" (eq kind :needs) "/needs" :count (and (plusp (needed)) (princ-to-string (needed))))
            (place "Removed files" "restore" (eq kind :removed) "/removed")
            (:h2 "Folders")
            (dolist (folder (all "folders"))
              (place (at folder "name") "folder" (equal id (at folder "id")) (format nil "/folder/~A" (at folder "id"))
                     :count (and (or (string/= "" (at folder "problem")) (each folder "held")) "!")))
            (place "Add a folder" "plus" nil "/add-folder")
            (:h2 "Devices")
            (dolist (device (all "devices"))
              (place (at device "name") (at device "kind") (equal id (at device "id")) (format nil "/device/~A" (at device "id")) :dot (if (and (at device "on") (not (at device "silent"))) :on :off)))
            (place "Add a device" "plus" nil "/add-device"))
          (:div :class "row self" (glyph (own "kind")) (:span :class "grow cut quiet" (own "name"))
            (way "" "/settings" :class "icon" :icon "gear" :label "Settings")
            (act "" :look (list "look" "light") :class "icon in-dark" :icon "today" :label "Use light colours")
            (act "" :look (list "look" "dark") :class "icon in-light" :icon "moon" :label "Use dark colours")
            (act "" :log-out nil :class "icon" :icon "leave" :label "Log out")))))))

(defun list-name (which folder)
  (ecase which
    (:needs "Needs you")
    (:removed "Removed files")
    (:all (or (and folder (the-folder folder) (at (the-folder folder) "name")) "Changes"))))

(defun empty-text (which looking)
  (cond (looking (format nil "Not found so far. Still looking through ~A." (joined looking)))
        ((string/= "" (string-trim " " (search-text *page*))) (if (eq which :removed) "No removed file has that name." "No file here has that name."))
        (t (ecase which (:needs "No file has two versions.") (:removed "No files have been removed.") (:all "Nothing has changed yet.")))))

(defun change-line (row from selected)
  (destructuring-bind (folder name tone text time &optional count) row
    (flet ((lines (title)
             (html (:span :class "row" (:span :class "grow cut strong" title)
                     (when (string= tone "gold") (:span :class "gold" (glyph "both"))))
                   (:span :class "quiet cut" text)
                   (:span :class (format nil "mono cut ~A" tone)
                     (format nil "~@[~A  ~]~A" (and (plusp time) (time-text time)) (or (and (the-folder folder) (at (the-folder folder) "name")) ""))))))
      (html
        (:li (cond ((null count) (:a :class "change" :href (file-address folder name from) :aria-current (if (equal selected (list folder name)) "true" "false")
                                   (lines (if (list-p name) (brief name) name))))
                   ((string= name "") (:a :class "change" :href (format nil "/folder/~A" folder) (lines (many count "file" "files"))))
                   (t (:button :type "button" :class "change" :data-on-click (action :search) :attrs (parameters (list "value" (format nil "~A/" name)))
                        (lines (format nil "~A in ~A" (many count "file" "files") name))))))))))

(defun changes-panel ()
  (multiple-value-bind (which folder) (showing)
    (multiple-value-bind (rows more looking) (rows)
      (let ((from (case which (:needs "needs") (:removed "removed"))) (selected (and (member (kind *page*) '(:file :leave-out)) (list (argument *page* "folder") (argument *page* "name")))))
        (html
          (:section :class "panel" :aria-label "Changes"
            (:p :class "name-of cut" (list-name which folder))
            (:label :class "search" (glyph "search")
              (:input :type "search" :id "search" :placeholder "Find a file" :aria-label "Find a file" :value (search-text *page*)
                      :data-on-input (action :search) :data-debounce "120" :attrs (parameters nil)))
            (if rows
                (html
                  (:ul :class "changes" :data-scroll (format nil "changes ~A ~A" which folder)
                    (dolist (row rows) (change-line row from selected))
                    (when (plusp more)
                      (:li :class "empty" (format nil "And ~:D more. ~:[Type a name to find one.~;Type more of the name.~]" more (finding-p which))))))
                (html (:p :class "empty" (empty-text which looking))))))))))

(defun waiting () (reduce #'+ (all "devices") :key (lambda (device) (at device "waiting"))))

(defun foot ()
  (let ((on (count-if (lambda (device) (at device "on")) (all "devices"))) (paused (st "paused"))
        (links (let ((kind (kind *page*)))
                 `(("Home" "home" "/" ,(eq kind :home)) ("Changes" "refresh" "/changes" ,(eq kind :changes))
                   (,(format nil "Needs you~[~:; ~:*~D~]" (needed)) "both" "/needs" ,(eq kind :needs))))))
    (html
      (:div :class "foot"
        (:nav :class "crumb" :aria-label "Pages"
          (loop for (text icon address current) in links
                do (:a :href address :aria-current (if current "true" "false") (glyph icon) text)))
        (:span :class "long" (dot (and (plusp on) (not paused))))
        (:span :class "mono grow words"
          (cond (paused "Paused. Changes wait on this device.") ((plusp (waiting)) (format nil "Bringing in ~A" (many (waiting) "change" "changes")))
                ((all "devices") (format nil "~D of ~A connected" on (many (length (all "devices")) "device" "devices"))) (t "No other devices yet")))
        (:button :type "button" :class "button" :data-on-click (action :pause) :attrs (parameters (list "on" (not paused)))
          (glyph (if paused "play" "pause")) (:span :class "long" (if paused "Resume" "Pause")))))))

(defun needs-text ()
  "What is waiting, for the script that shows notices. Each has the address to go to."
  (json:stringify
   (items (loop for need in (all "needs")
                collect (object "key" (at need "key") "kind" (at need "kind") "title" (at need "title") "text" (at need "text")
                                "href" (if (string= "versions" (at need "kind")) (file-address (at need "folder") (at need "name")) "/"))))))

(defparameter *sheets* '(:stop-sharing :who :rename :address :remove-device :leave-out :settings :add-folder :add-device :accept :welcome))

(defun main-kind (kind)
  "The kind of page behind a sheet, or KIND itself."
  (case kind ((:stop-sharing :who) :folder) ((:rename :address :remove-device) :device) (:leave-out :file) (t kind)))

(defun behind (page)
  "The address of the page behind the sheet that PAGE is."
  (case (kind page)
    ((:stop-sharing :who) (format nil "/folder/~A" (argument page "id")))
    ((:rename :address :remove-device) (format nil "/device/~A" (argument page "id")))
    (:leave-out (file-address (argument page "folder") (argument page "name")))
    (t "/")))

(defmethod fx:render ((page page))
  (let ((*page* page) (kind (kind page)))
    (whole-html
      (:div :id (fx:component-id page) :class (if (member kind '(:needs :removed :changes :folder-removed)) "desk at-list" "desk at-page")
        (rail) (changes-panel)
        (:main :class "body" (:div :class "page" (main-part (main-kind kind))) (foot))
        (when (member kind *sheets*)
          (:div :class "veil" (:div :class "sheet" :role "dialog" :aria-modal "true" (sheet-part kind))))
        (when (note page)
          ;; Another name each time starts the animation again.
          (:p :class (if (evenp (notes page)) "note a" "note b") :role "status" (note page)))
        (:div :id "needs" :hidden t :data-count (princ-to-string (needed)) :data-needs (needs-text))))))

;;; ------------------------------------------------------------ pages

(defgeneric main-part (kind)
  (:documentation "The right-hand part of a page.")
  (:method (kind) (declare (ignore kind)) (main-part :home)))

(defun gone (heading text) (html (kicker "Not here" "gold") (:h1 heading) (lead text) (:div :class "row" (way "Home" "/" :icon "home"))))

(defun folder-attention (folder)
  (let ((id (at folder "id")))
    (when (string/= "" (at folder "problem"))
      (attention "folder" (format nil "~A can't be used just now" (at folder "name")) (format nil "~A Nothing has been removed." (at folder "problem"))))
    (dolist (held (each folder "held"))
      (attention "trash" (format nil "~A deleted ~A from ~A" (capital (device-name (at held "device"))) (many (at held "count") "file" "files") (at folder "name"))
                          "That is most of the folder, so nothing has been deleted here yet."
        (act "Bring them back" :answer-deletion (list "folder" id "device" (at held "device") "accept" nil))
        (act "Delete here too" :answer-deletion (list "folder" id "device" (at held "device") "accept" t) :class "button warn")))))

(defmethod main-part ((kind (eql :home)))
  (let* ((folders (all "folders")) (devices (all "devices")) (conflicts (all "conflicts")) (paused (st "paused")) (moving (waiting))
         (silent (remove-if-not (lambda (device) (at device "silent")) devices)) (absent (remove-if (lambda (device) (at device "on")) devices)) (on (- (length devices) (length absent))))
    (kicker (if paused "Paused" "Your files") (if paused "gold" ""))
    (html (:h1 (cond (paused "Nothing is moving for now.") ((null folders) "No folders are shared yet.") ((null devices) "Add a device to share with.")
                     ((plusp moving) (format nil "Bringing in ~A" (many moving "change." "changes."))) ((zerop on) "Waiting for your other devices.")
                     (silent (format nil "~A ~A answering." (joined (mapcar (lambda (device) (at device "name")) silent)) (if (rest silent) "aren't" "isn't")))
                     ((some (lambda (device) (and (at device "on") (not (at device "met")))) devices) "Comparing your files.")
                     ((some (lambda (folder) (or (string/= "" (at folder "problem")) (each folder "held"))) folders) "Something needs you.")
                     (conflicts (format nil "Everything is the same, except ~A" (if (rest conflicts) (many (length conflicts) "" "files.") "one file.")))
                     (t "Everything is the same."))))
    (lead (cond (paused "Changes wait here until you resume.") ((null folders) "Choose one to share, or take one that another device offers.")
                ((null devices) "Your files stay on this device until you do.") ((zerop on) "You can keep working. Changes will cross when a device comes back.")
                ((and silent (zerop moving)) *silence*)
                (absent (format nil "~A will catch up when ~A back." (joined (mapcar (lambda (device) (at device "name")) absent)) (if (rest absent) "they come" "it comes")))
                (t "All your devices are connected.")))
    (html
      (:div
        (dolist (offer (all "offers"))
          (let ((from (the-device (at offer "device"))) (fields (list "folder" (at offer "folder") "device" (at offer "device"))))
            (attention "folder" (format nil "~A would like to share ~A" (capital (device-name (at offer "device"))) (at offer "name"))
                                 (if (at offer "have") "You already have this folder from another device."
                                     (format nil "Choose where to keep it on ~A.~@[ The files will come when ~A is back.~]" (this-one)
                                             (and from (not (at from "on")) (at from "name"))))
              (act "No thanks" :decline fields)
              (if (at offer "have") (act "Share it" :accept fields :class "button warn")
                  (way "Choose a place" (apply #'address "/accept" fields) :class "button warn")))))
        (mapc #'folder-attention folders)
        (loop for conflict in conflicts repeat 3
              do (attention "both" (format nil "~A was changed on two devices" (brief (at conflict "name"))) "Both versions are safe. Choose one when you're ready, or leave them."
                   (way "Compare" (file-address (at conflict "folder") (at conflict "name")) :class "button warn")))
        (when (nthcdr 3 conflicts) (way (format nil "And ~D more" (- (length conflicts) 3)) "/needs" :class "plain")))
      (:h2 "Devices")
      (:div :class "tiles"
        (dolist (device devices)
          (:a :class "card tile" :href (format nil "/device/~A" (at device "id"))
            (:span :class (if (at device "on") "top good" "top muted") (glyph (at device "kind") "big") (dot (and (at device "on") (not (at device "silent")))))
            (strong (at device "name"))
            (:span :class "quiet cut" (cond ((at device "on") (way-text device)) ((plusp (at device "seen")) (format nil "Away since ~A" (lower (time-text (at device "seen") t))))
                                            (t "Not connected yet")))))
        (:a :class "card tile add" :href "/add-device" (glyph "plus" "big") "Add a device"))
      (:h2 "Folders")
      (:div
        (dolist (folder folders)
          (let ((sharers (remove-if-not (lambda (device) (gives-to-p folder device)) devices)))
            (line-to (format nil "/folder/~A" (at folder "id")) "folder" (at folder "name")
                     (if (at folder "looking") "Looking through it" (format nil "~A, ~A" (many (at folder "files") "file" "files") (size (at folder "bytes"))))
              (dolist (device sharers) (:span :class (if (at device "on") "good" "muted") :title (at device "name") (glyph (at device "kind"))))
              (unless sharers (quiet "Only here")))))
        (:a :class "line coral" :href "/add-folder" (glyph "plus") (:span :class "strong" "Add a folder"))))))

(defun share-rows (folder)
  (html (:div (dolist (device (all "devices"))
                (toggle (at device "kind") (at device "name") (shared-text device folder) (gives-to-p folder device)
                        :give (list "device" (at device "id") "folder" (at folder "id")))))))

(defmethod main-part ((kind (eql :folder)))
  (let* ((id (argument *page* "id")) (folder (the-folder id)))
    (if (null folder)
        (gone "This folder is not shared here." "It may have been removed just now. The files themselves were not touched.")
        (html
          (kicker "Folder") (:h1 (at folder "name")) (:p :class "mono lead" (tilde (at folder "path")))
          (:div (folder-attention folder))
          (:div :class "row wrap"
            (if (eq (kind *page*) :folder-removed) (way "Changes" (format nil "/folder/~A" id) :icon "refresh")
                (way "Removed files" (format nil "/folder/~A/removed" id) :icon "restore"))
            (way "Stop sharing" (format nil "/folder/~A/stop" id)))
          (:div :class "facts" (fact "Files" (many (at folder "files") "file" "files")) (fact "Size" (size (at folder "bytes"))) (fact "Kept after removal" "30 days"))
          (:h2 "What crosses")
          (line-to (format nil "/folder/~A/rules" id) "filter" "Files to leave out"
                    (if (plusp (at folder "left")) (format nil "Leaving out ~A on ~A" (many (at folder "left") "item" "items") (this-one)) "Nothing is being left out"))
          (:h2 "Shared with")
          (share-rows folder)
          (if (all "devices") (lead "Turning a device off stops new changes from reaching it. It keeps the files it already has.")
              (way "Add a device" "/add-device" :icon "plus"))
          (when (each folder "skipped")
            (:h2 (format nil "~A can't be shared" (many (loop for group in (each folder "skipped") sum (at group "count")) "item" "items")))
            (lead "Everything else is shared, apart from the files you leave out.")
            (dolist (group (each folder "skipped"))
              (:div :class "line"
                (:div :class "grow" (:p :class "strong" (at group "title")) (quiet (at group "why"))
                  (dolist (name (each group "names")) (:p :class "mono muted cut" name))
                  (let ((more (- (at group "count") (length (each group "names"))))) (when (plusp more) (quiet (format nil "And ~:D more" more))))))))))))

(defmethod main-part ((kind (eql :folder-removed))) (main-part :folder))

(defmethod main-part ((kind (eql :rules)))
  (let ((rules (detail *page*)) (tried (tried *page*)) (line (or (typed *page*) "")))
    (if (stringp rules)
        (gone "This list can't be shown." rules)
        (html
          (kicker (let ((folder (the-folder (argument *page* "id")))) (if folder (at folder "name") ""))) (:h1 "Files to leave out")
          (lead "Every device that shares this folder uses the same list. Leaving a file out never deletes it: each device keeps the copy it has, and changes to it no longer cross.")
          (:div (dolist (group (each rules "groups"))
                  (toggle "filter" (at group "name") (at group "why") (at group "on") :leave-out-group (list "group" (at group "name")))))
          (:h2 "Your own")
          (:div (dolist (line (each rules "lines"))
                  (:div :class "row" (:span :class "mono grow cut" line)
                    (act "Remove" :keep-in (list "line" line) :class "plain" :label (format nil "Remove ~A" line)))))
          (:form :class "row" :data-on-submit (action :leave-out) :data-form-only t :attrs (parameters nil)
            (text-field "line" "A name, an ending such as *.iso, or a folder such as cache/" line :live :try :focus nil)
            (:button :class "button" "Leave out"))
          (:p :class (if (and tried (or (at tried "error") (> (or (at tried "count") 0) 100))) "quiet gold" "quiet") :role "status"
            (cond ((null tried) "") ((at tried "error")) ((at tried "keep") "This will never be left out, whatever the other lines say.")
                  ((zerop (at tried "count")) "No shared file matches this yet.")
                  (t (format nil "This would leave out ~A, ~A: ~{~A~^, ~}~:[.~; and more.~]" (many (at tried "count") "file" "files") (size (at tried "bytes"))
                             (each tried "names") (> (at tried "count") 3)))))
          (:h2 (format nil "Left out on ~A" (this-one)))
          (when (zerop (at rules "count")) (quiet "Nothing in this folder matches the list."))
          (:div (dolist (one (each rules "left")) (:div :class "row" (:span :class "grow cut" (at one "name")) (:span :class "mono muted cut" (at one "line")))))
          (let ((more (- (at rules "count") (length (each rules "left"))))) (when (plusp more) (quiet (format nil "And ~:D more." more))))
          (lead "The list is the file .samefoldignore in the folder, so you can also edit it with any text editor.")))))

(defmethod main-part ((kind (eql :device)))
  (let* ((id (argument *page* "id")) (device (the-device id)))
    (if (null device)
        (gone "This device is not one of yours." "It may have been removed just now.")
        (let ((on (at device "on")))
          (html
            (kicker (cond ((at device "silent") "Not answering") (on "Connected") (t "Away")) (if (and on (not (at device "silent"))) "good" "gold")) (:h1 (at device "name"))
            (lead (cond ((at device "silent") *silence*) (on "Connected now") (t (away device))))
            (:div :class (if on "card wire on" "card wire")
              (:div :class "end" (glyph (own "kind")) (quiet (capital (this-one)))) (:hr)
              (:div :class (if on "good" "muted") (:p :class "strong" (if on (at device "way") "Not connected"))
                (:p :class "mono muted" (cond ((not on) "Changes will wait") ((at device "silent") "Nothing arriving") ((> (at device "rate") 1000) (format nil "~A/s" (size (at device "rate")))) (t "Nothing to move"))))
              (:hr) (:div :class (if on "end good" "end muted") (glyph (at device "kind")) (quiet (at device "name"))))
            (:h2 "Folders you share with it")
            (if (all "folders")
                (html (:div (dolist (folder (all "folders"))
                              (toggle "folder" (at folder "name") (shared-text device folder) (gives-to-p folder device) :give (list "device" id "folder" (at folder "id"))))))
                (quiet "You aren't sharing any folders yet."))
            (:div :class "facts"
              (fact (if on "Address" "Last address") (or (find "" (list (at device "host") (at device "address") (at device "last")) :test-not #'string=) "Not known"))
              (fact "Encrypted" "Yes, always"))
            (when (string/= "" (at device "trouble")) (lead (format nil "Last try: ~A" (at device "trouble"))))
            (:div :class "row wrap" (way "Rename" (format nil "/device/~A/name" id)) (way "Change address" (format nil "/device/~A/address" id))
              (way "Remove device" (format nil "/device/~A/remove" id) :class "button warn")))))))

(defun content-address (name hash) (address "/content" "folder" (argument *page* "folder") "name" name "hash" hash))
(defun picture (name hash size) (when (and (picture-type name) (< size 40000000)) (html (:img :class "picture" :src (content-address name hash) :alt ""))))

(defmethod main-part ((kind (eql :file)))
  (let ((file (detail *page*)))
    (cond ((stringp file) (gone "This file can't be shown." file))
          ((rest (each file "versions")) (choice file))
          (t (one-file file)))))

(defun one-file (file)
  (let* ((name (at file "name")) (folder (at file "folder")) (there (at file "there")) (kept (each file "kept"))
         (gone (and (not there) (find-if (lambda (one) (and (string= folder (at one "folder")) (string= name (at one "name")))) (all "removed")))))
    (flet ((restore (one) (list "file" (at one "file"))))
      (html
        (kicker (if there (at (the-folder folder) "name") "Removed") (if there "" "muted")) (:h1 (brief name))
        (lead (if there (format nil "~A, last changed on ~A~@[, ~A~]" (size (at file "size")) (device-name (at file "by")) (and (plusp (at file "time")) (time-text (at file "time"))))
                  (format nil "Removed on ~A~@[, ~A~]" (device-name (at (or gone file) "by")) (and gone (time-text (at gone "time"))))))
        (:p :class "mono muted" (tilde (at file "path")))
        (:div :class "row wrap"
          (cond (there (:a :class "button main" :href (content-address name (at file "hash")) :download (brief name) (glyph (if (picture-type name) "image" "text")) "Download"))
                (kept (act "Restore" :restore (restore (first kept)) :class "button main" :icon "restore")))
          (when (and there (each file "leave") (not (list-p name))) (way "Leave out" (address "/leave-out" "folder" folder "name" name))))
        (when there (picture name (at file "hash") (at file "size")))
        (:h2 "Earlier versions")
        (unless kept
          (quiet (if there (format nil "None are kept on ~A. When another device replaces this file, the old version is kept here for 30 days." (this-one))
                     (format nil "~A has no copy, because the file was removed here. Your other devices keep one for 30 days, and you can restore it from there." (capital (this-one))))))
        (:div (dolist (one kept)
                (:div :class "line" (:div :class "grow" (:p :class "strong" (format nil "Set aside ~A" (lower (time-text (at one "time")))))
                                      (quiet (format nil "~A, kept until ~A" (size (at one "size")) (until-text (at one "time")))))
                  (act "Bring back" :restore (restore one) :class "plain"))))))))

(defun choice (file)
  (let* ((name (at file "name")) (versions (each file "versions")) (latest (reduce #'max versions :key (lambda (one) (at one "time"))))
         (alone (= 1 (count latest versions :key (lambda (one) (at one "time"))))))
    (html
      (kicker "Needs you" "gold") (:h1 "Which version do you want?")
      (lead (format nil "~A was changed in more than one place while your devices were apart.~:[~; The differences are marked.~]" (brief name) (at (first versions) "text")))
      (:div :class "versions"
        (dolist (one versions)
          (let ((by (at one "by")))
            (:div :class "card version"
              (:div :class "row" (:span :class "coral" (glyph (cond ((equal by (own "id")) (own "kind")) ((the-device by) (at (the-device by) "kind")) (t "desktop"))))
                (:span :class "strong grow cut" (capital (device-name by))) (when (and alone (= latest (at one "time"))) (:span :class "mono good" "Newer")))
              (quiet (format nil "~A, ~A" (time-text (at one "time")) (size (at one "size"))))
              (unless (at one "text") (picture (at one "name") (at one "hash") (at one "size")))
              (:div :class "text" (dolist (line (each one "lines"))
                                    (:div :class (cond ((at line "changed") "changed") ((at line "gap") "muted") (t "")) (if (at line "gap") "…" (at line "text")))))
              (:div :class "row" (:div :class "grow" (act "Use this one" :settle (list "use" (at one "hash")) :class "button main"))
                (:a :class "button" :href (content-address (at one "name") (at one "hash")) :download (brief (at one "name")) "Download"))))))
      (:div :class "row wrap" (act (if (nthcdr 2 versions) "Keep them all" "Keep both files") :settle (list "use" "") :icon "both")
        (quiet "Whichever you choose, the other version is kept for 30 days.")))))

;;; ------------------------------------------------------------ sheets

(defmacro sheet-body (heading &body body)
  `(html (:div :class "row" (:h2 ,heading) (way "" (behind *page*) :class "icon" :icon "close" :label "Close" :id "close"))
     (:div :class "stack" ,@body)))

(defgeneric sheet-part (kind))

(defun confirm (heading text yes name)
  (sheet-body heading (:p :class "muted" text)
    (:div :class "two" (way "Cancel" (behind *page*)) (act yes name (list "id" (argument *page* "id")) :class "button main"))))

(defun name-of (find) (let ((found (funcall find (argument *page* "id")))) (if found (at found "name") "this")))

(defmethod sheet-part ((kind (eql :stop-sharing)))
  (confirm (format nil "Stop sharing ~A?" (name-of #'the-folder)) "Your files stay where they are, here and on your other devices. Changes will no longer cross." "Stop sharing" :unshare))

(defmethod sheet-part ((kind (eql :remove-device)))
  (confirm (format nil "Remove ~A?" (name-of #'the-device))
           "It keeps the files it already has, but nothing new will reach it. To share with it again, you would compare the six digits again." "Remove device" :forget))

(defmethod sheet-part ((kind (eql :who)))
  (let ((folder (the-folder (argument *page* "id"))))
    (sheet-body (format nil "Who should have ~A?" (name-of #'the-folder))
      (quiet "Each device is asked where to keep it. One that is off now is asked when it comes back.")
      (when folder (share-rows folder))
      (way "Done" (behind *page*) :class "button main"))))

(defmethod sheet-part ((kind (eql :rename)))
  (sheet-body (format nil "Rename ~A" (name-of #'the-device))
    (act-form :rename (list "device" (argument *page* "id"))
      (quiet "Only you see this name.") (text-field "name" "Name" (name-of #'the-device) :draft t) (:button :class "button main" "Rename"))))

(defmethod sheet-part ((kind (eql :address)))
  (let ((device (the-device (argument *page* "id"))))
    (sheet-body (format nil "Where is ~A?" (name-of #'the-device))
      (when device
        (act-form :set-address (list "device" (at device "id"))
          (quiet (format nil "Leave this empty to use the last address that worked~:[~;, ~:*~A~]." (and (string/= "" (at device "last")) (at device "last"))))
          (text-field "address" "Name or address, such as 192.168.1.20" (at device "address") :draft t) (:button :class "button main" "Save"))))))

(defmethod sheet-part ((kind (eql :settings)))
  (sheet-body (format nil "Settings for ~A" (this-one))
    (act-form :own-name nil
      (quiet "New devices will see this name.") (text-field "name" "Name" (own "name") :draft t)
      (:div
        (toggle "bell" (format nil "Tell me on ~A" (this-one)) "When a share request, a file with two versions or a large deletion is waiting." (st "tell") :tell-me nil)
        ;; The browser itself knows whether this is on. See web-script.lisp.
        (:div :class "line" (glyph "bell")
          (:div :class "grow" (:p :class "strong" "Tell me in this browser")
            (quiet "The same, for as long as this page is open. Browsers allow it only on the computer that Samefold runs on."))
          (:button :type "button" :role "switch" :class "switch" :id "tell-here" :aria-checked "false" :aria-label "Tell me in this browser")))
      (:button :class "button main" "Done"))))

(defmethod sheet-part ((kind (eql :leave-out)))
  (let ((file (detail *page*)))
    (sheet-body "What should be left out?"
      (quiet "On every device. Each one keeps the copies it has, but changes to them no longer cross.")
      (unless (stringp file)
        (dolist (one (each file "leave"))
          (:button :type "button" :class "pick" :data-on-click (action :leave-out) :attrs (parameters (list "line" (at one "line")))
            (:span :class "grow"
              (strong (format nil (cond ((string= "file" (at one "what")) "Only ~A") ((string= "ending" (at one "what")) "Every file that ends in ~A") (t "Everything in ~A")) (at one "of")))
              (:p :class "mono muted cut" (at one "line")))))))))

(defun folder-list ()
  "The folders where the person is now, because a browser cannot show those itself."
  (let ((here (detail *page*)))
    (html
      (:div :class "scroll"
        (when (hash-table-p here)
          (when (at here "up") (:button :type "button" :class "pick" :data-on-click (action :visit) :attrs (parameters (list "path" (at here "up"))) (glyph "left") "Up one folder"))
          (dolist (name (each here "folders"))
            (:button :type "button" :class "pick" :data-on-click (action :visit) :attrs (parameters (list "path" (concatenate 'string (at here "path") name)))
              (glyph "folder") (:span :class "grow cut" name) (glyph "right")))
          (unless (each here "folders") (quiet "There are no folders in this one.")))))))

(defmethod sheet-part ((kind (eql :add-folder)))
  (sheet-body "Add a folder"
    (act-form :share nil
      (quiet (format nil "Pick a folder on ~A, or type its path." (this-one)))
      (text-field "path" "Folder" (or (typed *page*) "~/") :live :typed) (folder-list)
      (:button :class "button main" "Share it"))))

(defun the-offer (page)
  (find-if (lambda (offer) (and (string= (argument page "folder") (at offer "folder")) (string= (argument page "device") (at offer "device"))))
           (each (page-state page) "offers")))

(defmethod sheet-part ((kind (eql :accept)))
  (let ((offer (the-offer *page*)))
    (if (null offer)
        (sheet-body "This is no longer offered" (quiet "It was answered already, or taken back.") (way "Home" "/"))
        (sheet-body (format nil "Where should ~A go?" (at offer "name"))
          (act-form :accept (list "folder" (at offer "folder") "device" (at offer "device"))
            (quiet (format nil "Pick where to put it on ~A. A new folder is made if there isn't one. If it already holds files, both sets are brought together and nothing is replaced." (this-one)))
            (text-field "path" "Folder" (or (typed *page*) (format nil "~~/~A" (substitute #\_ #\/ (at offer "name")))) :live :typed) (folder-list)
            (:button :class "button main" "Keep it here"))))))

(defmethod sheet-part ((kind (eql :welcome)))
  (sheet-body "Welcome to Samefold"
    (:p :class "muted" "Keep folders the same on your own devices. There's no account to make.")
    (act-form :begin (list "next" "/add-folder")
      (quiet "What should your other devices call this one?") (text-field "name" "Name" (own "name") :draft t)
      (:div :class "two" (:button :class "button main" (glyph "folder") "Add a folder") (way "Join a device" "/add-device" :icon "link")))
    (:p :class "gold" "This is early software. Use it only with files you have another copy of.")))

(defmethod sheet-part ((kind (eql :add-device)))
  (let* ((pairing (st "pairing")) (phase (if pairing (at pairing "phase") "waiting"))
         (name (if (and pairing (string/= "" (or (at pairing "name") ""))) (at pairing "name") "the other device")))
    (cond
      ((member phase (list "compare" "agreeing") :test #'string=)
       (sheet-body "Do these numbers match?"
         (quiet (format nil "Look at ~A. It should show the same six digits. This is how you know it's really your device." name))
         (:p :class "digits" (format nil "~A ~A" (subseq (at pairing "code") 0 3) (subseq (at pairing "code") 3)))
         (when (string= phase "compare")
           (:div :class "two" (act "They match" :pair-answer (list "match" t) :class "button main" :icon "check") (act "They're different" :pair-answer (list "match" nil))))
         (quiet (if (string= phase "agreeing") (format nil "Waiting for the answer on ~A." name) "The other device asks the same question. Both have to agree."))))
      ((string= phase "done")
       (sheet-body (if (all "folders") "Which folders?" (format nil "~A is added" (capital name)))
         (quiet (if (all "folders") (format nil "~A will only see the folders you choose. You can change this later." (capital name)) "Share a folder next, or wait for one it offers."))
         (:div (dolist (folder (all "folders"))
                 (toggle "folder" (at folder "name") (format nil "~A, ~A" (many (at folder "files") "file" "files") (size (at folder "bytes")))
                         (and (member (at folder "id") (picked *page*) :test #'string=) t) :pick (list "folder" (at folder "id")))))
         (act "Done" :pair-done (list "device" (at pairing "id")) :class "button main")))
      (t
       (let ((near (remove-if (lambda (one) (or (member (string-downcase (or (at one "system") "")) (list "android" "ios") :test #'string=)
                                                (some (lambda (device) (some (lambda (key) (string= (at one "address") (first (uiop:split-string (at device key) :separator ":")))) (list "last" "address")))
                                                      (all "devices"))))
                              (nearby *page*)))
             (busy (string= phase "connecting")))
         (sheet-body "Add a device"
           (quiet "On the other device, open Samefold and choose \"Add a device\" too. Then pick it here, or pick this one there.")
           (cond ((string= phase "failed") (:p :class "gold" (at pairing "problem"))) (busy (:p :class "good" "Connecting")))
           (when near
             (:div :class "scroll" (dolist (one near)
                                     (:button :type "button" :class "pick" :disabled busy :data-on-click (action :call) :attrs (parameters (list "address" (at one "address")))
                                       (glyph "desktop") (:span :class "grow" (strong (at one "name")) (quiet "On your Tailscale network")) (glyph "right")))))
           (quiet (if near "Somewhere else? Type its address." "Type its address:"))
           (:form :class "row" :data-on-submit (action :call) :data-form-only t :attrs (parameters nil)
             (text-field "address" "Name or address, such as 192.168.1.20" "" :draft t) (:button :class "button" :disabled busy "Connect"))))))))

;;; ------------------------------------------------------------ what a person does

(defvar *actions* (make-hash-table))

(defmacro define-action (name (page &rest fields) &body body)
  "What happens when a person does NAME on PAGE. FIELDS are texts that came with it.
Returns an address to go to, or NIL to stay."
  (let ((given (gensym)))
    `(setf (gethash ,name *actions*)
           (lambda (,page ,given)
             (declare (ignorable ,page ,given))
             (let ,(loop for name in fields collect `(,name (field ,(string-downcase name) ,given))) ,@body)))))

(defun wish (page what &rest fields)
  "Ask the program for WHAT. If it refuses, say why on PAGE and do no more."
  (multiple-value-bind (reply problem) (apply #'ask (page-service page) what fields)
    (when problem (refuse 'samefold-error "~A" problem))
    (let ((state (samefold/control:state (page-service page))))
      (sb-thread:with-recursive-lock ((page-lock page)) (setf (page-state page) state)))
    reply))

(defun yes (text) (string= text "true"))

(defmethod fx:handle-action ((desk desk) action fields)
  (let ((page (fx:find-child desk (field "page" fields))) (act (gethash action *actions*)))
    (cond ((null act) '())
          ;; The page was forgotten. Load it again.
          ((null page) (list (fx:make-redirect-event "/")))
          (t (let ((next (handler-case (funcall act page fields)
                           (samefold-error (condition) (say page (princ-to-string condition)) nil)
                           (error (condition) (complain "Web page: ~A" condition) (say page "Something went wrong.") nil))))
               (cond (next (when (note page) (setf (flash desk) (shiftf (note page) nil)))
                           (list (fx:make-redirect-event next)))
                     (t (change page) '())))))))

(define-action :search (page value) (setf (search-text page) value) nil)
(define-action :typed (page value) (setf (typed page) value) nil)
(define-action :pause (page on) (wish page "pause" "on" (yes on)) nil)
(define-action :give (page device folder on) (wish page "give" "device" device "folder" folder "on" (yes on)) nil)
(define-action :decline (page folder) (wish page "decline" "folder" folder) nil)
(define-action :answer-deletion (page folder device accept)
  (wish page "answer-deletion" "folder" folder "device" device "accept" (yes accept)) nil)
(define-action :accept (page folder device path)
  (wish page "accept" "folder" folder "device" device "path" (if (string= path "") 'null path))
  (format nil "/folder/~A" folder))
(define-action :share (page path)
  (let ((id (at (wish page "share" "path" path) "folder")))
    (format nil "/folder/~A~:[~;/who~]" id (plusp (length (at (page-state page) "devices"))))))
(define-action :unshare (page id) (wish page "unshare" "folder" id) "/")
(define-action :forget (page id) (wish page "forget" "device" id) "/")
(define-action :rename (page device name) (wish page "rename" "name" name "device" device) (behind page))
(define-action :own-name (page name) (when (string/= "" (string-trim " " name)) (wish page "rename" "name" name "device" 'null)) "/")
(define-action :begin (page name) (when (string/= "" (string-trim " " name)) (wish page "rename" "name" name "device" 'null)) "/add-folder")
(define-action :set-address (page device address) (wish page "set-address" "device" device "address" address) (behind page))
(define-action :tell-me (page on) (wish page "tell-me" "on" (yes on)) nil)
(define-action :look (page look) (set-look (page-service page) (login page) look) (path page))
(define-action :log-out (page) (log-out (page-service page) (login page)) "/log-in")

(define-action :visit (page path)
  (let ((here (wish page "places" "path" path)))
    (setf (detail page) here
          (typed page) (if (eq :accept (kind page))
                           (let ((offer (the-offer page)))
                             (concatenate 'string (let ((*page* page)) (tilde (at here "path"))) (if offer (substitute #\_ #\/ (at offer "name")) "")))
                           (let ((text (let ((*page* page)) (tilde (at here "path"))))) (if (< 2 (length text)) (string-right-trim "/" text) text))))
    nil))

(define-action :restore (page file)
  (let ((shown (detail page)))
    (wish page "restore" "folder" (argument page "folder") "name" (argument page "name") "file" file "hash" (at shown "hash"))
    (say page (if (at shown "there") "Done. The version it replaced is kept too." "Restored. It will return on your other devices too."))
    (setf (detail page) (look-up page))
    nil))

(define-action :settle (page use)
  (let* ((first (first (each (detail page) "versions"))) (name (argument page "name")))
    (wish page "settle" "folder" (argument page "folder") "name" name "use" (if (string= use "") 'null use)
                        "hash" (if (and first (string= name (at first "name"))) (at first "hash") ""))
    (say page (if (string= use "") "Done. Both are ordinary files now." "Done. The other version is kept for 30 days."))
    (setf (detail page) (look-up page))
    nil))

(defun change-list (page folder add remove)
  (let ((reply (wish page "leave-out" "folder" folder "add" (items add) "remove" (items remove))))
    (when (eq :rules (kind page)) (setf (detail page) reply))))

(define-action :leave-out (page line)
  (if (eq :rules (kind page))
      (when (string/= "" (string-trim " " line))
        (change-list page (argument page "id") (list (string-trim " " line)) '())
        (setf (typed page) "" (tried page) nil)
        nil)
      (let ((folder (argument page "folder")))
        (change-list page folder (list line) '())
        (say page "Left out on every device. Nothing was deleted.")
        (format nil "/folder/~A/rules" folder))))
(define-action :keep-in (page line) (change-list page (argument page "id") '() (list line)) nil)
(define-action :leave-out-group (page group on)
  (let ((lines (let ((found (find group (each (detail page) "groups") :key (lambda (one) (at one "name")) :test #'string=))) (and found (each found "lines")))))
    (if (yes on) (change-list page (argument page "id") lines '()) (change-list page (argument page "id") '() lines))
    nil))
(define-action :try (page value)
  (setf (typed page) value
        (tried page) (and (string/= "" (string-trim " " value)) (nth-value 0 (ask (page-service page) "try-rule" "folder" (argument page "id") "line" (string-trim " " value)))))
  nil)

(define-action :call (page address) (when (string/= "" address) (wish page "pair" "address" address)) nil)
(define-action :pair-answer (page match)
  (wish page "pair-answer" "match" (yes match))
  (unless (yes match)
    (say page "Not added. Something may be between the two devices, so try again on a network you trust.")
    "/"))
(define-action :pick (page folder on)
  (setf (picked page) (if (yes on) (adjoin folder (picked page) :test #'string=) (remove folder (picked page) :test #'string=)))
  nil)
(define-action :pair-done (page device)
  (dolist (folder (picked page)) (wish page "give" "device" device "folder" folder "on" t))
  (setf (picked page) '())
  (stop-pairing page)
  (format nil "/device/~A" device))

;;; ------------------------------------------------------------ whole documents

(defun document (body &key look token)
  (whole-html
    (:doctype)
    (:html :lang "en" :data-look (and look (string/= look "") look)
      (:head (:meta :charset "utf-8") (:meta :name "viewport" :content "width=device-width, initial-scale=1")
        (when token (:raw (fx:csrf-meta-tag token)))
        (:title "Samefold") (:link :rel "icon" :href "/icon.svg") (:link :rel "stylesheet" :href "/app.css"))
      (:body (:raw body)
        (when token (:noscript "This page needs JavaScript.") (:script :src "/fluxion.js") (:script :src "/page.js"))))))

(defun page-response (status text) (list status '(:content-type "text/html; charset=utf-8") (list text)))

(defun login-page (&optional problem (status 200))
  (page-response status
    (document
     (whole-html
       (:form :class "gate" :method "post" :action "/log-in"
         (:img :src "/icon.svg" :alt "") (:h1 "Log in to Samefold")
         (:p :class "quiet" "This is the password for this computer's Samefold page. It isn't an account.")
         (:input :type "text" :name "username" :value "samefold" :autocomplete "username" :hidden t)
         (:input :type "password" :name "password" :aria-label "Password" :autocomplete "current-password" :autofocus t :required t)
         (when problem (:p :role "alert" :class "gold" problem))
         (:button :class "button main" "Log in")
         (:p :class "quiet" "Forgotten it? Run " (:span :class "mono" "samefold web password") " in a terminal on that computer."))))))

(defun show-page (app session env)
  "Fluxion calls this for every address that is not its own."
  (declare (ignore app))
  (let* ((desk (fx:session-component session "desk")) (service (desk-service desk)))
    (multiple-value-bind (kind id) (kind-of-page (getf env :path-info))
      (cond ((or (null kind) (eq :post (getf env :request-method))) (plain 404 "There is nothing here."))
            ((and (eq kind :home) (not (welcomed desk)) (null (samefold/service::folders service)) (null (samefold/service::devices service)))
             (setf (welcomed desk) t)
             (go-to "/welcome"))
            (t (let ((page (open-page desk (page-path (getf env :path-info) (getf env :query-string)) kind
                                      (if id (acons "id" id (query env)) (query env)))))
                 (when (and (member kind '(:add-folder :accept)))
                   (let ((here (ask service "places" "path" "~/"))) (unless (gethash "error" here) (setf (detail page) here))))
                 (page-response 200 (document (sb-thread:with-recursive-lock ((page-lock page)) (fx:render page))
                                              :look (third (find-key service *login*)) :token (fx:session-csrf-token session)))))))))
