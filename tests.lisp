;;;; tests.lisp - every connection here is on this machine, with throwaway keys
;;;; SPDX-License-Identifier: AGPL-3.0-or-later
;;;; SPDX-FileCopyrightText: 2026 Glenn Thompson

(defpackage #:samefold/tests (:use #:cl #:samefold #:fiveam))
(in-package #:samefold/tests)

(def-suite :samefold)
(in-suite :samefold)

(defvar *directory*)

(defun fresh (name) (make-device (merge-pathnames (format nil "~A/" name) *directory*)))

(defmacro with-devices ((&rest names) &body body)
  `(let ((*directory* (uiop:ensure-directory-pathname
                       (format nil "~Asamefold-test-~36R/" (uiop:temporary-directory)
                               (random (expt 36 10) (make-random-state t))))))
     (unwind-protect
          (let ,(loop for name in names collect `(,name (fresh ,(string-downcase name)))) ,@body)
       (uiop:delete-directory-tree *directory* :validate t :if-does-not-exist :ignore))))

(defun only (&rest devices)
  "An approval list holding DEVICES."
  (lambda (id) (member id (mapcar #'device-id devices) :test #'equalp)))

(defun outcome (function)
  (handler-case (funcall function) (error (condition) condition)))

(defun in-thread (function)
  (bordeaux-threads:make-thread (lambda () (outcome function))))

(defmacro with-listener ((listener port) &body body)
  `(let* ((,listener (usocket:socket-listen "127.0.0.1" 0 :element-type '(unsigned-byte 8)
                                                          :reuse-address t))
          (,port (usocket:get-local-port ,listener)))
     (declare (ignorable ,port))
     (unwind-protect (progn ,@body) (usocket:socket-close ,listener))))

(defun meet (here there here-approves there-approves here-does there-does)
  "Connect HERE to THERE. Return what each side's function returned or signalled."
  (with-listener (listener port)
    (flet ((side (open does)
             (let ((link (funcall open)))
               (unwind-protect (funcall does link) (close-link link)))))
      (let* ((server (in-thread (lambda () (side (lambda () (accept listener there there-approves))
                                             there-does))))
             (client (outcome (lambda () (side (lambda () (connect "127.0.0.1" port here here-approves))
                                           here-does)))))
        (values client (bordeaux-threads:join-thread server))))))

(defun text (string) (map 'octets #'char-code string))

(test an-id-survives-being-typed
  (with-devices (a)
    (let ((shown (id-string (device-id a))))
      (is (= 64 (length shown)))
      (is (equalp (device-id a) (parse-id shown)))
      (is (equalp (device-id a)
                  (parse-id (substitute #\O #\0 (string-upcase (remove #\- shown))))))
      (signals samefold-error (parse-id (subseq shown 1)))
      (signals samefold-error (parse-id (substitute #\u (char shown 0) shown))))))

(test a-key-is-private-and-never-replaced
  (with-devices (a)
    (declare (ignore a))
    (let ((directory (merge-pathnames "a/" *directory*)))
      (is (= #o600 (logand #o777 (sb-posix:stat-mode
                                  (sb-posix:stat (namestring (merge-pathnames "device.key" directory)))))))
      (signals samefold-error (make-device directory)))))

(test approved-devices-talk
  (with-devices (a b)
    (multiple-value-bind (client server)
        (meet a b (only b) (only a)
              (lambda (link)
                (send-message link 7 (text "hello"))
                (list (link-peer link) (multiple-value-list (receive-message link))
                      (cffi:foreign-funcall "SSL_get_version"
                                            :pointer (cl+ssl::ssl-stream-handle (samefold::link-stream link))
                                            :string)))
              (lambda (link)
                (multiple-value-bind (type content) (receive-message link)
                  (send-message link (1+ type) (reverse content)))
                (link-peer link)))
      (is (equalp (list (device-id b) (list 8 (text "olleh")) "TLSv1.3") client))
      (is (equalp (device-id a) server)))))

(test either-side-can-refuse
  (with-devices (a b other)
    (let ((read 0))
      (flet ((talk (link) (send-message link 1 (text "secret")) (receive-message link))
             (listen-in (link) (receive-message link) (incf read)))
        (multiple-value-bind (client server) (meet a b (only b) (only other) #'talk #'listen-in)
          (is (typep server 'peer-refused))
          (is (typep client 'error)))
        (multiple-value-bind (client server) (meet a b (only other) (only a) #'talk #'listen-in)
          (is (typep client 'peer-refused))
          (is (typep server 'error)))
        (is (zerop read) "nothing was read from a device that was not approved")))))

(defun openssl-client (port &rest arguments)
  (uiop:run-program (list* "timeout" "5" "openssl" "s_client" "-connect" (format nil "127.0.0.1:~D" port)
                           arguments)
                    :input nil :output nil :error-output nil :ignore-error-status t))

(test only-tls-1.3-with-an-ed25519-key-gets-in
  (with-devices (a b)
    (uiop:run-program (list "openssl" "req" "-x509" "-newkey" "rsa:2048" "-noenc" "-subj" "/CN=x"
                            "-keyout" (namestring (merge-pathnames "rsa.key" *directory*))
                            "-out" (namestring (merge-pathnames "rsa.pem" *directory*))))
    (flet ((try (&rest arguments)
             (with-listener (listener port)
               (let ((server (in-thread (lambda () (accept listener b (constantly t))))))
                 (apply #'openssl-client port arguments)
                 (bordeaux-threads:join-thread server))))
           (file (name) (namestring (merge-pathnames name *directory*))))
      (is (typep (try) 'error) "no certificate")
      (is (typep (try "-tls1_2" "-cert" (samefold::certificate-file a) "-key" (samefold::key-file a))
                 'error)
          "TLS 1.2")
      (is (typep (try "-cert" (file "rsa.pem") "-key" (file "rsa.key")) 'peer-refused) "an RSA key")
      (is (typep (try "-cert" (samefold::certificate-file a) "-key" (samefold::key-file a)) 'link)
          "the same client is let in with a proper key, so the refusals mean something"))))

(test a-message-length-is-checked-first
  (with-devices (a b)
    (multiple-value-bind (client server)
        (meet a b (only b) (only a)
              (lambda (link)
                (let ((stream (samefold::link-stream link)))
                  (dotimes (i 4) (write-byte 255 stream))
                  (finish-output stream)
                  (ignore-errors (receive-message link))))
              #'receive-message)
      (declare (ignore client))
      (is (typep server 'bad-message)))))

(test a-silent-device-is-not-waited-for-long
  (with-devices (a b)
    (let ((samefold::*silence-limit* 1) (started (get-universal-time)))
      (is (typep (meet a b (only b) (only a) #'receive-message (lambda (link) (declare (ignore link)) (sleep 3)))
                 'samefold::too-slow))
      (is (< (- (get-universal-time) started) 10)))
    (with-listener (listener port)
      (let ((samefold::*greeting-limit* 1) (quiet (usocket:socket-connect "127.0.0.1" port)))
        (unwind-protect (signals samefold::too-slow (accept listener b (constantly t)))
          (usocket:socket-close quiet))))))

(test both-screens-show-the-same-code
  (with-devices (a b)
    (let ((codes (loop repeat 3 collect
                   (multiple-value-list (meet a b (constantly t) (constantly t)
                                              #'pairing-code #'pairing-code)))))
      (loop for (here there) in codes
            do (is (stringp here)) (is (= 6 (length here))) (is (equal here there)))
      (is (< 1 (length (remove-duplicates codes :test #'equal))) "and a new one each time"))))

(test someone-in-the-middle-is-visible
  ;; The two devices meet M instead of each other. M can pass their messages on,
  ;; or pair with each of them separately.
  (with-devices (a b m)
    (flet ((attack (in-the-middle)
             (with-listener (for-a port-a)
               (with-listener (for-b port-b)
                 (let* ((yes (constantly t))
                        (b-side (in-thread (lambda () (pairing-code (accept for-b b yes)))))
                        (middle (in-thread (lambda ()
                                             (let ((from-a (accept for-a m yes))
                                                   (to-b (connect "127.0.0.1" port-b m yes)))
                                               (unwind-protect (funcall in-the-middle from-a to-b)
                                                 (close-link from-a) (close-link to-b))))))
                        (a-side (outcome (lambda () (pairing-code (connect "127.0.0.1" port-a a yes))))))
                   (bordeaux-threads:join-thread middle)
                   (values a-side (bordeaux-threads:join-thread b-side)))))))
      (multiple-value-bind (a-code b-code)
          (attack (lambda (from-a to-b)
                    (flet ((relay (from to) (multiple-value-call #'send-message to (receive-message from))))
                      (relay from-a to-b) (relay to-b from-a) (relay from-a to-b))))
        (is (stringp a-code))
        (is (typep b-code 'pairing-failed) "passing messages on breaks the commitment"))
      (multiple-value-bind (a-code b-code)
          (attack (lambda (from-a to-b) (pairing-code from-a) (pairing-code to-b)))
        (is (stringp a-code)) (is (stringp b-code))
        (is (not (equal a-code b-code)) "one in a million runs may match by chance")))))

;;; ------------------------------------------------------------ rules

(defun version (hash time &rest edits)
  (samefold::make-entry :name "a.txt" :hash hash :time time
                        :edits (loop for (device count) on edits by #'cddr collect (cons device count))))

(test edits-show-which-version-came-later
  (flet ((order (a b) (samefold::compare-edits a b)))
    (is (eq :same (order '(("a" . 1)) '(("a" . 1)))))
    (is (eq :after (order '(("a" . 2) ("b" . 1)) '(("a" . 1) ("b" . 1)))))
    (is (eq :before (order '() '(("a" . 1)))))
    (is (eq :apart (order '(("a" . 2)) '(("a" . 1) ("b" . 1)))))))

(test every-device-picks-the-same-winner
  (let ((versions (list (version "aa" 5 "a" 1) (version "bb" 5 "b" 1) (version "cc" 9 "c" 1) (version nil 99 "d" 1))))
    (dolist (one versions)
      (dolist (two (remove one versions))
        (is (not (eq (samefold::wins-p one two) (samefold::wins-p two one))))))
    (is (every (lambda (other) (samefold::wins-p other (fourth versions))) (subseq versions 0 3))
        "a file beats a deletion, however late")))

(test names-stay-inside-the-folder
  (dolist (name '("a" "a/b.txt" "..a" ".hidden" "a b/c.d.e" "café"))
    (is (samefold::safe-name-p name) "~S" name))
  (dolist (name (list "" "/etc/passwd" "../a" "a/../b" "a//b" "a/" "." "a/." ".samefold" ".Samefold/record"
                      "x/.samefold/y" (format nil "a~%b") (format nil "a~Cb" (code-char 0)) "a\\b"))
    (is (not (samefold::safe-name-p name)) "~S" name))
  (is (equal "x.d/a (conflict 12345678).txt" (samefold::conflict-name "x.d/a.txt" "123456789")))
  (is (equal "x.d/.rc (conflict 12345678-2)" (samefold::conflict-name "x.d/.rc" "123456789" 2))))

(test simulated-devices-agree-and-lose-nothing
  (let ((stops 0) (copies 0))
    (loop for seed from 1 to 4000
          do (multiple-value-bind (files conflicts stopped)
                 (samefold/simulator:simulate seed :devices (+ 2 (mod seed 3)) :steps (+ 6 (mod seed 60)))
               (declare (ignore files))
               (incf copies conflicts) (incf stops stopped)))
    (is (< 1000 copies)) (is (< 1000 stops))))

(defmacro with-broken ((name function) &body body)
  `(let ((sound (fdefinition ',name)))
     (unwind-protect (progn (handler-bind ((warning #'muffle-warning)) (setf (fdefinition ',name) ,function))
                            ,@body)
       (handler-bind ((warning #'muffle-warning)) (setf (fdefinition ',name) sound)))))

(test the-simulator-notices-broken-rules
  ;; A simulator that never fails proves nothing, so break a rule and look again.
  (flet ((caught-p ()
           (loop for seed from 1 to 4000
                 thereis (typep (outcome (lambda () (samefold/simulator:simulate
                                                     seed :devices (+ 2 (mod seed 3)) :steps (+ 6 (mod seed 60)))))
                                'samefold/simulator:simulation-failed))))
    (with-broken (samefold::wins-p (constantly t))
      (is (caught-p) "each device prefers its own version"))
    (with-broken (samefold::rescue (lambda (store slot name) (declare (ignore name)) (samefold::drop-slot store slot)))
      (is (caught-p) "an edit made at the last moment is thrown away"))
    (with-broken (samefold::conflict-copy
                  (lambda (loser) (samefold::make-entry
                                   :name (samefold::conflict-name (samefold::entry-name loser) (samefold::entry-hash loser))
                                   :hash (samefold::entry-hash loser) :time (samefold::entry-time loser)
                                   :edits (samefold::entry-edits loser))))
      (is (caught-p) "a conflict copy claims the history of the original"))))

;;; ------------------------------------------------------------ data from elsewhere

(test values-survive-encoding
  (dolist (value (list 0 127 128 (expt 2 60) "" (map 'string #'code-char '(233 26085 128512)) (text "bytes") '()
                       '(1 ("a" 2) ())))
    (is (equalp value (samefold::decode (samefold::encode value))))))

(test damaged-data-is-refused
  (let* ((entry (samefold::entry-list (version (make-string 64 :initial-element #\a) 5 "a" 1 "b" 2)))
         (good (samefold::encode (list 1 "id" 9 (list entry)))) (*random-state* (sb-ext:seed-random-state 7)))
    (is (samefold::list-entry entry))
    (loop repeat 20000
          do (let ((bad (copy-seq good)))
               (loop repeat (1+ (random 4)) do (setf (aref bad (random (length bad))) (random 256)))
               (let ((result (outcome (lambda ()
                                        (let ((value (samefold::decode (subseq bad 0 (random (1+ (length bad)))))))
                                          (when (and (listp value) (listp (fourth value)))
                                            (mapcar #'samefold::list-entry (fourth value))))
                                        :accepted))))
                 (unless (or (eq result :accepted) (typep result 'bad-message))
                   (fail "~A" result)))))
    (dolist (bad (list (list "../x" "" 0 0 "" '(("a" 1))) (list "x" "zz" 0 0 "" '(("a" 1))) (list "x" "" 0 0 "" '())
                       (list "x" "" 0 0 "" '(("b" 1) ("a" 1))) (list "x" "" 0 0 "" '(("a" 1) ("a" 2)))
                       (list "x" "" 0 0 "" '(("a" 0))) (list "x" "" -1 0 "" '(("a" 1))) 5 '()))
      (signals bad-message (samefold::list-entry bad)))))

;;; ------------------------------------------------------------ real folders

(defun file (folder name) (merge-pathnames (format nil "~A/~A" folder name) *directory*))

(defun put (folder name text)
  (let ((path (sb-ext:parse-native-namestring (namestring (file folder "")))))
    (ensure-directories-exist path)
    (let ((full (concatenate 'string (sb-ext:native-namestring path) name)))
      (ensure-directories-exist (sb-ext:parse-native-namestring full))
      (with-open-file (out (sb-ext:parse-native-namestring full) :direction :output :if-exists :supersede)
        (write-string text out)))))

(defun shown (folder)
  (let ((disk (open-disk (file folder ""))))
    (unwind-protect
         (loop for name in (samefold::visible-names disk (constantly nil))
               collect (cons name (map 'string #'code-char (samefold::visible-content disk name))))
      (close-disk disk))))

(defun together (a b &rest options)
  "Bring folders one and two together over a real link."
  (let ((disks (list (open-disk (file "one" "")) (open-disk (file "two" "")))))
    (unwind-protect
         (destructuring-bind (one two) (mapcar #'open-replica disks)
           (multiple-value-list
            (meet a b (only b) (only a)
                  (lambda (link) (apply #'exchange link one options))
                  (lambda (link) (apply #'exchange link two options)))))
      (mapc #'close-disk disks))))

(defmacro with-folders ((a b) &body body)
  `(with-devices (,a ,b)
     (put "one" "first.txt" "1") (put "two" "sub/second.org" "2")
     (share-folder (file "one" "")) (share-folder (file "two" ""))
     ,@body))

(test two-folders-come-together
  (with-folders (a b)
    (is (equal '(t t) (together a b)))
    (is (equal '(("first.txt" . "1") ("sub/second.org" . "2")) (shown "one")))
    (is (equal (shown "one") (shown "two")))
    (put "one" "first.txt" "one's") (put "two" "first.txt" "two's")
    (delete-file (file "one" "sub/second.org"))
    (is (equal '(t t) (together a b)))
    (is (equal (shown "one") (shown "two")))
    (is (= 2 (length (shown "one"))))
    (is (null (set-exclusive-or '("one's" "two's") (mapcar #'cdr (shown "one")) :test #'equal)))
    (is (not (probe-file (file "two" "sub/"))) "the empty folder goes too")
    (is (= 1 (length (directory (file "two" ".samefold/kept/sub/*.*")))) "the deleted file is kept")))

(test a-large-file-crosses-in-blocks
  (with-folders (a b)
    (let ((text (map-into (make-string 1300000) (let ((n 0)) (lambda () (code-char (+ 32 (mod (incf n 7) 90))))))))
      (put "one" "large.txt" text)
      (is (equal '(t t) (together a b)))
      (is (equal text (cdr (assoc "large.txt" (shown "two") :test #'equal)))))))

(test links-are-never-followed
  (with-folders (a b)
    (put "outside" "secret.txt" "secret")
    (let ((outside (string-right-trim "/" (namestring (file "outside" ""))))
          (link (namestring (file "two" "photos"))))
      (sb-posix:symlink outside link)
      (put "one" "photos/new.txt" "new")
      (is (equal '(t nil) (together a b)) "the file cannot be placed, and says so")
      (is (equal '("secret.txt") (mapcar #'file-namestring (directory (file "outside" "*.*")))))
      (is (not (assoc "photos/secret.txt" (shown "one") :test #'equal))))))

(test a-missing-folder-is-not-an-empty-one
  (with-folders (a b)
    (together a b)
    (rename-file (file "two" "") (file "unplugged" ""))
    (ensure-directories-exist (file "two" ""))
    (signals folder-missing (open-disk (file "two" "")))
    (is (= 2 (length (shown "one"))))))

(test a-mass-deletion-stops-and-asks
  (with-folders (a b)
    (dotimes (i 20) (put "one" (format nil "~D.txt" i) (format nil "file ~D" i)))
    (together a b)
    (dotimes (i 20) (delete-file (file "one" (format nil "~D.txt" i))))
    (is (typep (second (together a b)) 'many-deletions))
    (is (= 22 (length (shown "two"))))
    (is (equal '(t t) (together a b :allow-deletions t)))
    (is (= 2 (length (shown "two"))))))

(test only-one-program-uses-a-folder
  (with-folders (a b)
    (is (not (equalp (device-id a) (device-id b))))
    (let ((disk (open-disk (file "one" ""))))
      (signals samefold-error (open-disk (file "one" "")))
      (close-disk disk)
      (close-disk (open-disk (file "one" ""))))))

(test a-record-cut-short-is-still-readable
  (with-folders (a b)
    (together a b)
    (let* ((path (namestring (file "two" ".samefold/record"))) (bytes (samefold::read-file path)))
      (loop for cut from (length bytes) downto 100 by 37
            do (sb-posix:truncate path cut)
               (let ((disk (open-disk (file "two" ""))))
                 (unwind-protect (finishes (open-replica disk)) (close-disk disk))))
      (is (equal '(t t) (together a b)))
      (is (equal (shown "one") (shown "two"))))))

;;; ------------------------------------------------------------ faults reported in other programs

;;; Each of these is an open report about Syncthing. The number is its issue.

(defun rounds (a b &optional (count 2)) (loop repeat count do (together a b)))

(test a-name-that-turns-from-a-file-into-a-folder-and-back ; 10414
  (with-folders (a b)
    (put "one" "thing" "a file") (together a b)
    (delete-file (file "one" "thing")) (put "one" "thing/inside.txt" "in a folder")
    (is (equal '(t t) (together a b)) "in one meeting")
    (is (equal (shown "one") (shown "two")))
    (is (assoc "thing/inside.txt" (shown "two") :test #'equal))
    (uiop:delete-directory-tree (file "one" "thing/") :validate t) (put "one" "thing" "a file again")
    (is (equal '(t t) (together a b)))
    (is (equal "a file again" (cdr (assoc "thing" (shown "two") :test #'equal))))
    (delete-file (file "one" "thing"))
    (is (equal '(t t) (together a b)))
    (is (= 2 (length (shown "two"))) "and it does not come back")))

(test a-renamed-folder-is-not-sent-again ; 9230
  (with-folders (a b)
    (dotimes (i 12) (put "one" (format nil "old name/~D.txt" i) (format nil "content ~D" i)))
    (together a b)
    (rename-file (file "one" "old name/") (file "one" "new name/"))
    (let ((sent 0) (fetch (fdefinition 'samefold::fetch-contents)))
      (with-broken (samefold::fetch-contents (lambda (link hashes) (incf sent (length hashes)) (funcall fetch link hashes)))
        (is (equal '(t t) (together a b))))
      (is (zerop sent) "~D files were sent" sent))
    (is (equal (shown "one") (shown "two")))
    (is (not (probe-file (file "two" "old name/"))))))

(test names-with-pattern-characters ; 2606
  (with-folders (a b)
    (dolist (name '("[a-].txt" "*.org" "what?.txt" "{x,y}" "back`tick $HOME ;.txt" "-rf")) (put "one" name name))
    (rounds a b)
    (is (= 8 (length (shown "two"))))
    (put "one" "*.org" "changed") (delete-file (file "one" "\\[a-].txt"))
    (rounds a b)
    (is (equal (shown "one") (shown "two")))
    (is (= 7 (length (shown "two"))))))

(test deleted-files-stay-deleted ; 9982
  (with-folders (a b)
    (dotimes (i 15)
      (put "one" "again.txt" (format nil "~D" i)) (put "two" "deep/again.txt" (format nil "~D" i))
      (together a b)
      (delete-file (file "one" "again.txt")) (delete-file (file (if (evenp i) "one" "two") "deep/again.txt"))
      (rounds a b)
      (is (= 2 (length (shown "one")) (length (shown "two")))))))

(test a-file-that-cannot-be-replaced-is-left-alone ; 10989, 10950
  (with-folders (a b)
    (together a b)
    (put "one" "first.txt" "newer")
    (with-broken (samefold::move (lambda (&rest arguments)
                                   (declare (ignore arguments)) (samefold::refuse 'samefold-error "Not today.")))
      (is (typep (second (together a b)) 'samefold-error)))
    (is (equal "1" (cdr (assoc "first.txt" (shown "two") :test #'equal))) "the old version is still there")
    (rounds a b)
    (is (equal "newer" (cdr (assoc "first.txt" (shown "one") :test #'equal))) "and it was not taken for a deletion")
    (is (equal (shown "one") (shown "two")))))

(test devices-that-only-meet-through-another-agree ; 11011
  (loop for seed from 1 to 3000 do (samefold/simulator:simulate seed :devices 3 :steps (+ 10 (mod seed 60)) :chain t))
  (pass))

(test a-long-record-is-rewritten
  (with-folders (a b)
    (dotimes (i 700) (put "one" "first.txt" (format nil "~D" i))
      (let ((disk (open-disk (file "one" "")))) (samefold::scan (open-replica disk)) (close-disk disk)))
    (let ((path (file "one" ".samefold/record")))
      (flet ((size () (with-open-file (in path) (file-length in))))
        (is (equal '(t t) (together a b)))
        (loop repeat 700 do (put "one" "first.txt" (princ-to-string (random 1000000)))
          (let ((disk (open-disk (file "one" "")))) (samefold::scan (open-replica disk)) (close-disk disk)))
        (is (< (size) 250000) "~D bytes" (size))))
    (is (equal '(t t) (together a b)))
    (is (equal (shown "one") (shown "two")))))

;;; ------------------------------------------------------------ files to leave out

(defun out-p (rules name &optional folder)
  (and (samefold::left-out-by (samefold::parse-rules (sb-ext:string-to-octets (format nil "~{~A~%~}" rules) :external-format :utf-8))
                              name folder)
       t))

(test which-names-a-rule-matches
  (loop for (rules yes no) in '((("a.txt") ("a.txt" "x/a.txt" "a.txt/inside") ("ba.txt" "a.txt2" "A.txt"))
                                (("*.tmp") (".tmp" "a.tmp" "x/y/a.b.tmp") ("a.tmpx" "tmp"))
                                (("?.c") ("a.c" "é.c") (".c" "ab.c"))
                                (("a*b*c") ("abc" "aXbYc" "abbcc") ("ab" "acb" "abcd"))
                                (("/a.txt") ("a.txt") ("x/a.txt"))
                                (("x/*.o") ("x/a.o") ("a.o" "x/y/a.o" "z/x/a.o"))
                                (("x/**/z") ("x/z" "x/1/z" "x/1/2/z" "x/1/z/file") ("z" "y/z"))
                                (("**/z") ("z" "a/b/z") ("zz"))
                                (("build/") ("build/a" "x/build/a") ("build" "x/build"))
                                (("*.log" "!keep.log") ("a.log") ("keep.log" "x/keep.log"))
                                (("cache/" "!cache/good/") ("cache/a" "cache/b/c") ("cache/good/a"))
                                (("# note" "" "  " "\\#x" "\\!y") ("#x" "!y") ("# note" "note" "a"))
                                (("[a-z]" "a+b" "(c)") ("[a-z]" "a+b" "(c)") ("b"))
                                (("\\*") ("*") ("a"))
                                (("*") ("a" "a/b") ()))
        do (dolist (name yes) (is (out-p rules name) "~S should leave out ~S" rules name))
           (dolist (name no) (is (not (out-p rules name)) "~S should not leave out ~S" rules name)))
  (is (out-p '("build/") "build" t))
  (is (null (samefold::parse-rules nil)))
  (signals samefold-error (samefold::parse-rules (map 'samefold:octets #'identity '(255 254))))
  ;; A pattern made to be slow.
  (is (not (sb-ext:with-timeout 5 (out-p (list (format nil "~{~A~}b" (loop repeat 40 collect "a*"))) (make-string 5000 :initial-element #\a))))))

(test leaving-out-is-not-deleting
  (with-folders (a b)
    (put "one" "keep.txt" "k") (put "one" "notes.log" "log") (put "one" "pkg/deep/x.js" "js")
    (together a b)
    (put "one" ".samefoldignore" (format nil "*.log~%pkg/~%"))
    (is (equal '(t t) (together a b)))
    (is (assoc "notes.log" (shown "two") :test #'equal) "it stays on the other device")
    (is (assoc "pkg/deep/x.js" (shown "two") :test #'equal))
    ;; Now each device has its own.
    (put "one" "notes.log" "one's") (delete-file (file "two" "pkg/deep/x.js")) (put "two" "new.log" "two's")
    (rounds a b)
    (is (equal "log" (cdr (assoc "notes.log" (shown "two") :test #'equal))))
    (is (assoc "pkg/deep/x.js" (shown "one") :test #'equal))
    (is (not (assoc "new.log" (shown "one") :test #'equal)))
    ;; Take the rules away, and everything is shared again. The edits were separate.
    (put "two" "notes.log" "two's too")
    (put "one" ".samefoldignore" (format nil "# nothing~%"))
    (rounds a b 3)
    (is (equal (shown "one") (shown "two")))
    (is (assoc "new.log" (shown "one") :test #'equal))
    (is (null (set-difference '("one's" "two's too") (mapcar #'cdr (shown "one")) :test #'equal)))))

(test a-new-device-gets-only-what-is-shared
  (with-folders (a b)
    (put "one" ".samefoldignore" "secret/") (put "one" "secret/key" "private")
    (rounds a b)
    (is (not (assoc "secret/key" (shown "two") :test #'equal)))
    (is (assoc ".samefoldignore" (shown "two") :test #'equal))
    (put "two" "secret/own" "b's") (rounds a b)
    (is (not (assoc "secret/own" (shown "one") :test #'equal)))))

(test an-unreadable-list-stops-the-folder
  (with-folders (a b)
    (together a b)
    (with-open-file (out (file "one" ".samefoldignore") :direction :output :element-type '(unsigned-byte 8)) (write-sequence '(255 254 0) out))
    (put "one" "later.txt" "x")
    (is (typep (first (together a b)) 'samefold-error))
    (is (not (assoc "later.txt" (shown "two") :test #'equal)))))

(test simulated-people-change-what-is-left-out
  (let ((stops 0))
    (loop for seed from 1 to 4000
          do (incf stops (nth-value 2 (samefold/simulator:simulate seed :devices (+ 2 (mod seed 3)) :steps (+ 6 (mod seed 60))
                                                                        :chain (evenp (floor seed 3)) :rules t))))
    (is (< 1000 stops))))

(test checksums-are-sha-256
  (dolist (size '(0 1 55 56 63 64 65 1000 100003))
    (let ((content (coerce (loop for i below size collect (mod (* i 31) 256)) 'octets)))
      (is (equal (ironclad:byte-array-to-hex-string (ironclad:digest-sequence :sha256 content)) (samefold::hash-content content)))))
  (is (equal "e3b0c44298fc1c149afbf4c8996fb92427ae41e4649b934ca495991b7852b855" (samefold::hash-content (text "")))))
