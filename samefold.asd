;;;; SPDX-License-Identifier: AGPL-3.0-or-later
;;;; SPDX-FileCopyrightText: 2026 Glenn Thompson

(asdf:defsystem "samefold"
  :description "Keep folders the same across your own devices, with no central server."
  :author "Glenn Thompson <glenn@paren.works>"
  :license "AGPL-3.0-or-later"
  :version "0.0.1"
  :depends-on ((:require "sb-posix") "cl+ssl" "usocket" "ironclad")
  :serial t
  :components ((:file "device") (:file "link") (:file "pairing")
               (:file "rules") (:file "replica")
               (:file "encoding") (:file "disk") (:file "exchange"))
  :in-order-to ((asdf:test-op (asdf:test-op "samefold/tests"))))

(asdf:defsystem "samefold/tests"
  :depends-on ("samefold" "bordeaux-threads" "fiveam")
  :serial t
  :components ((:file "simulator") (:file "tests"))
  :perform (asdf:test-op (op system)
             (unless (uiop:symbol-call :fiveam :run! :samefold)
               (error "Samefold tests failed."))))

(asdf:defsystem "samefold/trial"
  :description "Two shared folders on one computer, to try by hand."
  :depends-on ("samefold/program")
  :components ((:file "trial/trial")))

(asdf:defsystem "samefold/program"
  :description "One shared folder between two computers, from the command line."
  :depends-on ("samefold")
  :components ((:file "program")))
