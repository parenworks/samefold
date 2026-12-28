;;;; SPDX-License-Identifier: AGPL-3.0-or-later
;;;; SPDX-FileCopyrightText: 2026 Glenn Thompson

(asdf:defsystem "samefold"
  :description "Keep folders the same across your own devices, with no central server."
  :author "Glenn Thompson <glenn@paren.works>"
  :license "AGPL-3.0-or-later"
  :version "0.0.1"
  :depends-on ((:require "sb-posix") "cl+ssl" "usocket" "ironclad")
  :serial t
  :components ((:file "device") (:file "link") (:file "pairing"))
  :in-order-to ((asdf:test-op (asdf:test-op "samefold/tests"))))

(asdf:defsystem "samefold/tests"
  :depends-on ("samefold" "bordeaux-threads" "fiveam")
  :components ((:file "tests"))
  :perform (asdf:test-op (op system)
             (unless (uiop:symbol-call :fiveam :run! :samefold)
               (error "Samefold tests failed."))))
