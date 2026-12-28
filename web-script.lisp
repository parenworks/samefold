;;;; web-script.lisp - the few things a page can only do in the browser itself
;;;; SPDX-License-Identifier: AGPL-3.0-or-later
;;;; SPDX-FileCopyrightText: 2026 Glenn Thompson

;;; Fluxion's own script keeps the page up to date and sends what a person does. This
;;; adds notices, the count in the title, Escape, and staying where the reader was in a
;;; list. It is Lisp too, turned into JavaScript by Parenscript.

(defpackage #:samefold/web-script
  (:use #:cl)
  (:import-from #:parenscript #:@ #:chain #:new #:create #:try #:array)
  (:export #:page-script))
(in-package #:samefold/web-script)

(defun page-script ()
  (ps:ps
    (defun find-one (selector) (chain document (query-selector selector)))
    (defun recall (store name) (try (chain store (get-item name)) (:catch (e) nil)))
    (defun keep (store name value) (try (chain store (set-item name value)) (:catch (e) nil)))

    ;; What is waiting for a person, as the server wrote it into the page.
    (defvar *told* nil)
    (defvar *gathering* nil)
    (defun needs ()
      (let ((element (find-one "#needs")))
        (if element (chain -j-s-o-n (parse (@ element dataset needs))) (array))))
    (defun can-tell () (and (@ window -notification) (@ window is-secure-context)))
    (defun telling ()
      (and (can-tell) (string= (@ window -notification permission) "granted")
           (string= (recall local-storage "samefold-tell") "yes")))
    (defun tell-about (need)
      (let ((notice (new (-notification (@ need title)
                                        (create :body (@ need text) :icon "/icon.svg" :tag (@ need key))))))
        (setf (@ notice onclick)
              (lambda ()
                (chain window (focus))
                (setf (@ window location href) (@ need href))
                (chain notice (close))))))
    (defun tell-new ()
      (let* ((now (needs)) (before (or *told* (array)))
             (fresh (chain now (filter (lambda (need) (not (chain before (includes (@ need key)))))))))
        (setf *told* (chain now (map (lambda (need) (@ need key)))))
        (when (and (telling) (not (chain document (has-focus))))
          (let ((files (chain fresh (filter (lambda (need) (string= (@ need kind) "versions"))))))
            (chain fresh (filter (lambda (need) (not (string= (@ need kind) "versions")))) (for-each tell-about))
            (cond ((= (@ files length) 1) (tell-about (aref files 0)))
                  ((> (@ files length) 1)
                   (tell-about (create :key "versions" :href "/needs"
                                       :title (+ (@ files length) " files were changed on two devices")
                                       :text "Every version is safe. Open Samefold to choose."))))))))

    ;; Fluxion has changed the page.
    (defun page-changed ()
      (let ((element (find-one "#needs")) (toggle (find-one "#tell-here")) (banner (find-one "#fluxion-connection-banner")))
        (when element
          (let ((title (+ (if (string= (@ element dataset count) "0") "" (+ "(" (@ element dataset count) ") ")) "Samefold")))
            (unless (string= (@ document title) title) (setf (@ document title) title)))
          ;; What was waiting when the page opened is on the page already.
          (if *told*
              (progn (clear-timeout *gathering*) (setf *gathering* (set-timeout tell-new 3000)))
              (setf *told* (chain (needs) (map (lambda (need) (@ need key)))))))
        (when toggle
          (let ((on (if (telling) "true" "false")))
            (unless (string= (chain toggle (get-attribute "aria-checked")) on) (chain toggle (set-attribute "aria-checked" on)))
            (when (@ toggle disabled) (setf (@ toggle disabled) (not (can-tell))))))
        ;; The program was started again, or this browser was logged out.
        (when (and banner (string= (@ banner dataset state) "expired")) (chain location (reload)))))

    (defun switch-telling ()
      (if (telling)
          (progn (keep local-storage "samefold-tell" "no") (page-changed))
          (chain -notification (request-permission)
                 (then (lambda (answer)
                         (when (string= answer "granted") (keep local-storage "samefold-tell" "yes"))
                         (page-changed))))))

    ;; Each page is loaded anew, so remember how far its lists were scrolled.
    (defun each-list (act)
      (chain document (query-selector-all "[data-scroll]")
             (for-each (lambda (element) (funcall act element (+ "scroll " (@ element dataset scroll)))))))

    (defun begin ()
      (each-list (lambda (element name) (setf (@ element scroll-top) (or (recall session-storage name) 0))))
      (chain window (add-event-listener "pagehide"
                                        (lambda () (each-list (lambda (element name) (keep session-storage name (@ element scroll-top)))))))
      (chain document (add-event-listener "click"
                                          (lambda (event) (when (chain event target (closest "#tell-here")) (switch-telling)))))
      (chain document (add-event-listener "keydown"
                                          (lambda (event)
                                            (when (string= (@ event key) "Escape")
                                              (let ((way (or (find-one "#close") (find-one "#home")))) (when way (chain way (click))))))))
      (page-changed)
      (chain (new (-mutation-observer page-changed))
             (observe (@ document body) (create :subtree t :child-list t :attributes t))))
    (begin)))
