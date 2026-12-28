;;;; The public page. It loads none of the Samefold program and stores nothing.
;;;; SPDX-License-Identifier: AGPL-3.0-or-later
;;;; SPDX-FileCopyrightText: 2026 Glenn Thompson
(require :asdf)
(let ((root (truename (or (uiop:getenv "FLUXION_ROOT") "../../Fluxion/"))))
  (push root asdf:*central-registry*)
  (assert (equal root (truename (asdf:system-source-directory "fluxion")))))
(if (find-package :quicklisp)
    (uiop:symbol-call :quicklisp :quickload "fluxion/hunchentoot" :silent t)
    (asdf:load-system "fluxion/hunchentoot"))

(defpackage #:samefold.site (:use #:cl) (:local-nicknames (#:fx #:fluxion)))
(in-package #:samefold.site)

(defparameter *page*
  (fx:render-page
   :title "Samefold | Same folder. Every device."
   :head-html "<link rel='icon' href='/icon.png'><link rel='stylesheet' href='/site.css'>
<meta name='theme-color' content='#141017'>
<meta name='description' content='Samefold keeps folders the same on your own computers, with no account and no central server. In development.'>
<meta property='og:title' content='Samefold'>
<meta property='og:description' content='Same folder. Every device. In development.'>
<meta property='og:image' content='https://samefold.paren.works/social.png'>"
   :body-html (uiop:read-file-string "index.html") :script-path "/demo.js"))

(defparameter *assets*
  '(("/mark.svg" "image/svg+xml" "../brand/mark.svg")
    ("/samefold.svg" "image/svg+xml" "../brand/samefold-dark.svg")
    ("/icon.png" "image/png" "../brand/icon.png")
    ("/social.png" "image/png" "../brand/social.png")
    ("/app-home.webp" "image/webp" "pictures/app-home.webp")
    ("/app-versions.webp" "image/webp" "pictures/app-versions.webp")
    ("/phone-home.webp" "image/webp" "pictures/phone-home.webp")
    ("/site.css" "text/css" "site.css")
    ("/demo.js" "application/javascript" "demo.js")
    ("/manrope.woff2" "font/woff2" "fonts/manrope.woff2")))

(defun routes (handler)
  (declare (ignore handler))
  (lambda (env)
    (let* ((path (getf env :path-info))
           (get (member (getf env :request-method) '(:get :head)))
           (asset (assoc path *assets* :test #'equal)))
      (cond ((and get (equal path "/"))
             (list 200 '(:content-type "text/html; charset=utf-8" :cache-control "no-store"
                         :content-security-policy "default-src 'self'; connect-src 'none'; object-src 'none'; frame-ancestors 'none'; base-uri 'none'; form-action 'none'"
                         :referrer-policy "no-referrer") (list *page*)))
            ((and get asset)
             (list 200 (list :content-type (second asset)) (truename (third asset))))
            (t '(404 (:content-type "text/plain") ("Not found")))))))

(defvar *stopping* nil)
(defun main ()
  (let* ((*default-pathname-defaults* (uiop:getcwd))
         (app (fx:make-fluxion-app :server :hunchentoot
                                  :port (parse-integer (or (uiop:getenv "PORT") "5318"))
                                  :max-thread-count 64 :max-accept-count 96 :listen-backlog 96
                                  :request-log nil)))
    (fx:add-middleware app #'routes)
    (dolist (signal (list sb-unix:sigint sb-unix:sigterm))
      (sb-sys:enable-interrupt signal (lambda (&rest args) (declare (ignore args)) (setf *stopping* t))))
    (unwind-protect
         (progn (fx:start app nil :address "127.0.0.1" :debug nil)
                (loop until *stopping* do (sleep .25)))
      (fx:stop app))))

(let ((output (uiop:getenv "SAMEFOLD_SITE_BUILD")))
  (if output
      (sb-ext:save-lisp-and-die output :executable t :save-runtime-options t
                                :toplevel (lambda () (sb-ext:disable-debugger) (main) (sb-ext:exit)))
      (main)))
