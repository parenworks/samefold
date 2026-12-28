;;;; Make ASDF find Samefold, and the version of Fluxion that it is tested with.
;;;; To use another one, set FLUXION_ROOT to its directory.
(require :asdf)
(load (merge-pathnames "quicklisp/setup.lisp" (user-homedir-pathname)))
(let ((fluxion (truename (uiop:ensure-directory-pathname (or (uiop:getenvp "FLUXION_ROOT") "lib/fluxion/")))))
  (push (uiop:getcwd) asdf:*central-registry*)
  (push fluxion asdf:*central-registry*)
  ;; Quicklisp may know another copy.
  (unless (equal fluxion (truename (asdf:system-source-directory "fluxion")))
    (error "Fluxion was not loaded from ~A" fluxion)))
