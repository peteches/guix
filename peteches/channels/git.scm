;;; git.scm — Channels for git VM
;;;
;;; Minimal channels (base + sops-guix)

(define-module (peteches channels git)
  #:use-module (guix channels)
  #:export (%git-channels))

(define %git-channels %minimal-channels)
