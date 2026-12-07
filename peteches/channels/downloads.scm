;;; downloads.scm — Channels for downloads VM
;;;
;;; Minimal channels (base + sops-guix)

(define-module (peteches channels downloads)
  #:use-module (guix channels)
  #:export (%downloads-channels))

(define %downloads-channels %minimal-channels)
