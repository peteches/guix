;;; plane.scm — Channels for plane VM
;;;
;;; Minimal channels (base + sops-guix)

(define-module (peteches channels plane)
  #:use-module (guix channels)
  #:export (%plane-channels))

(define %plane-channels %minimal-channels)
