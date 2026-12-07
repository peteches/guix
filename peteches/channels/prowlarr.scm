;;; prowlarr.scm — Channels for prowlarr VM
;;;
;;; Minimal channels (base + sops-guix)

(define-module (peteches channels prowlarr)
  #:use-module (guix channels)
  #:export (%prowlarr-channels))

(define %prowlarr-channels %minimal-channels)
