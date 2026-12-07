;;; common.scm — Channels for common VM utilities
;;;
;;; Minimal channels (base + sops-guix)

(define-module (peteches channels common)
  #:use-module (guix channels)
  #:export (%common-channels))

(define %common-channels %minimal-channels)
