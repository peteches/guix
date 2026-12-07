;;; loki.scm — Channels for loki VM
;;;
;;; Minimal channels (base + sops-guix)

(define-module (peteches channels loki)
  #:use-module (guix channels)
  #:export (%loki-channels))

(define %loki-channels %minimal-channels)
