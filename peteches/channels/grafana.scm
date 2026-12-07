;;; grafana.scm — Channels for grafana VM
;;;
;;; Minimal channels (base + sops-guix)

(define-module (peteches channels grafana)
  #:use-module (guix channels)
  #:export (%grafana-channels))

(define %grafana-channels %minimal-channels)
