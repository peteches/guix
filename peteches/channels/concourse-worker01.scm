;;; concourse-worker01.scm — Channels for concourse-worker01 VM
;;;
;;; Minimal channels (base + sops-guix)

(define-module (peteches channels concourse-worker01)
  #:use-module (guix channels)
  #:export (%concourse-worker01-channels))

(define %concourse-worker01-channels %minimal-channels)
