;;; concourse-web01.scm — Channels for concourse-web01 VM
;;;
;;; Minimal channels (base + sops-guix)

(define-module (peteches channels concourse-web01)
  #:use-module (guix channels)
  #:export (%concourse-web01-channels))

(define %concourse-web01-channels %minimal-channels)
