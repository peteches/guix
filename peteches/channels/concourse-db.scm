;;; concourse-db.scm — Channels for concourse-db VM
;;;
;;; Minimal channels (base + sops-guix)

(define-module (peteches channels concourse-db)
  #:use-module (guix channels)
  #:export (%concourse-db-channels))

(define %concourse-db-channels %minimal-channels)
