;;; rustdesk.scm — Channels for rustdesk VM
;;;
;;; Minimal channels (base + sops-guix)

(define-module (peteches channels rustdesk)
  #:use-module (guix channels)
  #:export (%rustdesk-channels))

(define %rustdesk-channels %minimal-channels)
