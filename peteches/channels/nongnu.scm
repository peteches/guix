;;; nongnu.scm — Nongnu channel (nonfree packages, kernel)
;;;
;;; Needed for: nongnu packages linux (nonfree kernel for Intel Arc B70)

(define-module (peteches channels nongnu)
  #:use-module (guix channels)
  #:export (%nongnu-channels))

(define %nongnu-channels
  (list
   (channel
    (name 'nongnu)
    (url "https://gitlab.com/nonguix/nonguix.git")
    (branch "master")
    (commit "c34986e6b23c50844cf7153596322a1e89714640")
    (introduction
     (make-channel-introduction
      "897c1a470da759236cc11798f4e0a5f7d4d59fbc"
      (openpgp-fingerprint
       "2A39 3FFF 68F4 EF7A 3D29  12AF 6F51 20A0 22FB B2D5"))))))
