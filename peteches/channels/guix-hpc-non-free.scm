;;; guix-hpc-non-free.scm — Guix HPC Non-free channel
;;;
;;; Needed for: dagon VM

(define-module (peteches channels guix-hpc-non-free)
  #:use-module (guix channels)
  #:export (%guix-hpc-non-free-channels))

(define %guix-hpc-non-free-channels
  (list
   (channel
    (name 'guix-hpc-non-free)
    (url "https://gitlab.inria.fr/guix-hpc/guix-hpc.git")
    (branch "master")
    (commit "e23f019cbd3322e12dcb3f2f3691b02028ac297d"))))
