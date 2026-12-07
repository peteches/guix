;;; guix-science-nonfree.scm — Guix Science Nonfree channel
;;;
;;; Needed for: guix-science-nonfree packages cuda, cuda-modules

(define-module (peteches channels guix-science-nonfree)
  #:use-module (guix channels)
  #:export (%guix-science-nonfree-channels))

(define %guix-science-nonfree-channels
  (list
   (channel
    (name 'guix-science-nonfree)
    (url "https://codeberg.org/guix-science/guix-science-nonfree.git")
    (branch "master")
    (commit "087531b56e718fb9a9b169fc9be5155f44d5d755")
    (introduction
     (make-channel-introduction
      "58661b110325fd5d9b40e798f4e0a5f7d4d59fbc"
      (openpgp-fingerprint
       "CA4F 8CF4 37D7 478F DA05  5FD4 4213 7701 1A37 8446"))))))
