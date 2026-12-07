;;; guix-science.scm — Guix Science channel
;;;
;;; Needed for: guix-science packages rstudio-node

(define-module (peteches channels guix-science)
  #:use-module (guix channels)
  #:export (%guix-science-channels))

(define %guix-science-channels
  (list
   (channel
    (name 'guix-science)
    (url "https://codeberg.org/guix-science/guix-science.git")
    (branch "master")
    (commit "147f797f9d257216a008772ea87cce8777aed350")
    (introduction
     (make-channel-introduction
      "b1fe5aaff3ab48e798a4cce02f0212bc91f423dc"
      (openpgp-fingerprint
       "CA4F 8CF4 37D7 478F DA05  5FD4 4213 7701 1A37 8446"))))))
