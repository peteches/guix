;;; critical-grind.scm — Critical Grind channel
;;;
;;; Needed for: critical-grind services campaign

(define-module (peteches channels critical-grind)
  #:use-module (guix channels)
  #:export (%critical-grind-channels))

(define %critical-grind-channels
  (list
   (channel
    (name 'critical-grind)
    (url "git@github.com:peteches/critical-grind-battlefronts.git")
    (branch "main")
    (commit "88d3d4c85801c7cc0ec2694b5a9d858e9e128c18"))))
