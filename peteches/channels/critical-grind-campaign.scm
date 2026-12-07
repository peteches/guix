;;; critical-grind-campaign.scm — Channels for critical-grind-campaign VM
;;;
;;; Needed: critical-grind channel

(define-module (peteches channels critical-grind-campaign)
  #:use-module (guix channels)
  #:export (%critical-grind-campaign-channels))

(define %critical-grind-campaign-channels
  (list
   ;; Base channels
   (channel
    (name 'guix)
    (url "https://git.guix.gnu.org/guix.git")
    (branch "master")
    (commit "75f5915409a6343ce3d0803d2d469fe3b7aad2ff"))
   (channel
    (name 'sops-guix)
    (url "https://github.com/fishinthecalculator/sops-guix.git")
    (branch "main")
    (commit "c3045852cec9e1d4ffa125661789ed22a673cffb")
    (introduction
     (make-channel-introduction
      "0bbaf1fdd25266c7df790f65640aaa01e6d2dbc9"
      (openpgp-fingerprint
       "8D10 60B9 6BB8 292E 829B  7249 AED4 1CC1 93B7 01E2"))))
   ;; Critical-grind channel (needed for critical-grind services)
   (channel
    (name 'critical-grind)
    (url "git@github.com:peteches/critical-grind-battlefronts.git")
    (branch "main")
    (commit "88d3d4c85801c7cc0ec2694b5a9d858e9e128c18"))))
