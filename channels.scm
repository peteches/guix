;;; channels.scm — all channel pins, single source of truth.
;;;
;;; This is a Guile module loaded via `guix repl -L .' or `guix repl -L .
;;; -- eval '...'.  It does NOT support `guix pull -C' because that mode
;;; strips `use-modules'.  For standard `guix pull' symlink this file to
;;; `~/.config/guix/channels.scm'.

(define-module (peteches channels)
  #:use-module (guix channels)
  #:export (%base-channels
            %dagon-channels))

;;; Base channel set — all channels verified by channel introduction.
(define %base-channels
  (list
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
   (channel
    (name 'guix-science)
    (url "https://codeberg.org/guix-science/guix-science.git")
    (branch "master")
    (commit "147f797f9d257216a008772ea87cce8777aed350")
    (introduction
     (make-channel-introduction
      "b1fe5aaff3ab48e798a4cce02f0212bc91f423dc"
      (openpgp-fingerprint
       "CA4F 8CF4 37D7 478F DA05  5FD4 4213 7701 1A37 8446"))))
   (channel
    (name 'guix-science-nonfree)
    (url "https://codeberg.org/guix-science/guix-science-nonfree.git")
    (branch "master")
    (commit "087531b56e718fb9a9b169fc9be5155f44d5d755")
    (introduction
     (make-channel-introduction
      "58661b110325fd5d9b40e6f0177cc486a615817e"
      (openpgp-fingerprint
       "CA4F 8CF4 37D7 478F DA05  5FD4 4213 7701 1A37 8446"))))
   (channel
    (name 'nonguix)
    (url "https://gitlab.com/nonguix/nonguix.git")
    (branch "master")
    (commit "c34986e6b23c50844cf7153596322a1e89714640")
    (introduction
     (make-channel-introduction
      "897c1a470da759236cc11798f4e0a5f7d4d59fbc"
      (openpgp-fingerprint
       "2A39 3FFF 68F4 EF7A 3D29  12AF 6F51 20A0 22FB B2D5"))))
   (channel
    (name 'guix)
    (url "https://git.guix.gnu.org/guix.git")
    (branch "master")
    (commit "75f5915409a6343ce3d0803d2d469fe3b7aad2ff"))
   (channel
    (name 'critical-grind)
    (url "git@github.com:peteches/critical-grind-battlefronts.git")
    (branch "main")
    (commit "88d3d4c85801c7cc0ec2694b5a9d858e9e128c18"))))

;; Full channel set — inherits %base-channels and adds guix-hpc-non-free.
;; guix-hpc-non-free lacks a channel introduction, so its commits are not
;; signature-verified (unlike every channel above).
(define %dagon-channels
  (append
   %base-channels
   (list
    (channel
     (name 'guix-hpc-non-free)
     (url "https://gitlab.inria.fr/guix-hpc/guix-hpc.git")
     (branch "master")
     (commit "e23f019cbd3322e12dcb3f2f3691b02028ac297d")))))
