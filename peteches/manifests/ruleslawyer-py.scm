;; Manifest for the RulesLawyerPy LangChain closure (plan §9).
;; Build with:
;;   guix build -L . -m peteches/manifests/ruleslawyer-py.scm
;; from the guix worktree root.  The packages live in (peteches packages
;; langchain), outside the (gnu packages) namespace, so specifications->manifest
;; cannot see them -- name them directly.
(use-modules (guix profiles)
             (peteches packages langchain))

(packages->manifest
 (list python-langgraph
       python-langchain-core
       python-langchain-openai
       python-langgraph-checkpoint-sqlite
       python-openai-2.54
       python-sqlite-vec))