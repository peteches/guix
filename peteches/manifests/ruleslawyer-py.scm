;; Manifest for the RulesLawyerPy LangChain closure (plan §9).
;; Build with:
;;   guix build -L . -m peteches/manifests/ruleslawyer-py.scm
;; from the guix worktree root.  The packages live in (peteches packages
;; langchain), outside the (gnu packages) namespace, so specifications->manifest
;; cannot see them -- name them directly.
;;
;; python-wrapper and python-websockets are named here explicitly per plan §9:
;; the bot's service launcher needs a python interpreter (python-wrapper
;; supplies bin/python; it carries no site-packages of its own), and
;; src/ruleslawyer/transport/discord.py imports websockets directly even though
;; it only reaches the closure transitively through langgraph-sdk today.  The
;; ruleslawyer-py package propagates both as well; this manifest is the
;; operator-facing way to install the same closure without the bot itself.
(use-modules (guix profiles)
             (gnu packages python)
             (gnu packages python-web)
             (peteches packages langchain))

(packages->manifest
 (list python-wrapper
       python-websockets
       python-langgraph
       python-langchain-core
       python-langchain-openai
       python-langgraph-checkpoint-sqlite
       python-openai-2.54
       python-sqlite-vec))