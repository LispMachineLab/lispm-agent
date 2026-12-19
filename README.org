#+title: LispM
#+startup: content

#+HTML: <p align="center"><img src="agent/assets/logo/lispm-lambda-rainbow.png" alt="LispM logo" width="200" /></p>
#+HTML: <p align="center"><a href="https://github.com/LispMachineLab/lispm/actions/workflows/test.yml"><img src="https://github.com/LispMachineLab/lispm/actions/workflows/test.yml/badge.svg" alt="test" /></a></p>

*LispM is an AI agent harness and classic-style desktop built on GNU Emacs and the ideas of the Lisp Machine, fifty years in the making.*

AI agents run inside Emacs rather than beside it. You chat with an agent as in Claude Code; underneath, the conversation is an Org document that is also the model's context, tools are Elisp functions, approvals are TODO states, memory is Org files under git, and agents wake on hooks and delegate to each other. LispM Desktop lays Emacs out as a classic-style desktop workspace for coding agents, ready from the first start.

The name comes from the Lisp Machine, where the editor and the system were one. See [[file:agent/DESIGN.org][agent/DESIGN.org]] for the agent design.

#+HTML: <p align="center"><img src="agent/assets/demo/lispm-demo.gif" alt="An agent fixes a failing test in Emacs, its conversation is shown as an org document, and it opens a diff window by evaluating Emacs Lisp" /></p>

* Repository Layout

This repository is the unified LispM OS core. Every layer stays modular and testable in plain =emacs -Q= without pulling in the desktop shell.

| Layer | Path | What it holds | Docs |
|-------+------+---------------+------|
| *SDK* | =sdk/= | =lispm-sdk=: UI controls, forms, layout, inline annotations, =lispm-kit= (commands & i18n), =lispm-prebuilt=, and shared =lispm-llm-provider= | [[file:sdk/README.org][sdk/README.org]] |
| *Runtime* | =runtime/= | Optional native runtimes and security: =kernel= (SBCL background worker), =auth= (ECL + libsodium encrypted secrets), =gl= (OpenGL canvas), =security= | [[file:runtime/kernel/README.md][kernel]], [[file:runtime/auth/README.org][auth]], [[file:runtime/gl/README.md][gl]], [[file:runtime/security/README.org][security]] |
| *Agent* | =agent/= | =lispm-agent=: Emacs-native coding agents, Org transcripts, tools, MCP, skills, and roster | [[file:agent/README.org][agent/README.org]] |
| *Desktop* | =desktop/= | =lispm-desktop=: classic-style desktop shell, window manager, Control Panels, and App Store | [[file:desktop/README.org][desktop/README.org]] |
| *Builtin* | =builtin/= | Built-in system apps: =finder= (spatial file manager) and =stickies= (notes) | [[file:builtin/stickies/README.org][stickies]] |

* External Ecosystem

Standalone applications live in their own repositories, depend on =lispm-sdk=, and install through LispM Desktop's App Store ([[https://github.com/LispMachineLab/lispm-store][lispm-store]]):

| Repository | Description |
|------------+-------------|
| [[https://github.com/LispMachineLab/lispm-store][lispm-store]] | The catalog LispM Desktop's App Store installs from |
| [[https://github.com/LispMachineLab/lispm-browser][lispm-browser]] | WebKit browser in Emacs with keyboard hints and Chrome extensions |
| [[https://github.com/LispMachineLab/lispm-writingwell][lispm-writingwell]] | Real-time AI writing studio for Org, Markdown, and LaTeX |
| [[https://github.com/LispMachineLab/lispm-mail][lispm-mail]] | Mail client built on LispM SDK |
| [[https://github.com/LispMachineLab/lispm-comfyui][lispm-comfyui]] | ComfyUI client inside Emacs |
| [[https://github.com/LispMachineLab/lispm-remote][lispm-remote]] | Remote desktop and session integration |

* Installation

** LispM.app on macOS (Apple Silicon)

On macOS 11 or later (Apple silicon):

#+begin_src sh
curl -fsSL https://lispm.ai/install.sh | sh
#+end_src

For the experimental Emacs 32 build (required for OpenGL canvases in =runtime/gl=):

#+begin_src sh
curl -fsSL https://lispm.ai/install.sh | LISPM_EMACS=32 sh
#+end_src

** On GNU/Linux

On Debian 12/13 or Ubuntu 22.04/24.04 (x86_64 or ARM):

#+begin_src sh
curl -fsSL https://lispm.ai/install.sh | sh
#+end_src

** In Your Own Emacs (30.1+)

Clone this repository and add the layers you want to =load-path=:

#+begin_src sh
git clone https://github.com/LispMachineLab/lispm ~/.lispm/lispm
#+end_src

To use the SDK and Agent in an existing Emacs setup (without LispM Desktop):

#+begin_src emacs-lisp
(dolist (dir '("~/.lispm/lispm/sdk"
               "~/.lispm/lispm/runtime/auth"
               "~/.lispm/lispm/agent/lisp"))
  (add-to-list 'load-path (expand-file-name dir)))

(require 'lispm-sdk)
(require 'lispm)
(lispm-mode-line-mode 1)
#+end_src

To launch the full LispM Desktop distribution:

#+begin_src sh
emacs --init-directory ~/.lispm/lispm/desktop
#+end_src

With =OPENAI_API_KEY= or =ANTHROPIC_API_KEY= in the environment, models work out of the box. Otherwise configure a backend in Control Panels or via =M-x lispm-llm-provider-configure=.

* Getting Started

- =M-x lispm= starts an agent in the current project and opens its Org chat (=C-u= picks a role).
- =M-x lispm-dashboard= shows every agent's state, pending approvals, and token usage.
- =M-x lispm-finder= opens the spatial file manager; =M-x lispm-stickies= opens notes.
- =M-x lispm-llm-provider-configure= sets the shared default model backend used by agents and SDK apps.

* Development & Testing

Every layer compiles with =byte-compile-error-on-warn t= and runs ERT tests in clean =emacs -Q=:

#+begin_src sh
make compile-sdk test-sdk         # isolated SDK (no runtime, agent, or desktop)
make compile-builtin test-builtin # builtin finder and stickies
make compile-runtime              # runtime/auth and runtime/security
make -C agent check-layers compile test LISPM_UI=../sdk LISPM_AUTH=../runtime/auth
make check                        # run core compile and test suites
#+end_src

* License

AGPL-3.0-or-later. See [[file:LICENSE][LICENSE]].
