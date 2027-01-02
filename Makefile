EMACS ?= emacs
# LispM UI (including Kit and Finder), which draws LispM's forms and
# translates its words, and LispM Auth, which keeps its secrets encrypted,
# libraries only git holds: checkouts beside this one by default.
LISPM_UI ?= ../lispm-ui
# Optional kernel checkout for the real worker integration tests and bundled lispm-auth.
LISPM_KERNEL ?= ../lispm-kernel
LISPM_AUTH ?= ../lispm-auth
LISPM_ACP ?= ../lispm-acp
LISPM_DESKTOP ?= ../lispm-desktop
VISUAL_OUTPUT ?= .cache/visual
# The sources, in lisp/, in strict dependency layer order (Layers 0 -> 4).
ELS = $(addprefix lisp/, \
      lispm-i18n.el lispm-agents-context.el \
      lispm-util.el lispm-secrets.el lispm-core.el lispm-policy.el lispm-documents.el lispm-workspace.el lispm-workspace-merge.el lispm-job.el lispm-sandbox.el lispm-services.el \
      lispm-roles.el lispm-media.el lispm-transcript.el lispm-transcript-page.el lispm-transcript-resume.el lispm-anthropic.el lispm-openai.el lispm-openai-responses.el lispm-control-protocol.el lispm-api.el \
      lispm-deftool-macros.el lispm-agents-core.el lispm-agents-sessions.el lispm-agents-terminals.el \
      lispm-agents.el lispm-agents-actions.el lispm-agents-mcp.el lispm-agents-ide.el \
      lispm-agents-claude.el lispm-agents-codex.el \
      lispm-tool-buffers.el lispm-tool-core.el lispm-tool-permissions.el lispm-tool-search.el lispm-tool-builtins.el \
      lispm-shell-classify.el lispm-tools.el lispm-elisp-worker.el lispm-elisp.el \
      lispm-memory-git.el lispm-memory-store.el lispm-tasks.el lispm-memory.el lispm-blackboard.el \
      lispm-inbox.el lispm-journal-policy.el lispm-journal.el lispm-merkle-kernel.el lispm-merkle.el lispm-merkle-continuation.el lispm-algebraic-plan.el lispm-merkle-dag.el lispm-session-prompt.el lispm-session-display.el lispm-session.el lispm-session-fork.el lispm-context-edit.el lispm-transcript-reader.el lispm-turns-request.el lispm-turns.el lispm-conditions.el \
      lispm-monitor.el \
      lispm-approval.el lispm-runtime.el lispm-control-plane.el lispm-agents-kernel-sessions.el lispm-lisp-check.el lispm-lisp.el lispm-lisp-macros.el \
      lispm-collab-routes.el lispm-collab.el lispm-merge-queue.el lispm-mcp.el \
      lispm-title.el lispm-episodes.el lispm-emacs.el \
      lispm-develop-core.el lispm-develop.el lispm-skills-core.el lispm-skills.el \
      lispm-agents-bridge.el \
      lispm-mcp-server.el lispm-ground.el lispm-presentations.el lispm-inspect.el \
      lispm-agents-roster.el lispm-settings.el \
      lispm-oauth.el lispm-oauth-flows.el lispm-oauth-providers.el lispm-backend-form.el lispm-config-forms.el lispm-runtime-tools.el lispm-session-tools.el lispm-process-tools.el \
      lispm-stage.el lispm-edits.el lispm-spotlight.el lispm-stage-runner.el \
      lispm-shell-stage.el lispm-eval-stage.el \
      lispm-chat-items.el lispm-chat-history.el lispm-chat-approval.el lispm-chat-view.el lispm-chat-commands.el lispm-chat-jump.el lispm-chat.el \
      lispm-agents-work.el lispm-office-scope.el lispm-office-actions.el lispm-office-inspect.el lispm-office-selection.el lispm-office.el \
      lispm-hyperbole.el lispm-bar-core.el lispm-bar.el \
      lispm-batch.el lispm-agent.el lispm.el lispm-terminal.el)
# Kit and scene libraries live under src/* in UI 0.17 source checkouts.
UI_LOAD = -L $(LISPM_UI) $(addprefix -L ,$(wildcard $(LISPM_UI)/src/*/))
# The dependencies of lispm.el (Package-Requires), installed by `make deps'.
DEPS = --eval "(progn (require 'package) (setq package-user-dir (expand-file-name \".deps\")) (package-initialize))" \
       $(UI_LOAD) -L $(LISPM_AUTH) -L $(LISPM_KERNEL)/lisp -L $(LISPM_ACP)

.PHONY: all deps compile check-layers test test-launcher test-kernel test-visual test-cli i18n demo clean

all: compile check-layers test

deps: .deps/.installed

.deps/.installed: lisp/lispm.el test/install-deps.el
	$(EMACS) -Q --batch $(UI_LOAD) -L $(LISPM_AUTH) -L $(LISPM_KERNEL)/lisp -l test/install-deps.el
	touch $@

# Warnings are errors: CI compiles with every supported Emacs.
# Remove orphaned bytecode for runtime primitives moved to lispm-kernel so
# incremental upgrades do not shadow lispm-kernel/lisp.
compile: deps
	rm -f lisp/lispm-exec.elc lisp/lispm-local-http.elc lisp/lispm-websocket.elc lisp/lispm-acp.elc lisp/lispm-agents-acp.elc lisp/lispm-characters.elc lisp/lispm-character-comfyui.elc lisp/lispm-character-rag.elc lisp/lispm-prolog.elc
	$(EMACS) -Q --batch $(DEPS) -L lisp --eval "(setq byte-compile-error-on-warn t)" \
	  -f batch-byte-compile $(ELS)

check-layers:
	$(EMACS) -Q --batch -L test -l test/check-boundaries.el -f lispm-check-boundaries-batch-and-exit

# Path resolution for bin/lispm-batch (dev sibling checkout vs install.sh).
test-launcher:
	$(SHELL) test/lispm-batch-launcher-test.sh

# Hyperbole's tests run in an Emacs of their own: loading Hyperbole
# changes syntax tables, keys and Org for the whole Emacs.
test: deps test-launcher
	$(EMACS) -Q --batch $(DEPS) -L lisp -L test \
	  -l test/lispm-test-helpers.el -l test/lispm-session-org-test.el \
	  -l test/lispm-streaming-test.el -l test/lispm-tools-mcp-test.el \
	  -l test/lispm-develop-test.el -l test/lispm-skills-test.el \
	  -l test/lispm-sandbox-test.el -l test/lispm-remote-disk-test.el \
	  -l test/lispm-loop-session-test.el -l test/lispm-conditions-test.el \
	  -l test/lispm-tool-errors-test.el -l test/lispm-roles-worktrees-test.el \
	  -l test/lispm-memory-test.el \
	  -l test/lispm-chat-history-test.el -l test/lispm-transcript-resume-test.el -l test/lispm-agents-resume-test.el \
	  -l test/lispm-chat-edits-test.el -l test/lispm-chat-jump-test.el -l test/lispm-chat-tools-test.el \
	  -l test/lispm-chat-layout-test.el -l test/lispm-presentations-test.el \
	  -l test/lispm-transcript-page-test.el -l test/lispm-transcript-reader-test.el \
	  -l test/lispm-context-edit-test.el \
	  -l test/lispm-policy-settings-test.el -l test/lispm-session-settings-test.el -l test/lispm-i18n-test.el \
	  -l test/lispm-agents-test.el -l test/lispm-peers-test.el \
	  -l test/lispm-mcp-server-bar-test.el -l test/lispm-terminal-test.el \
	  -l test/lispm-test.el -l test/lispm-documents-test.el -l test/lispm-elisp-test.el \
	  -l test/lispm-lisp-macros-test.el \
	  -l test/lispm-stage-test.el -l test/lispm-spotlight-test.el -l test/lispm-shell-stage-test.el -l test/lispm-eval-stage-test.el \
	  -l test/lispm-runtime-tools-test.el -l test/lispm-session-tools-test.el \
	  -l test/lispm-process-tools-test.el -l test/lispm-tool-search-test.el \
	  -l test/lispm-mcp-lifecycle-test.el -l test/lispm-security-test.el \
	  -l test/lispm-correctness-test.el -l test/lispm-basis-test.el -l test/lispm-unify-test.el \
	  -l test/lispm-layers-test.el -l test/lispm-concurrency-test.el -l test/lispm-persistence-test.el -l test/lispm-office-test.el \
	  -l test/lispm-workspace-test.el -l test/lispm-merkle-test.el -l test/lispm-merkle-equivalence-test.el -l test/lispm-merkle-continuation-test.el -l test/lispm-hpma-journal-test.el -l test/lispm-hpma-blackboard-test.el -l test/lispm-hpma-monitor-test.el -l test/lispm-hpma-recall-test.el -l test/lispm-control-plane-test.el \
	  -l test/lispm-agents-actions-test.el \
	  -l $(LISPM_ACP)/test/lispm-acp-test.el \
	  -l test/lispm-usability-audit-test.el \
	  -l test/lispm-request-context-test.el -l test/lispm-collab-routes-test.el \
	  -l test/lispm-algebraic-plan-test.el \
	  -l test/lispm-oauth-test.el \
	  -l test/lispm-windows-test.el \
	  -f ert-run-tests-batch-and-exit
	$(EMACS) -Q --batch $(DEPS) -L lisp -L test -l test/lispm-hyperbole-test.el \
	  --eval '(ert-run-tests-batch-and-exit "^lispm-hyperbole-test-")'
	python3 test/lispm-mcp-client-test.py

test-kernel: deps
	LISPM_KERNEL_PROGRAM=$(abspath $(LISPM_KERNEL))/build/lispm-kernel \
	  $(EMACS) -Q --batch $(DEPS) -L $(LISPM_KERNEL)/lisp -L lisp -L test \
	  -l test/lispm-test.el -l test/lispm-elisp-kernel-test.el \
	  --eval '(ert-run-tests-batch-and-exit "^lispm-elisp-kernel-test-")'

# The messages each catalog of i18n/ lacks, and those it holds that the code
# no longer gives; the tests fail on either.
i18n: deps
	$(EMACS) -Q --batch $(DEPS) -L lisp -L test -l test/lispm-i18n-test.el -f lispm-test-report-catalogs

# Desktop's capture harness is only a dependency of the graphical checks.
test-visual:
	$(SHELL) test/visual/run.sh "$(LISPM_DESKTOP)" "$(VISUAL_OUTPUT)" "$(VISUAL_BASELINE)" \
	  "$(EMACS)" $(UI_LOAD) -L $(LISPM_AUTH) -L $(LISPM_KERNEL)/lisp -L $(LISPM_ACP)

# Launch both public entry points with a private home and no model service.
test-cli: deps
	EMACS="$(EMACS)" UI_LISP="$(LISPM_UI)" AUTH_LISP="$(LISPM_AUTH)" \
	  KERNEL_LISP="$(LISPM_KERNEL)/lisp" python3 test/visual/check-batch.py -v
	$(SHELL) test/visual/check-terminal.sh "$(VISUAL_OUTPUT)" "$(EMACS)" -Q -nw $(DEPS)

# Record assets/demo/lispm-demo.mp4 and .gif again, in your own Emacs
# (macOS, ffmpeg and a model; see demo/record.sh).
demo: deps
	demo/record.sh

clean:
	rm -f lisp/*.elc test/*.elc
