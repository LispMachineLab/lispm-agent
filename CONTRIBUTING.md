# Contributing to LispM

Thank you for your interest in contributing to LispM. Please read these guidelines before opening a Pull Request so review time stays focused and predictable.

## Before You Write Code

- **Open an issue first for non-trivial changes.** New subsystems, architectural changes, new runtime dependencies, or changes to user-facing defaults must be discussed in an issue before opening a PR.
- **Check `main` and recent PRs.** Do not submit a parallel implementation of a subsystem that already exists on `main` (for example, `.lapp` bundles, desktop windowing, or kernel RPC). Build on the existing design or discuss replacing it in an issue first.
- **Keep scope narrow.** One PR should solve one well-defined problem: one bug fix, one focused feature, or one small refactor.

## What Will Not Be Accepted

- **Fork dumps or multi-subsystem drops.** PRs that bundle multiple unrelated subsystems or thousands of lines of reconstructed history into a single branch will be closed without review. Split independent fixes into separate PRs.
- **Unverified or partially broken submissions.** Do not open a PR against `main` with known failing tests, unrun local checks, or placeholder/missing build artifacts.
- **New runtime dependencies without prior agreement.** Core Emacs Lisp components (`sdk/`, `builtin/`, `desktop/`, `runtime/kernel/lisp/`) should not introduce new external runtime dependencies (such as Python, Swift, or extra background daemons) unless explicitly approved in an issue.
- **Silent changes to defaults or repository root clutter.** Do not change user-facing defaults (such as `lispm-kernel-program-source`) or add ad-hoc `.command` or release installer scripts to the repository root without prior discussion.

## Code & Style Requirements

- **Emacs Lisp:**
  - Every `.el` file must declare `;;; -*- lexical-binding: t; -*-` on the first line.
  - Explicitly `require` every library you use (do not rely on transitive requires) and avoid calling private (`--`) symbols across module boundaries.
  - Byte-compilation must pass with zero warnings.
- **Common Lisp (`runtime/kernel/`):**
  - Preserve worker fault isolation and existing wire protocol compatibility unless a protocol version bump is agreed on.
  - Do not hardcode OS-specific constants or paths without platform guards.
- **Licensing:**
  - All new source files must include an `SPDX-License-Identifier: AGPL-3.0-or-later` header and retain existing copyright notices.
  - Do not commit prebuilt binaries, personal paths, raw debug logs, or third-party assets without clear license compatibility.

## Required Verification

Run the checks relevant to the areas you touched before opening a PR:

```sh
# Full default check (SDK, Builtin Apps, Runtime Auth & Security)
make check

# Kernel Elisp byte-compilation and Lisp tests
make -C runtime/kernel compile
make -C runtime/kernel all test-lisp

# Agent module boundaries, byte-compilation, and tests
make -C agent check-layers LISPM_UI=../sdk LISPM_AUTH=../runtime/auth
make -C agent compile LISPM_UI=../sdk LISPM_AUTH=../runtime/auth
make -C agent test LISPM_UI=../sdk LISPM_AUTH=../runtime/auth
```

All GitHub Actions checks on the PR must be green before merge.

## Pull Request Checklist

- Use a clear commit and PR title (e.g. `fix(desktop): ...`, `feat(kernel): ...`).
- Fill out the PR template: explain **what** changed, **why**, and **how** you tested it.
- Reference the related issue (e.g. `Fixes #123`).
- Keep commits clean and rebased on current `main`.
