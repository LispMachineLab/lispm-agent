## Summary

<!-- Describe what this PR changes and why. Keep it to one focused topic. -->

Fixes #

## Changes

- 

## Verification

<!-- List the exact commands and environments (OS, Emacs / SBCL version) you ran. -->

- [ ] `make check`
- [ ] `make -C runtime/kernel compile` (if kernel touched)
- [ ] `make -C agent check-layers compile test LISPM_UI=../sdk LISPM_AUTH=../runtime/auth` (if agent touched)

## Checklist

- [ ] This PR addresses a single, focused issue or feature (not a multi-subsystem dump).
- [ ] Any architectural change, new subsystem, or new runtime dependency was discussed in an issue first.
- [ ] All new `.el` files use `lexical-binding: t` and byte-compile cleanly.
- [ ] All new source files include `SPDX-License-Identifier: AGPL-3.0-or-later`.
- [ ] No prebuilt binaries, missing artifact references, or unrelated root scripts are included.
