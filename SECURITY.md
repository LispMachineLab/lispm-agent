# Security Policy

## Reporting a Vulnerability

Please do **not** report security vulnerabilities through public GitHub issues.

Use GitHub's **Private Vulnerability Reporting** for this repository:

- https://github.com/LispMachineLab/lispm-agent/security/advisories/new

### Cross-Component Reports

If a report spans multiple LispM repositories (for example `lispm-agent`,
`lispm-kernel`, `lispm-auth`, `lispm-ui`, or `lispm-desktop`), submit it through
the `lispm-agent` advisory channel above and mention the affected repositories,
commits or versions, and reproduction steps in the report.

## What to Include

- Affected repository/version or commit SHA
- Environment (OS, Emacs version, kernel/sandbox configuration)
- Minimal reproduction steps or proof of concept
- Impact assessment (e.g., sandbox escape, policy bypass, secret exposure)

We will acknowledge receipt and coordinate remediation and disclosure through
the private advisory thread.
