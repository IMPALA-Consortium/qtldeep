# Copilot instructions

## Architecture decision records (ADRs)

ADRs record significant decisions and why they were made. They live in
`adr/` and are excluded from the package build.

### User control (hard rule)

- **Never create, edit, rename, delete or change the status of an ADR unless
  the user explicitly instructs you to do so for that specific ADR.**
- The user decides whether a decision gets an ADR. You may suggest in chat
  that a decision could be worth recording; do not act on the suggestion.
- Never cite an ADR number that does not exist in `adr/`.

### When an ADR is appropriate

Use this only to judge whether to suggest an ADR:

- architecture and component boundaries;
- the shape of the public interface;
- statistical or modelling methods;
- data handling, storage and retention;
- QC process, way of working and branching strategy.

Bug fixes, refactors and implementation details do not need an ADR.

### Location and naming

- One file per decision: `adr/NNNN-kebab-case-title.md`.
- `NNNN` is a four-digit sequential number; never reuse or renumber.
- `0000` records the decision to use ADRs.

### Template

```markdown
# NNNN. Title

Date: YYYY-MM-DD

## Status

Draft | Accepted

## Context

The problem, forces and constraints that call for a decision.

## Decision

What was decided, in active voice ("We will ...").

## Consequences

What becomes easier or harder: positive and negative effects and the
trade-offs accepted.

## References

External sources the decision relies on.
```

### Solution agnostic (hard rule)

ADRs describe concepts, behaviour and methods, never this repository's code.

- **Do not name** classes, functions, methods, arguments, files, objects,
  columns or any other identifier of this repository.
- **Do not include** code snippets.
- Describe what the system does instead, for example "the scoring layer
  accepts predictions from any model" or "site-level z-scores are corrected
  for overdispersion".
- Formulas and named statistical methods are allowed.

An ADR must remain valid after renames and refactoring.

### External references (required)

- Cite every external source the decision relies on in **References**:
  publications (with DOI or URL), R packages (for example torch, tidyverse
  packages, gsm, simaerep, qcthat), standards and guidelines.
- Cite packages and methods as a whole, not individual functions of
  external packages.

### Direction of references

- Issues, pull requests, code comments, roxygen documentation and tests may
  cite an ADR as `ADR-NNNN`. In code, use one short comment line, for
  example `# See ADR-0003.`
- ADRs **never** refer to this repository's code, issues, pull requests,
  branches or commits.

### Lifecycle

- **Draft:** may be edited, on the user's instruction.
- **Accepted:** not edited. A change requires a new ADR, created on the
  user's instruction, whose Context names the ADR it replaces.

### Style

- One decision per ADR.
- Plain language, short sentences; aim for one page.
