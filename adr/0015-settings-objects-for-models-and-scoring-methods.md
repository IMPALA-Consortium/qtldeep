# 0015. Settings objects for models and scoring methods

Date: 2026-12-09

## Status

Accepted

## Context

Fitting a model and scoring predictions each offer several variants, for
example a sequence model and a per-visit model, or funnel scoring and
empirical quantile scoring. Each variant has its own settings, some shared
and some specific to it. Users mostly read the help page of the main
fitting or scoring function and must find all settings there.

Two other ways of passing these settings were considered:

- **One named list as a single argument.** Settings are hidden in a list:
  the help page cannot document them as arguments, misspelled names are
  only detected late or not at all, editors cannot complete them, and
  calls become nested and harder to read.
- **A variable argument list on the main function.** Calls are short, but
  the settings of all variants share one undocumented slot. Arguments of
  the main function can be matched by partial names, names that exist on
  both levels clash, settings belonging to another variant are only
  rejected once fitting or scoring starts, and the defaults have to be
  documented by hand, where they drift from the code.

## Decision

We will pass the settings of each model type and each scoring method as a
settings object created by its own exported function.

- There is one settings function per model type and per scoring method.
  Its arguments are the settings, with their defaults.
- The main fitting and scoring functions take the settings object as one
  argument and choose the variant from its type. Settings that concern the
  whole fit, such as the random seed or progress output, stay arguments of
  the main function.
- Settings are checked when the settings object is created.
- The settings functions are documented on the help page of the main
  function they belong to, so one page shows all relevant settings.

## Consequences

- All settings are documented arguments with defaults taken from the code,
  so documentation and behaviour cannot drift apart.
- Unknown or misplaced settings fail immediately with a clear message, and
  editors can complete setting names.
- Variants are named by functions instead of strings; adding a variant adds
  a settings function without changing the main functions.
- Settings objects can be created once and reused across calls.
- The package exports more functions, and their names must not mask common
  functions of other packages.
- Calls are slightly longer than with a variable argument list.
