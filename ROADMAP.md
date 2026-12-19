# Roadmap

This document outlines the development direction and planned changes for Coal v0.2.0.

The primary goal of this release is to strengthen Coal's foundations as a total, declarative programming language, while improving the compiler infrastructure.

## v0.2.0

### 1. Recursion and corecursion

Redesign the language's structural recursion mechanism and introduce a corresponding mechanism for corecursion.

Planned work:

- Introduce a new rule-based recursion syntax.
- Bring back the `cotype` language construct.
- Introduce a corecursion syntax for codata production.
- Phase out current Mealy machine-based framework in most code.
- Formalize and validate termination and productivity guarantees.
- Update the language specification, compiler, examples, and tests.

### 2. Parser infrastructure

Replace the existing parsers with parsers generated using Alex and Happy.

Planned work:

- Introduce Alex-based lexical analysis.
- Introduce Happy-based parsing.
- Preserve and improve error reporting.
- Consolidate and simplify grammar definitions.

### 3. Compiler pipeline

Continue cleaning up and optimizing the compiler pipeline.

Areas of focus:

- Simplify intermediate representations and transformations.
- Improve compiler architecture and separation of concerns.
- Continue to identify and address performance bottlenecks.
- Improve diagnostics and error handling.

### 4. Documentation

- Improve project documentation.
- Collect all compiler docs in one central place.
- Update website to incorporate new recursion/corecursion syntax.

## Release strategy

Development towards v0.2.0 takes place on the `develop` branch.

Alpha releases will be published as major language features become usable. Beta releases will follow once the language design and implementation have stabilized.

This roadmap describes intended direction rather than a fixed delivery schedule. Priorities and scope may change as development progresses.
