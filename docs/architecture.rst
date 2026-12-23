.. _architecture:

============
Architecture
============

This page is the **project structure map**: where each kind of thing lives in
the repository. It is the single source of truth for the project structure,
read by the ``project-navigation`` and ``reusing`` skills before exploring the
code. Do not scan the whole tree to learn the layout — start here.

Top level
=========

.. list-table::
   :header-rows: 1

   * - Path
     - What it is
   * - ``lamagraph-core/``
     - Clash library implementing the interaction-net processor (hardware
       description).
   * - ``lamagraph-compiler/``
     - Haskell compiler for the LML language (parser, typechecker, encoders,
       evaluator).
   * - ``lamagraph-net-spec/``
     - Hardware-agnostic interaction-net IR and the agent-set skeleton
       (``NetSpec.Agents``, ``NetSpec.Agents.TH``); depended on by
       ``lamagraph-core`` and, later, ``lamagraph-compiler``.
   * - ``docs/``
     - Project documentation (this tree). ``index.rst`` is the entrypoint.
   * - ``tasks/``
     - Gitignored local working cache of the plans. The single source of truth
       is the ``<!-- global-plan -->`` comment on the hub issue and the
       ``<!-- detailed-plan -->`` comment on the task issue; the files here
       (``global_plan.md``, ``detailed_plan.md``) are convenience copies,
       never committed.
   * - ``.opencode/skills/``
     - Agent skills — thin pointers to the facts in ``docs/`` and the skills
       that own them.
   * - ``.github/workflows/``
     - CI. ``ci.yaml`` orchestrates ``pre-commit.yaml``, ``fourmolu.yaml``,
       ``hlint.yaml``, ``build-and-test.yaml``, ``coverage.yaml``.
   * - ``stack.yaml``
     - Stack project file (resolver + the three packages).

lamagraph-core
==============

Clash-based hardware description of the interaction-net processor.

.. list-table::
   :header-rows: 1

   * - Path
     - Contents
   * - ``src/Core/``
     - Processor core. ``Core.hs`` (top-level; ``topEntity`` loads the spec
       net through ``Core.Concrete.FromConfig``), ``CPU.hs``, ``Node.hs``,
       ``Reducer.hs``, ``Loader.hs``, ``Map.hs``.
   * - ``src/Core/Concrete/``
     - Concrete reduction-rule and type definitions. ``Initial.hs``,
       ``FromConfig.hs``, ``ReduceRulesLambda.hs``, ``TypesTH.hs`` (Template
       Haskell).
   * - ``src/Core/MemoryManager/``
     - Memory manager. ``MemoryManager.hs``, ``ChangesAccumulator.hs``,
       ``NodeChanges.hs``.
   * - ``src/INet/``
     - Interaction-net data structures, the rule EDSL instance, and dispatch
       generation. ``Net.hs``, ``Edsl.hs``, ``Edsl/Agents.hs`` (re-export of
       ``NetSpec.Agents.TH``), ``Edsl/Dispatch.hs``, ``Edsl/Instance.hs`` (the
       ``RuleBackend`` instance for ``RuleBuilder``), ``Define.hs`` (the
       λ-calculus ``INet`` instance generated from the ``NetSpec.Lambda``
       table).
   * - ``tests/``
     - Test suites: ``unittests.hs`` (test-library, HUnit/Hedgehog),
       ``doctests.hs`` (doctest-parallel), ``NodeGenerate.hs`` (helper).
   * - ``bin/``
     - Executables: ``Clash.hs`` (``clash``), ``Clashi.hs`` (``clashi``) —
       Clash simulation/interactive shells.
   * - ``docs/*.svg``
     - Figures referenced from the core (rule diagrams).
   * - ``hie.yaml``
     - HLS/IDE cradle mapping source paths to cabal components.
   * - ``lamagraph-core.cabal``
     - Package descriptor (exposed modules, ``clash``/``clashi`` exes,
       ``doctests`` + ``test-library`` suites).
   * - ``cabal.project``
     - Cabal project file (enables tests for HLS).

lamagraph-compiler
==================

Haskell compiler for the LML language. Source lives under
``src/Lamagraph/Compiler/``.

.. list-table::
   :header-rows: 1

   * - Path
     - Contents
   * - ``src/Lamagraph/Compiler/Syntax/``
     - Concrete syntax (AST) for LML: declarations, expressions, patterns,
       types, literals.
   * - ``src/Lamagraph/Compiler/Parser/``
     - Lexer + parser. ``Parser.hs`` / ``Parser.info`` / ``Parser/Lexer.hs``
       are **generated** by alex/happy and are gitignored (build artifacts).
       Hand-written: ``LexerTypes.hs``, ``LexerUtils.hs``, ``SrcLoc.hs``.
   * - ``src/Lamagraph/Compiler/ModuleResolver/``
     - Name resolution / module resolution.
   * - ``src/Lamagraph/Compiler/Typechecker/``
     - Type inference, unification, typechecker state.
   * - ``src/Lamagraph/Compiler/Core/``
     - Core language and LML-to-Core translation (``LmlToCore.hs``,
       ``MonadDesugar.hs``, ``Pretty.hs``).
   * - ``src/Lamagraph/Compiler/Nets/``
     - Net encodings and processing: ``Encodings/`` (lambda-calculus core,
       token-passing CBV), ``Reduction.hs``, ``Processing.hs``, ``Types.hs``,
       ``Examples.hs``, ``Utils.hs``, ``RuleEdsl.hs`` (the software
       ``RuleBackend`` instance, the ``declareRuleTable`` generator, and the
       legacy ``Rule`` adapter), ``LambdaRules.hs`` (the software lambda rule
       table generated from ``NetSpec.Lambda``).
   * - ``src/Lamagraph/Compiler/Eval.hs``
     - Evaluator.
   * - ``src/Lamagraph/Compiler/Driver.hs``
     - Compilation driver (wires the pipeline together).
   * - ``src/Lamagraph/Compiler/PrettyAst.hs``, ``PrettyLml.hs``
     - Pretty-printers.
   * - ``app/Main.hs``
     - Executable entrypoint (``lamagraph-compiler-exe``).
   * - ``test/``
     - Golden-test suite. ``Spec.hs`` is the tasty entrypoint; golden fixtures
       live under ``test/golden/`` (``core``, ``eval``, ``nets``, ``parser``,
       ``typechecker``) and ``test/golden-module/``.
   * - ``lamagraph-compiler.cabal``
     - Package descriptor, generated from ``package.yaml`` by hpack.
   * - ``CHANGELOG.md``
     - User-facing release notes (Keep a Changelog + PVP).

lamagraph-net-spec
==================

Hardware-agnostic interaction-net IR. Sits below ``lamagraph-core`` and
``lamagraph-compiler`` in the dependency graph.

.. list-table::
   :header-rows: 1

   * - Path
     - Contents
   * - ``src/NetSpec/Agents.hs``
     - ``AgentLabel`` class: the contract every agent-set singleton satisfies
       (runtime label + type-level secondary arity).
   * - ``src/NetSpec/Agents/TH.hs``
     - ``declareAgents``: the Template Haskell generator for the agent-set
       skeleton (label enum, kind enum, arity family, singleton GADT,
       ``AgentLabel`` instances).
   * - ``src/NetSpec/Config.hs``
     - The net syntax: ``Term`` (variables + agent applications with
       arity-sized ``Vec`` children), ``Config`` (interface + equations),
       ``SomeAgent``, pretty-printing.
   * - ``src/NetSpec/Validate.hs``
     - Structural validation: the wire discipline (each name at most twice,
       free ports declared in the interface), collecting all errors.
   * - ``src/NetSpec/Assembler.hs``
     - Subprogram composition: port sites, deterministic fresh-name
       instantiation (capture-safe), and gluing via an explicit name map.
   * - ``src/NetSpec/Build.hs``
     - The do-notation builder: composing subprograms into nets as a
       wiring-style program (``newNode`` to instantiate, ``connect`` to
       merge wires, ``interface`` to declare the open ports) over the
       accumulated configuration (a thin layer over ``composeInto`` and
       ``connectWires``).
   * - ``src/NetSpec/Rule.hs``
     - The hardware-agnostic rule EDSL: the ``RuleBackend`` class (``Port``,
       ``AgentSet``, ``fresh``, ``wire``, ``mapPorts``) a rule body is
       polymorphic over; bodies keep their natural type-level arity types
       (no uniform body type, no arity padding); ``RuleDecl`` + ``rule`` —
       the rule-table entry both backends generate dispatch from.
   * - ``src/NetSpec/Lambda.hs``
     - The lambda-calculus rule alphabet over ``RuleBackend`` (``betaBody``,
       ``eraseAnyBody``, ``eraseEraseBody``, ``eraseAgainst``,
       ``dupAnyBody``), the ``LambdaLabels`` agent-set declaration, and the
       ``lambdaRules`` table — the single source the core ``INet`` instance
       and the software dispatch are both generated from.
   * - ``src/NetSpec/Examples/Peano.hs``
     - Peano-arithmetic example nets (``Zero``/``Succ``/``Add``): the
       subprograms, the ported backend nets, and a composition demo —
       finished ``Config`` values that will feed both backends.
   * - ``src/NetSpec/Examples/Lambda.hs``
     - Example nets for the lambda-calculus agent set (declared in
       ``NetSpec.Lambda``): the subprograms, the ported backend net, and a
       composition demo.
   * - ``tests/``
     - Test suite: ``unittests.hs`` (test-library, tasty).
   * - ``lamagraph-net-spec.cabal``
     - Package descriptor (library + ``test-library`` suite).
   * - ``hie.yaml``
     - IDE cradle mapping source paths to cabal components.

Documentation
=============

.. list-table::
   :header-rows: 1

   * - Artifact
     - Where it lives / how it is checked
   * - Project docs (RST)
     - ``docs/``; ``index.rst`` is the toctree entrypoint.
   * - Haddock (public API)
     - Built by ``stack haddock lamagraph-core lamagraph-compiler
       lamagraph-net-spec`` (docs-build CI job).
   * - Per-package READMEs
     - ``lamagraph-core/README.md``, ``lamagraph-compiler/README.md``,
       ``lamagraph-net-spec/README.md``.
   * - Release notes
     - ``lamagraph-compiler/CHANGELOG.md``.
   * - Plans (global / detailed)
     - The ``<!-- global-plan -->`` comment on the hub issue and the
       ``<!-- detailed-plan -->`` comment on the task issue (single source of
       truth). ``tasks/`` holds a gitignored local cache.

CI
==

``.github/workflows/ci.yaml`` is the entrypoint; it calls, in order:

.. list-table::
   :header-rows: 1

   * - Workflow
     - Check
   * - ``pre-commit.yaml``
     - ``pre-commit run --all-files`` (tidy-up hooks).
   * - ``fourmolu.yaml``
     - Fourmolu format check (version pinned in the workflow).
   * - ``hlint.yaml``
     - HLint, fail on warning.
   * - ``build-and-test.yaml``
     - ``stack build --pedantic`` + ``stack test`` (ubuntu + macOS).
   * - ``coverage.yaml``
     - HPC coverage, uploaded to Codecov.
