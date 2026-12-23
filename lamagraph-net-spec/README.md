# lamagraph-net-spec

Hardware-agnostic interaction-net IR and the agent-set skeleton. Sits below
`lamagraph-core` and `lamagraph-compiler` in the dependency graph: both
backends consume the same agent declarations, the same net representation,
and the same rule tables. The hardware bridge exists: `lamagraph-core`'s
`Core.Concrete.FromConfig` compiles a `Config` into the initial RAM state
(`topEntity` loads `NetSpec.Examples.Lambda.selfApplyIdentity` through it);
the software-side bridge in `lamagraph-compiler` is tracked in #147.

## Layout

- `src/NetSpec/Agents.hs` — the `AgentLabel` class: the contract every
  agent-set singleton satisfies (runtime label + type-level secondary arity).
- `src/NetSpec/Agents/TH.hs` — `declareAgents`: the Template Haskell
  generator for the agent-set skeleton (label enum, kind enum, arity family,
  singleton GADT, `AgentLabel` instances).
- `src/NetSpec/Config.hs` — the net syntax: `Term` (variables + agent
  applications with arity-sized `Vec` children), `Config` (interface +
  equations), `SomeAgent`, pretty-printing.
- `src/NetSpec/Validate.hs` — structural validation: the wire discipline
  (each name at most twice, free ports declared in the interface),
  collecting all errors.
- `src/NetSpec/Assembler.hs` — subprogram composition: port sites,
  deterministic fresh-name instantiation (capture-safe), and gluing via an
  explicit name map.
- `src/NetSpec/Build.hs` — the do-notation builder: composing
  subprograms into nets as a program over the accumulated `Config` (a
  thin layer over `compose`).
- `src/NetSpec/Rule.hs` — the hardware-agnostic rule EDSL: the
  `RuleBackend` class (`Port`, `AgentSet`, `fresh`, `wire`, `mapPorts`)
  a rule body is polymorphic over; bodies keep their natural type-level
  arity types; `RuleDecl` + `rule` — the rule-table entry both backends
  generate dispatch from.
- `src/NetSpec/Lambda.hs` — the lambda-calculus rule alphabet over
  `RuleBackend` (`betaBody`, `eraseAnyBody`, `eraseEraseBody`,
  `eraseAgainst`, `dupAnyBody`), the `LambdaLabels` agent-set declaration,
  and the `lambdaRules` table — the single source the core `INet`
  instance and the software dispatch are both generated from.
- `src/NetSpec/Examples/Peano.hs` — Peano-arithmetic example nets
  (`Zero`/`Succ`/`Add`): the subprograms, the ported backend nets, and a
  composition demo — finished `Config` values that will feed both backends.
- `src/NetSpec/Examples/Lambda.hs` — example nets for the
  lambda-calculus agent set (declared in `NetSpec.Lambda`): the
  subprograms, the ported backend net, and a composition demo.
  `selfApplyIdentity` is the net `topEntity` synthesizes, loaded through
  `Core.Concrete.FromConfig`.
- `tests/` — test suite (tasty).
- `lamagraph-net-spec.cabal` — package descriptor.
- `hie.yaml` — IDE cradle.

What this package does **not** contain: allocation wrappers, node/edge
counts, or `INet` machinery (those stay in `lamagraph-core`), and no
hardware description.

## Build & test

Built as part of the Stack project at the repository root:

```shell
stack build lamagraph-net-spec
stack test lamagraph-net-spec
```

The full gate (format, lint, pedantic build, tests) is the `quality-gates`
skill, run by `.github/workflows/ci.yaml`.
