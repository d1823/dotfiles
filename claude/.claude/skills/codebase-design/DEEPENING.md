# Deepening

How to deepen a cluster of shallow modules safely, given what they depend on.
Uses the vocabulary in [SKILL.md](SKILL.md).

## Dependency categories

Classify each dependency of a candidate. The category decides how the deepened
module is tested across its seam.

1. **In-process.** Pure computation and in-memory state, no I/O. Always
   deepenable: merge the modules and test through the new interface directly.
   No adapter needed.

2. **Local-substitutable.** Dependencies with a local stand-in for tests:
   SQLite in memory for portable SQL, a disposable MySQL container otherwise,
   an in-memory filesystem. Deepenable when the stand-in exists. The tests run
   the deepened module against the stand-in. The seam stays internal; no port
   appears at the module's interface.

3. **Remote but owned (ports and adapters).** Your own services across a
   network: other applications, internal APIs. Define a **port**, an
   interface, at the seam. The deep module owns the logic and receives the
   transport as an **adapter**: HTTP or a queue in production, in memory in
   tests. The recommendation reads like: "Define a port at the seam, with an
   HTTP adapter for production and an in-memory adapter for tests, so the logic
   sits in one deep module even though it's deployed across a network."

4. **True external (mock).** Third-party services you don't control, such as
   Stripe or Twilio. The deepened module receives the dependency as an
   injected port, and tests provide a mock adapter.

## Seam discipline

- **One adapter means a hypothetical seam; two adapters mean a real one.**
  Introduce a port only when at least two adapters are justified, usually
  production and test. A seam with one adapter is just indirection.
- **Internal seams stay internal.** A deep module can have seams private to its
  implementation, used by its own tests. Don't expose them through the
  interface because tests use them.

## Tests: replace, don't layer

- Once tests exist at the deepened module's interface, the old unit tests on
  the shallow modules are waste. Delete them.
- Write the new tests at the deepened module's interface: the interface is the
  test surface.
- Assert on outcomes observable through the interface, not on internal state.
- Tests describe behavior, so they survive internal refactoring. A test that
  has to change when the implementation changes is testing past the interface.
