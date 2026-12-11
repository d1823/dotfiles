---
name: codebase-design
description: Shared vocabulary for designing deep modules. Use when the user
  wants to design or improve a module's interface, find deepening
  opportunities, decide where a seam goes, or make code more testable or easier
  for an agent to navigate, or when another skill needs the deep-module
  vocabulary.
---

Design **deep modules**: a lot of behavior behind a small interface, placed at
a clean seam, and tested through that interface. Use this vocabulary and these
principles wherever code is designed or restructured. The aim is leverage for
callers, locality for maintainers, and testability for everyone.

## Vocabulary

Use these terms exactly. Consistent language is the whole point, so don't
substitute "component", "service", "API" or "boundary".

**Module**: anything with an interface and an implementation, at any scale: a
function, a class, a package, or a slice through several tiers.
_Avoid_: unit, component, service.

**Interface**: everything a caller must know to use the module correctly. Its
type signature, and also its invariants, ordering constraints, error modes,
required configuration and performance characteristics.
_Avoid_: API, signature (both name only the type-level surface).

**Implementation**: the module's body of code. Distinct from **Adapter**: a
small adapter can have a large implementation (a MySQL repository), and a
large adapter a small one (an in-memory fake). Say "adapter" when the seam is
the topic, "implementation" otherwise.

**Depth**: leverage at the interface, meaning how much behavior a caller or a
test can exercise per unit of interface it has to learn. A module is **deep**
when a lot of behavior sits behind a small interface, and **shallow** when the
interface is nearly as complex as the implementation.

**Seam** _(Michael Feathers)_: a place where behavior can change without
editing that place; the location where a module's interface lives. Where the
seam goes is a design decision of its own, separate from what sits behind it.
_Avoid_: boundary (taken by DDD's bounded context).

**Adapter**: a concrete thing that satisfies an interface at a seam. The word
names a role, the slot it fills, not what it contains.

**Leverage**: what callers get from depth. More capability per unit of
interface learned; one implementation pays back across every call site and
every test.

**Locality**: what maintainers get from depth. Change, bugs, knowledge and
verification gather in one place instead of spreading across callers. Fix
once, fixed everywhere.

## Deep and shallow

A deep module has a small interface over a lot of implementation:

```
┌─────────────────────┐
│   Small interface   │  ← few methods, simple parameters
├─────────────────────┤
│                     │
│ Deep implementation │  ← complex logic hidden
│                     │
└─────────────────────┘
```

A shallow module has a large interface over little implementation. Avoid it:

```
┌─────────────────────────────────┐
│         Large interface         │  ← many methods, complex parameters
├─────────────────────────────────┤
│       Thin implementation       │  ← just passes through
└─────────────────────────────────┘
```

When designing an interface, ask whether it could have fewer methods, simpler
parameters, or hide more of the complexity inside.

## Principles

- **Depth belongs to the interface, not the implementation.** A deep module can
  be built from small, mockable, swappable parts, as long as they stay out of
  its interface. It can have **internal seams**, private to its implementation
  and used by its own tests, as well as the **external seam** at its interface.
- **The deletion test.** Imagine deleting the module. If the complexity
  vanishes, it was a pass-through. If the complexity reappears across its
  callers, it was earning its keep.
- **The interface is the test surface.** Callers and tests cross the same seam.
  A test that needs to reach past the interface means the module is probably
  the wrong shape.
- **One adapter means a hypothetical seam; two adapters mean a real one.**
  Don't introduce a seam unless something actually varies across it.

## Designing for testability

Accept dependencies instead of creating them:

```php
// Testable
function processOrder(Order $order, PaymentGateway $gateway): void {}

// Hard to test
function processOrder(Order $order): void
{
    $gateway = new StripeGateway();
}
```

Return results instead of producing side effects:

```php
// Testable
function calculateDiscount(Cart $cart): Discount {}

// Hard to test
function applyDiscount(Cart $cart): void
{
    $cart->total -= $discount;
}
```

Keep the surface small: fewer methods need fewer tests, and fewer parameters
need less setup.

## Relationships

- A **Module** has exactly one **Interface**, the surface it presents to
  callers and tests.
- **Depth** is a property of a **Module**, measured against its **Interface**.
- A **Seam** is where a **Module**'s **Interface** lives.
- An **Adapter** sits at a **Seam** and satisfies the **Interface**.
- **Depth** produces **Leverage** for callers and **Locality** for maintainers.

## Rejected framings

- **Depth as the ratio of implementation lines to interface lines**
  (Ousterhout): it rewards padding the implementation. Depth here is leverage.
- **"Interface" as PHP's `interface` keyword or a class's public methods**: too
  narrow. The interface is every fact a caller must know.
- **"Boundary"**: taken by DDD's bounded context. Say **seam** or **interface**.

## Going deeper

- [DEEPENING.md](DEEPENING.md): how to deepen a cluster of shallow modules
  given what they depend on, how to keep seams honest, and how the tests
  change.
- [DESIGN-IT-TWICE.md](DESIGN-IT-TWICE.md): parallel subagents design the
  interface in radically different ways, then the designs are compared on
  depth, locality and seam placement.

## Credits

Based on Matt Pocock's `codebase-design` skill:
https://github.com/mattpocock/skills/tree/main/skills/engineering/codebase-design
