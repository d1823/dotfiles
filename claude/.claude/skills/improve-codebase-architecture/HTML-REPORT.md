# HTML report

The review is one self-contained HTML file. Tailwind and Mermaid both come
from CDNs. Mermaid handles graph-shaped diagrams reliably; hand-built divs and
inline SVG handle the more editorial ones. Mix the two, or every diagram starts
to look generic.

## Scaffold

```html
<!doctype html>
<html lang="en">
  <head>
    <meta charset="utf-8" />
    <title>Architecture review for {{repository name}}</title>
    <script src="https://cdn.tailwindcss.com"></script>
    <script type="module">
      import mermaid from "https://cdn.jsdelivr.net/npm/mermaid@11/dist/mermaid.esm.min.mjs";
      mermaid.initialize({ startOnLoad: true, theme: "neutral", securityLevel: "loose" });
    </script>
    <style>
      /* What Tailwind doesn't cover cleanly: dashed seams, leak arrows, deep modules. */
      .seam { stroke-dasharray: 4 4; }
      .leak { stroke: #dc2626; }
      .deep { background: linear-gradient(135deg, #0f172a, #1e293b); }
    </style>
  </head>
  <body class="bg-stone-50 text-slate-900 font-sans">
    <main class="max-w-5xl mx-auto px-6 py-12 space-y-12">
      <header>...</header>
      <section id="candidates" class="space-y-10">...</section>
      <section id="top-recommendation">...</section>
    </main>
  </body>
</html>
```

## Header

The repository's name, the date, and a compact legend: a solid box is a
module, a dashed line a seam, a red arrow a leak, a thick dark box a deep
module. No introduction; straight into the candidates.

## Candidate card

The diagrams carry the weight. The prose is sparse and plain, and uses the
`codebase-design` vocabulary without ceremony. Each candidate is one
`<article>`:

- **Title**: short, naming the deepening, such as "Collapse the Order intake
  pipeline".
- **Badges**: the strength (`Strong` in emerald, `Worth exploring` in amber,
  `Speculative` in slate) and the dependency category (`in-process`,
  `local-substitutable`, `ports & adapters`, `mock`).
- **Files**: a monospaced list, `font-mono text-sm`.
- **Before and after**: the centerpiece, in two columns side by side.
- **Problem**: one sentence on what hurts.
- **Solution**: one sentence on what changes.
- **Wins**: bullets of a few words each, such as "Tests hit one interface",
  "Pricing logic stops leaking", "Delete the shallow wrappers".
- **ADR callout**, when one applies: one line in an amber-tinted box.

No paragraphs of explanation. A diagram that needs a paragraph to be
understood needs redrawing.

## Diagram patterns

Pick the pattern that fits each candidate, and vary them across the report.

- **Mermaid graph**, the workhorse for dependencies and call flow: X calls Y
  calls Z, and look at the mess. Wrap it in a Tailwind card, and use `classDef`
  to color leaks red and the deep module dark. Sequence diagrams suit "before:
  six round trips; after: one".

  ```html
  <div class="rounded-lg border border-slate-200 bg-white p-4">
    <pre class="mermaid">
      flowchart LR
        A[OrderHandler] --> B[OrderValidator]
        B --> C[OrderRepository]
        C -.leak.-> D[PricingClient]
        classDef leak stroke:#dc2626,stroke-width:2px;
        class C,D leak
    </pre>
  </div>
  ```

- **Hand-built boxes and arrows**, when Mermaid's layout fights you: modules
  as bordered `<div>`s, arrows as inline SVG `<line>` or `<path>` elements over
  a relatively positioned container. Use it when the "after" should read as one
  thick-bordered deep module with grayed-out internals, which Mermaid can't
  weight properly.
- **Cross-section**, for layered shallowness: stacked horizontal bands
  (`h-12 border-l-4`) for the layers a call passes through. Before, many thin
  layers each doing nothing; after, one thick band named for the consolidated
  responsibility.
- **Mass diagram**, for an interface as wide as its implementation: two
  rectangles per module, one for the interface and one for the implementation.
  Before, nearly the same height (shallow); after, a short interface over a
  tall implementation (deep).
- **Call-graph collapse**: before, a tree of calls as nested boxes; after, the
  same tree collapsed into one box, its now-internal calls faded inside.

## Style

- Editorial, not a corporate dashboard. Generous whitespace; serif headings
  (`font-serif`) suit stone and slate.
- Color sparingly: one accent (emerald or indigo), red for leaks, amber for
  warnings.
- Keep diagrams about 320px tall, so before and after sit side by side without
  scrolling.
- Label modules inside diagrams with `text-xs uppercase tracking-wider`, so
  they read as a schematic, not as UI.
- The only scripts are the Tailwind CDN and the Mermaid import. Nothing else is
  interactive.

## Top recommendation

One larger card: the candidate's name, one sentence on why, and a link to its
card.

## Tone

Plain, concise English, with the architectural nouns and verbs taken straight
from `codebase-design`. Concision is no excuse to drift.

- **Use exactly:** module, interface, implementation, depth, deep, shallow,
  seam, adapter, leverage, locality.
- **Never substitute:** component, service or unit for module; API or
  signature for interface; boundary for seam; layer or wrapper for module.
- **Phrasings that fit:** "Order intake module is shallow: its interface
  nearly matches its implementation." "Pricing leaks across the seam."
  "Deepen: one interface, one place to test." "Two adapters justify the seam:
  HTTP in production, in memory in tests."
- **Wins** name the gain in that vocabulary: "locality: bugs gather in one
  module", "leverage: one interface, every call site". Not "easier to
  maintain" or "cleaner code".

No hedging and no throat-clearing. A sentence that could be a bullet becomes
one; a bullet that could be cut is cut.
