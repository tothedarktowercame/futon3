# blueprints

How to split a statement that is too large for one seat into parts that separate seats
can establish, with an assembly showing the parts suffice. The practice comes from the
apm-lean blueprint batches (October 2026), where it worked better than any other method
tried. Joe, 2026-12-31: "these blueprints are really hot stuff so maybe we could turn
them into a new futon3 blueprints library and suggest those patterns be used and read at
this stage"; he puts "more credence on those because they're battle tested".

Source: `make-blueprint.md` in this directory (claude-14, 2026-10-23), copied unchanged
from `~/notes/packets/blueprints/`. The patterns here are drafted from it and are
status proposed. Where it and a pattern differ, the source wins.

In the War Machine these are the patterns the plan layer fits when it splits a hole,
and the checks the judge of a split applies.

## In order of use

1. `try-to-break-the-statement-first`
2. `efficiency/search-before-declaring-a-foundation-missing` (use what exists)
3. `statements-before-proofs`
4. `efficiency/split-by-shared-dependency`, `efficiency/give-the-dependent-piece-its-hypothesis`
5. The checks on each part: `true-at-the-stated-generality`, `no-vacuous-leaf`,
   `no-leaf-carries-the-whole-argument`, `faithful-to-the-source-statement`,
   `a-split-does-not-repeat-an-ancestor`
6. `the-assembly-closes-from-its-hypotheses`
7. `the-open-pieces-are-exactly-the-leaves`
8. `efficiency/seat-sized-units`, `efficiency/name-the-piece-that-is-not-one-turn`
9. `say-what-you-doubt`
10. Then `efficiency/review-the-decomposition-before-dispatch`,
    `efficiency/the-assembly-does-not-move`, `efficiency/split-the-partial-not-retry-it`,
    `efficiency/a-false-leaf-goes-back-to-the-statement`

Checks C1 to C10 of the source map to: C1, C7, C8 true-at-the-stated-generality; C2
no-vacuous-leaf; C3 no-leaf-carries-the-whole-argument; C4, C5
the-assembly-closes-from-its-hypotheses; C6 faithful-to-the-source-statement; C9
a-split-does-not-repeat-an-ancestor; C10 the-open-pieces-are-exactly-the-leaves.
