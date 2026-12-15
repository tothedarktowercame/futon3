# FUTON causal capability model — lexicon-first projection

> GENERATED from `capability-proof-futon-causal.edn`; do not edit this projection.
> This mechanism layer complements, and does not replace, `capability-proof-futon.edn`.

## Reading

The capability proof says **what FUTON can warrant**. This model says **what changes what**, by which mechanism, and whether that mechanism is actualised, partial, unrealised, or deliberately outside the machine boundary.

## Causal spine

```mermaid
flowchart LR
  OW[Operator world] --> OT[Operator turn]
  EV[Evidence] --> LU[驴] --> XI[象] --> GO[狗] --> MA[馬] --> AG[Agency] --> EV
  EV --> GI[Giraffe] --> WM[War Machine] --> GO
  EV --> CL[Cascade Live] --> WM
  EV -. proposed .-> X2[象-2000] -.-> CL
  CL --> DP[DiagramProver] --> CP[Capability proof]
  EV --> CP
```

## Mechanism-bearing terms

| Term | Actualisation | What it changes | Lexicon identity |
|---|---|---|---|
| **Operator world** | boundary | Needs, observations, values and consent enter the model only through operator-authorised channels. | — |
| **Operator turn** | actualised | A transient utterance becomes a stored observation. | storage/operator-turns-are-stored |
| **驴** | actualised | The current turn gains retrieved prior evidence and patterns. | futon3c/lu-donkey |
| **象** | actualised | Natural language becomes typed fragments, intent marks and targets. | futon3c/xiang-elephant |
| **Pattern library** | partial | Prior mechanisms become candidate guidance for a present situation. | patterns/pattern-catalog-search, patterns/pattern-edge-graph |
| **狗** | partial | Typed intent becomes a bounded tool-mediated action. | futon3c/gou-dog |
| **馬** | actualised | A proposed transition receives an explicit gate verdict. | futon3c/ma-horse |
| **Agency** | actualised | Work is routed between operator, seats and durable jobs. | futon3c/agency |
| **Evidence store** | actualised | Actions and outcomes become durable, attributable observations. | storage/evidence-store |
| **Proof path** | partial | Intent, operation, verification and commit become one auditable event chain. | — **gap:** The governing pattern exists, but Proof Path is not yet a lexicon entity. |
| **Giraffe** | partial | A work pool becomes a reachable, ready and consequence-aware frontier. | futon3c/giraffe |
| **Cascade Live** | partial | Distributed project claims become a current causal/strategic model. | futon3c/cascade-live, outer/cascade-live |
| **War Machine** | partial | Belief, wants and a ready frontier become a scored and selected policy. | futon2/war-machine |
| **DiagramProver** | partial | A proposed causal diagram receives a structural proof, counterexample or typed refusal. | — **gap:** DiagramProver is present in the capability proof but absent from the lexicon. |
| **象-2000** | unrealised | Pattern receipts and downstream outcomes become estimates of pattern effects. | — **gap:** 象-2000 is proposed work and is not yet a lexicon entity. |
| **Capability proof** | partial | Verified event chains become bounded capability claims with warrants. | storage/capability-star-map |
| **Mathematics formalisation pipeline** | actualised | Informal mathematical problems become checked Lean declarations and aligned explanations. | outer/apm-ground-control, outer/informal-lean-alignment |
| **Research-corpus mining** | partial | Research literature becomes a queryable relation and evidence corpus. | outer/peradam |
| **Compute substrate** | actualised | CPU, RAM, services and health observations become available execution capacity. | storage/zone, storage/zone-health |
| **External outcome** | boundary | Maintainers, clients, institutions and operator life supply verdicts the stack cannot self-certify. | — |

## Causal mechanisms

| Cause | Mechanism | Effect | Status | Witness |
|---|---|---|---|---|
| Operator world | `expresses` | Operator turn | observed | operator-authored turns; consent boundary in F10 |
| Operator turn | `is-read-by` | 象 | implemented | xiang-elephant lexicon entry and stored turn analyses |
| Evidence store | `is-retrieved-by` | 驴 | implemented | lu-donkey lexicon entry |
| 驴 | `supplies-context` | 象 | implemented | REPL loop 驴 → 象 |
| Pattern library | `suggests-reading` | 象 | implemented | operator-turn pattern retrieval receipts |
| 象 | `types-action-request` | 狗 | implemented | intent-marked replies and action turns |
| 狗 | `proposes-transition` | 馬 | implemented | REPL loop 狗 → 馬 |
| 馬 | `licenses-continuation` | Agency | implemented | gated handoff and review paths |
| Agency | `records-event` | Evidence store | implemented | I-evidence-per-turn and Agency evidence writes |
| Agency | `executes-phases` | Proof path | partial | proof-path pattern; per-commit receipts exist, but coverage is not universal |
| Proof path | `commits-witness` | Evidence store | partial | PSR/PUR and mission receipts |
| Evidence store | `updates-work-facts` | Giraffe | partial | Giraffe reads missions/tickets; live outcome feedback remains incomplete |
| Evidence store | `updates-causal-belief` | Cascade Live | partial | Cascade Live packets exist; end-of-run update contract remains open |
| Giraffe | `supplies-ready-frontier` | War Machine | partial | priority reader exists; stop-the-line reachability findings remain |
| Cascade Live | `supplies-predicted-effects` | War Machine | hypothesised | M-cascade-live-causal specifies the contract; closed-loop witness absent |
| Operator world | `supplies-wants` | War Machine | partial | focus relation slot exists; reviewed runs often record it absent |
| War Machine | `selects-policy` | 狗 | partial | full-loop runs exist; reliable self-directed operation is not yet established |
| Evidence store | `supplies-treatment-outcome-data` | 象-2000 | hypothesised | pattern/code receipts proposed; no estimator run |
| 象-2000 | `updates-pattern-effects` | Cascade Live | hypothesised | proposed in operator conversation; no implementation |
| Cascade Live | `submits-causal-model` | DiagramProver | partial | DiagramProver D1 exists; FUTON-wide model has not been submitted |
| DiagramProver | `bounds-claim` | Capability proof | partial | F4 D1 receipts; D2/D3 remain registered |
| Proof path | `supplies-certificate` | Capability proof | partial | current F1-F12 certificates; not every change follows a complete path |
| Compute substrate | `carries-workload` | Mathematics formalisation pipeline | implemented | zone services and APM ground-control runs |
| Mathematics formalisation pipeline | `supplies-formal-closures` | Capability proof | implemented | F1 APM certificates and checked Lean corpus |
| Compute substrate | `carries-workload` | Research-corpus mining | implemented | F2 Zone corpus harvest and serving probe |
| Research-corpus mining | `supplies-queryable-corpus` | Capability proof | partial | F2 harvest counts exist; continuous demand-shaped mining remains open |
| External outcome | `supplies-independent-verdict` | Capability proof | observed | maintainer/client/operator-granted certificates in F3, F9 and F10 |

## Capability links

| Mechanism node | Enables capability claims | Current status |
|---|---|---|
| Agency | F6 | actualised |
| Evidence store | F5, F12 | partial |
| War Machine | F3, F8 | partial |
| DiagramProver | F4 | partial |
| Capability proof | F7, F12 | partial |
| External outcome | F3, F9, F10 | actualised |
| Giraffe | F8 | unrealised |
| 象-2000 | F5, F7, F8 | unrealised |
| Mathematics formalisation pipeline | F1 | actualised |
| Research-corpus mining | F2 | partial |
| Compute substrate | F11 | actualised |

## Lexicon completeness

The canonical lexicon contains **255** identities. The generated inventory classifies all of them exactly once: **19 causal-core**, **143 actualised-support**, **69 partial-support**, **10 unrealised-support**, and **14 retired-context**.

Capability nodes without a direct mechanism link: **none**. This is deliberately reported rather than silently treated as complete.

The check fails on an omitted or duplicate lexicon identity, an unknown edge endpoint, a witnessless edge, an actualised edge through an unrealised node, or an unrecognised actuality/status class.

## Proof-path receipt

- **clock-in:** Joe requested continued lexicon-first development.
- **observe:** canonical F1-F12 proof; 255-entry lexicon; feature docs and code locators carried by lexicon entries
- **propose-claim:** An exhaustive identity check plus explicit core mechanisms distinguishes causal explanation from mere inventory.
- **apply-change:** Add this model, checker, generated coverage inventory and rendered projection.
- **verify:** Checker validates endpoints, witnesses, actuality consistency, F1-F12 coverage accounting and all 255 lexicon identities.
- **invariant-check:** Generated artifacts reproduce byte-for-byte; no lexicon term is silently omitted.
- **proof-commit:** Canonical model, exhaustive inventory, checker and renderer committed together; projection committed in futon3.
- **clock-out:** Completeness check passes and the operator-visible projection is ready.
