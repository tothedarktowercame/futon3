# Twenty short patterns, three layers (draft for correction, 2026-12-04)

Joe, 2026-12-04: "if we could write it all down succinctly as 20 flexiargs that have a
very tight almost haiku-like shape that describe what the system does when it runs, we
could always refactor or grow the total number ... that's the nature of a cascade." And:
"if it really is 20 patterns, we could have 60 'instantiations' or 'instances' across the
three layers. The paper will focus on the WM side, but even so it might be useful to think
at the full 3 x 20 scale as we think about what Cascade Live represents."

This file is one draft to be corrected in one pass. It is not yet twenty library files.

- **Whose words.** The four lines of each pattern are claude-27's compression of the long
  pattern named as its source, except B1, whose THEN and BECAUSE follow Joe's sentence
  ("we want to understand causal trends, in particular, which ones apply; and to notice
  that there are causal trends in the way the system itself develops").
- **The three layers** are the three regions of the Cascade Live page: the War Machine,
  FUTON, and the organisation layer (Triangle Cubed).
- **Instances.** Under each pattern, what stands for it in each layer. "Candidate" means I
  am guessing where it would live; "none written" means I know of nothing. I have checked
  the state of the War Machine instance only for B1. The others cite the contract
  (`futon2/docs/futon-aif-completeness.md`) and are not claims about what runs.
- **Sources.** Long forms in `futon3/library/aif/`. R18 and R19 have none. The library
  files R20 as "interoceptive tripwires"; an earlier ruling of Joe's has R20 as the final
  run certificate. That is unresolved here.

## Perceive (Cascade Live room: Notice)

### P1. One typed observation (R2, `structured-observation-vector`)
- IF the machine decides from what tools, traces and people report,
- HOWEVER reports arrive in different forms and cannot be set side by side,
- THEN put each tick's observations into one typed vector,
- BECAUSE only like can be compared with like from one tick to the next.

War Machine: the observation vector of a tick. FUTON: entries in the evidence store, typed
by kind (a turn, a commit, a test warrant). Organisation: candidate, outside work taken in
under a stated form and consent (gap G1).

### P2. Weigh the channel (R7, `evidence-precision-registry`)
- IF some sources are more reliable than others,
- HOWEVER treating them alike lets a claim outweigh a test,
- THEN keep a stated weight for each channel,
- BECAUSE how far to move depends on who is speaking.

War Machine: the per-channel precision. FUTON: a test warrant counts for more than an
agent's summary of its own work. Organisation: candidate, which records an outside party
accepts (gap G3).

### P3. Looking happens without being asked (R10, `scheduled-observer-entrypoint`)
- IF the machine is to run unattended,
- HOWEVER a scheduled tick that changes nothing still looks alive,
- THEN count a tick only when it changes something that can be observed,
- BECAUSE a green light on a stopped loop is worse than no light.

War Machine: a click that must leave a record. FUTON: Giraffe re-reads when a mission file
changes or an operator turn settles (checked 2026-12-04). Organisation: candidate, the
room "Notice".

### P4. Tripwires at the boundaries (R20 as filed, `interoceptive-tripwires`)
- IF a run passes from one phase to the next,
- HOWEVER an impossible state can be explained away by updating a belief,
- THEN check fixed conditions at each boundary, and on a trip freeze, record, park, summon,
- BECAUSE a violation is best examined while the state is still there.

War Machine: breakpoints at phase boundaries. FUTON: parks on dispatch, the injury ledger,
stop-the-line. Organisation: candidate, the room "What stays private" as a line that stops
work.

## Believe (room: Keep an account)

### B1. Which trends apply (R1, `belief-state-operational-hypotheses`)
- IF work is recorded where it is done,
- HOWEVER a record does not say which causal trends applied,
- THEN read the records as counts of where each pattern held, and as the state of each
  item of work,
- BECAUSE what held before is the best guide to what applies now, in the work and in the
  system's own development.

War Machine: the status belief over items of work runs at every click; the count per
pattern is staged, designed to be read from the shared hypergraph (R1 role draft, futon2).
FUTON: the room "What we believe about FUTON, and the evidence". Organisation: candidate,
"What the work is for": which benefits have been gained.

### B2. Move by the size of the surprise (R3, `predictive-coding-belief-update`)
- IF an observation arrives,
- HOWEVER taking it whole and ignoring it both lose something,
- THEN move the belief by the error, weighted by the channel, and keep the uncertainty,
- BECAUSE a belief that cannot be surprised cannot learn.

War Machine: the filter step on each recorded event. FUTON: a mission's status changes
when a commit ticks a row. Organisation: none written.

### B3. One number for surprise (R8, `free-energy-as-tick-scalar`)
- IF a tick produces many errors,
- HOWEVER nobody can watch them all,
- THEN give one number per tick for how surprised the machine is,
- BECAUSE a trend in one number is visible to the operator and to the machine.

War Machine: free energy per tick. FUTON: the page's counts of what is still to fill in.
Organisation: none written.

### B4. Prune what the evidence does not support (R17, `structure-learning-by-model-reduction`)
- IF counts accumulate,
- HOWEVER more evidence only sharpens the structure already there,
- THEN, away from the run, merge or drop structure the evidence does not support,
- BECAUSE some learning is forgetting.

War Machine: model reduction over learned counts. FUTON: retiring and compacting patterns
in the library. Organisation: candidate, the room "Allocate and graduate".

## Evaluate (room: Weigh)

### E1. One model, two callers (R4, `shared-kernel-predictive-forward-model`)
- IF options are scored by what they are predicted to bring about,
- HOWEVER a predictor kept apart from the live step drifts from it,
- THEN have the forecast and the step call the same dynamics,
- BECAUSE a forecast is worth what its agreement with the running thing is worth.

War Machine: the forward model. FUTON: the Lean model predicts a click before it is run.
Organisation: none written.

### E2. Score in named terms (R5, `expected-free-energy-scorecard`)
- IF each option receives one score,
- HOWEVER a bare number cannot be argued with,
- THEN compute it from named terms and keep the terms,
- BECAUSE a choice is explained by the term that decided it.

War Machine: the score of a cascade as what is wanted less what would be learned. FUTON:
Giraffe's order of work, with its stated reasons. Organisation: candidate, "Prove the
market".

### E3. Say what is wanted (R19, no long form)
- IF options are compared,
- HOWEVER with nothing stated as wanted, anything scores well,
- THEN state the preferences, and let the operator's focus set them,
- BECAUSE what is wanted is given to the machine, not inferred by it.

War Machine: the class preference, with class read from the operator's focus. FUTON: the
focus band; the benefit cards. Organisation: "What the work is for".

### E4. Look more than one step ahead (R13, `temporal-depth-beyond-greedy`)
- IF only the next step is scored,
- HOWEVER the best first step may be a poor step taken alone,
- THEN score sequences over a stated horizon,
- BECAUSE one step of lookahead is reaction, not planning.

War Machine: the horizon of H tests; policy rollout. FUTON: a mission's lifecycle phases.
Organisation: none written.

### E5. Each level its own quantities (R15, `hierarchical-and-temporal-depth`)
- IF a fast loop runs inside a slow one,
- HOWEVER one number serving two levels misleads both,
- THEN give each level its own quantities and state how they couple,
- BECAUSE the slow loop sets the target and the fast loop reports what happened.

War Machine: the outer selection and the inner click. FUTON: mission, task, turn.
Organisation: candidate, portfolio and project.

## Select (room: Choose)

### S1. Choose among named patterns (R6, `candidate-pattern-action-space`)
- IF what to do next is open,
- HOWEVER an unbounded choice cannot be scored,
- THEN choose from a bounded set of cascades built from recruited patterns,
- BECAUSE a named option can be recorded, compared and learned about.

War Machine: the cascades of a click. FUTON: the pattern library and the record of a
pattern's selection and use. Organisation: none written.

### S2. Stay within what is shared (R11, `hierarchical-budget-aware-action-selection`)
- IF several agents draw on the same resources,
- HOWEVER each choosing alone can use up what is shared,
- THEN check the budget at every level before committing,
- BECAUSE separate choices have to add up.

War Machine: the click budget. FUTON: seats, usage allocations, coordination of heavy
jobs. Organisation: "Allocate and graduate".

### S3. How firmly to commit (R14, `policy-precision-commitment-temperature`)
- IF scores are close,
- HOWEVER always taking the top repeats one path, and never committing finishes nothing,
- THEN keep a stated setting for how firmly to commit,
- BECAUSE exploring and finishing are traded against each other.

War Machine: policy precision. FUTON: how long to stay on a focus before choosing again.
Organisation: none written.

## Act (room: Act)

### A1. The act leaves a witness outside (R16, `grounded-actuation-not-reobservation`)
- IF the loop is to close,
- HOWEVER reading back one's own output is a mirror,
- THEN have the act write a witness where the model cannot fake it, and read that next,
- BECAUSE only a changed world can correct a belief.

War Machine: the commit that closes a row; the trail of marks in the hypergraph
(designed). FUTON: signed commits and the evidence store. Organisation: candidate, work an
outside party can check (gap G3).

### A2. No marking its own work (R9, `no-self-certification`)
- IF a verdict is to be issued,
- HOWEVER its maker can produce the evidence that moves it,
- THEN count only evidence the maker could not have made,
- BECAUSE independence is arranged, not promised.

War Machine: a different agent reviews. FUTON: the room "No marking its own work".
Organisation: an outside benchmark (benefit B17).

### A3. Cheap evidence does not stand for dear (R12, `two-layer-calibration`)
- IF the model's outputs shape the field it is scored against,
- HOWEVER agreement with itself accrues at every cycle,
- THEN keep consistency apart from witnessed outcomes, and let only outcomes claim value,
- BECAUSE what is cheap to collect proves less.

War Machine: the two layers of calibration. FUTON: a green test against a mission that
actually closed. Organisation: candidate, "Prove the market".

### A4. Quantities mean what their names say (R18, no long form)
- IF the machine is described in borrowed terms,
- HOWEVER a name can claim more than the computation delivers,
- THEN check each quantity against its definition,
- BECAUSE a description that cannot fail describes nothing.

War Machine: conformance to the Lean model. FUTON: the checker of the Cascade Live page's
guarantees. Organisation: none written.

## The sixty, counted

| | War Machine | FUTON | organisation |
|---|---|---|---|
| an instance named | 20 | 20 | 3 |
| candidate (a guess at where it would live) | 0 | 0 | 10 |
| none written | 0 | 0 | 7 |

The War Machine and FUTON columns are full because the contract and the page were written
against them. The organisation layer is where the sixty are mostly empty. Its three named instances are in E3, S2 and A2; ten are my guesses and seven are blank.
