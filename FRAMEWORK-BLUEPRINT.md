# A Clojure framework for financial operations

**Design proposal, not a shipped API.** Start with one question: can we replace a scan of
receipts with a running total without changing a single reservation decision? The answer
requires a business definition, an executable reference, a relationship between two data
representations, and a measurement. It does not require the business author to choose an array.

This blueprint extends the approach in [layout-descent](README.md). Today the repository
analyses Clojure source and measures JVM layouts for **read-only nested maps**. The domain
compiler, write paths, proof integrations and native targets below are proposed work. The
[worked example](#worked-example) runs with Clojure alone.

## Organize by financial responsibility

A **domain capsule** is a namespace, or a small group of namespaces, that owns facts and the
operations allowed to change them. Its public surface is typed queries, commands, replies and
published events. A caller never gets a mutable balance array or writes another domain's table.

| Owner | Owns | Does not decide |
| --- | --- | --- |
| `desk.money` | Currency, scale, rounding rules and exact arithmetic | When to round a particular invoice |
| `desk.agreements` | Effective-dated eligibility, netting sets and haircuts | How to store a scenario matrix |
| `desk.pricing` | Instruments, cash flows and prices for a named market snapshot | Which counterparties can offset losses |
| `desk.risk` | Scenario aggregation, margin and numerical accuracy policy | Whether a balance is still available at commit |
| `desk.collateral` | Limits, receipts, reservations and retries | Ledger posting internals |
| `desk.ledger` | Balanced postings, journal identity and reversals | The trade's pricing model |
| `desk.settlement` | Lifecycle, confirmations, recovery and reconciliation | Rewriting a posted journal entry |

A small application might use this tree. Start with one namespace per owner and split only
when different parts change independently.

```text
src/desk/money.cljc
src/desk/collateral/model.cljc      # public declarations, private logical relations
src/desk/collateral/api.cljc        # callers depend on this, not a provider
src/desk/adapters/postgres.clj      # conditional commit, receipts, outbox
src/desk/adapters/http.clj          # auth, decoding, validation, error mapping
specs/collateral.allium             # reviewed intent and open questions
profiles/checks/collateral.edn      # finite scopes, schedules, negative cases
profiles/workloads/collateral.edn   # read/write mix, skew, budgets
profiles/providers/collateral.edn   # candidate representations and targets
test/desk/collateral/replay_test.clj
```

Keep generated code and machine-produced evidence separate from authored namespaces. Do not
require a solver, a Vis session or an optimizer to serve a request. Pin the selected provider
at build or deployment time; never run a layout search on a live request.

## Give each kind of declaration a job

| Form | Question it answers | Example |
| --- | --- | --- |
| Type | Which values and units are meaningful? | USD cents, not an unlabelled decimal or an account ID |
| Shape | What are the axes, keys, measures and missing-value rules? | One receipt per `(account, request-id)` |
| Query | What value follows from the facts? | Sum accepted amounts; an empty sum is zero |
| Rule | Which outcome applies, and how are ties handled? | Existing receipt takes precedence over a fresh credit check |
| Command | What changes together, and what is returned? | Insert one receipt and return it, or reply without writing |
| Effect | What work is requested outside the transaction? | Deliver a notice keyed by the committed receipt |
| Invariant | What holds in every reachable state? | Held amount never exceeds the account limit |
| Law | How do executions or expressions relate? | Replaying an identical request preserves state and reply |
| Provider | How are operations implemented? | Scan a map, maintain a total, or build a columnar snapshot |
| Evidence | What justifies substituting this provider? | A checked proof, a bounded search, or named replay tests |

Use the smallest language suited to each operation. A transfer can expand to equal and
opposite postings in the **same commodity**; a fee must have a destination. A decision table
can require exactly one matching row, or ordered priority with an explicit default. An
instrument can compose dated cash flows. A lifecycle can enumerate legal transitions.
Do not force all four into a generic rule engine.

## Worked example

Policy for this example: one currency, immutable nonnegative limits, positive whole-cent
requests, no releases, and a request ID scoped to an account. Persist declines as well as
acceptances. A matching retry returns the original receipt even if capacity would now be
insufficient. A different amount for the same key is a conflict, not a new request. Unknown
accounts and invalid amounts are rejected at the boundary, not treated as credit declines.

The next form is **proposed data**, not a macro to install. It illustrates the canonical
representation after reading a domain namespace. Symbols are bound variables; operators
come from a closed vocabulary. No arbitrary `eval`, clocks, database calls or host predicates.

```edn
{:model/version 1
 :domain :desk.collateral
 :types {Account :keyword RequestId :keyword
         Cents [:integer {:min 0}] PositiveCents [:integer {:min 1}]}
 :inputs {limits [:map Account Cents]}
 :relations
 {receipts {:key [:account :id] :initial []
            :fields {:account Account :id RequestId :amount PositiveCents
                     :outcome [:enum :held :declined]}}}
 :queries
 {held {:args [a Account] :returns Cents
        :expr (sum [r (where receipts {:account a :outcome :held})]
                   (:amount r))}}
 :commands
 {reserve
  {:args [a Account id RequestId n PositiveCents]
   :requires [(contains? limits a)]
   :returns [:or [:row receipts] [:= :id-conflict]]
   :writes [receipts]
   :step (if-some [old (lookup receipts [a id])]
           (reply (if (= n (:amount old)) old :id-conflict))
           (let [fits (<= (+ (held a) n) (get limits a))
                 row {:account a :id id :amount n
                      :outcome (if fits :held :declined)}]
             (commit (insert receipts row) (reply row))))}}
 :laws
 {within-limit {:kind :state
                :claim (forall [a (keys limits)] (<= (held a) (get limits a)))}
  retry {:kind :replay :command reserve :same [:state :reply]}}}
```

A step takes explicit inputs, state and arguments and returns a new state, a reply and, if
needed, effect intents. `reply` alone preserves state. `commit` describes a single logical
transition. `retry` compares the result of one call with the result of applying that same
call again to the first result's state. It does not demand that a notification be sent twice.

### Executable reference

This standalone JVM Clojure sketch makes the intended semantics testable before a compiler
exists. The eventual interpreter should read the declaration above, not maintain a second
handwritten definition. Here `limits` and the initial state are trusted fixtures; adapters
must validate them when importing data. No effects are needed, so each step returns a pair.

```clojure
(ns desk.collateral.example)

(defn held [receipts account]
  (reduce +' 0 (for [[_ r] receipts
                     :when (and (= account (:account r)) (= :held (:outcome r)))]
                 (:amount r))))

(defn reserve [limits receipts [a id n]]
  (when-not (and (keyword? a) (contains? limits a) (keyword? id)
                 (integer? n) (pos? n))
    (throw (ex-info "Invalid reservation" {:account a :id id})))
  (if-let [old (get receipts [a id])]
    [receipts (if (= n (:amount old)) old :id-conflict)]
    (let [fits? (<= (+' (held receipts a) n) (get limits a))
          r {:account a :id id :amount n :outcome (if fits? :held :declined)}]
      [(assoc receipts [a id] r) r])))

(let [step (partial reserve {:a 100 :b 70})
      [s1 r1] (step {} [:a :x 70])
      [s2 r2] (step s1 [:a :y 70])
      [s3 r3] (step s2 [:b :x 70])]
  (assert (= [:held :declined :held] (mapv :outcome [r1 r2 r3])))
  (assert (= [s3 r1] (step s3 [:a :x 70])))
  (assert (= [s3 r2] (step s3 [:a :y 70])))
  (assert (= [s3 :id-conflict] (step s3 [:a :x 71])))
  (assert (= [70 70] (mapv #(held s3 %) [:a :b])))
  (assert (= :held (:outcome (second (step s3 [:a :z 30]))))))
```

Save that block as `example.clj` and run `clojure -M example.clj`. The retry of `:a/:x`
is the important case: only 30 cents remain, yet the 70-cent retry must still return `:held`.
A check of the final total alone would miss a wrong reply.

## Compile one model, not several handwritten descriptions

1. **Resolve and type-check.** Bind names and units, reject missing keys and undefined
   operators, and distinguish unbounded money from machine storage. Require explicit policies
   for absent rows, duplicates, empty reductions, FX sources and rounding stages.
2. **Normalize.** Expand domain constructs into typed expressions, relational queries,
   guarded transitions, replies, effects and laws. Retain the source location and stable rule
   ID on each node. A table with ordered priority must retain that order.
3. **Derive dependencies.** For `reserve`, the lookups read one receipt and one limit;
   `held` reads every accepted receipt of the account. A fresh insertion invalidates that
   account's total. The read set is larger than the write key; this matters for isolation.
4. **Interpret.** Run the normalized form against plain immutable data. Emit Malli boundary
   schemas and optionally supported Typed Clojure types. Neither replaces behavioural laws.
5. **Lower independently.** Generate check models and candidate implementations from the same
   resolved nodes. A backend reports supported nodes, abstractions, assumptions and omissions.
   Unsupported required properties block acceptance. A timeout is not a pass.

Keep profiles separate from meaning. Here is a proposed input to the compiler, **not** a
layout-descent plan. The check scope is deliberately tiny; it must never become a production
limit or train the performance search.

```edn
{:check {:limits {:a 100 :b 70} :ids [:x :y] :amounts [30 70 71]
         :workers 2 :failures [:after-commit-before-reply]}
 :workload {:accounts 100000 :receipts-per-account [0 1 32 1024]
            :read-write-ratios [1 10 100] :hot-account-fraction 0.01 :seed 7}
 :providers [{:id :reference :layout :map-scan}
             {:id :snapshot :layout :dense-columns :target :jvm}
             {:id :live :layout :maintained-total :target :jvm}]}
```

## Check the failure modes separately

| Question | Tool or technique | Negative case the check should expose |
| --- | --- | --- |
| Is the proposed index lossless? | Alloy, with finite account and request sets | Index by request ID alone; `:a/:x` and `:b/:x` collide |
| Do all schedules respect the limit? | Recife/TLC, with explicit worker steps | Both workers read 100 available; both commit 70 |
| Can an implementation preserve a sum? | Dafny or Java with OpenJML | Replace exact addition by unchecked wrapping addition |
| Does the provider preserve observations? | Replay against the Clojure reference | Recheck the limit before a retry and return a wrong decline |
| Does recovery match the protocol? | Integration test against the real adapter | Drop the reply after commit and repeat the same request |

Model the **broken** read/check/write sequence first. Require a trace that violates the limit.
Then model a version check and retry, using the same scope. Declaring the whole action atomic
from the outset would hide the race. A finite search covers only its reported bounds. A
safety check also does not prove that a retry eventually succeeds under contention.

In production, serialize updates per account or conditionally advance an account version in
the same transaction that writes the uniquely keyed receipt. On conflict, re-read and retry
the complete decision. A unique receipt key alone cannot prevent two **different** requests
from spending the same capacity. If an event is needed, persist its intent in that transaction
and deduplicate delivery by stable ID. A local commit cannot guarantee an external effect ran once.

## Make representation changes accountable

For each candidate define a projection from physical state to the public logical state.
For the live provider, require `totals[slot(a)] = held(receipts, a)` for every account.
Slots must be distinct, every committed receipt must be recoverable, and a rejected or
replayed command must not increment the total. Check initialization, then every transition:

```text
reference(project(p), command) = (s2, reply, intents)
provider(p, command)           = (p2, actual-reply, actual-intents)
require project(p2) = s2, actual-reply = reply, actual-intents = intents
```

A read-only snapshot implements a **query contract**, not the whole command interface.
Bind it to a snapshot version. Never approve a live reservation from a stale projection.
For `long` cents, validate the bounds of inputs and prove admission using `n <= limit - held`
under `0 <= held <= limit`. Otherwise use exact arithmetic or an explicit fallback. Rejecting
an otherwise valid request on overflow is not equivalent to the reference.

A Dafny proof applies to the implementation it verifies, not a separately generated dtype-next
loop. OpenJML can check a generated Java method under stated preconditions. For either path,
record what is trusted: the translation from the domain form, the compiler, runtime, packing
code and transaction adapter. Keep tests for these boundaries.

### A second operation: scenario risk

For one netting set, take `quantity[instrument]` and `scenarioLoss[instrument, scenario]`
in common reporting units. The decision is `max_s(sum_i(quantity[i] * scenarioLoss[i,s]))`.
Specify complete price coverage and a nonempty scenario axis. The provider may fuse the
product and sum without materializing an instrument-by-scenario result.

It **may not** move `max` inside the sum. With unit quantities and loss vectors `[10, -10]`
and `[-10, 10]`, the specified answer is zero; summing separate worst losses gives 20.
Likewise, exact addition permits regrouping only if the physical arithmetic supports it.
Floating-point reductions need an explicit order or an accepted error policy; rounding each
position is not generally equivalent to rounding the portfolio. A law permits an optimization
only in the domain where it was established.

## Select providers by measurement

Start with the existing [risk plan](examples/risk/plan.edn) to see how levels, patterns,
orders and workload weights fit together. For collateral, project a committed snapshot to
`account → request-id → held-cents`, excluding declines. The projection is sufficient for
`held`, not for replaying commands. Use only supported key, leaf and fold combinations.

Compare the map scan with a packed JVM snapshot and a direct primitive-array baseline.
Charge for converting IDs to slots, filtering, packing, building indexes, retaining memory
and rebuilding. For mutable candidates measure writes, contention, recovery and tail latency
separately. Repeat near-ties. Try a ClojureNative/C++ provider only after fixing cross-runtime
numeric and serialization semantics. Native execution is a candidate, not an assumption of speed.

Record the model and provider hashes, tool versions, proof obligations and assumptions, finite
scopes, failed traces, replay corpus, workload, hardware and measured spread. Reject semantic
failures before timing. A fast provider cannot substitute for a missing required proof. Keep
the current repository's `accept` as the sole writer of accepted layout plans and emitted code;
provider selection and write benchmarks are new work, not extra effects of analysis commands.

## Adopt it in an existing codebase

- **Discover.** Run `facts`, `flow` and `schema` against the existing source. Use Allium
  `/distill` to describe observed behaviour and `/elicit` to resolve intent. Attach source
  references and unresolved questions, not inferred permissions or transaction guarantees.
- **Review.** A proposed Vis extension imports a reviewed rule as a namespace patch. Show
  translated, ambiguous and unsupported clauses. After promotion the Clojure declaration owns
  executable semantics. Later spec or code changes produce a diff, not a silent rewrite.
- **Check.** Link Allium obligation IDs to replay tests. Present counterexamples as concrete
  command sequences with intermediate state and replies. Preserve minimized failures as tests.
- **Deploy gradually.** Shadow a read-only provider against the existing implementation on the
  same versioned snapshot. Compare outputs before switching reads. Never shadow a money-moving
  command by performing its external effects twice. Keep the prior provider available for rollback.

### First deliverable

One `reserve` declaration, one reference interpreter and one maintained-total provider.
Demonstrate the two-account index collision, the two-worker overspend, a lost reply and a
near-overflow case. Keep a test that intentionally breaks each implementation assumption.
Publish the check results next to a workload comparison. Add a second backend only once a
reviewer can trace one failed check from a concrete receipt back to its source rule.

## Design references

- [Allium](https://github.com/juxt/allium) and [Allium Tools](https://github.com/juxt/allium-tools): behavioural specifications and test obligations.
- [Relic](https://github.com/wotbrew/relic) and [Cozy](https://github.com/CozySynthesizer/cozy): maintained queries and representation synthesis.
- [Recife](https://github.com/pfeodrippe/recife) and [Alloy](https://alloytools.org/): finite transition and relational checks.
- [Truss](https://github.com/finiteloop/truss), [Dafny](https://dafny.org/) and [OpenJML](https://www.openjml.org/): provider contracts and implementation verification.
- [dtype-next](https://github.com/cnuernber/dtype-next) and [ClojureNative](https://github.com/clojurenative/clojurenative): candidate execution targets.
