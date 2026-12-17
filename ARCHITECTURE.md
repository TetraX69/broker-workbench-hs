# Broker Workbench Engine: Architecture Map

A guide to the code for someone who knows commercial property insurance well and Haskell not yet. Every module is explained in insurance terms first, then in Haskell terms.

See also: [`API.md`](API.md) for the HTTP interface, and [`CLAUDE.md`](CLAUDE.md) for the house rules (exact numbers, naming, explicit `do`, type signatures everywhere).

## 1. The big picture

```
 React front end  ──HTTP/JSON──►  Workbench.Api  ──►  pure engine modules  (all the insurance rules)
                                   (counter)            Money, Layer, Line, Signing, Pricing, Tax,
                                                        QuoteTotal, ClaimRecovery, PostBind, Gates ...
```

* **The engine is pure.** In Haskell terms, a *pure function* always gives the same answer for the same input and touches nothing else: no database, no clock, no network. Every premium, deductible, tax and recovery is worked out by pure functions, which is why they are easy to test (1,280+ tests) and why the same inputs always reproduce the same invoice to the cent.
* **The HTTP layer is thin.** `Workbench.Api` and its helpers read a JSON request, call the engine, and write the answer. No insurance rule lives there.
* **The server keeps nothing between calls.** Where one step needs the result of an earlier one (a claim erodes an aggregate; an endorsement changes what is in force), the client sends the state back in. This is a choice: it keeps the engine simple, and the database can come later without changing a single rule.
* **Numbers are exact.** Money, limits, rates and percentages are never `Double` or `Float`. They are `Scientific` (an exact decimal) wrapped in `Money` or `Percent`, so a limit can never be used as a rate by accident. `Percent 25` means 25%, not 0.25.
* **Refusals are data.** A rule that says no returns a `Left` with a readable reason (Haskell: `Either`, "either a refusal or an answer"). Nothing crashes, and several reasons can come back at once.

## 2. How to read a Haskell module here

| You see | It means |
|---|---|
| `newtype Money = Money {...}` | A labelled wrapper around a number, so a premium and a rate cannot be mixed up. |
| `data X = A \| B \| C` | A fixed list of choices, such as `Peril = AOP \| NamedWindstorm \| ...`. The compiler makes sure every choice is handled. |
| `Maybe a` | "There may or may not be one": an optional deductible maximum. |
| `Either e a` | "Either a refusal `e` or an answer `a`". Smart constructors (`mkLine`, `mkLayer`...) return this, so an invalid slip cannot be built. |
| a module's export list | What the rest of the code is allowed to touch. `Line` keeps its fields private, so "signed never exceeds written" cannot be broken from outside. |
| the comment above a function | The insurance meaning of that function. Start there. |

## 3. Folder map

```
app/Main.hs                 Starts the server; reads PORT, HOST, CORS_ORIGINS, ACCESS_CODE
src/Workbench.hs            One import that brings in the whole engine
src/Workbench/              The engine (this document)
test/                       One spec file per module, plus golden tests from the build document
test/fixtures/sov/          Sample SOV files (messy headings, total rows, and so on)
API.md                      The HTTP interface
```

## 4. The modules, grouped by the work they do

### Foundations: numbers and names

| Module | In insurance terms | Haskell notes |
|---|---|---|
| `Money` | Money and percentages, exact to the cent. Rounding is defined once: **nearest cent, halves away from zero**. Splitting an amount between carriers never loses or invents a cent (`splitMoney`; the largest line takes any leftover cent). | `Money` and `Percent` wrap `Scientific`. |
| `Currency` | The account currency (USD, GBP, EUR, CAD, AUD, JPY, CHF, SGD). Nothing is ever converted: a mixed-currency programme shows "mixed, not converted". | |
| `Identifiers` | The references that never change: client `SC-000031`, placement `SC-000031-P02`, MRC `SC-000031-P02-M01`, line, endorsement. | One `newtype` per kind of reference. |

### The Statement of Values

| Module | In insurance terms |
|---|---|
| `Sov/Fields` | The columns an SOV can have and the many names clients give them ("Business Income Value", "BI Limit" and "Rents / BI" are all Business Income). Also says which columns belong to Building, BPP and BI/EE. |
| `Sov/Import` | Reads a client's file: finds the real heading row under title rows, maps headings, drops TOTAL rows, and says what it did. CSV only for now. |
| `Sov/Types` | A location as imported, with its row number so every warning can say "row 14 of your file". |
| `Sov/Tiv` | **TIV = Building + BPP + BI/EE**, always computed from its parts, never stored on its own. A blank optional column counts as zero (with a warning); text like "TBC" leaves that location out of the total (with a warning). Checks the schedule total against the client's own total and names the missing columns if they differ. |

### The placement: layers, lines, signing, price

| Module | In insurance terms |
|---|---|
| `Layer` | One slice of the tower: **limit, attachment, type** (Primary, Excess of Loss, Quota Share, Deductible Buy-Down) and slice share. "$25M xs $25M". Layers of the same type and slice are alternatives (two competing leads) and their orders may not total over 100%. A quota share may run alongside an excess stack without double-counting the limit; two excess layers may not overlap. The **effective limit** is limit × slice share (20% of $50M = $10M). |
| `Line` | One carrier's share of one MRC: **written** share, **signed** share, firm or indication, valid-until. The rule *signed is never more than written* lives here, with private fields so nobody can bypass it. A line from an electronic quote (**API channel**) has locked commercial terms; an insurer's reply or decline is the only thing that changes them. |
| `Signing` | Signs the lines down to the firm order, pro rata to what each wrote. A hand-typed signed share stays as typed. Reports whether the MRC is signed to its order, and the capacity secured (indications do not count). |
| `Pricing` | The money flow for one MRC: premium at 100% → each carrier's share → brokerage → earnings (brokerage, a fee, or capped brokerage). **Rate on line** = layer premium ÷ effective limit. Any leftover cent goes to the largest signed line so the lines reconcile. |
| `Pricing/Renewal` | Renewal rate change: expiring and renewal rate per $100 of TIV, the **flat-rate premium** (expiring premium scaled to the new TIV), and the bridge `expiring + exposure change + rate change = renewal`. |

### Perils, deductibles and tax

| Module | In insurance terms |
|---|---|
| `Peril` | The perils (AOP, Named Windstorm, Earthquake, Flood, Convective Storm) and **sublimits** (per occurrence or annual aggregate). A sublimit sits *inside* the programme limit; it never adds to it. Tracks how much of each aggregate and of the overall policy aggregate a policy year has used; a renewal starts with full aggregates. |
| `Deductible` | Flat ($100,000 per occurrence) or percentage (5% with minimum and maximum). Percentages are worked **per unit, per location** (Building, BPP, Time Element each separately; never summed across undamaged locations), on either the individual unit or the combined location TIV, with the min/max applying per unit-location or per occurrence. |
| `Tax` | **Surplus lines tax and stamping fees**, kept as separate lines, never folded into premium. A table of states (FL, TX, CA, NY, IL) with effective dates; the right schedule is the latest one in force on the inception date. The NRRA **home-state rule**: the whole tax goes to one filing state, not split by TIV. Each tax line says whether its base is premium only or premium plus taxable fees (Illinois' fire marshal tax is premium only). |

### The quote and the money owed

| Module | In insurance terms |
|---|---|
| `QuoteTotal` | The one-page answer: **gross placed premium + fees + taxes/stamping = gross total payable by the insured**, then brokerage/earnings, then what each market is owed. Fees say whether they are taxable and who they are payable to (broker, carrier, MGA, a named carrier). Capped brokerage allocates the capped total across carriers pro rata. The check *net to markets + taxes + fees + earnings = gross total payable* is built in. |
| `QuoteTotal/InForce` | The same quote built from a policy as it stands after endorsements, so a mid-term change flows into a new quote with no re-keying. |
| `Render/Invoice` | Lays the reconciled quote out as print-ready HTML or Markdown. The **client invoice** hides brokerage and earnings; the **internal statement** adds broker earnings and the per-carrier remittance. It recalculates nothing; it only formats figures the engine already worked out. HTML-escapes everything. |

### Claims

| Module | In insurance terms |
|---|---|
| `ClaimRecovery` | The claim waterfall. Gross loss → **deductible** → **sublimit** → **programme limit** → **overall policy aggregate** → **tower, ground up** (anything above the top or in a gap is uninsured) → **split across markets** by signed share. If a layer is signed under 100%, each market still pays its share of the full loss (several liability) and the rest is an unplaced retention. A multi-peril event applies the single highest deductible (or each separately, by wording). It proves `deductible + cuts + uninsured + unplaced + market recoveries = gross loss` to the cent. |

### Governance: who may do what, and when

| Module | In insurance terms |
|---|---|
| `Permissions` | Roles (Broker, Account Executive, Account Manager, Compliance, Read-only), the actions each may do, and one rule that is fixed (a Broker can never create an MRC). The single place that answers "may this person do that?". |
| `Sanctions` | Screening status of the broker and insured (not screened, no match, potential match, cleared, confirmed). A potential match raises a review task for Compliance. |
| `Gates` | The checkpoints. **Mark Final** (every MRC signed to its order, orders within 100%, something signed, and sanctions screened with no open or confirmed match). **Peer review** by a second person. **Bound confirmation** (grid Final, peer review done, screened and clear, something signed). **Change after Final** (needs a reason; raises the *Changed after Final* flag; a second qualified user clears it; refused once Bound). |
| `PostBind` | After bind, every change is an **endorsement** (limits, slice share, carrier change, premium, extension, cancellation...) with its own peer review and agreement basis. What was bound is never overwritten. |
| `PostBind/InForce` | What is in force *now*: as bound plus the agreed endorsements, oldest effective date first. Premium and earnings in force, effective limit, slice-share history, and the split of each endorsement premium across the lines. Withdrawing a confirmation puts the figures back by itself. |
| `Validation` | One error type that wraps every module's refusals, with the plain-English message for each, and the difference between a **refusal** and an **amber note** that blocks nothing (such as an Excess of Loss attaching at nil). |

### The HTTP layer

| Module | What it does |
|---|---|
| `Api` | The counter: routes, request readers, reply writers, CORS, server start-up. Handlers are `Value -> Either [Text] Value` (a JSON request in, a refusal list or a JSON answer out), which is why they test without a network. |
| `Api/Json` | The "keying" layer: JSON numbers → exact `Money`/`Percent`; words such as `"lead"` or `"flood"` → engine types; and the reverse. Shared readers for lines, layers and users. |
| `Api/Gates` | The governance endpoints: final-check, change-after-final (and clearing the flag), api-reply. |
| `Api/PostBind` | The endorsement endpoint. Replays the client's list of steps through `PostBind` and returns the in-force figures and the open tasks. |
| `Api/Access` | The shared access code in front of `/api/...`, compared in constant time. A door key, not a sign-in. |

## 5. Where to look when you want to change something

| You want to... | Start in |
|---|---|
| Add or change a state's surplus lines tax rate | `Tax` (the table of states and effective dates) |
| Recognise another SOV column heading | `Sov/Fields` |
| Change who may mark Final / confirm bound | `Permissions` (the default grid), then `Gates` |
| Change what blocks Mark Final or Bound | `Gates` (`finalBlocks`, `bindContextBlock`) and its message in `Validation` |
| Change how a claim is split | `ClaimRecovery` |
| Change a percentage deductible rule | `Deductible` |
| Change a plain-English message | `Validation` (`explain...` functions) |
| Add a field to a request | The reader in `Api` / `Api/Gates` / `Api/PostBind`, then document it in `API.md` |
| Add an endpoint | `routes` in `Api`, a handler, a test in `test/ApiSpec.hs`, and `API.md` |

## 6. Testing

* Run `cabal build` and `cabal test` before finishing any change (the house rule). Both must be clean, with no warnings.
* Each module has a spec file in `test/` named after it (`GatesSpec.hs`, `TaxSpec.hs`...). `ApiSpec.hs` drives the whole HTTP application in memory, with no network.
* `PlacementGoldenSpec` and the SOV golden table check the engine against the worked examples in the build document (Appendices B and C), to the cent.
* Mutation habit: after a change, deliberately break the rule (flip a comparison, drop a check) and confirm a test fails. A rule no test notices is not yet pinned down.

## 7. Known limits

* **No sign-in.** The access code is one shared key; the caller supplies the user (id, name, role) in each request and the engine trusts it.
* **Default permission grid only.** Requests cannot supply their own.
* **No storage.** The client holds the state between calls.
* **Tax rates are seeded.** They are in code, with effective dates, until they move to configuration or a database.
* **CSV only** for SOV import. No Excel, geocoding, or construction/sprinkler normalising yet.
* **No lockout** after wrong access codes; put the server behind a rate-limiting proxy.
* Confirming an **endorsement** has its own sanctions check (open or confirmed match blocks); it does not yet require "screened".
