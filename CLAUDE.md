# CLAUDE.md — North American Commercial Property Broker Workbench (Haskell)

## Project

North American Commercial Property Broker Workbench — the **Haskell backend / engine**.
This is a clean rebuild in its own folder. The legacy project is a sibling directory
and must not be modified from here.

## User Profile

- **Beginner to Haskell.**
- **Deep commercial property insurance domain expert.**
- Explain every design decision in **plain insurance terms** first (what it means on a
  slip, a binder, an SOV, a tower), and only then in Haskell terms. When introducing a
  Haskell concept (`newtype`, `Maybe`, `Either`, type class), say what it is in one
  sentence and why it is the right tool here.

## Domain Rules

Model North American commercial property concepts strictly. Do not collapse concepts
that a broker would keep separate.

- **Statement of Values (SOV):** a schedule of locations. Each location carries its own
  address, COPE-style attributes, and values. Keep location-level and schedule-level
  totals distinct.
- **TIV (Total Insured Value):** always broken into its components, never a single number:
  - Building
  - BPP (Business Personal Property / contents)
  - Business Income / Extra Expense (BI/EE)
  - TIV = Building + BPP + BI/EE, computed, never stored independently of its parts.
- **Perils:**
  - AOP (All Other Perils)
  - Named Windstorm
  - Earthquake
  - Flood
- **Deductibles and sublimits** must support **both** forms, per peril:
  - Flat amount (e.g. $50,000 per occurrence)
  - Percentage (e.g. 5% of TIV at the affected location, with an optional minimum/maximum)
  - Sublimits (e.g. Flood $5,000,000 annual aggregate) are limits inside the program
    limit, not additions to it.
- **Layered & Shared Property Towers:**
  - Layers have an **attachment point** and a **limit** (e.g. $10M xs $5M).
  - Shared/syndicated layers are filled by **carrier quota-share lines**
    (each carrier's participation as a percentage of the layer).
  - Quota-share lines on a layer must sum to 100% when the layer is fully placed;
    report any shortfall or overage explicitly.
  - **Surplus lines taxes and stamping fees** are state-driven and applied to premium
    on non-admitted placements. They are separate line items, not folded into premium.
  - **Commissions** (broker commission, and any carrier/MGA fees) are separate line items
    and calculated on the correct base (premium before taxes/fees unless stated otherwise).
  - Keep a clear distinction between: layer premium, carrier share of premium,
    taxes/fees, commission, and total amount due.

## Numeric Safety

- **Never use `Float` or `Double`** for money, limits, deductibles, rates, or percentages.
  No exceptions, including in tests and examples.
- Always use **`Data.Scientific`** (from the `scientific` package) for these values.
- Wrap numbers in descriptive `newtype`s (e.g. `Money`, `Rate`, `Percentage`) so a limit
  cannot be accidentally used as a rate.
- Define rounding rules in one place (premium and tax rounding conventions), never ad hoc.

## Code Style

- **GHC2021** language edition (set in the `.cabal` file).
- **Explicit `do`-notation.** Prefer it over clever monadic combinators.
- **Descriptive record fields** (e.g. `locationBuildingValue`, not `lbv`). Prefix fields
  with the type name to avoid clashes.
- **Top-level type signatures on every function**, including helpers.
- **Beginner-friendly code:** avoid operator soup, point-free golf, lens-style libraries,
  and heavy type-level tricks (no GADTs, type families, or DataKinds unless I explicitly
  approve them). Prefer small, named functions and plain pattern matching.
- Add a short comment above each domain function explaining it in insurance terms.
- Make invalid states hard to build: smart constructors that return `Either` with a
  readable validation error.

## Workflow

- **Always run `cabal build` and `cabal test` before finishing any coding turn.**
  Report the actual result; if either fails, say so and show the output.
- Do not write application code beyond what the current approved step requires.
- Propose structure/design changes and get approval before large refactors.
- Do not touch the legacy sibling project.
