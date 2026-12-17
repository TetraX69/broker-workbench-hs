# Broker Workbench Engine: HTTP API

The engine is a small JSON-over-HTTP server. It works out placements, quotes, claims and post-bind changes for North American commercial property. It keeps **no state between calls**: you send in everything it needs, and it sends back the answer (and, where the next call needs it, the new state).

All examples below are real responses from the running engine.

## Contents

1. [Running it and calling it](#1-running-it-and-calling-it)
2. [Conventions](#2-conventions)
3. [Errors](#3-errors)
4. [Endpoints](#4-endpoints): [health](#get-health) · [sov/import](#post-apisovimport) · [placement/sign](#post-apiplacementsign) · [quote/calculate](#post-apiquotecalculate) · [quote/from-inforce](#post-apiquotefrom-inforce) · [claims/recover](#post-apiclaimsrecover) · [postbind/endorse](#post-apipostbindendorse) · [placement/final-check](#post-apiplacementfinal-check) · [placement/change-after-final](#post-apiplacementchange-after-final) · [placement/api-reply](#post-apiplacementapi-reply)
5. [Shared building blocks](#5-shared-building-blocks)

## 1. Running it and calling it

Settings come from environment variables:

| Variable | Meaning | Default |
|---|---|---|
| `PORT` | Port to listen on | `8080` |
| `HOST` | Address to listen on | `127.0.0.1` (this machine only) |
| `CORS_ORIGINS` | Comma-separated web origins allowed to call from a browser, e.g. `http://localhost:5173` | any origin |
| `ACCESS_CODE` | Shared access code. When set, every `/api/...` route needs it. Blank is refused at startup. | unset (no code needed) |

```bash
ACCESS_CODE=change-me CORS_ORIGINS=http://localhost:5173 cabal run broker-workbench-hs
```

### Access code

When `ACCESS_CODE` is set, send it on **every `/api/...` request**, in either form:

```
X-Access-Code: change-me
Authorization: Bearer change-me
```

* It is a shared door key, not a sign-in. It does not say who is calling.
* `GET /health` never needs it. Browser `OPTIONS` preflight requests never need it.
* A missing or wrong code is refused with HTTP 401 (see [Errors](#3-errors)). The code is compared in constant time.
* `GET /health` tells you whether a code is switched on (`authEnabled`) so a frontend can decide whether to ask for one. It never reveals the code.

Every `POST` sends `Content-Type: application/json` and one JSON object as the body.

## 2. Conventions

* **Money, rates and shares are JSON numbers**, read exactly (no floating point). `1000000`, `1000000.00` and `1e6` are the same amount. Replies may print `60` or `60.0`; treat them as equal. Do not send money as strings.
* **Percentages are percent points**: `25` means 25%. Slice shares, written and signed shares, brokerage and deductible percentages all work this way.
* **Dates** are `YYYY-MM-DD`.
* **Rounding** is to the cent, halves away from zero, computed once per line item.
* **Currencies** are three-letter codes (`USD`, `GBP`, `EUR`, `CAD`, `AUD`, `JPY`, `CHF`, `SGD`). A quote or claim is in one currency; mixed currencies are refused rather than converted.
* **Words** (perils, layer types, roles, and so on) are matched ignoring case and punctuation. A word the engine does not know is refused with the list of words it does accept.
* **All refusals are plain English**, ready to show a user.

## 3. Errors

Every refusal has the same shape: `ok` is `false`, and `errors` is a list of messages. A refusal that has several reasons lists them all, so a screen can show the whole checklist at once.

| Status | When | Body |
|---|---|---|
| `200` | Worked. `ok` is `true`. | the reply |
| `400` | The body is not JSON, a field is missing or malformed, or the engine's rules refuse the request. | `{"ok": false, "errors": ["..."]}` |
| `401` | `ACCESS_CODE` is set and the code is missing or wrong. | `{"ok": false, "errors": ["Invalid or missing access code."]}` |
| `404` | No such endpoint. | `{"ok": false, "errors": ["There is no such endpoint."]}` |

A malformed field names where it went wrong, for example `At .lines[1]: ...`.

401 example (wrong code):

```json
{
  "errors": [
    "Invalid or missing access code."
  ],
  "ok": false
}
```

400 example (a required field is missing):

```json
{
  "errors": [
    "'lines' is required."
  ],
  "ok": false
}
```

400 example (a rule refuses, with every reason at once, from `final-check`):

```json
{
  "errors": [
    "The order of 100% on MRC-2 is above the capacity secured of 0%. Lower the order to the capacity secured, or have the indication confirmed firm.",
    "Orders in one layer group total 200%, which is more than 100%.",
    "Sanctions screening has not been run on this placement. Capture both parties on Client and insureds so it can run, and wait for a clear result, before the grid is marked Final or an MRC is confirmed bound."
  ],
  "ok": false
}
```

## 4. Endpoints

### GET /health

Open, no code needed. Use it to check the engine is up and whether a code is required.

```json
{
  "authEnabled": true,
  "engineVersion": "0.1.0.0",
  "ok": true,
  "status": "ok"
}
```

### POST /api/sov/import

Read a Statement of Values and give back each location, its TIV broken into Building, BPP (contents) and BI/EE (business income / extra expense), and warnings. TIV is always computed from its parts. A blank optional column counts as zero with a warning; text such as "TBC" leaves that location's TIV out of the total with a warning.

Request: send the SOV as **either** `csv` (text) **or** `rows` (a list of objects keyed by column heading).

| Field | Type | Notes |
|---|---|---|
| `csv` | string | The whole file as text, header row first. |
| `rows` | array of objects | The same data as JSON rows. |

Common headings are recognised under many names (for example "Business Income Value", "Business Interruption" and "BI Limit" all mean Business Income).

```json
{
  "csv": "Location Name,Address,City,State,Building Value,Contents Value,Business Income Value\nPlant 1,1 Main St,Tampa,FL,12000000,3000000,2500000\nWarehouse 2,2 Dock Rd,Houston,TX,8000000,4000000,0\n"
}
```

Response:

```json
{
  "ok": true,
  "headerRow": 1,
  "columns": [
    "Location Name",
    "Address",
    "City",
    "State",
    "Building Value",
    "Contents Value",
    "Business Income Value"
  ],
  "locations": [
    {
      "biEe": {
        "amount": 2500000,
        "status": "amount"
      },
      "blankComponents": [],
      "bpp": {
        "amount": 3000000,
        "status": "amount"
      },
      "building": {
        "amount": 12000000,
        "status": "amount"
      },
      "sourceRow": 2,
      "tiv": 17500000,
      "tivSource": "sumOfComponents",
      "unreadableComponents": [],
      "values": {
        "address": "1 Main St",
        "building_value": 12000000,
        "business_income": 2500000,
        "city": "Tampa",
        "contents": 3000000,
        "property_name": "Plant 1",
        "state": "FL"
      },
      "warnings": []
    },
    "... one entry per location ..."
  ],
  "summary": {
    "biEe": 2500000,
    "bpp": 7000000,
    "building": 20000000,
    "locationCount": 2,
    "locationsWithoutTiv": 0,
    "reconciliation": {
      "difference": null,
      "status": "notPossible"
    },
    "tiv": 29500000,
    "unmappedComponents": [
      "improvements_betterments",
      "outdoor_property",
      "machinery_equipment",
      "stock_inventory",
      "fine_arts",
      "vehicle_fleet",
      "extra_expense"
    ]
  },
  "warnings": [],
  "...": "also: mapping, ignoredColumns, excludedRows"
}
```

### POST /api/placement/sign

Sign a set of market lines pro rata to an order and report the capacity secured. A line's signed share can never exceed its written share. Indications do not count as capacity.

| Field | Type | Notes |
|---|---|---|
| `asOf` | date | Day the signing is checked (an expired quote is not firm). |
| `order` | number | The order, in percent points. |
| `lines` | array of [lines](#line) | |

```json
{
  "asOf": "2027-01-01",
  "order": 100,
  "lines": [
    {
      "market": "Lead Co",
      "role": "lead",
      "written": 60,
      "signed": 60
    },
    {
      "market": "Follow Co",
      "role": "follow",
      "written": 40,
      "signed": 40
    }
  ]
}
```

Response:

```json
{
  "capacitySecured": 100,
  "indicationTotal": 0,
  "lines": [
    {
      "channel": "typed",
      "declineReason": null,
      "firmness": "firm",
      "market": "Lead Co",
      "role": "lead",
      "signed": 60,
      "signedByHand": true,
      "status": "signed",
      "validUntil": null,
      "written": 60
    },
    {
      "channel": "typed",
      "declineReason": null,
      "firmness": "firm",
      "market": "Follow Co",
      "role": "follow",
      "signed": 40,
      "signedByHand": true,
      "status": "signed",
      "validUntil": null,
      "written": 40
    }
  ],
  "ok": true,
  "order": 100,
  "orderCheck": {
    "status": "signedToOrder"
  },
  "signedTotal": 100,
  "writtenTotal": 100
}
```

`orderCheck.status` is `signedToOrder`, `notSignedToOrder` (with the `signed` share) or `orderAboveCapacity` (with `capacitySecured` and `indicationTotal`).

### POST /api/quote/calculate

The full quote for a placement: premium per MRC, fees, surplus lines tax and stamping fees, the amount the insured pays, brokerage and earnings, and what is owed to each market. Optionally compares to expiring and renders an invoice.

| Field | Type | Notes |
|---|---|---|
| `currency` | string | One currency for the whole quote. |
| `asOf` | date, optional | Day lines are checked as firm. Defaults to the tax inception date. |
| `mrcs` | array | See below. |
| `fees` | array, optional | Broker, carrier or MGA fees. See below. |
| `remuneration` | object, optional | How the broker is paid. See below. Default: plain brokerage. |
| `tax` | object, optional | Surplus lines tax. See below. Default: none (admitted placement). |
| `renewal` | object, optional | Adds a renewal rate comparison. |
| `invoice` | object, optional | Adds invoice documents. |

**`mrcs[]`**: one per layer.

| Field | Type | Notes |
|---|---|---|
| `id` | string | MRC reference. |
| `premium` | money | Premium for 100% of the layer. |
| `brokeragePercent` | percent | Brokerage as a percent of premium. |
| `layer` | [layer](#layer), optional | Needed for effective limit and rate on line. |
| `lines` | array of [lines](#line) | Placement: only signed shares count. |
| `currency` | string, optional | Defaults to the quote currency. |

**`fees[]`**: `name`, `amount`, `taxable` (default `true`: most states put broker fees in the tax base), `payee` (`broker` default, `carrier`, `mga`, or `carrierMarket` with `market` naming the carrier). Carrier and MGA fees go to net payable to markets or MGA, not to broker earnings.

**`remuneration`**: `{"type": "brokerage"}` (default), `{"type": "capped", "cap": 90000}` (brokerage capped; the excess stays with the markets) or `{"type": "fee", "fee": 75000}` (fee account: no brokerage taken from the markets).

**`tax`**: `{"type": "surplusLines", "homeState": "FL", "inception": "2027-01-01", "filingStateOverride": "TX"}`. Under the NRRA Home State rule, 100% of the tax and stamping fee goes to the state of filing, which is the insured's home state unless `filingStateOverride` is given. Rates are looked up by state **and the inception date** (effective-dated schedules). Seeded states: FL, TX, CA, NY, IL. A state with no schedule on that date is refused.

**`renewal`**: `expiringTiv`, `expiringPremium`, `renewalTiv`, optional `renewalPremium` (defaults to this quote's premium), optional `targetRateChange` (percent points, e.g. `-5`).

**`invoice`**: `clientId`, `placementId`, `insured`, `inception`, `expiry`, optional `includeInternalRemittance` (default `false`: a client invoice hides brokerage and earnings; `true` adds the broker and per-carrier remittance), optional `format` (`html`, `markdown`, `both`; default `both`). The `inception` must equal the tax inception date.

```json
{
  "currency": "USD",
  "asOf": "2027-01-01",
  "mrcs": [
    {
      "id": "MRC-1",
      "premium": 1000000,
      "brokeragePercent": 10,
      "layer": {
        "type": "excessOfLoss",
        "limit": 25000000,
        "attachment": 25000000,
        "sliceShare": 20
      },
      "lines": [
        {
          "market": "Lead Co",
          "role": "lead",
          "written": 60,
          "signed": 60
        },
        {
          "market": "Follow Co",
          "role": "follow",
          "written": 40,
          "signed": 40
        }
      ]
    }
  ],
  "fees": [
    {
      "name": "Broker fee",
      "amount": 10000
    }
  ],
  "tax": {
    "type": "surplusLines",
    "homeState": "FL",
    "inception": "2027-01-01"
  },
  "renewal": {
    "expiringTiv": 100000000,
    "expiringPremium": 900000,
    "renewalTiv": 110000000,
    "targetRateChange": -5
  },
  "invoice": {
    "clientId": "CL-0001",
    "placementId": "PL-0001",
    "insured": "Acme Properties LLC",
    "inception": "2027-01-01",
    "expiry": "2028-01-01",
    "includeInternalRemittance": false,
    "format": "markdown"
  }
}
```

Response (trimmed; unlisted fields are named in `"..."`):

```json
{
  "ok": true,
  "reconciles": true,
  "quote": {
    "currency": "USD",
    "grossPlacedPremium": 1000000.0,
    "totalFees": 10000.0,
    "totalTaxes": 50500.0,
    "grossTotalPayable": 1060500.0,
    "brokerage": 100000.0,
    "brokerEarnings": 100000.0,
    "netPayableToMarkets": 900000.0,
    "mrcLayerFigures": [
      {
        "effectiveLimit": 5000000.0,
        "mrc": "MRC-1",
        "rateOnLine": 20.0
      }
    ],
    "carrierNets": [
      {
        "attributedFees": 0,
        "brokerageKept": 60000.0,
        "grossPremium": 600000.0,
        "market": "Lead Co",
        "netPayable": 540000.0,
        "premium": 540000.0,
        "uncappedBrokerage": 60000.0
      },
      {
        "attributedFees": 0,
        "brokerageKept": 40000.0,
        "grossPremium": 400000.0,
        "market": "Follow Co",
        "netPayable": 360000.0,
        "premium": 360000.0,
        "uncappedBrokerage": 40000.0
      }
    ],
    "taxStatement": {
      "state": "FL",
      "applicableDate": "2027-01-01",
      "total": 50500.0,
      "lines": [
        {
          "amount": 49894.0,
          "base": 1010000.0,
          "basis": "gross placed premium plus taxable fees",
          "kind": "KindSurplusLinesTax",
          "name": "Florida surplus lines tax",
          "rate": 4.94
        },
        {
          "amount": 606.0,
          "base": 1010000.0,
          "basis": "gross placed premium plus taxable fees",
          "kind": "KindStampingFee",
          "name": "FSLSO stamping fee",
          "rate": 0.06
        }
      ]
    },
    "...": "also: mrcPremiums, fees, feesToBroker, feesToCarriers, feesToMga, taxableFees, remunerationFee, marketShares, netPremiumToMarkets, netPayableToMga, unattributedCarrierFees"
  },
  "renewal": {
    "expiringPremium": 900000,
    "expiringRate": 0.9,
    "exposureDelta": 90000.0,
    "flatRatePremium": 990000.0,
    "grossPremiumChange": 11.1111,
    "pureRateChange": 1.0101,
    "rateDelta": 10000.0,
    "reconciles": true,
    "renewalPremium": 1000000.0,
    "renewalRate": 0.9091,
    "targetPremium": 940500.0,
    "targetVariance": 59500.0
  },
  "invoice": {
    "includesInternalRemittance": false,
    "markdown": "# Quote and invoice\n\n## Placement\n\n- Client ID: CL-0001\n- Placement ID: PL-0001\n- Insured: Acme Properties LLC\n- State of filing (NRRA home state): FL\n- Policy period: 2027-01-01 to 2028-01-01\n- Currency: USD\n- Remuneration basis: Brokerage ..."
  }
}
```

The reconciliation `net to markets + taxes + fees + earnings = gross total payable` is checked on every quote; `reconciles` reports it. `rateOnLine` is the layer premium divided by the effective participating limit (limit × slice share).

### POST /api/quote/from-inforce

The same quote, built from **in-force records** (what a policy looks like after endorsements) instead of fresh lines. Send the `mrcs` array returned by [`/api/postbind/endorse`](#post-apipostbindendorse) as it is. `fees`, `remuneration`, `tax`, `renewal` and `invoice` work exactly as above.

Each `mrcs[]` entry reads: `id`, `currency`, `layerType`, `limit`, `attachment`, `sliceShare`, `premiumAtHundredAsBound`, `premiumAsBound`, `endorsementPremium`, `earningsAsBound`, `earnings`, optional `expiry`/`cancelledFrom`, and `lines[]` of `id`, `market`, `role`, `share`, `standing` (`bound`, `cancelled`, `ended`), optional `from`/`to`. Extra fields are ignored.

```json
{
  "currency": "USD",
  "asOf": "2027-06-15",
  "mrcs": [
    {
      "agreedEndorsements": 1,
      "attachment": 25000000,
      "cancelledFrom": null,
      "currency": "USD",
      "earnings": 105000.0,
      "earningsAsBound": 100000.0,
      "effectiveLimit": 7500000.0,
      "endorsementPremium": 50000.0,
      "expiry": null,
      "id": "MRC-1",
      "layerType": "Excess of Loss",
      "limit": 25000000,
      "lines": [
        {
          "from": null,
          "id": "L1",
          "market": "Lead Co",
          "role": "lead",
          "share": 60,
          "standing": "bound",
          "to": null
        },
        {
          "from": null,
          "id": "L2",
          "market": "Follow Co",
          "role": "follow",
          "share": 40,
          "standing": "bound",
          "to": null
        }
      ],
      "notFullyPlacedSince": null,
      "premium": 1050000.0,
      "premiumAsBound": 1000000.0,
      "premiumAtHundredAsBound": 1000000,
      "sliceShare": 30,
      "totalShare": 100
    }
  ],
  "fees": [
    {
      "name": "Broker fee",
      "amount": 10000
    }
  ],
  "tax": {
    "type": "surplusLines",
    "homeState": "FL",
    "inception": "2027-01-01"
  }
}
```

Response (trimmed):

```json
{
  "ok": true,
  "reconciles": true,
  "quote": {
    "currency": "USD",
    "grossPlacedPremium": 1050000.0,
    "totalTaxes": 53000.0,
    "grossTotalPayable": 1113000.0,
    "brokerEarnings": 105000.0,
    "netPayableToMarkets": 945000.0,
    "mrcLayerFigures": [
      {
        "effectiveLimit": 7500000.0,
        "mrc": "MRC-1",
        "rateOnLine": 14.0
      }
    ],
    "...": "same shape as /api/quote/calculate"
  }
}
```

### POST /api/claims/recover

Run a loss through the claim waterfall: deductible (flat or percentage, per unit per location, with minimum/maximum), peril sublimit, programme limit, overall policy aggregate, then the tower from the ground up, then split across markets by signed share. One or several perils in one occurrence.

| Field | Type | Notes |
|---|---|---|
| `currency`, `dateOfLoss`, `policyInception`, `policyExpiry` | | The loss must fall inside the policy period. |
| `exposures[]` | array | `location`, `building`, `bpp`, `timeElement`: the values at risk (for percentage deductibles). |
| `perilLosses[]` | array | `peril`, `deductible`, `losses[]` (`location`, `building`, `bpp`, `timeElement`). |
| `deductibleWording` | string, optional | `highestDeductibleApplies` (default: only the single highest deductible applies across perils) or `separatePerPeril`. |
| `cover` | object | `programmeLimit`, `sublimits[]` (`peril`, `basis`: `perOccurrence` or `annualAggregate`, `amount`), optional `overallPolicyAggregate`. Sublimits sit **inside** the programme limit. |
| `tower[]` | array | `layer` and `lines`. Layers may not overlap, except a `quotaShare` running alongside an excess stack. |
| `periodUse` | object, optional | What earlier claims this policy year already used. Send back the `periodUse` of the previous reply. Omit for the first claim. |

**Deductible**: `{"type": "flat", "amount": 100000}` or `{"type": "percentage", "percent": 5, "base": "individualUnit" | "combinedLocationTiv", "minimum": 50000, "maximum": 500000, "capScope": "perUnitLocation" | "perOccurrence"}`.

**`periodUse`**: `{"annualAggregateUsed": [{"peril": "flood", "used": 4000000}], "overallUsed": 4000000}`. Aggregates reset to full at renewal: omit it for a new policy period.

```json
{
  "currency": "USD",
  "dateOfLoss": "2027-06-01",
  "policyInception": "2027-01-01",
  "policyExpiry": "2028-01-01",
  "exposures": [
    {
      "location": "Plant 1",
      "building": 20000000,
      "bpp": 5000000,
      "timeElement": 5000000
    }
  ],
  "perilLosses": [
    {
      "peril": "flood",
      "deductible": {
        "type": "flat",
        "amount": 100000
      },
      "losses": [
        {
          "location": "Plant 1",
          "building": 10000000
        }
      ]
    }
  ],
  "cover": {
    "programmeLimit": 25000000,
    "sublimits": [
      {
        "peril": "flood",
        "basis": "annualAggregate",
        "amount": 12000000
      }
    ]
  },
  "tower": [
    {
      "layer": {
        "type": "Primary",
        "limit": 25000000,
        "attachment": 0
      },
      "lines": [
        {
          "market": "Lead Co",
          "role": "lead",
          "written": 60,
          "signed": 60
        },
        {
          "market": "Follow Co",
          "role": "follow",
          "written": 40,
          "signed": 40
        }
      ]
    }
  ]
}
```

Response (trimmed):

```json
{
  "ok": true,
  "reconciles": true,
  "claim": {
    "grossLoss": 10000000,
    "deductibleBorne": 100000.0,
    "netAfterDeductible": 9900000.0,
    "sublimitCappedReduction": 0.0,
    "overallAggregateReduction": 0.0,
    "limitedBy": "notLimited",
    "totalInsuredRecovery": 9900000.0,
    "layers": [
      {
        "amount": 9900000.0,
        "layer": {
          "attachment": 0,
          "effectiveLimit": 25000000.0,
          "limit": 25000000,
          "sliceShare": 100,
          "top": 25000000,
          "type": "Primary"
        },
        "markets": [
          {
            "amount": 5940000.0,
            "market": "Lead Co",
            "signed": 60
          },
          {
            "amount": 3960000.0,
            "market": "Follow Co",
            "signed": 40
          }
        ],
        "unplaced": 0.0
      }
    ],
    "uninsuredExcess": 0.0,
    "unplacedRetention": 0.0,
    "totalMarketRecovery": 9900000.0,
    "marketTotals": [
      {
        "amount": 5940000.0,
        "market": "Lead Co"
      },
      {
        "amount": 3960000.0,
        "market": "Follow Co"
      }
    ],
    "periodUse": {
      "annualAggregateUsed": [
        {
          "peril": "Flood",
          "used": 9900000.0
        }
      ],
      "overallUsed": 0
    },
    "warnings": [],
    "perils": "... per-peril breakdown with the deductible workings ..."
  }
}
```

`reconciles` checks that **deductible + sublimit cut + overall-aggregate cut + uninsured excess + unplaced layer retention + market recoveries = gross loss**, to the cent. Where a layer is signed to less than 100%, each market still pays its signed share of the full layer loss (several liability) and the unsigned part is `unplacedRetention`, with a warning.

### POST /api/postbind/endorse

Endorsements and cancellations after bind. Because the engine keeps no state, you send the **bound MRCs** and the **ordered list of steps taken so far**; the engine replays them through the real rules (permissions, peer review by a different person, agreement, premium) and returns the record and the figures now in force. Send the same list plus the new step each time.

| Field | Type | Notes |
|---|---|---|
| `placementId`, `today`, `inception`, `expiry` | | |
| `users[]` | array | The people who appear in `steps`: [user](#user). |
| `bound[]` | array | `id`, `currency`, `layer`, `premium` (for 100%), `brokeragePercent`, `lines[]` (each a [line](#line) plus a stable `id`), optional `order`. |
| `remuneration`, `screening`, `firmTypes` | optional | As elsewhere. |
| `steps[]` | array | See below. |

**Steps.** Each has `by` (a user id), optional `on` (date; default `today`) and an `action`:

| `action` | Other fields |
|---|---|
| `raise` | `type` (`parties`, `schedule`, `limits`, `extension`, `carrier`, `premium`, `wording`, `cancellation`, `other`, or `firm:Name`), `description`, `reason`, `effective`, `mrcs[]`, optional `detail`, optional `cancelLevel` (`oneMrc`, `wholePeriod`) |
| `edit` | `edit`: one of `{"basis": "leaderOnly" \| "leaderAndParties" \| "everyParticipant"}`, `{"tick": "L1", "ticked": true}`, `{"premium": {"type": "nil" \| "additional" \| "return" \| "none", "amount": 50000}}`, `{"detail": {...}}` |
| `submit`, `review`, `unconfirm` | |
| `confirm` | optional `platform` (`ppl`, `whitespace`, `other`) |
| `decline`, `withdraw` | `reason` |

**Pointing at an endorsement:** `"endorsement": "MRC-1-E01"`, or `"raise": 0, "mrc": "MRC-1"` (the first `raise` step, from 0, and the MRC it was raised on).

**`edit.detail`**: `{"limits": {"limit": 30000000, "attachment": 25000000}}`, `{"sliceShare": 30}`, `{"extension": "2028-03-01"}`, or `{"carrier": {"leaving": ["L2"], "shareChanges": [{"line": "L1", "newShare": 70, "newLineId": "L1b"}], "joining": [{"market": "New Co", "share": 30, "lineId": "L3"}]}}`. A `parties` or `schedule` change carries its detail on the `raise` step (`"detail": {"schedule": {"tivInForce": 120000000, "locationsAdded": 2}}`).

The raiser cannot review their own endorsement; a refusal names the step that failed, e.g. `Step 6: ...`.

```json
{
  "placementId": "PL-1",
  "today": "2027-06-01",
  "inception": "2027-01-01",
  "expiry": "2027-12-31",
  "users": [
    {
      "id": 1,
      "name": "Ann Broker",
      "role": "broker"
    },
    {
      "id": 2,
      "name": "Bo Manager",
      "role": "accountManager"
    }
  ],
  "bound": [
    {
      "id": "MRC-1",
      "currency": "USD",
      "layer": {
        "type": "excessOfLoss",
        "limit": 25000000,
        "attachment": 25000000,
        "sliceShare": 20
      },
      "premium": 1000000,
      "brokeragePercent": 10,
      "lines": [
        {
          "id": "L1",
          "market": "Lead Co",
          "role": "lead",
          "written": 60,
          "signed": 60
        },
        {
          "id": "L2",
          "market": "Follow Co",
          "role": "follow",
          "written": 40,
          "signed": 40
        }
      ]
    }
  ],
  "steps": [
    {
      "by": 1,
      "action": "raise",
      "type": "limits",
      "description": "Raise slice",
      "reason": "Client asked",
      "effective": "2027-06-15",
      "mrcs": [
        "MRC-1"
      ]
    },
    {
      "by": 1,
      "action": "edit",
      "raise": 0,
      "mrc": "MRC-1",
      "edit": {
        "detail": {
          "sliceShare": 30
        }
      }
    },
    {
      "by": 1,
      "action": "edit",
      "raise": 0,
      "mrc": "MRC-1",
      "edit": {
        "premium": {
          "type": "additional",
          "amount": 50000
        }
      }
    },
    "... remaining steps (edit premium, edit basis, submit, review, confirm) ..."
  ]
}
```

Response:

```json
{
  "ok": true,
  "changes": [
    {
      "cancelLevel": null,
      "description": "Raise slice",
      "effective": "2027-06-15",
      "endorsements": [
        {
          "agreementBasis": "Leader only",
          "agreementParties": [],
          "confirmedAt": "2027-06-01",
          "confirmedBy": 2,
          "detail": {
            "sliceShare": 30
          },
          "endedBy": null,
          "endedReason": null,
          "id": "MRC-1-E01",
          "mrc": "MRC-1",
          "premium": {
            "amount": 50000.0,
            "type": "additional"
          },
          "reviewedAt": "2027-06-01",
          "reviewedBy": 2,
          "status": "Agreed"
        }
      ],
      "id": "PL-1-C01",
      "raisedAt": "2027-06-01",
      "raisedBy": 1,
      "reason": "Client asked",
      "status": {
        "status": "agreed"
      },
      "type": "Limit, attachment or slice share"
    }
  ],
  "period": {
    "agreedEndorsements": 1,
    "cancellationPartAgreed": false,
    "earnings": {
      "amount": 105000.0,
      "currency": "USD"
    },
    "earningsAsBound": {
      "amount": 100000.0,
      "currency": "USD"
    },
    "endorsementPremium": {
      "amount": 50000.0,
      "currency": "USD"
    },
    "expiry": "2027-12-31",
    "premium": {
      "amount": 1050000.0,
      "currency": "USD"
    },
    "premiumAsBound": {
      "amount": 1000000.0,
      "currency": "USD"
    },
    "status": "In force"
  },
  "mrcs": [
    {
      "agreedEndorsements": 1,
      "attachment": 25000000,
      "cancelledFrom": null,
      "currency": "USD",
      "earnings": 105000.0,
      "earningsAsBound": 100000.0,
      "effectiveLimit": 7500000.0,
      "endorsementPremium": 50000.0,
      "expiry": null,
      "id": "MRC-1",
      "layerType": "Excess of Loss",
      "limit": 25000000,
      "lines": [
        {
          "from": null,
          "id": "L1",
          "market": "Lead Co",
          "role": "lead",
          "share": 60,
          "standing": "bound",
          "to": null
        },
        {
          "from": null,
          "id": "L2",
          "market": "Follow Co",
          "role": "follow",
          "share": 40,
          "standing": "bound",
          "to": null
        }
      ],
      "notFullyPlacedSince": null,
      "premium": 1050000.0,
      "premiumAsBound": 1000000.0,
      "premiumAtHundredAsBound": 1000000,
      "sliceShare": 30,
      "totalShare": 100
    }
  ],
  "sliceShareHistory": [
    {
      "history": [
        {
          "after": 30,
          "before": 20,
          "effective": "2027-06-15",
          "endorsement": "MRC-1-E01"
        }
      ],
      "mrc": "MRC-1"
    }
  ],
  "premiumSplits": [
    {
      "endorsement": "MRC-1-E01",
      "lines": [
        {
          "amount": 30000.0,
          "line": "L1",
          "market": "Lead Co"
        },
        {
          "amount": 20000.0,
          "line": "L2",
          "market": "Follow Co"
        }
      ],
      "mrc": "MRC-1"
    }
  ],
  "tasks": []
}
```

* `mrcs` are the in-force figures and feed [`/api/quote/from-inforce`](#post-apiquotefrom-inforce) directly.
* `tasks` are the peer-review signals: `peerReview` (with the `reviewers` who may do it, never the raiser), `confirmAgreement`, or `completeDraft` (with what is `missing`). The engine only reports them; creating tasks in a task store is up to the caller.
* `premiumSplits` show each agreed premium endorsement split across the lines, to the cent.

### POST /api/placement/final-check

May the grid be marked Final? Checks the user's permission, that each MRC is signed to its order, that orders in a layer group do not exceed 100%, that something is signed, and **sanctions screening: the placement must have been screened, with no open or confirmed match** (only `noMatch` and `matchCleared` pass). Returns every blocker at once.

| Field | Type | Notes |
|---|---|---|
| `user` | [user](#user) | Needs the "mark a grid Final" permission. |
| `today` | date | |
| `screening` | string | `notScreened` (default if omitted: blocked), `noMatch`, `potentialMatch`, `matchCleared`, `matchConfirmed`. |
| `mrcs[]` | array | `id`, [layer](#layer), optional `order` (percent), `lines`. |

```json
{
  "user": {
    "id": 1,
    "name": "Ann Broker",
    "role": "broker"
  },
  "today": "2027-01-01",
  "screening": "noMatch",
  "mrcs": [
    {
      "id": "MRC-1",
      "layer": {
        "type": "Primary",
        "limit": 25000000,
        "attachment": 0
      },
      "order": 100,
      "lines": [
        {
          "market": "Lead Co",
          "role": "lead",
          "written": 60,
          "signed": 60
        },
        {
          "market": "Follow Co",
          "role": "follow",
          "written": 40,
          "signed": 40
        }
      ]
    }
  ]
}
```

Response when ready:

```json
{
  "mrcs": [
    {
      "id": "MRC-1",
      "orderCheck": {
        "status": "signedToOrder"
      }
    }
  ],
  "ok": true,
  "readyToMarkFinal": true,
  "sanctionsReviewTask": false,
  "screening": "Clear"
}
```

When not ready, a `400` lists every reason (see the example in [Errors](#3-errors)).

### POST /api/placement/change-after-final

Two actions, chosen by `action` (default `change`).

**Change**: edit, add or replace lines after the grid is Final. Raises the *Changed after Final* flag and writes audit entries. A reason is required. If the MRC already has a Bound confirmation, send `bound` (the confirmation) and the engine refuses; carrier or share changes after bind go through [`/api/postbind/endorse`](#post-apipostbindendorse).

| Field | Type | Notes |
|---|---|---|
| `user`, `today`, `inception` | | |
| `gridFinal` | bool, optional | Default `true`. |
| `mrc` | object | `id`, `layer`, optional `order`, `lines`. |
| `bound` | object, optional | `{"by": 1, "at": "2027-02-01", "platform": "ppl"}`: the MRC is already bound. |
| `reason` | string | Required. |
| `changes[]` | array | `type`: `edit` (with `line` index from 0 and `edit`: one of `written`, `signed`, `firmness`, `notTakenUp`, `confirmFirm`, `validUntil`), `add` (`newLine`), `replace` (`line`, `newLine`), `insurerReply` (`line`, `reply`), `insurerDecline` (`line`, optional `reason`). |

API-channel lines (see [line](#line)) have locked terms: written share, role, brokerage, premium and valid-until cannot be edited directly. You can change status and sign them, or replace them with a new line.

```json
{
  "user": {
    "id": 1,
    "name": "Ann Broker",
    "role": "broker"
  },
  "today": "2027-02-01",
  "inception": "2027-03-01",
  "mrc": {
    "id": "MRC-1",
    "layer": {
      "type": "Primary",
      "limit": 25000000,
      "attachment": 0
    },
    "order": 100,
    "lines": [
      {
        "market": "Lead Co",
        "role": "lead",
        "written": 60,
        "signed": 60
      },
      {
        "market": "Follow Co",
        "role": "follow",
        "written": 40,
        "signed": 40
      }
    ]
  },
  "reason": "Follow reduces its line",
  "changes": [
    {
      "type": "edit",
      "line": 1,
      "edit": {
        "signed": 30
      }
    },
    {
      "type": "edit",
      "line": 1,
      "edit": {
        "written": 30
      }
    }
  ]
}
```

Response:

```json
{
  "audit": {
    "by": 1,
    "conditions": [
      {
        "message": "The grid had been marked Final.",
        "type": "gridMarkedFinal"
      }
    ],
    "entries": [
      {
        "line": 1,
        "type": "edited"
      },
      {
        "line": 1,
        "type": "edited"
      }
    ],
    "mrc": "MRC-1",
    "on": "2027-02-01",
    "reason": "Follow reduces its line"
  },
  "flag": {
    "by": 1,
    "on": "2027-02-01",
    "reason": "Follow reduces its line"
  },
  "lines": [
    {
      "channel": "typed",
      "declineReason": null,
      "firmness": "firm",
      "market": "Lead Co",
      "role": "lead",
      "signed": 60,
      "signedByHand": true,
      "status": "signed",
      "validUntil": null,
      "written": 60
    },
    {
      "channel": "typed",
      "declineReason": null,
      "firmness": "firm",
      "market": "Follow Co",
      "role": "follow",
      "signed": 30,
      "signedByHand": true,
      "status": "signed",
      "validUntil": null,
      "written": 30
    }
  ],
  "ok": true,
  "orderCheck": {
    "capacitySecured": 90,
    "indicationTotal": 0,
    "status": "orderAboveCapacity"
  }
}
```

**Clear**: a **second** qualified user reviews the change and clears the flag. The person who made the change cannot; a non-empty review note is required; the MRC must still be signed to its order.

```json
{
  "action": "clear",
  "user": {
    "id": 2,
    "name": "Bo Manager",
    "role": "accountManager"
  },
  "today": "2027-02-02",
  "mrc": {
    "id": "MRC-1",
    "layer": {
      "type": "Primary",
      "limit": 25000000,
      "attachment": 0
    },
    "order": 100,
    "lines": [
      {
        "market": "Lead Co",
        "role": "lead",
        "written": 60,
        "signed": 60
      },
      {
        "market": "Follow Co",
        "role": "follow",
        "written": 40,
        "signed": 40
      }
    ]
  },
  "flag": {
    "by": 1,
    "on": "2027-02-01",
    "reason": "Follow reduces its line"
  },
  "note": "Reviewed, shares correct"
}
```

Response:

```json
{
  "audit": {
    "clearedBy": 2,
    "clearedOn": "2027-02-02",
    "flagWas": {
      "by": 1,
      "on": "2027-02-01",
      "reason": "Follow reduces its line"
    },
    "mrc": "MRC-1",
    "note": "Reviewed, shares correct"
  },
  "flag": null,
  "ok": true
}
```

### POST /api/placement/api-reply

An electronic carrier replied to, or declined, an API-channel line. Send `asOf`, the `line` (with `"channel": "api"` and `validUntil`) and **either** `reply` **or** `decline`.

* **Reply** (`written`, `firmness`, `validUntil`): updates the line. If the new written share falls below what was signed, or the reply downgrades the line to an indication, the signed share is capped or cleared, `effects` says so, and `needsSigningRecheck` is `true` so the caller re-checks the MRC.
* **Decline** (optional `reason`): the line becomes `declined`, its signed share is cleared and it no longer counts as capacity. A line that is already bound or replaced cannot be declined.
* A typed line is refused for both.

```json
{
  "asOf": "2027-01-01",
  "line": {
    "market": "Api Co",
    "role": "lead",
    "written": 60,
    "signed": 50,
    "channel": "api",
    "validUntil": "2027-02-01"
  },
  "reply": {
    "written": 40,
    "firmness": "firm",
    "validUntil": "2027-03-01"
  }
}
```

Response:

```json
{
  "effects": [
    {
      "from": 50,
      "to": 40,
      "type": "signedShareCapped"
    }
  ],
  "line": {
    "channel": "api",
    "declineReason": null,
    "firmness": "firm",
    "market": "Api Co",
    "role": "lead",
    "signed": 40,
    "signedByHand": true,
    "status": "signed",
    "validUntil": "2027-03-01",
    "written": 40
  },
  "needsSigningRecheck": true,
  "ok": true
}
```

Decline response:

```json
{
  "effects": [],
  "line": {
    "channel": "api",
    "declineReason": "Out of appetite",
    "firmness": "firm",
    "market": "Api Co",
    "role": "lead",
    "signed": 0,
    "signedByHand": false,
    "status": "declined",
    "validUntil": "2027-02-01",
    "written": 60
  },
  "needsSigningRecheck": true,
  "ok": true
}
```

## 5. Shared building blocks

### Line

A carrier's line on a layer.

| Field | Type | Notes |
|---|---|---|
| `market` | string | Carrier name. |
| `role` | `lead` \| `follow` | |
| `written` | percent | Share the market offered. |
| `signed` | percent, optional | Share signed (never above `written`). Omit to leave it to pro-rata signing. |
| `firmness` | `firm` \| `indication`, optional | An indication is not capacity and cannot be signed. |
| `validUntil` | date, optional | Quote lapse date. **Required** for API lines. |
| `channel` | `typed` (default) \| `api` | `api` lines come from a carrier's electronic quote: their commercial terms are locked. |

Replies add `status` (`written`, `signed`, `bound`, `notTakenUp`, `declined`, `replaced`), `signedByHand` and `declineReason`.

### Layer

| Field | Type | Notes |
|---|---|---|
| `type` | string | `primary`, `excessOfLoss`, `quotaShare`, `deductibleBuyDown` (slip wording such as `Excess of Loss` also works). |
| `limit` | money | The whole band, e.g. 25000000. |
| `attachment` | money | Zero for primary and quota share. An excess layer at zero is accepted with a warning. |
| `sliceShare` | percent, optional | The part of the band this layer takes (default 100). A 20% quota share of a $50M band has an effective limit of $10M. Quota-share layers may run alongside an excess stack; two excess layers may not overlap. |

### User

`{"id": 1, "name": "Ann Broker", "role": "broker", "admin": false, "active": true}`. Roles: `broker`, `accountExecutive`, `accountManager`, `compliance`, `readOnly`. Permissions follow the default grid (the request cannot supply its own). The engine trusts the user you send; it does not authenticate them.

### Perils

`aop` (All Other Perils), `namedWindstorm`, `earthquake`, `flood`, `convectiveStorm` (also `windAndHail`).
