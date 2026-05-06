# PRAEMIUM

Batch insurance premium billing and producer commission sub-ledger.

PRAEMIUM ("praemium" - Lat. *reward, premium*) is an enterprise mainframe
sub-ledger used by mid-tier P&C and life carriers to:

* Generate billing schedules (annual / semi-annual / quarterly / monthly /
  list-bill / payroll-deduction) from policy issue, endorsement and renewal
  events delivered by the upstream policy admin system.
* Post cash receipts (lockbox, ACH, agency-sweep) against open invoices,
  applying the configured waterfall (oldest-first, by line, by mod) and
  generating short-paid / over-paid suspense items.
* Compute producer compensation - new-business commission, renewal
  commission, override (sub-producer) commission, contingent / profit-sharing
  commission - net of charge-backs on cancellations and reversals.
* Run the agency-bill sweep, computing the agent's net remittance after
  withholding the gross commission earned on swept items.
* Build the carrier general-ledger feed (debit/credit pairs, by company,
  branch, line-of-business, and statutory account) and the IRS Form 1099-NEC
  producer file at year-end.

## Compilation environment

* IBM Enterprise COBOL for z/OS V6.3 (NSYMBOL(NATIONAL), TRUNC(BIN), ARITH(EXTEND))
* DB2 for z/OS v12 (coprocessor SQL)
* JCL targets JES2; uses GDG roll for the bill cycle output

## Module map

| Program     | Role                                              |
|-------------|---------------------------------------------------|
| PRMBILL01   | Bill generation (issue / renewal / endorsement)   |
| PRMPOST02   | Cash apply (lockbox / ACH / agency sweep)         |
| PRMCOMM03   | Producer commission calculation                   |
| PRMSWEEP4   | Agency-bill sweep, account current statement      |
| PRMGLPST5   | GL feed builder (FBA fixed format)                |
| PRMRPT06    | 1099-NEC producer reporting                       |
| PRMAGE07    | A/R aging (0-30 / 31-60 / 61-90 / 91-120 / 120+)  |
| DTUTIL      | Date arithmetic (act/act, act/360, 30/360)        |
| MONEYRND    | Money rounding (banker's, half-up, half-away)     |
| FXTRIANG    | FX triangulation through reporting CCY            |
| PRORATE     | Pro-rata / short-rate premium proration           |

## Operating cycle

```
       day-end events                  end-of-month
   +---------------------+         +---------------------+
   | issue / endorse /   |         | aging, dunning,     |
   | cancel feed         |-------->| commission calc,    |
   +---------------------+         | sweep, GL post      |
                                   +---------------------+
                                              |
                                       year-end |
                                              v
                                   +---------------------+
                                   | 1099-NEC build      |
                                   +---------------------+
```

## Data domains

The DB2 schema (`ddl/PRAEMIUM.SQL`) defines:

* `PRM_MAST` - per-policy premium master (mod-level)
* `PRM_BILL` - billing schedule rows (one per installment)
* `PRM_TXN`  - cash and adjustment transactions
* `PRD_MAST` - producer master (W-9, 1099 election, payee bank)
* `PRD_RATE` - producer commission tiers (LOB / state / new vs renewal)
* `PRD_COMM` - earned commission ledger
* `GL_FEED`  - GL hand-off (FBA-format)
* `FX_RATE`  - daily FX rates (base = USD)

## License

Proprietary. (c) Praemium Technologies.
