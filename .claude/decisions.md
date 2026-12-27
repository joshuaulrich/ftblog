# ftblog decisions

Decisions with their reasons and rejected alternatives, as thought at the
time. Append-only: add entries at the end with the project-docs skill; a
later entry can supersede an earlier one, but old entries are never edited
or removed. Proposals that are not decided are in `current_state.md`.

Migrated on 2026-12-26. claude.ai did not expose per-message timestamps to
the tool used, so entry dates come from the related Git commits unless noted.
"Commit" as a source means the reason was read from the commit message; the
discussion behind it is not in this project's chats. The rules from account
memory are dated the day they were recorded; when they were decided is not
known.

---

---

## D-0001 2026-12-02 — portf_return refactor

URL: https://claude.ai/chat/3a1a3136-95f6-4440-83b4-de5ad7f582fa

### Decisions

How the shared `portf_return*` code was refactored.

1. **Shared portf_return code lives in small internal helpers.**
2. **Behavior tests use synthetic data.**
3. **The refactor preserves the portf_return_momo 1/n_assets quirk.**
4. **momo_type choices are in each signature and matched once, up front.**

Josh's answers to the choice prompts aren't visible in the chat. The choices
below are what was built.

### Shared portf_return code lives in small internal helpers

`.month_end_weights()`, `.weights_to_return()` and `.momo_weights()`; each
public function supplies a weight function and a column name. Josh asked that
all shared code be extracted and behavior proven unchanged.

Rejected: one higher-order `.portf_return()`, and also exporting a generic
`portf_return()` (adds public API).

### Behavior tests use synthetic data

Month ends and momentum rankings are known by construction. Optimizer
expectations call `portf_wts_*()` on the same window, so machine differences
in math libraries can't cause false failures.

Rejected: saved `.rds` reference outputs (fragile across platforms) and frozen
copies of the old functions.

### The refactor preserves the portf_return_momo 1/n_assets quirk

Each selected asset got `1 / n_assets` even when fewer qualified. Kept so the
refactor changed no results. Superseded for behavior by
"scale_exposure controls exposure when too few assets qualify".

### momo_type choices are in each signature and matched once, up front

`c("relative", "positive", "above average", "sharpe")` with `match.arg()` at
the top of each momentum function. Josh asked for it as a fixup to the Sharpe
commit (chat, 2026-12-03).

With a `NULL` default validated inside the loop, an invalid value passed
silently when no month end qualified, and `args()` hid the choices.

---

## D-0002 2026-12-02 — Exposure scaling

URL: <n/a>

### Decision

What happens when too few assets qualify.

1. **scale_exposure controls exposure when too few assets qualify.**

Source: commit 166fdd6.

### scale_exposure controls exposure when too few assets qualify

Default `FALSE`: qualifying assets are fully invested, and nothing is held
when fewer than 2 qualify (1 if `n_assets = 1`). `TRUE`: each position is
`1 / n_assets` and the rest is not invested, the old `portf_return_momo()`
behavior applied to every variant.

Supersedes "The refactor preserves the portf_return_momo 1/n_assets quirk":
the default now changes `portf_return_momo()` results for non-"relative" types
when fewer than `n_assets` qualify. No rejected alternatives are recorded.

---

## D-0003 2026-12-04 — Data, cash and execution delay

URL: <n/a>

### Decisions

How the shipped data is built, how cash is credited, and trade timing.

1. **aaa_returns is rebuilt from the saved 2023 base.**
2. **International Real Estate is RWX through 2025-07, then VNQI.**
3. **T-bill cash earns the full bond-equivalent yield.**
4. **Uninvested weight earns the column named by cash.**
5. **exec_delay defaults to 0.**
6. **cash_hurdle, signal_dates and vol_cap stay off main.**

Source: commits 69404fa, e6d32d6, 2a9ca09, 9c024f2.

### aaa_returns is rebuilt from the saved 2023 base

`data-raw/aaa_returns.R` starts from `aaa_returns_2023.rda` because fund
history can't be downloaded again unchanged (adjusted prices are revised).
The 2026-03 update had dropped the Cash column; this restored it.

### International Real Estate is RWX through 2025-07, then VNQI

RWX traded too thinly.

### T-bill cash earns the full bond-equivalent yield

The old `(1 + rate)^(1/360)` per trading day accrued about 70% of the yield.

### Uninvested weight earns the column named by cash

`cash = NULL` (default) earns 0. The cash column is never an asset. An asset
column with annualized volatility below 1% raises a warning.

### exec_delay defaults to 0

Trading days between the month end used for the signal and the trade.
`0` keeps earlier behavior; `1` is what someone who gets the signal after the
close can do. `last_weights` doesn't change with it.

### cash_hurdle, signal_dates and vol_cap stay off main

Josh's reflog shows `main` reset to 9c024f2, with these commits left off
`main`. No reason is recorded.

---

## D-0004 2026-12-04 — Pipeline refactor direction

URL: https://claude.ai/chat/9d8d820c-dd46-443b-b379-f35319646e2c

### Decision

The direction of the next refactor.

1. **Refactor ftblog into a pipeline of small functions on plain values.**

Date is the chat's last update; the message date isn't available.

### Refactor ftblog into a pipeline of small functions on plain values

Josh states a design is agreed, following Rich Hickey's principles, with
signatures, constraints and a commit sequence. The design text could not be
read during migration.

---

## D-0005 2026-12-09 — Cash splice

URL: <n/a>

### Decision

How the Cash column is built.

1. **Cash is DTB3 net of fee, then BIL, then SGOV.**

Source: commit a9af6fb.

### Cash is DTB3 net of fee, then BIL, then SGOV

DTB3 less BIL's 0.135% expense ratio before 2007-05-31, BIL until 2021-06-01,
SGOV after. The whole series is then net of fund costs.

---

## D-0006 2026-12-12 — Revised proxies

URL: <n/a>

### Decision

Where better proxy series go.

1. **Better proxies go in aaa_returns_revised; aaa_returns is unchanged.**

Source: commits 83f9a7f, c335307, d0acb6f, 7329f84, d1d1416.

### Better proxies go in aaa_returns_revised; aaa_returns is unchanged

So the blog posts still reproduce.

- Gold: LBMA price before 2000-08-31, then COMEX futures until GLD, both less
  GLD's fee. Replaces SGGDX, mostly mining stocks at about 1.7x GLD's
  volatility. The GoldPrice.com source file is not included.
- International Real Estate: TAREX 1998-09 to 2004-09, FIREX until RWX.
  Replaces XRFIX, a US REIT closed-end fund.
- Treasuries: synthetic 8.5 and 25 year par bonds before IEF and TLT.
  VFITX and VUSTX have shorter durations.

---

## D-0007 2026-12-26 — Rules from account memory

URL: <n/a>

### Decisions

Rules Josh stated, recorded in claude.ai account memory.

1. **Blog code policy.**

These are recorded as Josh's statements in his claude.ai account memory, not
in any chat in this project.

### Blog code policy

Fixes to arguably wrong ftblog behavior may break backward compatibility:
revise the post, link a PDF of the original, and give an `install_github()`
pinned to the commit that reproduces it. Extensions keep benchmarks that
preserve the posts' published results.

---

## D-0008 2026-12-27 — Proposed pipeline design

URL: https://claude.ai/code/project/chan_01EqoqpyXARdEQkeSwR3wLzD?thread=cmsg_01EqoqpyXARdEQkeSwR3wLzD66y85XLTPoSUi22mSzsCJu

### Decision

The design behind D-0004, written out so that it can be read with the other
decisions. Josh hasn't confirmed it.

1. **`momo_type = "sharpe"` stays.**
2. **No decision on the pipeline's functions; the design below is a proposal.**

### 1. `momo_type = "sharpe"` stays

It is a public option, so removing it could break code outside the package. A
pipeline has to support it, which is the only reason the design has
`trailing_sharpe()`.

### 2. No decision on the pipeline's functions; the design below is a proposal

#### Context

D-0004 adopted a pipeline of small functions on plain values, but its design
text could not be read when that entry was written. It was recovered later.
Claude drafted the design with Josh's input. Josh chose the names
`asset_returns` and `risk_free` and had a `skip` argument removed. None of these
functions exist yet. The compatibility notes in `current_state.md` cover where
the design doesn't fit the current code.

#### Proposed design

The steps run in this order, each taking and returning plain values:
`asset_returns()`, a score, `top_n_above()`, `weight_assets()`,
`add_risk_free()`, `portf_return()`.

- **`asset_returns(assets, risk_free)`** validates once: identical index, and
  `risk_free` has one column. It warns about any asset column that looks like
  cash (annualized volatility below 1%). Returns a plain
  `list(assets = <xts>, risk_free = <1-column xts>)`.
- **`month_ends(x)`** returns the last index value of each month of `x$assets`.
- **`trailing_return(x, n_days, dates = month_ends(x), excess = FALSE)`** and
  **`trailing_sharpe()`**, with the same arguments, return an xts with a row per
  date and a column per asset: total return, or mean over standard deviation of
  daily returns, over the `n_days + 1` rows ending at each date. `excess = TRUE`
  subtracts the risk-free total return over the same rows; the Sharpe version
  uses daily excess returns instead. Dates without enough history are `NA`, so
  no `skip` argument is needed.
- **`top_n_above(score, n, threshold = -Inf, min_n = 1L)`** returns a logical xts
  of the same shape: per row, the top `n` scores above `threshold`, or none if
  fewer than `min_n` qualify. `threshold` is a scalar or one value per row. `NA`
  score rows give `NA` rows.
- **`weight_assets(x, held, n_days, wts_fun)`** calls `wts_fun` on the held
  columns of the window ending at each date. One held asset gets weight 1
  without calling `wts_fun`; none held gives all zeros.
- **`scale_exposure(weights, held, n)`** multiplies each row by `k / n`, where `k`
  is the number held in that row of `held`. It isn't counted from the weights,
  since an optimizer can give a held asset zero weight.
- **`add_risk_free(weights)`** appends a `risk_free` column, 1 less the row sum.
- **`portf_return(x, weights, lag = 1L)`** returns daily portfolio returns. Each
  weight row takes effect `lag` rows after its date and is held until the next
  row. Columns are matched by name against `x$assets` and `risk_free`. It stops
  if a row doesn't sum to 1, within a tolerance. Later drift and cost arguments
  go here and nowhere else.
- **`portf_wts_equal_risk(returns)`**, **`portf_wts_min_var(returns)`** and
  **`portf_wts_efficient(returns)`** take only the window; `weight_assets()` sets
  its length.

The model parameters (`n`, `n_days`, `wts_fun`) have no defaults in the new
functions, because a default hides a choice.

The current options map onto it:

| `momo_type` | Score | Threshold |
|---|---|---|
| `"relative"` | `trailing_return()` | `-Inf` |
| `"positive"` | `trailing_return()` | 0 |
| `"above average"` | `trailing_return()` | the row mean of the score |
| `"sharpe"` | `trailing_sharpe()` | 0 |

`scale_exposure = FALSE` is `min_n = min(2, n)`. `TRUE` is `min_n = 1` followed by
`scale_exposure()`.

#### Implications

As proposed, the `portf_return_*()` functions stay as thin wrappers with their
current signatures, defaults, output and attributes, so the blog posts still reproduce.
Behavior that is arguably wrong can be fixed outright and the posts revised, but
new functionality must not change existing results.

#### Open questions

Whether to build it as described. The commit sequence is also only suggested:
pin the wrappers' current
output in tests; add the new functions with their own tests; rebuild the
wrappers on them with the existing tests unchanged; simplify the
`portf_wts_*()` signatures.

#### Cross-references

- D-0004: adopted the direction; this entry describes a proposed design for it.
- D-0002 and D-0003: the exposure, cash and delay behavior to preserve.
