# ftblog — Specification

What is currently true, one item per ruling. Overwritten in place; the
reasons are in `decisions.md`, cited by ID, and status work and open
questions are in `current_state.md`. Each item ends with its status and the
entries it rests on. The status table is script-written. Statuses come from
reading the code on 2026-12-26; nothing was run.

<!-- uncited-allowlist
-->

## Status

<!-- BEGIN GENERATED: status-table -->

| Section | Item | Status | Note |
|---|---|---|---|
| I.1 · Portfolio return functions | Shared helpers | implemented |  |
| I.1 · Portfolio return functions | Behavior tests | implemented |  |
| I.1 · Portfolio return functions | momo_type | implemented |  |
| I.1 · Portfolio return functions | Exposure | implemented |  |
| I.1 · Portfolio return functions | Uninvested weight | implemented |  |
| I.1 · Portfolio return functions | Execution delay | implemented |  |
| I.1 · Portfolio return functions | Cash hurdle, signal dates, volatility cap | rejected | kept off main; no reason recorded |
| I.2 · Shipped data | Base series | implemented |  |
| I.2 · Shipped data | International Real Estate | implemented |  |
| I.2 · Shipped data | T-bill cash | implemented |  |
| I.2 · Shipped data | Cash splice | implemented |  |
| I.2 · Shipped data | Revised proxies | implemented |  |
| I.3 · Direction and policy | Pipeline refactor | not implemented |  |
| I.3 · Direction and policy | Blog code policy | partial | no tag, and neither AAA post pins a commit |

<!-- END GENERATED: status-table -->

---

## Part I — Rulings

### I.1 Portfolio return functions

**Shared helpers.** The `portf_return*` functions share small internal helpers; each
public function supplies a weight function and a column name.
`status: implemented` · *(D-0001)*

**Behavior tests.** Tests use synthetic data whose month ends and momentum rankings are
known by construction.
`status: implemented` · *(D-0001)*

**momo_type.** The choices are listed in each momentum function's signature and
matched once, at the top.
`status: implemented` · *(D-0001)*

**Exposure.** `scale_exposure = FALSE` (default) invests fully in the qualifying assets,
and holds nothing when fewer than 2 qualify (1 if `n_assets = 1`). `TRUE`
holds `1 / n_assets` in each and leaves the rest uninvested.
`status: implemented` · *(D-0002)*

**Uninvested weight.** It earns the column named by `cash`, or 0 when `cash = NULL` (default).
The cash column is never an asset. An asset column with annualized
volatility below 1% raises a warning.
`status: implemented` · *(D-0003)*

**Execution delay.** `exec_delay` is the number of trading days between the signal month end and
the trade. The default is 0. `last_weights` doesn't change with it.
`status: implemented` · *(D-0003)*

**Cash hurdle, signal dates, volatility cap.** `cash_hurdle`, `signal_dates` and `vol_cap` are not on `main`.
`status: rejected: kept off main; no reason recorded` · *(D-0003)*

### I.2 Shipped data

**Base series.** `aaa_returns` is rebuilt from the saved 2023 base, because fund history
can't be downloaded again unchanged.
`status: implemented` · *(D-0003)*

**International Real Estate.** RWX through 2025-07, then VNQI.
`status: implemented` · *(D-0003)*

**T-bill cash.** T-bill cash earns the full bond-equivalent yield.
`status: implemented` · *(D-0003)*

**Cash splice.** DTB3 less BIL's expense ratio before BIL, BIL until 2021-06-01, then SGOV.
`status: implemented` · *(D-0005)*

**Revised proxies.** Better proxies go in `aaa_returns_revised`; `aaa_returns` is unchanged so
the blog posts still reproduce. Gold uses the LBMA price, then COMEX
futures, until GLD. International Real Estate uses TAREX, then FIREX, until
RWX. Treasuries use synthetic par bonds before IEF and TLT.
`status: implemented` · *(D-0006)*

### I.3 Direction and policy

**Pipeline refactor.** Refactor into a pipeline of small functions on plain values. D-0008
proposes the signatures, not yet confirmed. Separate risky assets from cash, score at
month ends, select holdings, weight them and credit residual cash. Preserve
wrapper defaults, results and attributes. Keep model choices explicit in
new functions. See `current_state.md` for compatibility gaps.
`status: not implemented` · *(D-0004, D-0008)*

**Blog code policy.** A fix to wrong behavior may break backward compatibility: revise the post,
link a PDF of the original, and give an `install_github()` pinned to the
commit that reproduces it. Extensions keep benchmarks that preserve the
posts' published results.
`status: partial: no tag, and neither AAA post pins a commit` · *(D-0007)*

---

## Part II — Reference
