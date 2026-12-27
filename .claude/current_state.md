# ftblog current state

**What this file is.** Status and work, not rulings. `specification.md`
states the rulings and carries the status table. `decisions.md` is the
journal, cited by ID. This file is overwritten in place as work lands.

**Editing rule.** Keep it terse and keep it true. Cite decisions by ID, never
by date. If a fact here drifts from the code, the code wins and this file is
wrong; fix it.

**As of:** 2026-12-26, from reading the source and Git files. No package code
or tests were run, and the package was not built or checked.

---

## Summary

`main` includes `aaa_returns_revised`. Exposure scaling, cash crediting and execution delay are
implemented. The pipeline refactor has not been started in this project's
chats.

---

## Code compared with decisions

| Area | Code today | Decision or intent |
|---|---|---|
| Shared helpers | implemented | matches (D-0001) |
| `momo_type` | four choices, `match.arg()` up front | matches (D-0001) |
| Exposure | `scale_exposure`, `.momo_weights()` without `min_assets` | matches (D-0002); replaced the 1/n_assets quirk |
| Cash, delay | `cash`, `exec_delay` | matches (D-0003) |
| Pipeline of plain-value functions | functions still take and return xts, with `weights` attributes | intended (D-0004); see `pipeline-design.md` |
| `.create_aaa_returns()` | still in the package, truncates at "/2023" | moving it is unconfirmed |
| Blog posts pinned | no tag; neither AAA post pins a commit (read 2026-12-26) | policy says to pin when behavior changes (D-0007) |

---

## Problems seen in the code (by reading, not running)

- `man/aaa_returns.Rd` says 7024 rows. That is the 2023 length;
  `aaa_returns_revised.Rd` says 7755 and its test expects the same index.
- `update_aaa_returns()` applies `na.omit()` across all assets, so one missing
  price drops that date's returns for every asset, without a message.
- `portf_summary()` and `to_monthly_returns()` use PerformanceAnalytics (in
  Suggests) without the `requireNamespace()` check the weight functions use.
- Roxygen typos: "These function use", and "to calculate to calculate" for
  `portf_return_momo_min_var`.

---

## Pipeline compatibility review

The complete second paste in 9d8d820c is in `pipeline-design.md` (D-0004).
The suggested four commits still need confirmation. At d1d1416:

- Keep the inclusive score window of n_days + 1 rows. Optimizers use
  last(..., n_days_vol) within that window. Equal-weight momentum has no
  volatility parameter. Preserve the minimum holding count and scale by
  the number selected, including any asset assigned zero weight.
- Map exec_delay to lag = exec_delay + 1. Return lagged daily weights and
  unlagged last_weights with the original asset columns. Keep the added
  risk-free column internal to wrappers. Existing test-portf_return.R
  covers delay and scaling. Add a pipeline equivalence case.
- The cash warning already uses 1% annualized volatility. DTB3 already
  compounds over calendar gaps in .tbill_returns(). The old fix is obsolete.
- A downstream [redacted] calls .split_cash(), .momo_weights(),
  .month_end_weights() and .weights_to_return() directly. Coordinate its
  migration before retiring those helpers.

The exported aaa-todo memory also mentions a Sharpe test warning, the
e29b42c message, four measurement scripts and a possible cash-before-NA-drop
issue. Verify these leads before treating them as defects.

## Blog reproducibility

The AAA posts install the latest ftblog. Since they were written, the data
runs through 2026-11, International Real Estate switches to VNQI, and Cash
changed. Full-sample and out-of-sample figures can differ from the published
ones. The exported calls the posts use still match the signatures.

---

## Live open questions

1. **How should the pipeline handle absent cash and optimizer signatures?**
   The design requires a risk-free series. Existing wrappers accept NULL
   and earn zero on residual weight. Preserve that behavior. Check callers
   of the two-argument weight functions before dropping `n_days_vol`.
2. **Should the posts be pinned, and to which commit?** 2d7d24f is the last
   commit before the data update.
3. **Merge the unmerged IERBX proxy and raw price script work?**
4. **Should `.create_aaa_returns()` move to `data-raw/`?**

---

## Unconfirmed proposals

None of these is a decision. Where the unmerged commits are is in
`thread-notes.md`.

- **Move `.create_aaa_returns()` out of the package into `data-raw/`.** Josh
  asked whether a script would be better; Claude said yes. No reply.
  (chat 3a1a3136)
- **Keep the weight-function signature for a cash hurdle**, using a date
  lookup such as `cash[index(r)]` instead of passing row numbers. Claude's
  position; no reply. (chat 3a1a3136)
- **Tag 2d7d24f and pin the two AAA posts to it.** Claude's suggestion; no
  reply. (chat 3a1a3136)
- **Note in the "sharpe" docs that it favors low-volatility assets.** From a
  review Josh pasted in; Claude called it optional. (chat 3a1a3136)
- **Every new model feature defaults to existing behavior.** Claude's
  proposal; no reply. (chat 3a1a3136)
- **Use IERBX for International Real Estate 1997-10 to 2004-09**, replacing
  TAREX and most of the XRFIX span. Committed, authored by Claude, not merged.
- **Save every raw price series used to build the data**
  (`data-raw/aaa_prices.R`). Committed, not merged; its message says it has
  not been run.

---

## Next

1. Confirm the pipeline sequence and pin wrapper behavior in tests before refactoring.
2. Settle the open questions above.

---

## Deferred Items

*As of D-0007. The as-of line names the newest `decisions.md` entry.*

- **Zero-volatility cash in the Sharpe ranking.** Was parked until the cash
  work; `cash` now removes the named column, and a cash-like column left in
  warns (D-0003).

---

## Private files

The GitHub repo is public.

- `.gitignore` excludes `.claude/`, except `specification.md`, `decisions.md`
  and `current_state.md`, which are tracked, and the research outputs in the root
  (`*.csv`, `*.out`, `*.rds`), and `.Rbuildignore` excludes the same from a
  build. Added 2026-12-26 and checked with `git check-ignore -v`,
  `git status --ignored`, and each regex against the file list; not checked by
  building. Older branches do not have these rules.
- No tracked file on any local or remote-tracking branch matches the rules.

---
