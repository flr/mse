# Changelog

## mse 2.4.15

### NEW FEATURES

- `compare()` methods for FLmse and FLmses objects. Tracking metrics
  `pid` and `time` are ignored in the comparison.
- `performance(FLmses)` accepts filters on any performance column,
  e.g. `performance(runs, statistic == "SB")`.
- `performance(FLmses)` accepts `period` to average over one or several
  named periods.
- `performance(FLmses)` adds an optional `label` column, from the names
  of the FLmse elements or the `label` argument.
- `c(FLmses, FLmses)` merges the performance tables of both objects.
- `[` on FLmses subsets the performance table to the selected runs,
  matching by `label` when present.
- `performance<-` accepts a data.frame for FLmses objects.
- [`mps()`](https://flrproject.org/mse/reference/mps.md) accepts a list
  of options for longer arguments.

### USER-VISIBLE CHANGES

- `performance` tables, including those stored in FLmses, have their
  standard columns first, in the order
  `om, biol, mp, year, statistic, iter, data, name, desc, label`,
  followed by any extra columns. `label` is only present when available.
- [`performance()`](https://flrproject.org/mse/reference/performance.md)
  no longer returns `type` and `run` columns. `mp` is now the long
  identifier of each MP, unique per FLmse, and `label` is an optional
  short name used in plots. Arguments `type` and `run` have been
  removed: use `mp`.
- `performance(FLmses)` builds `mp` from a single `mp` value pasted with
  the names of the FLmse, or from one `mp` per FLmse, defaulting to the
  label or names. A single `label` is pasted with the names too.
- `tracking(FLmses)` identifies each run by its `mp`, and adds `om` and
  `label` when the performance table has them. It replaces the `run`
  column. Columns are ordered
  `om, biol, mp, year, metric, iter, data, label`.
- The tracking table of an FLmse, set by
  [`mp()`](https://flrproject.org/mse/reference/mp.md), has
  `biol, year, metric, iter, data` as its first columns.
- [`mps()`](https://flrproject.org/mse/reference/mps.md) no longer has a
  `type` argument: the names of the runs are used as `mp`.
- `performance(list(FLo))` pastes a given `mp` with the names of the
  list.
- [`c()`](https://rdrr.io/r/base/c.html) on FLmses rejects arguments
  that are not FLmses objects, and stops if an `mp` (or `mp` and
  `label`, when both tables have it) repeats across the objects.
- [`FLmses()`](https://flrproject.org/mse/reference/FLmses-class.md)
  accepts FLo objects, converting each to a run.
- [`mps()`](https://flrproject.org/mse/reference/mps.md) checks module
  options.
- `performance(FLmse)` improved to take extra arguments.

### BUG FIXES

- [`c()`](https://rdrr.io/r/base/c.html) on FLmses with an empty
  performance table no longer fails.
- `performance(FLmses)` stops with an error when a given `mp` is not
  unique per FLmse.

## mse 2.4.14

### BUG FIXES

- years argument was not passed to performance(FLQuants) for some lists

## mse 2.4.13

### BUG FIXES

- refpts is now correctly handled in performance(), with correct
  defaults.
- performance table has standard column names, order and type enforced.

## mse 2.4.10

### NEW FEATURES

- `append(FLombf, FLombf, after)` method to join two operating models at
  a year boundary.
- `append(FLom, FLom, after)` method to join two operating models at a
  year boundary.
- - `vb(FLonmbf)` method computes for each biol using corresponding
    fisheries.

### USER-VISIBLE CHANGES

- `tunebisect` now accepts the window argument to return the complete om
  and oem objects.
- `performance(FLmse)` handles metrics as formulas or values in …

### BUG FIXES

- Class definition for FLmse needed a prototype call for tracking slot,
  as data.table is a S3 class.

## mse 2.4.9

### BUG FIXES

- performance() repeated the run column for certain calls
- .combinegoFish now uses combine to merge refpts so it works if refpts
  has more than one row

### USER-VISIBLE CHANGES

- tac.is now accepts a different number of years to compute F status quo
  in intermediate year projection
- Altered default metrics for plot(FLom), same as plot(FLstock)
- tracking for om (F.om, Sb.om, B.om abnd C.om) now reflect the advice
  year value (ay)
- mps has a clearer interface and dispatch for parallelization

## mse 2.4.4

### BUG FIXES

- Depends package changed to get all of FLasher loaded

### USER-VISIBLE CHANGES

- ‘management_lag’ in mp() args must be greater than 0

### USER-VISIBLE CHANGES

- mp() does not accept a management_lag smaller than 1, otherwise OM
  won’t update.

## mse 2.4.3

### BUG FIXES

- The correct ‘fy’ is now set in mp() when ‘data_lag’, ‘management_lag’
  and ‘frq’ are all \> 1

## mse 2.4.2

### NEW FEATURES

- The `setcontrol` function allows changes on the fly to an mpCtrl
  object, for example inside a call to
  [`mp()`](https://flrproject.org/mse/reference/mp.md),
  e.g. `mp(om, control=setcontrol(ctrl, hcr=list(min=0.1))` to change
  the existing value for the `min` argument to a new one.

### USER-VISIBLE CHANGES

- plot_hockeystick.hcr uses geom_label rather than geom_text.
- oem will simplify stock according to dims of observations\$stk only

### BUG FIXES

- iter(FLmses) used wrong name for object when subsetting tracking
  data.table.

## mse 2.2.2

### NEW FEATURES

- New hockeystick.hcr, can be used to set multiple HS-shaped HCRs.

## mse 2.2

### NEW FEATURES

- The FLom class now derives from a parent virtual class FLo.
- A FLombf class contains slots [@biols](https://github.com/biols), of
  class FLBiols, and [@fisheries](https://github.com/fisheries), of
  class FLFisheries.
- mp() now class a goFish method for each of the FLo-derived classes:
  FLom and FLombf.
- oem modules need to take an FLo-based object as input.
- tracking is handled by methods dealing with stock being of either
  FLStock or FLStocks class.
- Added performance(FLombf) to be called by performance(FLmse).
- merge(FLQuant, data.table) method to assemble output tables.
- debugf() method for FLom and FLombf, applies to projection slot.

### USER-VISIBLE CHANGES

- Argument indicators in performance() has been renamed statistics, to
  clarify the role of that element. Indicator is now restricted to refer
  to empirical metrics obtained from operating model observations that
  are used to provide indications of changes in stock status. For
  example, catch rates by fleet.
- dims(FLombf) returns unit and season data.

## mse 2.1

### NEW FEATURES

- metrics method for FLmse, calls metrics(FLStock).
- control(FLmse) and control(FLmse)\<- can extract or modify individual
  list elements.
- Accessors for <FLoem@observations> and
  [@deviances](https://github.com/deviances) now accept a subsetting
  name, as in observations(FLoem, “stk”).
- Inputs to tunebisect() are now checked for coherence and dimensions.
- fwd(FLom) calls FLasher::fwd(stock(FLom), sr(FLom), …).

### BUG FIXES

- Bug in calculation for multiple years, recycling of refpts going first
  along years, not iters.

## mse 2.0

### USER-VISIBLE CHANGES

- genArgs renamed args
- ctrl.mp renamed ctrl
- elements of ctrl.mp don’t use ctrl.## anymore
- mp oem default became NULL

### BUG FIXES

- mlc.est fixed
- it wrongly passed to goFish fixed
- oem set of dataYears fixed
- mp without oem now creates one which is conform the other objects.

## mse 1.0

### USER-VISIBLE CHANGES

- metric.phcr, C.obs and C.est added to the tracking matrix
- length.est renamed to mlc.est

### BUG FIXES

- movingF hcr and phcr fied to work with FLPars

## mse 0.9

### USER-VISIBLE CHANGES

- Complete new code base.

### BUG FIXES

### UTILITIES

### DOCUMENTATION

### DEPRECATED & DEFUNCT

## mse 0.0.4

### USER-VISIBLE CHANGES

- Methods moved to FLCore: rnoise, rlnoise
