# Compute Performance Statistics for Management Procedure Evaluation

Evaluates the performance of a management procedure by computing
statistical metrics across simulated projections. Supports multiple
input types (FLQuants, FLStock, FLStocks, FLom, FLmse, FLmses, and
lists) and computes custom statistics defined by formulas that reference
metrics and reference points.

## Usage

``` r
performance(x, ...) <- value

# S4 method for class 'FLQuants'
performance(
  x,
  statistics = mse::statistics[c("C", "F", "SB", "AAVC")],
  refpts = FLPar(),
  years = setNames(nm = dimnames(x[[1]])$year[-1]),
  om = character(0),
  mp = NULL,
  ...
)

# S4 method for class 'FLo'
performance(
  x,
  refpts = x@refpts,
  statistics = mse::statistics[c("C", "F", "HR", "SB")],
  metrics = NULL,
  om = name(x),
  ...
)

# S4 method for class 'FLombf'
performance(
  x,
  refpts = FLCore::refpts(x),
  statistics = mse::statistics[c("C", "F", "HR", "SB")],
  metrics = NULL,
  om = name(x),
  ...
)

# S4 method for class 'FLmse'
performance(
  x,
  refpts = FLCore::refpts(x),
  statistics = .validStatistics(om(x)),
  metrics = NULL,
  years = dimnames(om(x))$year[-1],
  om = name(x@om),
  mp = NULL,
  control = FALSE,
  ...
)

# S4 method for class 'FLmse,data.frame'
performance(x) <- value

# S4 method for class 'FLmses'
performance(x, ...)

# S4 method for class 'FLmses,data.frame'
performance(x) <- value

# S4 method for class 'list'
performance(x, statistics, refpts = NULL, years = "missing", ...)

# S4 method for class 'FLStock'
performance(
  x,
  statistics,
  metrics = list(R = rec, SB = ssb, B = tsb, C = catch, L = landings, D = discards, F =
    fbar, HR = hr),
  ...
)

# S4 method for class 'FLStocks'
performance(x, statistics, ...)
```

## Arguments

- x:

  An object holding simulation results. Supported classes: `FLQuants`,
  `FLStock`, `FLStocks`, `FLom`, `FLmse`, `FLmses`, or `list`.

- ...:

  Additional arguments passed through (e.g., custom metrics, tracking
  data). For `FLmses`, unnamed calls are row filters on the performance
  table, e.g.
  `performance(runs, mp %like% "MP29", statistic == "yellow")`, combined
  with `&`. Other named arguments are passed to the method for each run.
  For `FLmses`, `period` gives the years to average over: a vector for a
  single period or a named list for several. Unnamed periods are
  labelled by their year range. Output has a `period` column, `year` is
  the last year of the period, and `data` is the mean over the period's
  years. Filters are applied first.

- value:

  Object to assign, an FLmse or FLmses performance table, `data.frame`.

- statistics:

  A list of statistics to compute. Each element must be a named list
  with a formula and metadata (name, desc). See Details.

- refpts:

  Reference points for calculations, typically an `FLPar` object.
  Defaults to the reference points held by inputs that contain them. For
  `FLmses` and lists, a supplied `FLPar` applies to every member, while
  a named list supplies one object per member. `FLQuants` defaults to an
  empty `FLPar()`.

- years:

  Years on which statistics should be computed. Can be:

  - A vector of years to use

  - A named list of year vectors (names become year labels in output)
    Defaults to last year of input if omitted.

- om:

  Optional name for the operating model.

- mp:

  Optional MP identifier, a long description of the MP used. For
  `FLmses`, one value (pasted with the names) or one per FLmse. Defaults
  to the label, or MP1, MP2, ... Must be unique per FLmse.

- metrics:

  Optional metrics object for FLStock/FLStocks input. Can be:

  - An `FLQuants` object with pre-computed metrics

  - A list of metric functions

  - A single function to compute metrics

- control:

  Logical. For FLmse input, include HCR control arguments in output?
  Defaults to FALSE.

## Value

A `data.table` containing computed performance statistics with columns:

- statistic: Name of the computed statistic

- year: Year or period for which statistic was computed

- name: Display name of statistic

- desc: Description of statistic

- iter: Iteration number (or 1 if statistic computes a probability)

- data: The computed value

- om, mp: Identifiers for the analysis

## Details

Each statistic is defined as a named list containing:

- A formula (unnamed element) using metric and reference point names,
  e.g., `~yearMeans(SB/SB0)`

- name: Short name for tables/plots, e.g., `"SB/SB[0]"`

- desc: Longer description, e.g., "Mean spawner biomass relative to
  unfished"

Statistics formulas can reference:

1.  Names of `FLQuants` elements (metrics from estimation)

2.  Parameter names in the `refpts` object

3.  FLQuant dimension names (age, year, unit, season, area)

4.  Functions callable on the source object (for non-FLQuants input)

## See also

[statistics](https://flrproject.org/mse/reference/statistics.md),
`refpts()`,
[`metrics()`](https://flrproject.org/FLCore/reference/metrics.html)

## Author

Iago Mosqueira (WMR)

## Examples

``` r
# LOAD example FLmse object
data(plesim)
# Extract FLQuants using metrics
x <- metrics(om)
performance(x, statistics=statistics[c("SB", "SBMSY", "F", "FMSY")],
  refpts=refpts(om), om="ple", mp="test")
#>            om   biol     mp  year statistic  iter         data     name
#>        <char> <char> <char> <int>    <char> <int>        <num>   <char>
#>     1:    ple   <NA>   test  1961        SB     1 39511.679303   SB (t)
#>     2:    ple   <NA>   test  1961        SB    10 39511.679303   SB (t)
#>     3:    ple   <NA>   test  1961        SB   100 39511.679303   SB (t)
#>     4:    ple   <NA>   test  1961        SB    11 39511.679303   SB (t)
#>     5:    ple   <NA>   test  1961        SB    12 39511.679303   SB (t)
#>    ---                                                                 
#> 37996:    ple   <NA>   test  2055      FMSY    95     4.301398 F/F[MSY]
#> 37997:    ple   <NA>   test  2055      FMSY    96     4.301398 F/F[MSY]
#> 37998:    ple   <NA>   test  2055      FMSY    97     4.301398 F/F[MSY]
#> 37999:    ple   <NA>   test  2055      FMSY    98     4.301398 F/F[MSY]
#> 38000:    ple   <NA>   test  2055      FMSY    99     4.301398 F/F[MSY]
#>                                      desc
#>                                    <char>
#>     1:                    Spawner biomass
#>     2:                    Spawner biomass
#>     3:                    Spawner biomass
#>     4:                    Spawner biomass
#>     5:                    Spawner biomass
#>    ---                                   
#> 37996: Fishing mortality relative to FMSY
#> 37997: Fishing mortality relative to FMSY
#> 37998: Fishing mortality relative to FMSY
#> 37999: Fishing mortality relative to FMSY
#> 38000: Fishing mortality relative to FMSY
# Compute on OM, name taken from slot
performance(om, statistics=statistics[c("SB", "SBMSY", "F", "FMSY")],
  mp="test")
#>            om   biol     mp  year statistic  iter         data     name
#>        <char> <char> <char> <int>    <char> <int>        <num>   <char>
#>     1:    PLE          test  1961        SB     1 39511.679303   SB (t)
#>     2:    PLE          test  1961        SB    10 39511.679303   SB (t)
#>     3:    PLE          test  1961        SB   100 39511.679303   SB (t)
#>     4:    PLE          test  1961        SB    11 39511.679303   SB (t)
#>     5:    PLE          test  1961        SB    12 39511.679303   SB (t)
#>    ---                                                                 
#> 37996:    PLE          test  2055      FMSY    95     4.301398 F/F[MSY]
#> 37997:    PLE          test  2055      FMSY    96     4.301398 F/F[MSY]
#> 37998:    PLE          test  2055      FMSY    97     4.301398 F/F[MSY]
#> 37999:    PLE          test  2055      FMSY    98     4.301398 F/F[MSY]
#> 38000:    PLE          test  2055      FMSY    99     4.301398 F/F[MSY]
#>                                      desc
#>                                    <char>
#>     1:                    Spawner biomass
#>     2:                    Spawner biomass
#>     3:                    Spawner biomass
#>     4:                    Spawner biomass
#>     5:                    Spawner biomass
#>    ---                                   
#> 37996: Fishing mortality relative to FMSY
#> 37997: Fishing mortality relative to FMSY
#> 37998: Fishing mortality relative to FMSY
#> 37999: Fishing mortality relative to FMSY
#> 38000: Fishing mortality relative to FMSY
# Setup an example MSE
control <- mpCtrl(list(
  est = mseCtrl(method=perfect.sa),
  hcr = mseCtrl(method=fixedF.hcr, args=list(ftrg=0.15))))
# ... and run it
mse <- mp(om, ctrl=control, args=list(iy=2025, fy=2030))
#> 2025  - 2026  - 2027  - 2028  - 2029  - 
# Compute performance using all default statistics, data(statistics)
performance(mse, mp="test")
#> Key: <mp, statistic, year>
#>           om   biol     mp  year statistic  iter     data      name
#>       <char> <char> <char> <int>    <char> <int>    <num>    <char>
#>    1:    PLE          test  2025         C     1 1261.108     C (t)
#>    2:    PLE          test  2025         C    10 1303.160     C (t)
#>    3:    PLE          test  2025         C   100 1703.979     C (t)
#>    4:    PLE          test  2025         C    11 1402.612     C (t)
#>    5:    PLE          test  2025         C    12 1453.531     C (t)
#>   ---                                                              
#> 7880:    PLE          test  2026    yellow     1    0.890 P(Yellow)
#> 7881:    PLE          test  2027    yellow     1    0.870 P(Yellow)
#> 7882:    PLE          test  2028    yellow     1    0.780 P(Yellow)
#> 7883:    PLE          test  2029    yellow     1    0.740 P(Yellow)
#> 7884:    PLE          test  2030    yellow     1    0.720 P(Yellow)
#>                                               desc
#>                                             <char>
#>    1:                                        Catch
#>    2:                                        Catch
#>    3:                                        Catch
#>    4:                                        Catch
#>    5:                                        Catch
#>   ---                                             
#> 7880: Probability of being in Kobe yellow quadrant
#> 7881: Probability of being in Kobe yellow quadrant
#> 7882: Probability of being in Kobe yellow quadrant
#> 7883: Probability of being in Kobe yellow quadrant
#> 7884: Probability of being in Kobe yellow quadrant
# or select a few of them
performance(mse, statistics=statistics[c("SBMSY", "FMSY")], mp="test")
#> Key: <mp, statistic, year>
#>           om   biol     mp  year statistic  iter      data       name
#>       <char> <char> <char> <int>    <char> <int>     <num>     <char>
#>    1:    PLE          test  2025      FMSY     1 1.2704782   F/F[MSY]
#>    2:    PLE          test  2025      FMSY    10 1.6370809   F/F[MSY]
#>    3:    PLE          test  2025      FMSY   100 1.2342225   F/F[MSY]
#>    4:    PLE          test  2025      FMSY    11 1.4703439   F/F[MSY]
#>    5:    PLE          test  2025      FMSY    12 1.5022282   F/F[MSY]
#>   ---                                                                
#> 1196:    PLE          test  2030     SBMSY    95 0.6511697 SB/SB[MSY]
#> 1197:    PLE          test  2030     SBMSY    96 0.7036977 SB/SB[MSY]
#> 1198:    PLE          test  2030     SBMSY    97 0.9568992 SB/SB[MSY]
#> 1199:    PLE          test  2030     SBMSY    98 1.1840236 SB/SB[MSY]
#> 1200:    PLE          test  2030     SBMSY    99 0.9837542 SB/SB[MSY]
#>                                     desc
#>                                   <char>
#>    1: Fishing mortality relative to FMSY
#>    2: Fishing mortality relative to FMSY
#>    3: Fishing mortality relative to FMSY
#>    4: Fishing mortality relative to FMSY
#>    5: Fishing mortality relative to FMSY
#>   ---                                   
#> 1196: Spawnwer biomass relative to SBMSY
#> 1197: Spawnwer biomass relative to SBMSY
#> 1198: Spawnwer biomass relative to SBMSY
#> 1199: Spawnwer biomass relative to SBMSY
#> 1200: Spawnwer biomass relative to SBMSY
# Setup an example MSE and run it
control <- mpCtrl(list(
  est = mseCtrl(method=perfect.sa),
  hcr = mseCtrl(method=fixedF.hcr, args=list(ftrg=0.15))))
mse <- mp(om, ctrl=control, args=list(iy=2025, fy=2030))
#> 2025  - 2026  - 2027  - 2028  - 2029  - 
# Combine runs into an FLmses, here the same run under two names
runs <- FLmses(r00=mse, r01=mse)
# Filter rows with bare expressions on any performance column
performance(runs, statistic == "SB", mp %like% "r0")
#>           om   biol     mp  year statistic  iter      data   name
#>       <char> <char> <char> <int>    <char> <int>     <num> <char>
#>    1:    PLE           r00  2025        SB     1  7409.298 SB (t)
#>    2:    PLE           r00  2025        SB    10  5948.554 SB (t)
#>    3:    PLE           r00  2025        SB   100 11887.140 SB (t)
#>    4:    PLE           r00  2025        SB    11 10195.615 SB (t)
#>    5:    PLE           r00  2025        SB    12  6616.340 SB (t)
#>   ---                                                            
#> 1196:    PLE           r01  2030        SB    95  8109.044 SB (t)
#> 1197:    PLE           r01  2030        SB    96  8763.177 SB (t)
#> 1198:    PLE           r01  2030        SB    97 11916.307 SB (t)
#> 1199:    PLE           r01  2030        SB    98 14744.696 SB (t)
#> 1200:    PLE           r01  2030        SB    99 12250.734 SB (t)
#>                  desc  label
#>                <char> <fctr>
#>    1: Spawner biomass    r00
#>    2: Spawner biomass    r00
#>    3: Spawner biomass    r00
#>    4: Spawner biomass    r00
#>    5: Spawner biomass    r00
#>   ---                       
#> 1196: Spawner biomass    r01
#> 1197: Spawner biomass    r01
#> 1198: Spawner biomass    r01
#> 1199: Spawner biomass    r01
#> 1200: Spawner biomass    r01
# Average over a period; year holds the last year of the period
performance(runs, period=2027:2030, statistic == "SB")
#>          om   biol     mp  year statistic  iter      data   name
#>      <char> <char> <char> <int>    <char> <int>     <num> <char>
#>   1:    PLE           r00  2030        SB     1  9057.350 SB (t)
#>   2:    PLE           r00  2030        SB    10  7269.841 SB (t)
#>   3:    PLE           r00  2030        SB   100 12352.484 SB (t)
#>   4:    PLE           r00  2030        SB    11 11059.287 SB (t)
#>   5:    PLE           r00  2030        SB    12  8758.206 SB (t)
#>  ---                                                            
#> 196:    PLE           r01  2030        SB    95  7090.848 SB (t)
#> 197:    PLE           r01  2030        SB    96  7845.982 SB (t)
#> 198:    PLE           r01  2030        SB    97 11056.898 SB (t)
#> 199:    PLE           r01  2030        SB    98 13945.746 SB (t)
#> 200:    PLE           r01  2030        SB    99 11713.950 SB (t)
#>                 desc  label    period
#>               <char> <fctr>    <fctr>
#>   1: Spawner biomass    r00 2027-2030
#>   2: Spawner biomass    r00 2027-2030
#>   3: Spawner biomass    r00 2027-2030
#>   4: Spawner biomass    r00 2027-2030
#>   5: Spawner biomass    r00 2027-2030
#>  ---                                 
#> 196: Spawner biomass    r01 2027-2030
#> 197: Spawner biomass    r01 2027-2030
#> 198: Spawner biomass    r01 2027-2030
#> 199: Spawner biomass    r01 2027-2030
#> 200: Spawner biomass    r01 2027-2030
# Several named periods, one row per statistic, period and run
performance(runs, period=list(short=2026:2027, long=2028:2030),
  statistic %like% "SB")
#>           om   biol     mp  year statistic  iter         data
#>       <char> <char> <char> <int>    <char> <int>        <num>
#>    1:    PLE           r00  2027   PSB20B0     1    0.5500000
#>    2:    PLE           r00  2027    PSBMSY     1    0.1200000
#>    3:    PLE           r00  2027    PSBlim     1    0.9350000
#>    4:    PLE           r00  2027        SB     1 8027.0284449
#>    5:    PLE           r00  2027        SB    10 6292.1866412
#>   ---                                                        
#> 1608:    PLE           r01  2030    minSB0    95    0.1755626
#> 1609:    PLE           r01  2030    minSB0    96    0.1946930
#> 1610:    PLE           r01  2030    minSB0    97    0.2683188
#> 1611:    PLE           r01  2030    minSB0    98    0.3354144
#> 1612:    PLE           r01  2030    minSB0    99    0.2818545
#>                         name
#>                       <char>
#>    1: P(SB > 0.20 %*% SB[0])
#>    2:         P(SB>=SB[MSY])
#>    3:        P(SB>SB[limit])
#>    4:                 SB (t)
#>    5:                 SB (t)
#>   ---                       
#> 1608:          min(SB/SB[0])
#> 1609:          min(SB/SB[0])
#> 1610:          min(SB/SB[0])
#> 1611:          min(SB/SB[0])
#> 1612:          min(SB/SB[0])
#>                                                      desc  label period
#>                                                    <char> <fctr> <fctr>
#>    1: Probability that spawner biomass is above 20% SB[0]    r00  short
#>    2:         Probability of SB greater or equal to SBMSY    r00  short
#>    3:     Probability that spawner biomass is above SBlim    r00  short
#>    4:                                     Spawner biomass    r00  short
#>    5:                                     Spawner biomass    r00  short
#>   ---                                                                  
#> 1608:        Minimum spawner biomass relative to unfished    r01   long
#> 1609:        Minimum spawner biomass relative to unfished    r01   long
#> 1610:        Minimum spawner biomass relative to unfished    r01   long
#> 1611:        Minimum spawner biomass relative to unfished    r01   long
#> 1612:        Minimum spawner biomass relative to unfished    r01   long
```
