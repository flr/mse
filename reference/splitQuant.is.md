# Split a target across fisheries

Splits the specified fishing control value across multiple fisheries
according to the proportions provided in `split`. The resulting controls
are combined into a single `fwdControl` object.

## Usage

``` r
splitQuant.is(stk, ctrl, split, quant, args, tracking)
```

## Arguments

- stk:

  An FLStock object containing stock information.

- ctrl:

  An FLasher forward control object (`fwdControl`) specifying the
  control year, quantity and target value.

- split:

  A numeric vector or list specifying the relative proportions allocated
  to each fishery. Values are normalised internally to sum to one.

- quant:

  Character string specifying the quantity to control. Defaults to the
  first unique quantity in `ctrl`.

- args:

  A list of additional arguments. Must contain:

  frq

  :   Frequency information.

  stock

  :   Biological information used when `quant` is `"f"` or `"fbar"`.

- tracking:

  Tracking information to be returned unchanged.

## Value

A list containing:

- ctrl:

  An updated `fwdControl` object with the control value distributed
  across fisheries according to `split`.

- tracking:

  The original tracking information.

## Details

When `quant` is `"f"` or `"fbar"`, the biological information and
minimum and maximum fishing ages are also added to the control object.

The proportions supplied in `split` are normalised by dividing each
element by their sum. A separate control is generated for each fishery,
with the original control value multiplied by the corresponding
proportion.

For fishing mortality controls (`quant = "f"` or `"fbar"`), the stock
information and fishing age range are additionally specified in the
resulting control object.

## See also

[`FLasher::fwdControl()`](https://rdrr.io/pkg/FLasher/man/fwdControl.html)
