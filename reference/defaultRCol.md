# Default reverse colour palette for overlays

Returns the default colour palette used for negative values when
`symmetric=TRUE` in
[`overlay`](https://mouse-imaging-centre.github.io/MRIcrotome/reference/overlay.md):
a blue-to-turquoise ramp with 255 colours. Set the `MRIcrotomeRcol`
option to change it, e.g. `options(MRIcrotomeRcol = cm.colors(255))`.

## Usage

``` r
defaultRCol()
```

## Value

A character vector of colours.

## Examples

``` r
defaultRCol()
#>   [1] "#0000FF" "#0000FF" "#0001FF" "#0002FF" "#0003FF" "#0004FF" "#0005FF"
#>   [8] "#0006FF" "#0007FF" "#0008FF" "#0009FF" "#000AFF" "#000BFF" "#000CFF"
#>  [15] "#000DFF" "#000EFF" "#000FFF" "#0010FF" "#0011FF" "#0012FF" "#0013FF"
#>  [22] "#0014FF" "#0015FF" "#0016FF" "#0017FF" "#0018FF" "#0019FF" "#001AFF"
#>  [29] "#001BFF" "#001BFF" "#001CFF" "#001DFF" "#001EFF" "#001FFF" "#0020FF"
#>  [36] "#0021FF" "#0022FF" "#0023FF" "#0024FF" "#0025FF" "#0026FF" "#0027FF"
#>  [43] "#0028FF" "#0029FF" "#002AFF" "#002BFF" "#002CFF" "#002DFF" "#002EFF"
#>  [50] "#002FFF" "#0030FF" "#0031FF" "#0032FF" "#0033FF" "#0034FF" "#0035FF"
#>  [57] "#0036FF" "#0036FF" "#0037FF" "#0038FF" "#0039FF" "#003AFF" "#003BFF"
#>  [64] "#003CFF" "#003DFF" "#003EFF" "#003FFF" "#0040FF" "#0041FF" "#0042FF"
#>  [71] "#0043FF" "#0044FF" "#0045FF" "#0046FF" "#0047FF" "#0048FF" "#0049FF"
#>  [78] "#004AFF" "#004BFF" "#004CFF" "#004DFF" "#004EFF" "#004FFF" "#0050FF"
#>  [85] "#0051FF" "#0051FF" "#0052FF" "#0053FF" "#0054FF" "#0055FF" "#0056FF"
#>  [92] "#0057FF" "#0058FF" "#0059FF" "#005AFF" "#005BFF" "#005CFF" "#005DFF"
#>  [99] "#005EFF" "#005FFF" "#0060FF" "#0061FF" "#0062FF" "#0063FF" "#0064FF"
#> [106] "#0065FF" "#0066FF" "#0067FF" "#0068FF" "#0069FF" "#006AFF" "#006BFF"
#> [113] "#006CFF" "#006CFF" "#006DFF" "#006EFF" "#006FFF" "#0070FF" "#0071FF"
#> [120] "#0072FF" "#0073FF" "#0074FF" "#0075FF" "#0076FF" "#0077FF" "#0078FF"
#> [127] "#0079FF" "#007AFF" "#007BFF" "#007CFF" "#007DFF" "#007EFF" "#007FFF"
#> [134] "#0080FF" "#0081FF" "#0082FF" "#0083FF" "#0084FF" "#0085FF" "#0086FF"
#> [141] "#0087FF" "#0088FF" "#0088FF" "#0089FF" "#008AFF" "#008BFF" "#008CFF"
#> [148] "#008DFF" "#008EFF" "#008FFF" "#0090FF" "#0091FF" "#0092FF" "#0093FF"
#> [155] "#0094FF" "#0095FF" "#0096FF" "#0097FF" "#0098FF" "#0099FF" "#009AFF"
#> [162] "#009BFF" "#009CFF" "#009DFF" "#009EFF" "#009FFF" "#00A0FF" "#00A1FF"
#> [169] "#00A2FF" "#00A3FF" "#00A3FF" "#00A4FF" "#00A5FF" "#00A6FF" "#00A7FF"
#> [176] "#00A8FF" "#00A9FF" "#00AAFF" "#00ABFF" "#00ACFF" "#00ADFF" "#00AEFF"
#> [183] "#00AFFF" "#00B0FF" "#00B1FF" "#00B2FF" "#00B3FF" "#00B4FF" "#00B5FF"
#> [190] "#00B6FF" "#00B7FF" "#00B8FF" "#00B9FF" "#00BAFF" "#00BBFF" "#00BCFF"
#> [197] "#00BDFF" "#00BEFF" "#00BEFF" "#00BFFF" "#00C0FF" "#00C1FF" "#00C2FF"
#> [204] "#00C3FF" "#00C4FF" "#00C5FF" "#00C6FF" "#00C7FF" "#00C8FF" "#00C9FF"
#> [211] "#00CAFF" "#00CBFF" "#00CCFF" "#00CDFF" "#00CEFF" "#00CFFF" "#00D0FF"
#> [218] "#00D1FF" "#00D2FF" "#00D3FF" "#00D4FF" "#00D5FF" "#00D6FF" "#00D7FF"
#> [225] "#00D8FF" "#00D9FF" "#00D9FF" "#00DAFF" "#00DBFF" "#00DCFF" "#00DDFF"
#> [232] "#00DEFF" "#00DFFF" "#00E0FF" "#00E1FF" "#00E2FF" "#00E3FF" "#00E4FF"
#> [239] "#00E5FF" "#00E6FF" "#00E7FF" "#00E8FF" "#00E9FF" "#00EAFF" "#00EBFF"
#> [246] "#00ECFF" "#00EDFF" "#00EEFF" "#00EFFF" "#00F0FF" "#00F1FF" "#00F2FF"
#> [253] "#00F3FF" "#00F4FF" "#00F5FF"
```
