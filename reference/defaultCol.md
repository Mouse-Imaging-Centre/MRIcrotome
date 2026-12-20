# Default colour palette for overlays

Returns the default colour palette used by
[`overlay`](https://mouse-imaging-centre.github.io/MRIcrotome/reference/overlay.md):
a red-to-yellow ramp with 255 colours. Set the `MRIcrotomeCol` option to
change it, e.g. `options(MRIcrotomeCol = heat.colors(255))`.

## Usage

``` r
defaultCol()
```

## Value

A character vector of colours.

## Examples

``` r
defaultCol()
#>   [1] "#FF0000" "#FF0100" "#FF0200" "#FF0300" "#FF0400" "#FF0500" "#FF0600"
#>   [8] "#FF0700" "#FF0800" "#FF0900" "#FF0A00" "#FF0B00" "#FF0C00" "#FF0D00"
#>  [15] "#FF0E00" "#FF0F00" "#FF1000" "#FF1100" "#FF1200" "#FF1300" "#FF1400"
#>  [22] "#FF1500" "#FF1600" "#FF1700" "#FF1800" "#FF1900" "#FF1A00" "#FF1B00"
#>  [29] "#FF1C00" "#FF1D00" "#FF1E00" "#FF1F00" "#FF2000" "#FF2100" "#FF2200"
#>  [36] "#FF2300" "#FF2400" "#FF2500" "#FF2600" "#FF2700" "#FF2800" "#FF2900"
#>  [43] "#FF2A00" "#FF2B00" "#FF2C00" "#FF2D00" "#FF2E00" "#FF2F00" "#FF3000"
#>  [50] "#FF3100" "#FF3200" "#FF3300" "#FF3400" "#FF3500" "#FF3600" "#FF3700"
#>  [57] "#FF3800" "#FF3900" "#FF3A00" "#FF3B00" "#FF3C00" "#FF3D00" "#FF3E00"
#>  [64] "#FF3F00" "#FF4000" "#FF4100" "#FF4200" "#FF4300" "#FF4400" "#FF4500"
#>  [71] "#FF4600" "#FF4700" "#FF4800" "#FF4900" "#FF4A00" "#FF4B00" "#FF4C00"
#>  [78] "#FF4D00" "#FF4E00" "#FF4F00" "#FF5000" "#FF5100" "#FF5200" "#FF5300"
#>  [85] "#FF5400" "#FF5500" "#FF5600" "#FF5700" "#FF5800" "#FF5900" "#FF5A00"
#>  [92] "#FF5B00" "#FF5C00" "#FF5D00" "#FF5E00" "#FF5F00" "#FF6000" "#FF6100"
#>  [99] "#FF6200" "#FF6300" "#FF6400" "#FF6500" "#FF6600" "#FF6700" "#FF6800"
#> [106] "#FF6900" "#FF6A00" "#FF6B00" "#FF6C00" "#FF6D00" "#FF6E00" "#FF6F00"
#> [113] "#FF7000" "#FF7100" "#FF7200" "#FF7300" "#FF7400" "#FF7500" "#FF7600"
#> [120] "#FF7700" "#FF7800" "#FF7900" "#FF7A00" "#FF7B00" "#FF7C00" "#FF7D00"
#> [127] "#FF7E00" "#FF7F00" "#FF8000" "#FF8100" "#FF8200" "#FF8300" "#FF8400"
#> [134] "#FF8500" "#FF8600" "#FF8700" "#FF8800" "#FF8900" "#FF8A00" "#FF8B00"
#> [141] "#FF8C00" "#FF8D00" "#FF8E00" "#FF8F00" "#FF9000" "#FF9100" "#FF9200"
#> [148] "#FF9300" "#FF9400" "#FF9500" "#FF9600" "#FF9700" "#FF9800" "#FF9900"
#> [155] "#FF9A00" "#FF9B00" "#FF9C00" "#FF9D00" "#FF9E00" "#FF9F00" "#FFA000"
#> [162] "#FFA100" "#FFA200" "#FFA300" "#FFA400" "#FFA500" "#FFA600" "#FFA700"
#> [169] "#FFA800" "#FFA900" "#FFAA00" "#FFAB00" "#FFAC00" "#FFAD00" "#FFAE00"
#> [176] "#FFAF00" "#FFB000" "#FFB100" "#FFB200" "#FFB300" "#FFB400" "#FFB500"
#> [183] "#FFB600" "#FFB700" "#FFB800" "#FFB900" "#FFBA00" "#FFBB00" "#FFBC00"
#> [190] "#FFBD00" "#FFBE00" "#FFBF00" "#FFC000" "#FFC100" "#FFC200" "#FFC300"
#> [197] "#FFC400" "#FFC500" "#FFC600" "#FFC700" "#FFC800" "#FFC900" "#FFCA00"
#> [204] "#FFCB00" "#FFCC00" "#FFCD00" "#FFCE00" "#FFCF00" "#FFD000" "#FFD100"
#> [211] "#FFD200" "#FFD300" "#FFD400" "#FFD500" "#FFD600" "#FFD700" "#FFD800"
#> [218] "#FFD900" "#FFDA00" "#FFDB00" "#FFDC00" "#FFDD00" "#FFDE00" "#FFDF00"
#> [225] "#FFE000" "#FFE100" "#FFE200" "#FFE300" "#FFE400" "#FFE500" "#FFE600"
#> [232] "#FFE700" "#FFE800" "#FFE900" "#FFEA00" "#FFEB00" "#FFEC00" "#FFED00"
#> [239] "#FFEE00" "#FFEF00" "#FFF000" "#FFF100" "#FFF200" "#FFF300" "#FFF400"
#> [246] "#FFF500" "#FFF600" "#FFF700" "#FFF800" "#FFF900" "#FFFA00" "#FFFB00"
#> [253] "#FFFC00" "#FFFD00" "#FFFF00"
options(MRIcrotomeCol = colorRampPalette(c("white", "red"))(255))
defaultCol()[1]
#> [1] "#FFFFFF"
options(MRIcrotomeCol = NULL)
```
