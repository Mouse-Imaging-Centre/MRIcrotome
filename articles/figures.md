# Making pretty figures using MRIcrotome

MRIcrotome draws figures from 3D arrays. This vignette uses the volumes
that
[`exampleVolumes()`](https://mouse-imaging-centre.github.io/MRIcrotome/reference/exampleVolumes.md)
returns: *anatVol*, a real cut-out of a mouse brain MRI from the RMINC
test data, *stats*, a made-up map of t-statistics in the same space, and
*labels*, which divides the anatomy by intensity into dark (1) and light
(2) tissue. (Note for RMINC users: with your own data, *anatVol* and
*stats* would be the output of *mincArray*.)

``` r

library(grid)
library(MRIcrotome)
```

    ## 
    ## Attaching package: 'MRIcrotome'

    ## The following object is masked from 'package:graphics':
    ## 
    ##     legend

``` r

v <- exampleVolumes()
anatVol <- v$anatomy
stats <- v$stats
labels <- v$labels
dim(anatVol)
```

    ## [1] 50 50 50

The best way to use MRIcrotome is through pipes. MRIcrotome exports the
`%>%` pipe from *magrittr*, and the native pipe `|>` (R 4.1 and later)
works too. The graphics subsystem is *grid* graphics, which is why
*grid* is loaded above.

That’s it for the set-up. On to actual package usage.

## Simple figures

Starting off with the simplest figure; a coronal slice through the
brain.

``` r

sliceSeries(nrow = 1, slices=25) %>% 
  anatomy(anatVol, low=700, high=1400) %>% 
  draw()
```

![](figures_files/figure-html/unnamed-chunk-2-1.png)

That’s the basic anatomy of displaying MRI anatomy. It always begins
with a call to sliceSeries, following by a call to anatomy, and finally
the command to draw the results.

Let’s prettify it, and overlay the stats.

``` r

sliceSeries(nrow = 1, slices=25) %>% 
  anatomy(anatVol, low=700, high=1400) %>% 
  overlay(stats, low=2, high=6, symmetric = TRUE) %>%
  draw()
```

![](figures_files/figure-html/unnamed-chunk-3-1.png)

So far, so good. A legend would be nice, though.

``` r

sliceSeries(nrow = 1, begin=20, end=35) %>% 
  anatomy(anatVol, low=700, high=1400) %>% 
  overlay(stats, low=2, high=6, symmetric = TRUE) %>%
  legend("t-statistics") %>%
  draw()
```

![](figures_files/figure-html/unnamed-chunk-4-1.png)

The command is called sliceSeries for a reason …

``` r

sliceSeries(nrow = 5, ncol=5, begin=5, end=45) %>% 
  anatomy(anatVol, low=700, high=1400) %>% 
  overlay(stats, low=2, high=6, symmetric = TRUE) %>%
  legend("t-statistics") %>%
  draw()
```

![](figures_files/figure-html/unnamed-chunk-5-1.png)

You can also have more than one slice series:

``` r

sliceSeries(nrow = 8, begin=5, end=45) %>% 
  anatomy(anatVol, low=700, high=1400) %>% 
  sliceSeries() %>% # if no arguments are specified, reuse previous sliceSeries args
  anatomy() %>% # if no arguments are specified, reuse previous anatomy call
  overlay(stats, low=2, high=6, symmetric = TRUE) %>%
  legend("t-statistics") %>%
  draw()
```

![](figures_files/figure-html/unnamed-chunk-6-1.png)

And with some titles:

``` r

sliceSeries(nrow = 8, begin=5, end=45) %>% 
  anatomy(anatVol, low=700, high=1400) %>% 
  addtitle("Anatomy") %>%
  sliceSeries() %>%
  anatomy() %>%
  overlay(stats, low=2, high=6, symmetric = TRUE) %>%
  addtitle("Stats") %>%
  legend("t-statistics") %>%
  draw()
```

![](figures_files/figure-html/unnamed-chunk-7-1.png)

And change the layout orientation

``` r

sliceSeries(ncol = 8, begin=5, end=45) %>% 
  anatomy(anatVol, low=700, high=1400) %>% 
  addtitle("Anatomy") %>%
  sliceSeries() %>%
  anatomy() %>%
  overlay(stats, low=2, high=6, symmetric = TRUE) %>%
  addtitle("Stats") %>%
  legend("t-statistics") %>%
  draw(layout = "row")
```

![](figures_files/figure-html/unnamed-chunk-8-1.png)

Multiple legends

``` r

sliceSeries(ncol = 8, begin=5, end=45) %>% 
  anatomy(anatVol, low=700, high=1400) %>% 
  addtitle("Anatomy") %>%
  legend() %>%
  sliceSeries() %>%
  anatomy() %>%
  overlay(stats, low=2, high=6, symmetric = TRUE) %>%
  addtitle("Stats") %>%
  legend("t-statistics") %>%
  draw(layout = "row")
```

![](figures_files/figure-html/unnamed-chunk-9-1.png)

Let’s do multiple legends on the same slice series, going with a column
layout. A reused
[`anatomy()`](https://mouse-imaging-centre.github.io/MRIcrotome/reference/anatomy.md)
can have its own legend too.

``` r

sliceSeries(nrow = 8, begin=5, end=45) %>% 
  anatomy(anatVol, low=700, high=1400) %>% 
  addtitle("Anatomy") %>%
  sliceSeries() %>%
  anatomy() %>%
  legend() %>%
  overlay(stats, low=2, high=6, symmetric = TRUE) %>%
  addtitle("Stats") %>%
  legend("t-statistics") %>%
  draw()
```

![](figures_files/figure-html/unnamed-chunk-10-1.png)

It can also do contours

``` r

sliceSeries(nrow = 1, begin=20, end=35) %>% 
  anatomy(anatVol, low=700, high=1400) %>% 
  contours(anatVol, levels=c(1000, 1400), col="blue") %>%
  draw()
```

![](figures_files/figure-html/unnamed-chunk-11-1.png)

Of course contours can be mixed with sliceSeries as you please

``` r

sliceSeries(nrow = 1, begin=20, end=35) %>% 
  anatomy(anatVol, low=700, high=1400) %>% 
  sliceSeries() %>%
  anatomy() %>%
  contours(anatVol, levels=c(1000, 1400), col="blue") %>%
  sliceSeries() %>%
  contours(anatVol, levels=c(1000, 1400), col="blue") %>%
  draw()
```

![](figures_files/figure-html/unnamed-chunk-12-1.png)

Contours can be given different colours, linetypes, and widths

``` r

sliceSeries(nrow = 1, begin=20, end=35) %>% 
  contours(anatVol, levels=c(1000, 1400), col=c("blue", "red"), lwd=1:2, lty=c(1,3)) %>%
  draw()
```

![](figures_files/figure-html/unnamed-chunk-13-1.png)

The most likely use is combined with stats - let’s highlight the most
significant:

``` r

sliceSeries(nrow = 1, begin=20, end=35) %>% 
  anatomy(anatVol, low=700, high=1400) %>% 
  overlay(stats, low=2, high=6, symmetric = TRUE) %>%
  legend("t-statistics") %>%
  contours(abs(stats), levels=c(3,5), lwd=2, lty=c(3,1), col="green") %>%
  draw()
```

![](figures_files/figure-html/unnamed-chunk-14-1.png)

Contours can of course have legends, too.

``` r

sliceSeries(nrow = 1, begin=20, end=35) %>% 
  anatomy(anatVol, low=700, high=1400) %>% 
  overlay(stats, low=2, high=6, symmetric = TRUE) %>%
  legend("t-statistics") %>%
  contours(abs(stats), levels=c(3,5), lwd=2, lty=c(3,1), col="green") %>%
  legend("Most sig.") %>%
  draw()
```

![](figures_files/figure-html/unnamed-chunk-15-1.png)

Contours can also outline regions of a volume of labels, such as an
atlas or a segmentation. Here label 1 (the dark tissue) is outlined; the
legend shows the label value.

``` r

sliceSeries(nrow = 1, begin=20, end=35) %>% 
  anatomy(anatVol, low=700, high=1400) %>% 
  contours(labels, labels = 1, col = "magenta") %>%
  legend("dark tissue") %>%
  draw()
```

![](figures_files/figure-html/unnamed-chunk-16-1.png)

And contours can take on any colour scale

``` r

sliceSeries(nrow = 1, begin=20, end=35) %>% 
  anatomy(anatVol, low=700, high=1400) %>% 
  contours(abs(stats), levels=2:6, col=topo.colors(255), lty=3) %>%
  legend("t statistics") %>%
  draw()
```

![](figures_files/figure-html/unnamed-chunk-17-1.png)

And of course works in slice series with multiple slices too

``` r

sliceSeries(nrow=5, ncol=6, begin=3, end=48) %>%
  contours(anatVol, levels=c(1000, 1200, 1500), col=gray.colors(255)) %>%
  draw()
```

![](figures_files/figure-html/unnamed-chunk-18-1.png)

Opacity can be controlled with the alpha parameter to anatomy and
overlay:

``` r

sliceSeries(nrow=5, begin=15, end=35) %>%
  anatomy(anatVol, low=700, high=1400) %>%
  overlay(stats, 2, 6, symmetric = TRUE, alpha=0.1) %>%
  addtitle("alpha=0.1") %>%
  sliceSeries() %>% anatomy() %>%
  overlay(stats, 2, 6, symmetric = TRUE, alpha=0.5) %>%
  addtitle("alpha=0.5") %>%  
  sliceSeries() %>% anatomy() %>%
  overlay(stats, 2, 6, symmetric = TRUE, alpha=0.9) %>%
  addtitle("alpha=0.9") %>%  
  draw()
```

![](figures_files/figure-html/unnamed-chunk-19-1.png)

And you can add indicators of your slice selection

``` r

sliceSeries(nrow=5, begin=15, end=35) %>%
  anatomy(anatVol, low=700, high=1400) %>%
  overlay(stats, 2, 6, symmetric = TRUE, alpha=0.1) %>%
  addtitle("alpha=0.1") %>%
  sliceSeries() %>% anatomy() %>%
  overlay(stats, 2, 6, symmetric = TRUE, alpha=0.5) %>%
  addtitle("alpha=0.5") %>%  
  sliceSeries() %>% anatomy() %>%
  overlay(stats, 2, 6, symmetric = TRUE, alpha=0.9) %>%
  addtitle("alpha=0.9") %>%  
  legend("t-statistics") %>%
  contourSliceIndicator(anatVol, c(700, 1400)) %>%
  draw()
```

![](figures_files/figure-html/unnamed-chunk-20-1.png)

If you’d rather display a slice underneath the slice indicators, you can
do that too

``` r

sliceSeries(nrow=5, begin=15, end=35) %>%
  anatomy(anatVol, low=700, high=1400) %>%
  overlay(stats, 2, 6, symmetric = TRUE, alpha=0.1) %>%
  addtitle("alpha=0.1") %>%
  sliceSeries() %>% anatomy() %>%
  overlay(stats, 2, 6, symmetric = TRUE, alpha=0.5) %>%
  addtitle("alpha=0.5") %>%  
  sliceSeries() %>% anatomy() %>%
  overlay(stats, 2, 6, symmetric = TRUE, alpha=0.9) %>%
  addtitle("alpha=0.9") %>%  
  legend("t-statistics") %>%
  anatomySliceIndicator(anatVol, 700, 1400) %>%
  draw()
```

![](figures_files/figure-html/unnamed-chunk-21-1.png)

Let’s see some possible permutations of slice dimensions and
sliceIndicator dimensions

``` r

sliceSeries(nrow=5, begin=15, end=35) %>%
  anatomy(anatVol, low=700, high=1400) %>%
  legend("intensity") %>%
  contourSliceIndicator(anatVol,c(700, 1400)) %>%
  draw()
```

![](figures_files/figure-html/unnamed-chunk-22-1.png)

``` r

sliceSeries(nrow=5, begin=15, end=35, dimension = 1) %>%
  anatomy(anatVol, low=700, high=1400) %>%
  legend("intensity") %>%
  contourSliceIndicator(anatVol, c(700, 1400)) %>%
  draw()
```

![](figures_files/figure-html/unnamed-chunk-22-2.png)

``` r

sliceSeries(nrow=5, begin=10, end=40, dimension = 3) %>%
  anatomy(anatVol, low=700, high=1400) %>%
  legend("intensity") %>%
  contourSliceIndicator(anatVol, c(700, 1400)) %>%
  draw()
```

![](figures_files/figure-html/unnamed-chunk-22-3.png)

``` r

sliceSeries(nrow=5, begin=10, end=40, dimension = 3) %>%
  anatomy(anatVol, low=700, high=1400) %>%
  legend("intensity") %>%
  contourSliceIndicator(anatVol, c(700, 1400), dimension = 2) %>%
  draw()
```

![](figures_files/figure-html/unnamed-chunk-22-4.png)
