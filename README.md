
<!-- README.md is generated from README.Rmd. Please edit that file -->

# comecol

<!-- badges: start -->

<!-- badges: end -->

The goal of comecol is to provide useful function for community ecology.

## Installation

You can install the development version of comecol from
[GitHub](https://github.com/) with:

``` r
# install.packages("pak")
pak::pak("fgillet3/comecol")
```

## Example

This is a basic example which shows you how to solve a common problem:

``` r
library(comecol)
#> Loading required package: vegan
#> Loading required package: permute
#> Loading required package: agricolae
#> Loading required package: gclus
#> Loading required package: cluster
#> Registered S3 method overwritten by 'gclus':
#>   method         from 
#>   reorder.hclust vegan
#> Loading required package: ggplot2
#> Loading required package: plyr
#> Loading required package: ggpubr
#> 
#> Attaching package: 'ggpubr'
#> The following object is masked from 'package:plyr':
#> 
#>     mutate
## basic example code
data(sweetpotato)

# Check ANOVA assumptions
shapiro.test(resid(aov(sweetpotato$yield ~ sweetpotato$virus)))
#> 
#>  Shapiro-Wilk normality test
#> 
#> data:  resid(aov(sweetpotato$yield ~ sweetpotato$virus))
#> W = 0.95878, p-value = 0.7663
bartlett.test(sweetpotato$yield, sweetpotato$virus)
#> 
#>  Bartlett test of homogeneity of variances
#> 
#> data:  sweetpotato$yield and sweetpotato$virus
#> Bartlett's K-squared = 2.3886, df = 3, p-value = 0.4958

# Since assumptions are met, perform the parametric tests:
ggplert(
  yield,
  virus,
  data = sweetpotato,
  reorder = TRUE,
  xlab = "Virus",
  ylab = "Yield")
#> $comparison
#>        mean       se       sd  min  max median n group
#> cc 24.40000 2.084067 3.609709 21.7 28.5   23.0 3     b
#> fc 12.86667 1.246774 2.159475 10.6 14.9   13.1 3     c
#> ff 36.33333 4.233727 7.333030 28.0 41.8   39.2 3     a
#> oo 36.90000 2.482606 4.300000 32.1 40.4   38.2 3     a
#> 
#> $p.value
#> [1] 0.0007334172
#> 
#> $p.adjust
#> [1] "holm"
#> 
#> $plot
```

<img src="man/figures/README-example-1.png" alt="" width="100%" />
