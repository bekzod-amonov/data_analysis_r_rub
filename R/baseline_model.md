Baseline model
================

``` r
library(tidyverse)
library(fixest)
source("R/data_pipeline.R")
```

## Step 1 — PLZ fixed effects and regression sample

Before using PLZ fixed effects, let’s check whether SSI actually varies
within postcodes. If almost every postcode had only one SSI value, PLZ
FE would absorb the variation we need.

``` r
# Check whether PLZ FE can use within-postcode SSI variation
zip_ssi<-df|>
group_by(plz)|>
summarise(n=n(),n_ssi=n_distinct(Sozialindexstufe),ssi_sd=sd(Sozialindexstufe),.groups="drop")
summary(zip_ssi[c("n","n_ssi","ssi_sd")])
```

    ##        n              n_ssi           ssi_sd      
    ##  Min.   :   1.0   Min.   :1.000   Min.   :0.0000  
    ##  1st Qu.:   1.0   1st Qu.:1.000   1st Qu.:0.0000  
    ##  Median :   4.0   Median :2.000   Median :0.8413  
    ##  Mean   : 234.5   Mean   :2.685   Mean   :0.8416  
    ##  3rd Qu.: 338.8   3rd Qu.:4.000   3rd Qu.:1.3397  
    ##  Max.   :2663.0   Max.   :7.000   Max.   :2.9451  
    ##                                   NA's   :89

``` r
mean(zip_ssi$n_ssi>1)
```

    ## [1] 0.5068493

``` r
mean(df$plz%in%zip_ssi$plz[zip_ssi$n_ssi>1])
```

    ## [1] 0.9950489

``` r
# Build the common regression sample for M1-M3
reg<-df|>
filter(kaufpreis>0,wohnflaeche>0)|>
drop_na(kaufpreis,Sozialindexstufe,wohnflaeche,zimmeranzahl,baujahr,kategorie_Haus,plz,school_ID)|>
mutate(ln_price=log(kaufpreis),baujahr_cohort=if_else(baujahr<1900,"pre-1900",as.character(floor(baujahr/10)*10)),baujahr_cohort=factor(baujahr_cohort),kategorie_Haus=factor(kategorie_Haus))
nrow(df)
```

    ## [1] 68469

``` r
nrow(reg)
```

    ## [1] 53627

``` r
range(substr(as.character(df$adat),1,4))
```

    ## [1] "2007" "2022"

The listings cover 2007 to 2022, while the SSI refers to 2022. We need
to decide on the sample period and on year fixed effects before
estimating M1.

``` r
# Check how much support we have across SSI levels
support<-reg|>
group_by(Sozialindexstufe)|>
summarise(n=n(),n_plz=n_distinct(plz),.groups="drop")|>
mutate(share=n/sum(n))
support
```

    ## # A tibble: 9 × 4
    ##   Sozialindexstufe     n n_plz   share
    ##              <dbl> <int> <int>   <dbl>
    ## 1                1  9018    98 0.168  
    ## 2                2 15304   157 0.285  
    ## 3                3  9949   113 0.186  
    ## 4                4  6480    89 0.121  
    ## 5                5  4603    83 0.0858 
    ## 6                6  3932    84 0.0733 
    ## 7                7  3370    62 0.0628 
    ## 8                8   188    13 0.00351
    ## 9                9   783    10 0.0146

PLZ fixed effects are feasible: 99.5% of listings are in postcodes with
more than one SSI level. The regression sample keeps 53,627 of 68,469
listings (78%), with missing year built as the main reason for the loss.
SSI 8 and 9 together make up only 1.8% of the sample, so their estimates
will be imprecise. 89 postcodes contain only one listing, which may
point to wrong postcodes.
