Baseline model
================

``` r
library(tidyverse)
library(fixest)
source("R/data_pipeline.R")
```

## Step 1: Baseline sample

``` r
# Keep listings with all variables needed for the baseline models
reg<-df|>
filter(kaufpreis>0,wohnflaeche>0)|>
drop_na(kaufpreis,Sozialindexstufe,wohnflaeche,zimmeranzahl,baujahr,kategorie_Haus,plz,school_ID)|>
mutate(
ln_price=log(kaufpreis),
baujahr_cohort=if_else(baujahr<1900,"pre-1900",as.character(floor(baujahr/10)*10)),
baujahr_cohort=factor(baujahr_cohort),
kategorie_Haus=factor(kategorie_Haus)
)
c(df=nrow(df),reg=nrow(reg))
```

    ##    df   reg 
    ## 24009 18929

The regression sample keeps 18,929 of 24,009 matched listings. Almost
all lost listings have no year built or house type, so our results refer
to listings with complete information.

## Step 2: SSI variation within postcodes

``` r
# PLZ fixed effects need different SSI levels within a postcode
zip_ssi<-reg|>
group_by(plz)|>
summarise(n=n(),n_ssi=n_distinct(Sozialindexstufe),ssi_sd=sd(Sozialindexstufe),.groups="drop")
summary(zip_ssi[c("n","n_ssi","ssi_sd")])
```

    ##        n              n_ssi           ssi_sd      
    ##  Min.   :  1.00   Min.   :1.000   Min.   :0.0000  
    ##  1st Qu.:  9.00   1st Qu.:2.000   1st Qu.:0.4024  
    ##  Median : 20.00   Median :2.000   Median :0.6840  
    ##  Mean   : 26.51   Mean   :2.422   Mean   :0.7901  
    ##  3rd Qu.: 31.00   3rd Qu.:3.000   3rd Qu.:1.1847  
    ##  Max.   :159.00   Max.   :6.000   Max.   :2.8868  
    ##                                   NA's   :57

``` r
mean(zip_ssi$n_ssi>1)
```

    ## [1] 0.7829132

``` r
mean(reg$plz%in%zip_ssi$plz[zip_ssi$n_ssi>1])
```

    ## [1] 0.9134661

PLZ fixed effects are usable: 91% of listings are in postcodes with more
than one SSI level.
