library(tidyverse)

# load data
housing<-read_csv("data/cross_section/CampusFile_HK_2022.csv",col_types=cols(plz=col_character(),ergg_1km=col_character(),gid2019=col_character(),kid2019=col_character()),show_col_types=FALSE)|>
filter(blid=="North Rhine-Westphalia")
distance<-read_csv("data/distance_to_schools.csv",col_types=cols(ergg_1km=col_character(),school_ID=col_character()),show_col_types=FALSE)
ssi<-read_delim("data/2022_social_index.csv",delim=";",col_types=cols(Schulnummer=col_character()),show_col_types=FALSE)|>
mutate(Sozialindexstufe=suppressWarnings(as.numeric(Sozialindexstufe)))

# housing cleaning
num_vars<-c("kaufpreis","wohnflaeche","grundstuecksflaeche","schlafzimmer","zimmeranzahl","badezimmer","baujahr")
missing_codes<-c(-5,-6,-7,-8,-9,-10,-11)
missing_labels<-c("Implausible value","Old variable","Not specified","Variable for other types only","Other missing","Future variable","Anonymized")

housing<-housing|>
mutate(across(all_of(num_vars),~suppressWarnings(as.numeric(.x))),kategorie_Haus=replace(kategorie_Haus,kategorie_Haus%in%missing_labels,NA_character_),plz=replace(plz,plz%in%missing_labels,NA_character_))|>
mutate(across(all_of(num_vars),~replace(.x,.x%in%missing_codes,NA_real_)),
kaufpreis=if_else(kaufpreis>5e7,NA_real_,kaufpreis),
wohnflaeche=if_else(wohnflaeche>10000,NA_real_,wohnflaeche),
grundstuecksflaeche=if_else(grundstuecksflaeche>5000,NA_real_,grundstuecksflaeche),
zimmeranzahl=if_else(zimmeranzahl>25,NA_real_,zimmeranzahl),
schlafzimmer=if_else(schlafzimmer>20|(!is.na(zimmeranzahl)&schlafzimmer>zimmeranzahl),NA_real_,schlafzimmer),
badezimmer=if_else(badezimmer>15,NA_real_,badezimmer),
baujahr=if_else(baujahr<1000|baujahr>2120,NA_real_,baujahr))

# nearest and second-nearest primary schools
nearest<-distance|>
filter(school_type==2,nn_order==1)|>
transmute(ergg_1km,school_ID,dist)
second<-distance|>
filter(school_type==2,nn_order==2)|>
transmute(ergg_1km,school2_ID=school_ID,dist2=dist)

primary<-nearest|>
left_join(second,by="ergg_1km")|>
left_join(ssi|>transmute(school_ID=Schulnummer,Sozialindexstufe),by="school_ID")|>
left_join(ssi|>transmute(school2_ID=Schulnummer,SSI2=Sozialindexstufe),by="school2_ID")

# common analytical dataframe
df<-housing|>
inner_join(primary,by="ergg_1km")|>
filter(between(Sozialindexstufe,1,9))