## ----setup, include=FALSE----------------------------------------------------------------------
knitr::opts_chunk$set(echo = TRUE)


## ----------------------------------------------------------------------------------------------
####### LOAD PACKAGES
library(dplyr)
library(tidyverse)


## ----------------------------------------------------------------------------------------------

####### 1. READ THE WORKING DIRECTORY FOR ALL FILES

##List all files showing all variablesof interest .tab files
Oluwa_list <- list.files(
  path = "C:/Users/oluwa/OneDrive - University of Glasgow/DISSERTATION/Data Downloaded/RECENT", 
  pattern = "\\.tab$", 
  full.names = TRUE
)


## ----------------------------------------------------------------------------------------------
####### READ AND EXTRACT EACH FILE BY YEAR PATTERN

file_2013 <- Oluwa_list[grepl("shes13i", Oluwa_list)]
data_2013 <- read_delim(file_2013, delim = "\t")


## ----------------------------------------------------------------------------------------------
file_2015 <- Oluwa_list[grepl("shes15i", Oluwa_list)]
data_2015 <- read_delim(file_2015, delim = "\t")


## ----------------------------------------------------------------------------------------------
file_2017 <- Oluwa_list[grepl("shes_17i", Oluwa_list)]
data_2017 <- read_delim(file_2017, delim = "\t")


## ----------------------------------------------------------------------------------------------
file_2019 <- Oluwa_list[grepl("shes19i", Oluwa_list)]
data_2019 <- read_delim(file_2019, delim = "\t")


## ----------------------------------------------------------------------------------------------
file_2021 <- Oluwa_list[grepl("shes21i", Oluwa_list)]
data_2021 <- read_delim(file_2021, delim = "\t")


## ----------------------------------------------------------------------------------------------
####### SELECT VARIABLES OF INTEREST
## YEAR 2013
sel_2013 <- select (data_2013, ghq12scr,LiveArea,BirthPla,  maritalg, Ethnic12,econac12,Involve, numyear2, Sex,ag16g10,URINDSC2,limitill,PCrisis, Contact)
  


## ----------------------------------------------------------------------------------------------
## YEAR 2015
sel_2015 <- select (data_2015, ghq12scr,LiveArea,BIRTHPLA3, maritalg,Ethnic05,econac12,Involve, numyear2, Sex,ag16g10,URINDSC2,limitill,PCrisis, Contact)


## ----------------------------------------------------------------------------------------------
## YEAR 2017
sel_2017 <- select (data_2017, ghq12scr,LiveArea,BIRTHPLA3,maritalg,Ethnic05,econac12,Involve,numyear2,Sex,ag16g10,Urbrur2a,limitill,PCrisis, Contact)



## ----------------------------------------------------------------------------------------------
## YEAR 2019
sel_2019 <- select (data_2019, ghq12scr,LiveArea,BIRTHPLA3,maritalg,Ethnic05,econac12,INVOLV19,numyear2,Sex,ag16g10,Urbrur2a_16 ,limitill,PCRIS19,CONTAC19)


## ----------------------------------------------------------------------------------------------
## YEAR 2021
sel_2021 <- select (data_2021, ghq12scr,LiveArea,BIRTHPLA3,maritalg,Ethnic05,econac12,INVOLV19,numyear2,Sex,ag16g10,urbrur2a_20,limitill,PCRIS19,CONTAC19)


## ----------------------------------------------------------------------------------------------
A13 <- select (data_2013, ghq12scr,LiveArea,BirthPla,  maritalg, Ethnic12,econac12,Involve, numyear2, Sex,ag16g10,URINDSC2,limitill,PCrisis, Contact)


## ----------------------------------------------------------------------------------------------
A15<- select (data_2013, ghq12scr,LiveArea,BirthPla,  maritalg, Ethnic12,econac12,Involve, numyear2, Sex,ag16g10,URINDSC2,limitill,PCrisis, Contact)


## ----------------------------------------------------------------------------------------------
A17 <- select (data_2017, ghq12scr,LiveArea,BIRTHPLA3,maritalg,Ethnic05,econac12,Involve,numyear2,Sex,ag16g10,Urbrur2a,limitill,PCrisis, Contact)


## ----------------------------------------------------------------------------------------------
A19 <- select (data_2019, ghq12scr,LiveArea,BIRTHPLA3,maritalg,Ethnic05,econac12,INVOLV19,numyear2,Sex,ag16g10,Urbrur2a_16 ,limitill,PCRIS19,CONTAC19)


## ----------------------------------------------------------------------------------------------
A21 <- select (data_2021, ghq12scr,LiveArea,BIRTHPLA3,maritalg,Ethnic05,econac12,INVOLV19,numyear2,Sex,ag16g10,urbrur2a_20,limitill,PCRIS19,CONTAC19)



## ----------------------------------------------------------------------------------------------
## FILTERING MISSING VALUES
##2013

sel_2013 <- filter(sel_2013, ghq12scr >= 0, LiveArea >0, BirthPla > 0,maritalg > 0, Ethnic12 > 0,econac12 > 0, Sex > 0, Involve >0,ag16g10 > 0,URINDSC2 > 0,numyear2 >= 0, limitill > 0,Contact >0, PCrisis>0)


## ----------------------------------------------------------------------------------------------
##2015

sel_2015 <- filter(sel_2015, ghq12scr >= 0, LiveArea >0, BIRTHPLA3 > 0, maritalg > 0, Ethnic05 > 0,econac12 > 0,  Sex > 0, Involve >0,ag16g10 > 0,URINDSC2 > 0,numyear2 >= 0, limitill > 0,Contact >0, PCrisis>0)


## ----------------------------------------------------------------------------------------------
##2017

sel_2017 <- filter (sel_2017,ghq12scr >= 0,LiveArea >0, BIRTHPLA3 > 0,maritalg > 0, Ethnic05 > 0,econac12 > 0, Sex > 0, Involve>0,ag16g10 > 0,Urbrur2a > 0,numyear2 >= 0, limitill > 0,Contact >0, PCrisis>0)


## ----------------------------------------------------------------------------------------------
##2019
sel_2019 <- filter (sel_2019, ghq12scr >= 0, LiveArea >0, BIRTHPLA3 > 0, maritalg > 0, Ethnic05 > 0,econac12 > 0,  Sex > 0, INVOLV19 >0,ag16g10 > 0,Urbrur2a_16 > 0,numyear2 >= 0,limitill > 0,CONTAC19 >0, PCRIS19>0)


## ----------------------------------------------------------------------------------------------
##2021

sel_2021 <- filter(sel_2021,ghq12scr >= 0, LiveArea >0, BIRTHPLA3 > 0, maritalg > 0, Ethnic05 > 0,econac12 > 0, Sex > 0, INVOLV19 > 0, ag16g10 > 0,urbrur2a_20 > 0,numyear2 >= 0, limitill > 0,CONTAC19 >0, PCRIS19 > 0)


## ----------------------------------------------------------------------------------------------
####### RENAMING VARIABLES TO A THESAME NAME ACROSS THE YEARS

##2013

rename13var <- sel_2013 %>%
   rename(GHQ_Score = ghq12scr, Lengthof_stay = LiveArea, Birth_country = BirthPla , Maritalstatus = maritalg, Ethnicity = Ethnic12, Economic_activity = econac12,  community_involvement = Involve,num_GPconsult = numyear2,Sex = Sex,Age = ag16g10, Urban_rural = URINDSC2, Limitinglongstandillness =limitill, Num_peoplesupport=PCrisis, oft_contactsupport=Contact
        ) %>%
  mutate(Year = 2013)


## ----------------------------------------------------------------------------------------------
##2015

rename15var <- sel_2015 %>%
  rename(GHQ_Score = ghq12scr,
           Lengthof_stay = LiveArea, Birth_country = BIRTHPLA3 , Maritalstatus = maritalg,
             Ethnicity = Ethnic05, Economic_activity = econac12, community_involvement = Involve, num_GPconsult = numyear2,Sex = Sex,Age = ag16g10,Urban_rural = URINDSC2, Limitinglongstandillness =limitill,Num_peoplesupport=PCrisis, oft_contactsupport=Contact
        ) %>%
  mutate(Year = 2015)


## ----------------------------------------------------------------------------------------------
##2017

rename17var <- sel_2017 %>%
  rename(GHQ_Score = ghq12scr,
          Lengthof_stay = LiveArea, Birth_country = BIRTHPLA3 , Maritalstatus = maritalg,
             Ethnicity = Ethnic05, Economic_activity = econac12, community_involvement = Involve,num_GPconsult = numyear2,Sex = Sex,Age = ag16g10,Urban_rural = Urbrur2a, Limitinglongstandillness =limitill,Num_peoplesupport=PCrisis, oft_contactsupport=Contact
        ) %>%
  mutate(Year = 2017)


## ----------------------------------------------------------------------------------------------
##2019

rename19var <- sel_2019 %>%
  rename(GHQ_Score = ghq12scr,
    Lengthof_stay = LiveArea, Birth_country = BIRTHPLA3, Maritalstatus = maritalg, Ethnicity = Ethnic05, Economic_activity = econac12, community_involvement = INVOLV19,num_GPconsult = numyear2,Sex = Sex,Age = ag16g10,Urban_rural = Urbrur2a_16,Limitinglongstandillness =limitill, Num_peoplesupport=PCRIS19, oft_contactsupport=CONTAC19
        ) %>%
  mutate(Year = 2019)


## ----------------------------------------------------------------------------------------------
##2021

rename21var <- sel_2021 %>%
  rename(GHQ_Score = ghq12scr,
    Lengthof_stay = LiveArea, Birth_country = BIRTHPLA3, Maritalstatus = maritalg, Ethnicity= Ethnic05, Economic_activity = econac12, community_involvement = INVOLV19, num_GPconsult = numyear2, Sex = Sex,Age = ag16g10,Urban_rural = urbrur2a_20,Limitinglongstandillness =limitill,Num_peoplesupport=PCRIS19, oft_contactsupport=CONTAC19
        ) %>%
  mutate(Year = 2021)



## ----------------------------------------------------------------------------------------------
######## VALUE COERCING
## 2013

harmo13 <- rename13var<-rename13var %>%
  mutate( rename13var, 
            Maritalstatus = factor(Maritalstatus,
                  levels = 1:6,
              labels = c("Married/civil partnership","Living as married","Single","Married/civil partnership - separated", "Divorced/dissolved civil partnership","Widowed/surviving civil partner")),
          
           Sex = factor(Sex,
                  levels = 1:2,
                 labels = c("male","female")),
        
           Age  = factor( Age,
                  levels = 1:7,
                 labels = c("16-24","25-34","35-44","45-54","55-64","65-74","75+")),
           
           Urban_rural   = factor( Urban_rural ,
                  levels = 1:2,
                 labels = c("Urban","Rural")),
           
          Limitinglongstandillness  = factor( Limitinglongstandillness,
                  levels = 1:3,
                 labels = c("Limiting LI","Non limiting LI", "No LI"))
         
                    )


## ----------------------------------------------------------------------------------------------
## 2015

harmo15 <- rename15var<-rename15var %>%
  mutate( rename15var, 
            Maritalstatus = factor(Maritalstatus,
                  levels = 1:6,
              labels = c("Married/civil partnership","Living as married","Single","Married/civil partnership - separated", "Divorced/dissolved civil partnership","Widowed/surviving civil partner")),
              
            Sex = factor(Sex,
                  levels = 1:2,
                 labels = c("male","female")),
          
           Age  = factor( Age,
                  levels = 1:7,
                 labels = c("16-24","25-34","35-44","45-54","55-64","65-74","75+")),
           
            Urban_rural   = factor( Urban_rural ,
                  levels = 1:2,
                 labels = c("Urban","Rural")),
           
           Limitinglongstandillness  = factor( Limitinglongstandillness,
                  levels = 1:3,
                 labels = c("Limiting LI","Non limiting LI", "No LI"))
         
            
                   )


## ----------------------------------------------------------------------------------------------
## 2017

harmo17 <- rename17var<-rename17var %>%
  mutate( rename17var, 
            Maritalstatus = factor(Maritalstatus,
                  levels = 1:6,
              labels = c("Married/civil partnership","Living as married","Single","Married/civil partnership - separated", "Divorced/dissolved civil partnership","Widowed/surviving civil partner")),
              
             Sex = factor(Sex,
                  levels = 1:2,
                 labels = c("male","female")),
          
             Age  = factor( Age,
                  levels = 1:7,
                 labels = c("16-24","25-34","35-44","45-54","55-64","65-74","75+")),
           
           Urban_rural   = factor( Urban_rural ,
                  levels = 1:2,
                 labels = c("Urban","Rural")),
           
           Limitinglongstandillness  = factor( Limitinglongstandillness,
                  levels = 1:3,
                 labels = c("Limiting LI","Non limiting LI", "No LI"))
         
                  )


## ----------------------------------------------------------------------------------------------
## 2019

harmo19 <- rename19var<-rename19var %>%
  mutate( rename19var, 
            Maritalstatus = factor(Maritalstatus,
                  levels = 1:6,
              labels = c("Married/civil partnership","Living as married","Single","Married/civil partnership - separated", "Divorced/dissolved civil partnership","Widowed/surviving civil partner")),
              
             Sex = factor(Sex,
                  levels = 1:2,
                 labels = c("male","female")),
          
             Age  = factor( Age,
                  levels = 1:7,
                 labels = c("16-24","25-34","35-44","45-54","55-64","65-74","75+")),
           
           Urban_rural   = factor( Urban_rural ,
                  levels = 1:2,
                 labels = c("Urban","Rural")),
           
          Limitinglongstandillness  = factor( Limitinglongstandillness,
                  levels = 1:3,
                 labels = c("Limiting LI","Non limiting LI", "No LI"))
           
          
                           )


## ----------------------------------------------------------------------------------------------
## 2021

harmo21 <- rename21var <-rename21var %>%
  mutate( rename21var, 
            Maritalstatus = factor(Maritalstatus,
                  levels = 1:6,
              labels = c("Married/civil partnership","Living as married","Single","Married/civil partnership - separated", "Divorced/dissolved civil partnership","Widowed/surviving civil partner")),
              
            Sex = factor(Sex,
                  levels = 1:2,
                 labels = c("male","female")),
         
           Age  = factor( Age,
                  levels = 1:7,
                 labels = c("16-24","25-34","35-44","45-54","55-64","65-74","75+")),
           
           Urban_rural   = factor( Urban_rural ,
                  levels = 1:2,
                 labels = c("Urban","Rural")),
           
           Limitinglongstandillness  = factor( Limitinglongstandillness,
                  levels = 1:3,
                 labels = c("Limiting LI","Non limiting LI", "No LI"))
         
           
                    )


## ----------------------------------------------------------------------------------------------
##### Harmonization and Coercing

	library(dplyr)

##Ethnicity
harmo13 <- rename13var <- rename13var %>%
  mutate(
    Ethnicity = case_when(
      Ethnicity == 1 ~ "White: Scottish",
      Ethnicity == 2 ~ "White: Other British",
      Ethnicity %in% c(3,4,5, 6) ~ "White: Other",
      Ethnicity %in% c( 8, 9, 10, 11, 12) ~ "Asian",
      Ethnicity %in% c(7,13, 14, 15, 16, 17, 18, 19) ~ "Other minority ethnic"
    ),
    Year = 2013
  )


## ----------------------------------------------------------------------------------------------
##2015
harmo15 <- rename15var<- rename15var %>%
  mutate( 
    Ethnicity = case_when(
      Ethnicity == 1 ~ "White: Scottish",
      Ethnicity == 2 ~ "White: Other British",
      Ethnicity == 3 ~  "White: Other",
      Ethnicity == 4 ~ "Asian",
      Ethnicity == 5 ~ "Other minority ethnic"
    ),
    Year = 2015
  )


## ----------------------------------------------------------------------------------------------
##2017
harmo17 <- rename17var<- rename17var %>%
  mutate( 
    Ethnicity = case_when(
      Ethnicity == 1 ~ "White: Scottish",
      Ethnicity == 2 ~ "White: Other British",
      Ethnicity == 3 ~  "White: Other",
      Ethnicity == 4 ~ "Asian",
      Ethnicity == 5 ~ "Other minority ethnic"
    ),
    Year = 2017
  )


## ----------------------------------------------------------------------------------------------
##2019
harmo19 <- rename19var<- rename19var %>%
  mutate( 
    Ethnicity = case_when(
      Ethnicity == 1 ~ "White: Scottish",
      Ethnicity == 2 ~ "White: Other British",
      Ethnicity == 3 ~  "White: Other",
      Ethnicity == 4 ~ "Asian",
      Ethnicity == 5 ~ "Other minority ethnic"
    ),
    Year = 2019
  )


## ----------------------------------------------------------------------------------------------
##2021
harmo21 <- rename21var<- rename21var %>%
  mutate( 
    Ethnicity = case_when(
      Ethnicity == 1 ~ "White: Scottish",
      Ethnicity == 2 ~ "White: Other British",
      Ethnicity == 3 ~  "White: Other",
      Ethnicity == 4 ~ "Asian",
      Ethnicity == 5 ~ "Other minority ethnic"
    ),
    Year = 2021
  )


## ----------------------------------------------------------------------------------------------
## Country of birth
##2013
harmo13 <- rename13var <- rename13var %>% 
  mutate(
    Birth_country = case_when(
    Birth_country  == 1 ~ "Scotland",
    Birth_country  %in% c(2,3,4) ~ "England, Wales or Northern Ireland",
    Birth_country  %in% c(5, 6) ~ "Elsewhere"
    ),
    Year = 2013
  )


## ----------------------------------------------------------------------------------------------
##2015
harmo15 <- rename15var <-rename15var%>%
  mutate(
    Birth_country = case_when(
    Birth_country  == 1 ~ "Scotland",
    Birth_country  == 2 ~ "England, Wales or Northern Ireland",
    Birth_country  == 3 ~ "Elsewhere"
    ),
    Year = 2015
  )


## ----------------------------------------------------------------------------------------------
##2017
harmo17 <- rename17var <-rename17var%>%
  mutate(
    Birth_country = case_when(
    Birth_country  == 1 ~ "Scotland",
    Birth_country  == 2 ~ "England, Wales or Northern Ireland",
    Birth_country  == 3 ~ "Elsewhere"
    ),
    Year = 2017
  )


## ----------------------------------------------------------------------------------------------
##2019
harmo19 <- rename19var <-rename19var%>%
  mutate(
    Birth_country = case_when(
    Birth_country  == 1 ~ "Scotland",
    Birth_country  == 2 ~ "England, Wales or Northern Ireland",
    Birth_country  == 3 ~ "Elsewhere"
    ),
    Year = 2019
  )


## ----------------------------------------------------------------------------------------------
##2021
harmo21 <- rename21var <-rename21var%>%
  mutate(
    Birth_country = case_when(
    Birth_country  == 1 ~ "Scotland",
    Birth_country  == 2 ~ "England, Wales or Northern Ireland",
    Birth_country  == 3 ~ "Elsewhere"
    ),
    Year = 2021
  )


## ----------------------------------------------------------------------------------------------
## Economic activity

harmo13 <- rename13var <- rename13var %>%
  mutate(
    Economic_activity = case_when(
    Economic_activity == 1 ~ "In full-time education",
    Economic_activity  %in% c(2) ~ "In paid employment, self-employed or training",
    Economic_activity  %in% c(3) ~ "Permanently unable to work",
    Economic_activity == 4 ~ "Looking for/intending to look for paid work",
    Economic_activity == 5 ~ "Retired",
    Economic_activity %in% c(6,7) ~ "Looking after home/family/doing something else"
    ))

harmo15 <- rename15var <- rename15var %>%
  mutate(
    Economic_activity = case_when(
    Economic_activity == 1 ~ "In full-time education",
    Economic_activity  %in% c(2) ~ "In paid employment, self-employed or training",
    Economic_activity  %in% c(3) ~ "Permanently unable to work",
    Economic_activity == 4 ~ "Looking for/intending to look for paid work",
    Economic_activity == 5 ~ "Retired",
    Economic_activity %in% c(6,7) ~ "Looking after home/family/doing something else"
    ))

harmo17 <- rename17var <- rename17var %>%
  mutate(
    Economic_activity = case_when(
    Economic_activity == 1 ~ "In full-time education",
    Economic_activity  %in% c(2) ~ "In paid employment, self-employed or training",
    Economic_activity  %in% c(3) ~ "Permanently unable to work",
    Economic_activity == 4 ~ "Looking for/intending to look for paid work",
    Economic_activity == 5 ~ "Retired",
    Economic_activity %in% c(6,7) ~ "Looking after home/family/doing something else"
    ))


harmo19 <- rename19var <- rename19var %>%
  mutate(
    Economic_activity = case_when(
    Economic_activity == 1 ~ "In full-time education",
    Economic_activity  %in% c(2) ~ "In paid employment, self-employed or training",
    Economic_activity == 3 ~ "Permanently unable to work",
    Economic_activity == 4 ~ "Looking for/intending to look for paid work",
    Economic_activity == 5 ~ "Retired",
    Economic_activity %in% c(6,7) ~ "Looking after home/family/doing something else"
    ))


harmo21 <- rename21var <- rename21var %>%
  mutate(
    Economic_activity = case_when(
    Economic_activity == 1 ~ "In full-time education",
    Economic_activity  %in% c(2) ~ "In paid employment, self-employed or training",
    Economic_activity == 3 ~ "Permanently unable to work",
    Economic_activity == 4 ~ "Looking for/intending to look for paid work",
    Economic_activity == 5 ~ "Retired",
    Economic_activity %in% c(6,7) ~ "Looking after home/family/doing something else"
    ))


## ----------------------------------------------------------------------------------------------
## Length of stay

harmo13 <- rename13var <- rename13var %>%
  mutate(
    Lengthof_stay = case_when(
    Lengthof_stay  %in% c(1,2,3) ~ "less than 5 years",
    Lengthof_stay  %in% c(4,5) ~ "5 years and above "
    ),
    Year = 2013
  )


## ----------------------------------------------------------------------------------------------
harmo15 <- rename15var <- rename15var %>%
  mutate(
    Lengthof_stay = case_when(
    Lengthof_stay  %in% c(1,2,3) ~ "less than 5 years",
    Lengthof_stay  %in% c(4,5) ~ "5 years and above "
    ),
    Year = 2015
  )


## ----------------------------------------------------------------------------------------------
harmo17 <- rename17var <- rename17var %>%
  mutate(
    Lengthof_stay = case_when(
    Lengthof_stay  %in% c(1,2,3) ~ "less than 5 years",
    Lengthof_stay  %in% c(4,5) ~ "5 years and above "
    ),
    Year = 2017
  )


## ----------------------------------------------------------------------------------------------
harmo19 <- rename19var <- rename19var %>%
  mutate(
    Lengthof_stay = case_when(
    Lengthof_stay  %in% c(1,2,3) ~ "less than 5 years",
    Lengthof_stay  %in% c(4,5) ~ "5 years and above "
    ),
    Year = 2019
  )



## ----------------------------------------------------------------------------------------------
harmo21 <- rename21var <- rename21var %>%
  mutate(
    Lengthof_stay = case_when(
    Lengthof_stay  %in% c(1,2,3) ~ "less than 5 years",
    Lengthof_stay  %in% c(4,5) ~ "5 years and above "
    ),
    Year = 2021
  )



## ----------------------------------------------------------------------------------------------

##community_involvement
library(dplyr)

harmo13 <- rename13var <- rename13var %>%
  mutate(
    community_involvement = case_when( 
    community_involvement %in% c(1,2) ~ "High involvement",
    community_involvement %in% c(3,4) ~ "Low involvement",
    TRUE ~ NA_character_  # for missing or unexpected values
    ),
    Year = 2013
  )
	


## ----------------------------------------------------------------------------------------------
library(dplyr)

harmo15 <- rename15var <- rename15var %>%
  mutate(
    community_involvement = case_when( 
    community_involvement %in% c(1,2) ~ "High involvement",
    community_involvement %in% c(3,4) ~ "Low involvement",
    TRUE ~ NA_character_  # for missing or unexpected values
    ),
    Year = 2015
  )
	


## ----------------------------------------------------------------------------------------------
library(dplyr)

harmo17 <- rename17var <- rename17var %>%
  mutate(
    community_involvement = case_when( 
    community_involvement %in% c(1,2) ~ "High involvement",
    community_involvement %in% c(3,4) ~ "Low involvement",
    TRUE ~ NA_character_  # for missing or unexpected values
    ),
    Year = 2017
  )
	


## ----------------------------------------------------------------------------------------------
library(dplyr)

harmo19 <- rename19var <- rename19var %>%
  mutate(
    community_involvement = case_when( 
    community_involvement %in% c(1,2) ~ "High involvement",
    community_involvement %in% c(3,4) ~ "Low involvement",
    TRUE ~ NA_character_  # for missing or unexpected values
    ),
    Year = 2019
  )
	


## ----------------------------------------------------------------------------------------------
library(dplyr)

harmo21 <- rename21var <- rename21var %>%
  mutate(
    community_involvement = case_when( 
    community_involvement %in% c(1,2) ~ "High involvement",
    community_involvement %in% c(3,4) ~ "Low involvement",
    TRUE ~ NA_character_  # for missing or unexpected values
    ),
    Year = 2021
  )
	


## ----------------------------------------------------------------------------------------------
## Frequency of Contacting Support
library(dplyr)

harmo13 <- rename13var <- rename13var %>%
  mutate(
    oft_contactsupport = case_when(
      oft_contactsupport %in% c(1,2) ~ "frequent contact", 
      oft_contactsupport %in% c(3,4,5) ~ "infrequent/no contact",
      TRUE ~ NA_character_  # for missing or unexpected values
    ),
    Year = 2013
    )



## ----------------------------------------------------------------------------------------------
library(dplyr)

harmo15 <- rename15var <- rename15var %>%
  mutate(
    oft_contactsupport = case_when(
      oft_contactsupport %in% c(1,2) ~ "frequent contact", 
      oft_contactsupport %in% c(3,4,5) ~ "infrequent/no contact",
      TRUE ~ NA_character_  # for missing or unexpected values
    ),
    Year = 2015
    )


## ----------------------------------------------------------------------------------------------
library(dplyr)

harmo17 <- rename17var <- rename17var %>%
  mutate(
    oft_contactsupport = case_when(
      oft_contactsupport %in% c(1,2) ~ "frequent contact", 
      oft_contactsupport %in% c(3,4,5) ~ "infrequent/no contact",
      TRUE ~ NA_character_  # for missing or unexpected values
    ),
    Year = 2017
    )


## ----------------------------------------------------------------------------------------------
library(dplyr)

harmo19 <- rename19var <- rename19var %>%
  mutate(
    oft_contactsupport = case_when(
      oft_contactsupport %in% c(1,2) ~ "frequent contact", 
      oft_contactsupport %in% c(3,4,5) ~ "infrequent/no contact",
      TRUE ~ NA_character_  # for missing or unexpected values
    ),
    Year = 2019
    )


## ----------------------------------------------------------------------------------------------
library(dplyr)

harmo21 <- rename21var <- rename21var %>%
  mutate(
    oft_contactsupport = case_when(
      oft_contactsupport %in% c(1,2) ~ "frequent contact", 
      oft_contactsupport %in% c(3,4,5) ~ "infrequent/no contact",
      TRUE ~ NA_character_  # for missing or unexpected values
    ),
    Year = 2021
    )


## ----------------------------------------------------------------------------------------------
## APPENDING/BINDING ALL DATASET
## 2013, 2015, 2017, 2019, 2021

Overalldata <- bind_rows(harmo13, harmo15,harmo17, harmo19, harmo21)  


## ----------------------------------------------------------------------------------------------
View(Overalldata)


## ----------------------------------------------------------------------------------------------

##
table_labels <- c(
  
  GHQ_Score = "GHQ-12 Mental Health Score",
  Lengthof_stay = "Length of Stay (Years)",
  Birth_country = "Birth Country",
  Num_peoplesupport = "Number of People for Support",
  oft_contactsupport = "Frequency of Contact",
  num_GPconsult = "GP Consults per Year",
  Limitinglongstandillness = "Limiting Long-term Illness",
  Age = "Age (years)",
  Sex = "Sex",
  Ethnicity = "Ethnicity",
  Community_involvement = "Community Involvement level",
  Economic_activity = "Economic Activity",
  Maritalstatus = "Marital Status",
  Urban_rural = "Urban/Rural Residence"
)



## ----------------------------------------------------------------------------------------------
library(tibble)

variable_table <- enframe(table_labels, name = "Variables", value = "Description")
print(variable_table)



## ----------------------------------------------------------------------------------------------
####### Variable Table

variable_table <- variable_table %>%
  mutate(Domain = case_when(
    Variables %in% c( "Birth_country", "Lengthof_stay") ~ "Acculturation",
    Variables %in% c("Num_peoplesupport", "oft_contactsupport", "Community_involvement") ~ "Social Support",
    Variables %in% c("num_GPconsult", "Limitinglongstandillness") ~ "Healthcare Access and Use",
    Variables %in% c("Income", "Economic_activity", "Urban_rural", "Maritalstatus" ) ~ "Social Determinants of Health",
   Variables %in% c("Sex", "Age", "Ethnicity") ~ "Socio-demographic Controls",
   Variables %in% c("GHQ_Score") ~ "Outcome: Mental Wellbeing",
    TRUE ~ "Other"
  ))



## ----------------------------------------------------------------------------------------------
library(kableExtra)

knitr::kable(variable_table, caption = "Selected Variables , Descriptions and Domains")



## ----------------------------------------------------------------------------------------------

####### Frequency of variables by year

library(dplyr)
library(tidyr)

Overalldata  %>%
  count(Year, GHQ_Score) %>%
  pivot_wider(
    names_from = Year,
    values_from = n,
    values_fill = 0
  )


## ----------------------------------------------------------------------------------------------
Overalldata  %>%
  count(Year, Lengthof_stay ) %>%
  pivot_wider(
    names_from = Year,
    values_from = n,
    values_fill = 0
  )



## ----------------------------------------------------------------------------------------------
 Overalldata %>%
  count(Year, Birth_country ) %>%
  pivot_wider(
    names_from = Year,
    values_from = n,
    values_fill = 0
  )


## ----------------------------------------------------------------------------------------------
library(dplyr)
library(tidyr)

Overalldata  %>%
  count(Year, Ethnicity) %>%
  pivot_wider(
    names_from = Year,
    values_from = n,
    values_fill = 0
  )


## ----------------------------------------------------------------------------------------------
library(dplyr)
library(tidyr)

Overalldata  %>%
  count(Year, Economic_activity) %>%
  pivot_wider(
    names_from = Year,
    values_from = n,
    values_fill = 0
  )


## ----------------------------------------------------------------------------------------------
library(dplyr)
library(tidyr)

Overalldata  %>%
  count(Year, Maritalstatus) %>%
  pivot_wider(
    names_from = Year,
    values_from = n,
    values_fill = 0
  )



## ----------------------------------------------------------------------------------------------
library(dplyr)
library(tidyr)

Overalldata  %>%
  count(Year, num_GPconsult) %>%
  pivot_wider(
    names_from = Year,
    values_from = n,
    values_fill = 0
  )


## ----------------------------------------------------------------------------------------------
library(dplyr)
library(tidyr)

Overalldata %>%
  count(Year, Age) %>%
  pivot_wider(
    names_from = Year,
    values_from = n,
    values_fill = 0
  )


## ----------------------------------------------------------------------------------------------
library(dplyr)
library(tidyr)

Overalldata  %>%
  count(Year, Urban_rural) %>%
  pivot_wider(
    names_from = Year,
    values_from = n,
    values_fill = 0
  )


## ----------------------------------------------------------------------------------------------
library(dplyr)
library(tidyr)

Overalldata %>%
  count(Year, Limitinglongstandillness) %>%
  pivot_wider(
    names_from = Year,
    values_from = n,
    values_fill = 0
  )


## ----------------------------------------------------------------------------------------------
library(dplyr)
library(tidyr)

Overalldata %>%
  count(Year, Sex) %>%
  pivot_wider(
    names_from = Year,
    values_from = n,
    values_fill = 0
  )


## ----------------------------------------------------------------------------------------------
library(dplyr)
library(tidyr)

Overalldata %>%
  count(Year, Num_peoplesupport) %>%
  pivot_wider(
    names_from = Year,
    values_from = n,
    values_fill = 0
  )


## ----------------------------------------------------------------------------------------------
sum(is.na(Overalldata   $ Num_peoplesupport))



## ----------------------------------------------------------------------------------------------
library(dplyr)
library(tidyr)

Overalldata %>%
  count(Year, oft_contactsupport) %>%
  pivot_wider(
    names_from = Year,
    values_from = n,
    values_fill = 0
  )


## ----------------------------------------------------------------------------------------------
library(dplyr)
library(tidyr)

Overalldata %>%
  count(Year, community_involvement ) %>%
  pivot_wider(
    names_from = Year,
    values_from = n,
    values_fill = 0
  )


## ----------------------------------------------------------------------------------------------

## Creating a new column for nativity status inside the overall data frame......

  Overalldata <- Overalldata  %>%
  mutate(migration_status= if_else(Birth_country %in% c("Scotland", "England, Wales or Northern Ireland"), 
                                    "non-migrants", "Immigrants"))


## ----------------------------------------------------------------------------------------------
Overalldata %>%
  count(migration_status) %>%
  mutate(
    percentage = round((n / sum(n)) * 100, 1)
  )



## ----------------------------------------------------------------------------------------------
table(Overalldata$Year, Overalldata$migration_status, useNA = "ifany")


## ----------------------------------------------------------------------------------------------
## Creating a data frame for immigrants

library(dplyr)

Immigrants <- Overalldata %>%
  filter(!Birth_country %in% c("Scotland", "England, Wales or Northern Ireland"))


## ----------------------------------------------------------------------------------------------

## Central Tendency of GHQ12 score (mean, median, Standard deviation)

library(dplyr)

 GHQScore_byYear <- Overalldata %>%
  group_by(Year) %>%
  summarise(
    count = n(),
    mean_GHQ = mean(GHQ_Score),
    median_GHQ = median(GHQ_Score),
    sd_GHQ = sd(GHQ_Score),
    min_GHQ = min(GHQ_Score),
    max_GHQ = max(GHQ_Score),
    .groups = "drop"
  )


## ----------------------------------------------------------------------------------------------
print(GHQScore_byYear)


## ----------------------------------------------------------------------------------------------

####### INTERQUARTILE RANGE OF GHQ SCORE BY NATIVITY 
library(dplyr)

Overalldata %>%
  group_by(migration_status) %>%
  summarise(
    Q1 = quantile(GHQ_Score, 0.25, na.rm = TRUE),
    Median = quantile(GHQ_Score, 0.50, na.rm = TRUE),
    Q3 = quantile(GHQ_Score, 0.75, na.rm = TRUE),
    IQR = IQR(GHQ_Score, na.rm = TRUE),
    .groups = "drop"
  )



## ----------------------------------------------------------------------------------------------
## (a) Frequency table of the mean GHQ score by nativity status

mean_GHQ <- Overalldata %>%
  group_by(Year, migration_status) %>%
  summarise(
    mean_GHQscore = mean(GHQ_Score, na.rm = TRUE),
    se = sd(GHQ_Score, na.rm = TRUE) / sqrt(n()),
    .groups = "drop"
  )


## ----------------------------------------------------------------------------------------------
print(mean_GHQ)


## ----------------------------------------------------------------------------------------------

####### DESCRIPTIVE STATISTICS TABLE

library(dplyr)
library(arsenal)
library(tidyr)
library(kableExtra)

 Overalldata %>%
  tableby(
    migration_status ~ .,
    data = .,
    statistic = list(
      all_continuous() ~ "mean (sd)",
      all_categorical() ~ "count (pct)"
    ),
    test = FALSE
  ) %>%
  summary(
    title = "Descriptive Statistics by migration status",
    labelTranslations = table_labels,
    bold = TRUE,
    results='asis'
  )


## ----------------------------------------------------------------------------------------------
##Frequency table for Migration Status
##mode 
library(dplyr)

library(dplyr)

# Step 1: Define a binary outcome for 'poor mental health' (e.g., GHQ-12 ≥ 4 is common)
prevalence <- Overalldata %>%
  mutate(poor_mental_health = ifelse(GHQ_Score >= 3, 1, 0))

# Step 2: Group by migration_status and calculate prevalence
prevalence_summary <- prevalence %>%
  group_by(migration_status) %>%
  summarise(
    total = n(),
    poor_mental_health_n = sum(poor_mental_health, na.rm = TRUE),
    prevalence = round((poor_mental_health_n / total) * 100, 2)
  )

prevalence_summary





## ----------------------------------------------------------------------------------------------

library(dplyr)

# Step 1: Define a binary outcome for 'poor mental health' (e.g., GHQ-12 ≥ 4 is common)
prevalence <- Overalldata %>%
  mutate(poor_mental_health = ifelse(GHQ_Score >= 3, 1, 0))

# Step 2: Group by migration status and calculate prevalence
preva <- prevalence %>%
  summarise(
    total = n(),
    poor_mental_health_n = sum(poor_mental_health, na.rm = TRUE),
    prevalence = round((poor_mental_health_n / total) * 100, 2)
  )

preva



## ----------------------------------------------------------------------------------------------

####### Visualization - (a) Yearly GHQ Score and migration status

library(ggplot2)


ggplot(mean_GHQ, aes(x = factor(Year), y = mean_GHQscore, fill = migration_status)) + 
  geom_bar(stat = "identity", position = "dodge") +
  geom_errorbar(aes(ymin = mean_GHQscore - se, ymax = mean_GHQscore + se),
                position = position_dodge(width = 0.9), width = 0.25) +
  labs(
    title = "Yearly Mean GHQ Score by Migration Status",
       x = "Year",
       y = "Mean GHQ Score (Lower = Better Mental Health)",
       fill = "migration status",
  caption = "Source: Scottish Health Survey" 
  ) +
  scale_fill_manual(values = c("Immigrants" = "orange", "non-migrants" = "blue")) +
  theme_minimal(base_size = 14)
  



## ----------------------------------------------------------------------------------------------

## Line Graph

library(ggplot2)


ggplot(mean_GHQ, aes(x = Year, y = mean_GHQscore, color = migration_status, group = migration_status)) +
  geom_line(size = 1.2) +
  geom_point(size = 3) +
  geom_errorbar(aes(ymin = mean_GHQscore - se, ymax = mean_GHQscore + se), width = 0.2) +
  scale_color_manual(values = c("non-migrants" = "blue", "Immigrants" = "orange")) +
  labs(
    title = "Average GHQ-12 Score by Migration Status",
    x = "Survey Years",
    y = "GHQ Score (Lower = Better Mental Health)",
    color = "Migration Status"
  ) + 
  scale_x_continuous(breaks = seq(2013, 2021, 2))+
  theme_minimal(base_size = 14) +
  theme(legend.position = "top")



## ----------------------------------------------------------------------------------------------
t.test(GHQ_Score ~ migration_status, data = Overalldata)



## ----------------------------------------------------------------------------------------------
Overalldata$Ethnicity <- as.factor(Overalldata$Ethnicity)

Overalldata$Ethnicity <- relevel(Overalldata$Ethnicity, ref = "White: Scottish") 



## ----------------------------------------------------------------------------------------------
Overalldata$Economic_activity <- as.factor(Overalldata$Economic_activity)

Overalldata$Economic_activity <- relevel(Overalldata$Economic_activity, ref = "In paid employment, self-employed or training") 


## ----------------------------------------------------------------------------------------------
Overalldata$Limitinglongstandillness <- as.factor(Overalldata$Limitinglongstandillness)

Overalldata$Limitinglongstandillness <- relevel(Overalldata$Limitinglongstandillness, ref = "No LI") 


## ----------------------------------------------------------------------------------------------
## Converting  migration_status to a factor 
Overalldata$migration_status <- as.factor(Overalldata$migration_status)

## Relevel it to make "non-migrants" the reference category
Overalldata$migration_status <- relevel(Overalldata$migration_status, ref = "non-migrants")

## Run the model 
m1 <- lm(GHQ_Score ~ migration_status, data = Overalldata)

## View the output
summary(m1)




## ----------------------------------------------------------------------------------------------
## Mental health and residency status
## fully controlled 
## Run mm1 
mm1 <- lm(GHQ_Score ~ migration_status + Age + Sex + Ethnicity + community_involvement + Economic_activity + Maritalstatus + Urban_rural+ Lengthof_stay + num_GPconsult +  Limitinglongstandillness + Num_peoplesupport + oft_contactsupport + factor(Year),
            data = Overalldata) 

## View the output
summary(mm1)



## ----------------------------------------------------------------------------------------------
## Partially controlled  - using fixed variables that applies for pre & post migration
## Run mmp 
mmp <- lm(GHQ_Score ~ migration_status + Age + Sex + Ethnicity + Economic_activity + Maritalstatus + Urban_rural+ Limitinglongstandillness + factor(Year),
            data = Overalldata) 

## View the output
summary(mmp)


## ----------------------------------------------------------------------------------------------
# Frequency table
table(Immigrants$Lengthof_stay)

# Proportions
prop.table(table(Immigrants$Lengthof_stay)) * 100



## ----------------------------------------------------------------------------------------------
## Length of stay
## Visualization

library(ggplot2)

ggplot(Immigrants , aes(x = Lengthof_stay, fill = Lengthof_stay)) +
  geom_bar() +
  labs(title = "Distribution of Length of Stay Among Immigrants",
       x = "Length of Stay Category", y = "Count") +
  theme_minimal() +
  scale_fill_brewer(palette = "blue") +
  theme(legend.position = "none")





## ----------------------------------------------------------------------------------------------
## Comparing GHQ Score across stay groups of immigrants

library(dplyr)

Immigrants %>%
  group_by(Lengthof_stay) %>%
  summarise(
    mean_GHQ = mean(GHQ_Score, na.rm = TRUE),
    sd_GHQ = sd(GHQ_Score, na.rm = TRUE),
    n = n()
  )


## ----------------------------------------------------------------------------------------------
## t test for length of stay and mental health
t.test(GHQ_Score ~ Lengthof_stay, data = Immigrants)



## ----------------------------------------------------------------------------------------------
## length of stay with covariates
Staymodel<-lm(GHQ_Score ~ Lengthof_stay + Age + Sex + Ethnicity + Economic_activity + Maritalstatus + Urban_rural+ Limitinglongstandillness + factor(Year),
            data = Immigrants) 

## View the output
summary(Staymodel)



## ----------------------------------------------------------------------------------------------
Overalldata$Ethnicity <- as.factor(Overalldata$Ethnicity)

Overalldata$Ethnicity <- relevel(Overalldata$Ethnicity, ref = "White: Scottish") 



## ----------------------------------------------------------------------------------------------
Overalldata$Economic_activity <- as.factor(Overalldata$Economic_activity)

Overalldata$Economic_activity <- relevel(Overalldata$Economic_activity, ref = "In paid employment, self-employed or training") 


## ----------------------------------------------------------------------------------------------
Overalldata$Limitinglongstandillness <- as.factor(Overalldata$Limitinglongstandillness)

Overalldata$Limitinglongstandillness <- relevel(Overalldata$Limitinglongstandillness, ref = "No LI") 


## ----------------------------------------------------------------------------------------------
##Fit an interaction model

supmodel <- lm(GHQ_Score ~ Num_peoplesupport * migration_status, data = Overalldata)

summary(supmodel)



## ----------------------------------------------------------------------------------------------
library(ggplot2)

ggplot(Overalldata, aes(x = Num_peoplesupport, y = GHQ_Score, color = migration_status)) +
  geom_point(alpha = 0.2) +
  geom_smooth(method = "lm", se = TRUE) +
  labs(
    title = "Interaction: Num of Support People and Migration Status on Mental Health",
    x = "Number of Perceived Support People  ",
    y = "GHQ Score(Lower = Better Mental Health)",
    color = "migration_status"
  ) +
  theme_minimal()



## ----------------------------------------------------------------------------------------------
# Model with interaction between number of social support and residency status

##fully controlled

supmodel1_interaction <- lm(GHQ_Score ~ Num_peoplesupport * residency_status + Lengthof_stay  + community_involvement + Age + Sex + Ethnicity  + Economic_activity + Maritalstatus + Urban_rural+ num_GPconsult + Limitinglongstandillness +  factor(Year),
                        data = Overalldata)

## View the output
summary(supmodel1_interaction)

                        


## ----------------------------------------------------------------------------------------------
##partially controlled

Psupmodel1_interaction <- lm(GHQ_Score ~ Num_peoplesupport * residency_status + Age + Sex + Ethnicity  + Economic_activity + Maritalstatus + Urban_rural + Limitinglongstandillness +  factor(Year),
                        data = Overalldata)

## View the output
summary(Psupmodel1_interaction)



## ----------------------------------------------------------------------------------------------
Overalldata$oft_contactsupport <- as.factor(Overalldata$oft_contactsupport)

Overalldata$oft_contactsupport <- relevel(Overalldata$oft_contactsupport, ref = "infrequent/no contact") 


## ----------------------------------------------------------------------------------------------
##Fit an interaction model for frequency of contact

Frsupmodel <- lm(GHQ_Score ~ oft_contactsupport * migration_status, data = Overalldata)

summary(Frsupmodel)


## ----------------------------------------------------------------------------------------------
# Model with interaction between frequency of contacting support and migration_status

#fully controlled 
FFrsupmodel <- lm(GHQ_Score ~ oft_contactsupport * migration_status + Lengthof_stay  + community_involvement + Age + Sex + Ethnicity  + Economic_activity + Maritalstatus + Urban_rural+ num_GPconsult + Limitinglongstandillness +  factor(Year),
                        data = Overalldata)

## View the output
summary(FFrsupmodel)


## ----------------------------------------------------------------------------------------------
#Partially controlled 

PFrsupmodel <- lm(GHQ_Score ~ oft_contactsupport * migration_status + Age + Sex + Ethnicity  + Economic_activity + Maritalstatus + Urban_rural + Limitinglongstandillness +  factor(Year),
                        data = Overalldata)

## View the output
summary(PFrsupmodel)


## ----------------------------------------------------------------------------------------------
Overalldata$community_involvement <- as.factor(Overalldata$community_involvement)

Overalldata$community_involvement <- relevel(Overalldata$community_involvement, ref = "Low involvement") 


## ----------------------------------------------------------------------------------------------
## Testing the main effect of community involvement only

com_model <- lm(GHQ_Score ~ community_involvement, data = Overalldata)

summary(com_model )


## ----------------------------------------------------------------------------------------------
## Testing the interaction effect between community involvement and residency status

# Main effects and interaction
com_model_interaction <- lm(GHQ_Score ~ community_involvement * migration_status, data = Overalldata)

summary(com_model_interaction)



## ----------------------------------------------------------------------------------------------

## Partial model with confounders
Pcom_model_interaction <- lm(GHQ_Score ~ community_involvement * migration_status +
                   Age + Sex + Ethnicity + Economic_activity + Maritalstatus +
                   Urban_rural + Limitinglongstandillness + factor(Year),
                 data = Overalldata)


summary(Pcom_model_interaction)



## ----------------------------------------------------------------------------------------------


### Fit linear regression with interaction
GPmodel <- lm(num_GPconsult ~ GHQ_Score * migration_status, data = Overalldata)

# 4. Model summary
summary(GPmodel)



## ----------------------------------------------------------------------------------------------
## Adjusted model with confounders

PGPmodel <- lm(num_GPconsult ~ GHQ_Score * migration_status +
                   Age + Sex + Ethnicity + Economic_activity + Maritalstatus +
                   Urban_rural + Limitinglongstandillness + factor(Year),
                 data = Overalldata)
summary(PGPmodel)


## ----------------------------------------------------------------------------------------------

## Visualiasation of interaction between Mental Health and migration_status on Healthcare Utilisation 

# Load required packages
library(ggplot2)

# Fit the model
GPmodel <- lm(num_GPconsult ~ GHQ_Score * migration_status, data = Overalldata)

# Create predicted values for plotting
new_data <- expand.grid(
  GHQ_Score = seq(min(Overalldata$GHQ_Score, na.rm = TRUE),
                  max(Overalldata$GHQ_Score, na.rm = TRUE),
                  length.out = 100),
migration_status = unique(Overalldata$migration_status)
)

# Add predictions and CIs
new_data$pred <- predict(GPmodel, newdata = new_data, interval = "confidence")[, "fit"]
new_data$lwr  <- predict(GPmodel, newdata = new_data, interval = "confidence")[, "lwr"]
new_data$upr  <- predict(GPmodel, newdata = new_data, interval = "confidence")[, "upr"]

# Plot
ggplot(new_data, aes(x = GHQ_Score, y = pred, color = migration_status, fill = migration_status)) +
  geom_line(size = 1) +
  geom_ribbon(aes(ymin = lwr, ymax = upr), alpha = 0.2, color = NA) +
  labs(
    title = "Interaction Between Mental Health and Migration Status on Healthcare Utilisation",
    x = "GHQ Score (Higher = Worse Mental Health)",
    y = "Predicted Number of GP Consultations",
    color = "Residency Status",
    fill = "Residency Status"
  ) +
  theme_minimal(base_size = 14)


