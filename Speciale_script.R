##################################################################################
### Speciale - juni 2025, Institut for Statskundskab, vejleder Mads AE
## Lasse SK og Jacob Risager Villadsen
##################################################################################
## Titel: Kvinder i magtens centrum
# En global undersøgelse af sammenhængen mellem kvinders repræsentation i 
# regeringer og varetagelsen af kvinders politiske interesser
##################################################################################

# Sætter vores arbejdsmappe: 
setwd("SÆT_ARBEJDSMAPPEN_HER")

# Først kører vi relevante pakker i R.
library(vdemdata)
library(glmmTMB)
library(dplyr)
library(purrr)
library(slider)
library(tidyr)
library(car)
library(countrycode)
library(devtools)
library(fixest)
library(forcats)
library(ggplot2)
library(gridExtra)
library(lmtest)
library(marginaleffects)
library(modelsummary)
library(openxlsx)
library(plm)
library(readxl)
library(rworldmap)
library(rworldxtra)
library(rnaturalearth)      
library(rnaturalearthdata)  
library(sf)                 
library(sandwich)
library(usethis)
library(viridis)
library(WDI)
library(panelAR) # Installeret fra https://cran.r-project.org/src/contrib/Archive/panelAR/

# Specificerer options ift. modelsummary.
options(
  OutDec = ",",
  modelsummary_factory_latex = "kableExtra"
)

# Loader datasættet til at arbejde med det.
D_whogov_manyindic_controls <- read.csv("Speciale_datasæt_FKG549_BMN935.csv")

#
##
###OBS: Linje 58 til 630 bruges til at rense, sammenflette og konstruere datasættet "Speciale_datasæt_FKG549_BMN935"
## Med dette datasæt loaded, kan disse linjer altså springes over.
# Scriptet indeholder alle de analyser, forudsætningstest, robusthedstjek og figurer som indgår i specialet.

#################################
# Loader først WhoGov datasættet:
#################################

D_whogov <- read.csv("WhoGov_crosssectional_V3.0.csv")

View(D_whogov)

## Inspicerer landekoderne
# Inspicerer datasættet - bruger iso3c kaldet country_isocode
unique(D_whogov$country_isocode)

#Laver med det samme en variabel for andelen af kvindelige ministre.
D_whogov$propensity_female_ministers = D_whogov$n_female_minister / D_whogov$n_minister
# Variablen konstrueres ud fra andelen af primære ministre. Der findes også mere perifære mål for regeringen.

#
##
###
##
#

#########
##########
###########
############
#######################################################################
# Nu hvor WhoGov er loaded, inkluderer vi afhængige og kontrolvariable.
#######################################################################

# Inkluderer først barselsdage og spædbørnsdødelighed hentet fra World Bank.

# Læser excel filerne
maternity_leave <- read_excel("P_Data_Extract_From_Gender_Statistics_maternityleave.xlsx")
wb_data <- read_excel("infant_mortality_data.xlsx")

############################################################################################
# Rengør nu de forskellige datasæt og gør det klart til at blive sammenflettet med D_whogov.
############################################################################################

# Rengør datasæt maternity_leave
colnames(maternity_leave)
unique(maternity_leave$`Country Code`)

names(maternity_leave) <- c(
  "year",
  "year_code",
  "country",
  "country_isocode",
  "gender_parity_index",
  "maternity_leave_days",
  "govt_benefits_full"
)

# Konverterer relevante variable til numeriske
maternity_leave$gender_parity_index <- as.numeric(ifelse(maternity_leave$gender_parity_index == "..", NA, maternity_leave$gender_parity_index))
maternity_leave$maternity_leave_days <- as.numeric(ifelse(maternity_leave$maternity_leave_days == "..", NA, maternity_leave$maternity_leave_days))

# Og binær 
maternity_leave$govt_benefits_full <- as.numeric(ifelse(maternity_leave$govt_benefits_full == "..", NA, maternity_leave$govt_benefits_full))

# Rengjort datasæt:
maternity_leave_clean <- maternity_leave

##
#
##

####################################
# Rengør yderligere World Bank data
####################################

wb_data$country_isocode <- wb_data$iso3c

####################################
# Fletter al dataen til WhoGov
####################################
merged_data <- wb_data %>%
  full_join(maternity_leave_clean, by = c("country_isocode", "year"))
colnames(merged_data)

#Og leftjoiner dataen til WhoGov datasættet.
D_merged_manyindic <- D_whogov %>%
  left_join(merged_data, by = c("country_isocode", "year"))

# Inspicerer datasættet, og tjekker at der ikke er nogle mislykkede merges:
View(D_merged_manyindic)


#####################################
# Inkluderer flere relevante variable
#####################################

# Loader datasættene

# Quality of Government (QoG) Standard dataset
qog <- read.csv("qog_std_ts_jan25.csv")
qog_2 <- read.csv("qog_std_ts_jan22.csv") ## - uddannelsesligheds-indekset har hul i 2018 i nyere datasæt. QoG fra 2022 har løbende data fra 2006-2020.

#WDI
wdi <- read_excel("P_Data_Extract_From_World_Development_Indicators.xlsx", 
                  sheet = "Data")

# Andre WDI inkluderes direkte fra WDI pakken.

# Vdem inkluderes direkte fra vdem pakken.

####################
# Rengør QoG dataset
####################

qog_clean <- qog %>%
  # Opret ISO3C landekode til sammenlægning og divider wdi_wombuslawi med 100
  mutate(
    iso3c = ccodealp, # ccodealp=iso3c-kode / tilsvarer country_isocode i WhoGov.
    wdi_wombuslawi = wdi_wombuslawi / 100, # Ændrer wdi_wombuslawi (WBL) til at gå mellem 0-1
    wdi_popurbagr = wdi_popurbagr / 100, # nedskalerer urbanisering.
    who_matmort = who_matmort / 100 # Nedskalerer who_matmort så det er på samme skala som spædbørnsdødelighed (per 1.000 levende fødsler)
  ) %>%
  # Vælger kun de relevante variable
  select(iso3c, year, who_matmort, wdi_wombuslawi, wdi_popurbagr)

qog_clean_2 <- qog_2 %>%
  # Omdøber også her ISO3C landekode til sammenlægning
  mutate(
    iso3c = ccodealp
  ) %>%
  # Vælger kun de relevante variable
  select(iso3c, year, gggi_eas)

################################################
# Rengør World Development Indicators dataset
################################################
wdi_clean <- wdi %>%
  # Navngiver variablene med simplere navne, der også passer overens for resten når de merges.
  rename(
    year = Time,
    iso3c = `Country Code`, # tilsvarer country_isocode i WhoGov
    female_lfpr = `Labor force participation rate, female (% of female population ages 15+) (modeled ILO estimate) [SL.TLF.CACT.FE.ZS]`,
    pop_total = `Population, total [SP.POP.TOTL]`
  ) %>%
  # Konverterer manglende til NA
  mutate(across(everything(), ~ifelse(. == "..", NA, .))) %>%
  # Konverterer de valgte kolonner til numeriske
  mutate(across(c(female_lfpr, pop_total), ~as.numeric(as.character(.)))) %>%
  # Laver log transformation af befolkning og dividerer female_lfpr med 100 for at få den til at gå fra 0-1
  mutate(
    female_lfpr = female_lfpr / 100,
    ln_pop = log(pop_total)
  ) %>%
  # Vælger de relevante kolonner
  select(iso3c, year, female_lfpr, ln_pop)


# Importerer også andre relevante variable direkte fra WDI via pakken. Herunder bl.a. oil rents og BNI pc ppp variable (også literacy rate, fertilitetsrate og BNP). 
# (sidst hentet d. 8.5.2025)
wdi_gni <- WDI(
  country = "all",
  indicator = c("NY.GDP.PCAP.PP.KD", "NY.GNP.PCAP.PP.CD", "NY.GDP.PETR.RT.ZS", "SE.ADT.LITR.ZS", "SP.DYN.TFRT.IN"),
  start = 1960,
  end = NULL,
  extra = TRUE,
  cache = NULL,
  latest = NULL,
  language = "en"
)

# Transformerer BNI til log og omdøber.
wdi_gni$log_gni_pc_ppp <- log(wdi_gni$NY.GNP.PCAP.PP.CD)

# Oil rents % af BNP skaleres til at være fra 0-1
wdi_gni$NY.GDP.PETR.RT.ZS <- wdi_gni$NY.GDP.PETR.RT.ZS / 100

# Laver en variabel country_isocode ud fra iso3c rækken.
wdi_gni$country_isocode <- wdi_gni$iso3c

###############################################
# Inkluderer også relevante variable fra V-dem.
###############################################
# (sidst hentet d. 3.5.2025)
vdem_clean <- vdem %>%
  mutate(
    iso3c = country_text_id, # svarer til iso3c.
    v2lgfemleg = v2lgfemleg / 100 # Transformerer v2lgfemleg variablen til at gå fra 0-1 (i stedet for 0-100)
  ) %>%
  # Vælger kun de relevante variable
  select(iso3c, year, v2lgfemleg, v2x_polyarchy, v2x_corr, v2x_regime)

###############################
# Sammenfletter nu datasættene.
###############################

colnames(D_whogov_manyindic_controls)
# Sammenfletter med QoG
D_whogov_manyindic_controls <- D_merged_manyindic %>%
  left_join(qog_clean, by = c("country_isocode" = "iso3c", "year" = "year"))
#
D_whogov_manyindic_controls <- D_merged_manyindic %>%
  left_join(qog_clean_2, by = c("country_isocode" = "iso3c", "year" = "year"))

# Sammenfletter med World Development Indicators
D_whogov_manyindic_controls <- D_whogov_manyindic_controls %>%
  left_join(wdi_clean, by = c("country_isocode" = "iso3c", "year" = "year"))

# Sammenfletter med de yderligere kontrolvariable fra WDI
D_whogov_manyindic_controls <- D_whogov_manyindic_controls %>%
  left_join(
    wdi_gni %>% 
      dplyr::select(country_isocode, year, log_gni_pc_ppp, NY.GDP.PCAP.PP.KD, NY.GNP.PCAP.PP.CD, NY.GDP.PETR.RT.ZS, SE.ADT.LITR.ZS) %>%
      rename(gdp_pc_ppp = NY.GDP.PCAP.PP.KD, gni_pc_ppp = NY.GNP.PCAP.PP.CD, oil_rents_gdp = NY.GDP.PETR.RT.ZS, literacy_rate = SE.ADT.LITR.ZS),
    by = c("country_isocode", "year")
  )

D_whogov_manyindic_controls <- D_whogov_manyindic_controls %>%
  left_join(vdem_clean, by = c("country_isocode" = "iso3c", "year" = "year"))

#Inspicerer det sammenflettede datasæt.
View(D_whogov_manyindic_controls)

##############################
# Rengør det endelige datasæt
#############################

# Nedskalerer wdi_popurbagr til også at gå fra 0-1.
D_whogov_manyindic_controls$wdi_popurbagr <- D_whogov_manyindic_controls$wdi_popurbagr / 100

# Tjekker at der ikke er nogen lande duplicates:
# Tæller forekomster af hvert (country_isocode, year)-par
dup_counts <- D_whogov_manyindic_controls %>%
  count(country_isocode, year) %>%
  filter(n > 1)
  print(dup_counts)
# Ingen lande duplicates.

# Sletter 3 observationer for USA i 1963, der kommer fra WhoGov datasættet, der ellers løber fra 1966-2023.
D_whogov_manyindic_controls <- D_whogov_manyindic_controls %>%
  filter(year >= 1966)

#
##
###
####
#####
######
###########################################################################
# Laver en kumulativ variabel og løbende gennemsnit variable for andelen af 
# kvindelige ministre
###########################################################################

# Definerer en CustomCumsum funktion (inspireret af den brugt i Nyrup & Bramwell 2020)
CustomCumsum<-function(x,alpha){
  out<-x[1]
  for(i in 2:length(x))
    out[i] <- out[i-1]*alpha+x[i]
  out
} # Deprecieringsfunktion


############################################################################
# Laver kumulativ variabel, med hhv. 1, 5 og 10 procents deprecieringsrater.
############################################################################

D_whogov_manyindic_controls <- D_whogov_manyindic_controls %>%
  group_by(country_isocode) %>%
  mutate(
    female_ministers_stock_99 = CustomCumsum(propensity_female_ministers, 0.99),
    female_ministers_stock_95 = CustomCumsum(propensity_female_ministers, 0.95),
    female_ministers_stock_90 = CustomCumsum(propensity_female_ministers, 0.90)
  ) %>%
  ungroup() %>%
  mutate(
    female_ministers_stock_99 = female_ministers_stock_99 / max(female_ministers_stock_99, na.rm = TRUE),
    female_ministers_stock_95 = female_ministers_stock_95 / max(female_ministers_stock_95, na.rm = TRUE),
    female_ministers_stock_90 = female_ministers_stock_90 / max(female_ministers_stock_90, na.rm = TRUE)
  )

################################################################################
# Laver løbende gennemsnit variable - hvis der kun er 9 tilgængelige
# observationer i en periode, regnes det også som det 10 års løbende gennemsnit.
################################################################################

D_whogov_manyindic_controls <- D_whogov_manyindic_controls %>%
  arrange(country_isocode, year) %>%
  group_by(country_isocode) %>%
  mutate(
    propensity_female_ministers_ra_10 = slide_dbl(
      propensity_female_ministers,
      .f = ~if (sum(is.na(.x)) <= 1) mean(.x, na.rm = TRUE) else NA_real_,
      .before = 9,
      .complete = TRUE
    ),
    propensity_female_ministers_ra_20 = slide_dbl(
      propensity_female_ministers,
      .f = ~if (sum(is.na(.x)) <= 1) mean(.x, na.rm = TRUE) else NA_real_,
      .before = 19,
      .complete = TRUE
    ),
    propensity_female_ministers_ra_30 = slide_dbl(
      propensity_female_ministers,
      .f = ~if (sum(is.na(.x)) <= 1) mean(.x, na.rm = TRUE) else NA_real_,
      .before = 29,
      .complete = TRUE
    )
  ) %>%
  ungroup()

#
##
###
####
#####
###############################################
#Transformerer relevante variable til analysen.
###############################################

#######################################################################
# Laver transformationer af variable til analysen og robusthedsmodeller
#######################################################################

# Liste over afhængige variable
# Logit-transformation af variabler for model 1 og 2
logit_transformation <- function(x) {
  # Håndtering af værdier mellem 0 og 1 for at undgå problemer med log(0) eller log(1)
  x[x <= 0] <- 0.001  # Sætter værdier tæt på 0 til 0.001 for at undgå log(0)
  x[x >= 1] <- 0.999  # Sætter værdier tæt på 1 til 0.999 for at undgå log(1)
  return(log(x / (1 - x)))  # Beregner logit-transformationen
}

# Anvender logit-transformation på variablerne i model 1 og 2
D_whogov_manyindic_controls$wdi_wombuslawi_logit <- logit_transformation(D_whogov_manyindic_controls$wdi_wombuslawi)
D_whogov_manyindic_controls$gggi_eas_logit <- logit_transformation(D_whogov_manyindic_controls$gggi_eas)

# Log-transformation af variabler for model 3-5
# Anvender log-transformation på variablerne i model 3-5
D_whogov_manyindic_controls$wb_infantmortality_log <- log(D_whogov_manyindic_controls$wb_infantmortality)
D_whogov_manyindic_controls$who_matmort_log <- log(D_whogov_manyindic_controls$who_matmort)
D_whogov_manyindic_controls$maternity_leave_days_01_log <- log(D_whogov_manyindic_controls$maternity_leave_days + 1) # Da der findes 0, og det er et antal tilføjes 1 for ikke at få negative værdier

# Tjekker de transformerede variable
head(D_whogov_manyindic_controls[, c("wdi_wombuslawi_logit", "gggi_eas_logit", 
                                     "wb_infantmortality_log", "who_matmort_log", 
                                     "maternity_leave_days_01_log")], n = 20)

#########################################################################
# Laver transformation af variable til beta-regressions robusthedstjekket
#########################################################################

boundary_transformation <- function(x) {
  # Håndtering af værdier mindre end eller lig med 0
  x[x <= 0] <- 0.001  # Sætter værdier tæt på 0 til 0.001
  
  # Håndtering af værdier større end eller lig med 1
  x[x >= 1] <- 0.999  # Sætter værdier tæt på 1 til 0.999
  
  return(x)
}

# Anvender korrektion på variablene.  
D_whogov_manyindic_controls$gggi_eas_br <- boundary_transformation(D_whogov_manyindic_controls$gggi_eas)
D_whogov_manyindic_controls$wdi_wombuslawi_br <- boundary_transformation(D_whogov_manyindic_controls$wdi_wombuslawi)


###################################
#Laver laggede uafhængige variable:
###################################

D_whogov_manyindic_controls <- D_whogov_manyindic_controls %>%
  arrange(country_isocode, year) %>%  # Sørg for at sortere efter land og år
  group_by(country_isocode) %>%  # Gruppering efter land
  mutate(
    female_ministers_stock_99_lag1 = dplyr::lag(female_ministers_stock_99, 1),
    female_ministers_stock_99_lag2 = dplyr::lag(female_ministers_stock_99, 2),
    female_ministers_stock_99_lag3 = dplyr::lag(female_ministers_stock_99, 3),
    female_ministers_stock_99_lag5 = dplyr::lag(female_ministers_stock_99, 5),
    
    female_ministers_stock_95_lag1 = dplyr::lag(female_ministers_stock_95, 1),
    female_ministers_stock_95_lag2 = dplyr::lag(female_ministers_stock_95, 2),
    female_ministers_stock_95_lag3 = dplyr::lag(female_ministers_stock_95, 3),
    female_ministers_stock_95_lag5 = dplyr::lag(female_ministers_stock_95, 5),
    
    female_ministers_stock_90_lag1 = dplyr::lag(female_ministers_stock_90, 1),
    female_ministers_stock_90_lag2 = dplyr::lag(female_ministers_stock_90, 2),
    female_ministers_stock_90_lag3 = dplyr::lag(female_ministers_stock_90, 3),
    female_ministers_stock_90_lag5 = dplyr::lag(female_ministers_stock_90, 5),
    
    propensity_female_ministers_ra_10_lag1 = dplyr::lag(propensity_female_ministers_ra_10, 1),
    propensity_female_ministers_ra_10_lag2 = dplyr::lag(propensity_female_ministers_ra_10, 2),
    propensity_female_ministers_ra_10_lag3 = dplyr::lag(propensity_female_ministers_ra_10, 3),
    propensity_female_ministers_ra_10_lag5 = dplyr::lag(propensity_female_ministers_ra_10, 5),
    
    propensity_female_ministers_ra_20_lag1 = dplyr::lag(propensity_female_ministers_ra_20, 1),
    propensity_female_ministers_ra_20_lag2 = dplyr::lag(propensity_female_ministers_ra_20, 2),
    propensity_female_ministers_ra_20_lag3 = dplyr::lag(propensity_female_ministers_ra_20, 3),
    propensity_female_ministers_ra_20_lag5 = dplyr::lag(propensity_female_ministers_ra_20, 5),
    
    propensity_female_ministers_ra_30_lag1 = dplyr::lag(propensity_female_ministers_ra_30, 1),
    propensity_female_ministers_ra_30_lag2 = dplyr::lag(propensity_female_ministers_ra_30, 2),
    propensity_female_ministers_ra_30_lag3 = dplyr::lag(propensity_female_ministers_ra_30, 3),
    propensity_female_ministers_ra_30_lag5 = dplyr::lag(propensity_female_ministers_ra_30, 5),
    
    propensity_female_ministers_lag1 = dplyr::lag(propensity_female_ministers, 1),
    propensity_female_ministers_lag2 = dplyr::lag(propensity_female_ministers, 2),
    propensity_female_ministers_lag3 = dplyr::lag(propensity_female_ministers, 3),
    propensity_female_ministers_lag5 = dplyr::lag(propensity_female_ministers, 5),
    
    log_gni_pc_ppp_lag1 = dplyr::lag(log_gni_pc_ppp, 1),
    log_gni_pc_ppp_lag2 = dplyr::lag(log_gni_pc_ppp, 2),
    log_gni_pc_ppp_lag3 = dplyr::lag(log_gni_pc_ppp, 3),
    log_gni_pc_ppp_lag5 = dplyr::lag(log_gni_pc_ppp, 5),
    
    v2x_polyarchy_lag1 = dplyr::lag(v2x_polyarchy, 1),
    v2x_polyarchy_lag2 = dplyr::lag(v2x_polyarchy, 2),
    v2x_polyarchy_lag3 = dplyr::lag(v2x_polyarchy, 3),
    v2x_polyarchy_lag5 = dplyr::lag(v2x_polyarchy, 5),
    
    v2lgfemleg_lag1 = dplyr::lag(v2lgfemleg, 1),
    v2lgfemleg_lag2 = dplyr::lag(v2lgfemleg, 2),
    v2lgfemleg_lag3 = dplyr::lag(v2lgfemleg, 3),
    v2lgfemleg_lag5 = dplyr::lag(v2lgfemleg, 5),
    
    ln_pop_lag1 = dplyr::lag(ln_pop, 1),
    ln_pop_lag2 = dplyr::lag(ln_pop, 2),
    ln_pop_lag3 = dplyr::lag(ln_pop, 3),
    ln_pop_lag5 = dplyr::lag(ln_pop, 5),
    
    female_lfpr_lag1 = dplyr::lag(female_lfpr, 1),
    female_lfpr_lag2 = dplyr::lag(female_lfpr, 2),
    female_lfpr_lag3 = dplyr::lag(female_lfpr, 3),
    female_lfpr_lag5 = dplyr::lag(female_lfpr, 5),
    
    wdi_popurbagr_lag1 = dplyr::lag(wdi_popurbagr, 1),
    wdi_popurbagr_lag2 = dplyr::lag(wdi_popurbagr, 2),
    wdi_popurbagr_lag3 = dplyr::lag(wdi_popurbagr, 3),
    wdi_popurbagr_lag5 = dplyr::lag(wdi_popurbagr, 5),
    
    v2x_corr_lag1 = dplyr::lag(v2x_corr, 1),
    v2x_corr_lag2 = dplyr::lag(v2x_corr, 2),
    v2x_corr_lag3 = dplyr::lag(v2x_corr, 3),
    v2x_corr_lag5 = dplyr::lag(v2x_corr, 5),
    
    oil_rents_gdp_lag1 = dplyr::lag(oil_rents_gdp, 1),
    oil_rents_gdp_lag2 = dplyr::lag(oil_rents_gdp, 2),
    oil_rents_gdp_lag3 = dplyr::lag(oil_rents_gdp, 3),
    oil_rents_gdp_lag5 = dplyr::lag(oil_rents_gdp, 5),
    
  ) %>%
  ungroup()


######################################
#Laver også laggede afhængige variable
######################################

D_whogov_manyindic_controls <- D_whogov_manyindic_controls %>%
  arrange(country_isocode, year) %>%  # Sorterer efter land og år
  group_by(country_isocode) %>%  # Grupperer efter land
  mutate(
    wdi_wombuslawi_lag1 = dplyr::lag(wdi_wombuslawi, 1),
    gggi_eas_lag1 = dplyr::lag(gggi_eas, 1),
    wb_infantmortality_lag1 = dplyr::lag(wb_infantmortality, 1),
    who_matmort_lag1 = dplyr::lag(who_matmort, 1),
    maternity_leave_days_lag1 = dplyr::lag(maternity_leave_days, 1),
    
    # Tidsforskudte versioner af de transformerede variable.
    wdi_wombuslawi_logit_lag1 = dplyr::lag(wdi_wombuslawi_logit, 1),
    gggi_eas_logit_lag1 = dplyr::lag(gggi_eas_logit, 1),
    wb_infantmortality_log_lag1 = dplyr::lag(wb_infantmortality_log, 1),
    who_matmort_log_lag1 = dplyr::lag(who_matmort_log, 1),
    maternity_leave_days_01_log_lag1 = dplyr::lag(maternity_leave_days_01_log, 1),
    gggi_eas_br_lag1 = dplyr::lag(gggi_eas_br, 1),
    wdi_wombuslawi_br_lag1 = dplyr::lag(wdi_wombuslawi_br, 1)
  ) %>%
  ungroup()


########################
# EKSPORTERER DATASÆTTET
########################

# Eksporterer datasæt til aflevering og analysen:

# Faste variable (uden lag)
base_vars <- c(
  "country_isocode", "year",
  
  # Afhængige og transformationer
  "wdi_wombuslawi", "gggi_eas", 
  "wdi_wombuslawi_br", "gggi_eas_br",         # → Medtages kun uden lag
  "wb_infantmortality", "wb_infantmortality_log",
  "who_matmort", "who_matmort_log", 
  "maternity_leave_days", "maternity_leave_days_01_log",
  "wdi_wombuslawi_logit", "gggi_eas_logit",
  
  # Uafhængige (alle varianter)
  "propensity_female_ministers", "propensity_female_ministers_ra_10",
  "propensity_female_ministers_ra_20", "propensity_female_ministers_ra_30",
  "female_ministers_stock_90", "female_ministers_stock_95", "female_ministers_stock_99",
  
  # Kontroller
  "log_gni_pc_ppp", "v2x_polyarchy", "v2lgfemleg", "ln_pop", "female_lfpr",
  "wdi_popurbagr", "v2x_corr", "oil_rents_gdp",
  
  # Kontekstvariable
  "v2x_regime", "income"
)

# Afhængige variable: kun de øvrige med lag 1
ldv_vars <- c(
  "wdi_wombuslawi", "gggi_eas", 
  # "wdi_wombuslawi_br", "gggi_eas_br" fjernet her, da der ikke findes lag1
  "wb_infantmortality_log", "who_matmort_log", 
  "maternity_leave_days",
  "wdi_wombuslawi_logit", "gggi_eas_logit",
  "wb_infantmortality", "who_matmort", "maternity_leave_days_01_log"
)
ldv_lagged <- paste0(ldv_vars, "_lag1")

# Øvrige variable med lag 1-5
rhs_vars <- c(
  "propensity_female_ministers", "propensity_female_ministers_ra_10",
  "propensity_female_ministers_ra_20", "propensity_female_ministers_ra_30",
  "female_ministers_stock_90", "female_ministers_stock_95", "female_ministers_stock_99",
  "log_gni_pc_ppp", "v2x_polyarchy", "v2lgfemleg", "ln_pop", "female_lfpr",
  "wdi_popurbagr", "v2x_corr", "oil_rents_gdp"
)
rhs_lagged <- unlist(lapply(rhs_vars, function(var) {
  paste0(var, "_lag", c(1, 2, 3, 5))
}))

# Samlet liste over variable
all_vars <- c(base_vars, ldv_lagged, rhs_lagged)

# Filtrérer datasættet
analysis_data <- D_whogov_manyindic_controls %>%
  select(all_of(all_vars))


#
##
###
####
#####
###### Eksportér til CSV
write.csv(analysis_data, "Speciale_datasæt_FKG549_BMN935.csv", row.names = FALSE)

#################################################################
#
##
### START HER MED DATASÆTTET "Speciale_datasæt_FKG549_BMN935" 
##
#
#################################################################

################################################################################
#Vi bruger i den primære analyse følgende afhængige variable: wdi_wombuslawi (WBL indekset), gggi_eas (uddannelseslighed), wb_infantmortality_log (log af spædbørnsdødelighed), who_matmort_log (log af mødredødelighed) og maternity_leave_days (antal barselsdage).
#Vi bruger følgende primære uafhængige variabel: propensity_female_ministers_ra_10 
#Vi bruger følgende kontrolvariable: log_gni_pc_ppp (indkomstniveau), v2x_polyarchy (demokratiniveau), v2lgfemleg (andel kvinder i parlament), ln_pop (log population), female_lfpr (kvinder på arbejdsmarkedet),v2x_corr_lag1 (korruption), oil_rents_gdp_lag1 (olieindtægterandel af BNP) wdi_popurbagr (Urbanisering)
################################################################################

##############################################################
# Som robusthedstjek medtages også propensity_female_ministers, female_ministers_stock_99, female_ministers_stock_95, female_ministers_stock_90, propensity_female_ministers_ra_20 og propensity_female_ministers_ra_30, som uafhængige variable.
# samt de transformerede afhængige variable ovenfor: wdi_wombuslawi_logit, gggi_eas_logit, wb_infantmortality, who_matmort, samt maternity_leave_days_01_log
##############################################################

####################################################
# Laver plots til vores primære uafhængige variable.
####################################################

# Opretter individuelle histogrammer
p1 <- ggplot(D_whogov_manyindic_controls, aes(x = log_gni_pc_ppp)) +
  geom_histogram(fill = "#e76e6b", color = "white") +
  labs(title = "Log BNI pc PPP", x = "log_gni_pc_ppp", y = "Antal") +
  theme_minimal()

p2 <- ggplot(D_whogov_manyindic_controls, aes(x = v2x_polyarchy)) +
  geom_histogram(fill = "#e76e6b", color = "white") +
  labs(title = "Demokratiniveau", x = "v2x_polyarchy", y = "Antal") +
  theme_minimal()

p3 <- ggplot(D_whogov_manyindic_controls, aes(x = v2lgfemleg)) +
  geom_histogram(fill = "#e76e6b", color = "white") +
  labs(title = "Andel kvinder i parlamentet", x = "v2lgfemleg", y = "Antal") +
  theme_minimal()

p4 <- ggplot(D_whogov_manyindic_controls, aes(x = ln_pop)) +
  geom_histogram(fill = "#e76e6b", color = "white") +
  labs(title = "Log befolkning", x = "ln_pop", y = "Antal") +
  theme_minimal()

p5 <- ggplot(D_whogov_manyindic_controls, aes(x = female_lfpr)) +
  geom_histogram(fill = "#e76e6b", color = "white") +
  labs(title = "Kvinder på arbejdsmarkedet", x = "female_lfpr", y = "Antal") +
  theme_minimal()

p6 <- ggplot(D_whogov_manyindic_controls, aes(x = v2x_corr)) +
  geom_histogram(fill = "#e76e6b", color = "white") +
  labs(title = "Korruptionsindeks", x = "v2x_corr", y = "Antal") +
  theme_minimal()

p7 <- ggplot(D_whogov_manyindic_controls, aes(x = oil_rents_gdp)) +
  geom_histogram(fill = "#e76e6b", color = "white") +
  labs(title = "Olie andel af BNP", x = "oil_rents_gdp", y = "Antal") +
  theme_minimal()

p8 <- ggplot(D_whogov_manyindic_controls, aes(x = wdi_popurbagr)) +
  geom_histogram(fill = "#e76e6b", color = "white") +
  labs(title = "Urbanisering", x = "wdi_popurbagr", y = "Antal") +
  theme_minimal()

# Kombinerer alle plots i et 2*4 grid (portrætformat)
grid.arrange(p1, p2, p3, p4, p5, p6, p7, p8, nrow = 4, ncol = 2)

##########################################################
# Laver tabel for fordelingen af vores uafhængige variable
##########################################################

vars <- c(
  "log_gni_pc_ppp",
  "v2x_polyarchy",
  "v2lgfemleg",
  "ln_pop",
  "female_lfpr",
  "v2x_corr",
  "oil_rents_gdp",
  "wdi_popurbagr"
)

# Laver en summary-tabel
summary_df <- D_whogov_manyindic_controls %>%
  select(all_of(vars)) %>%
  summarise(across(everything(), list(
    "Minimum" = ~min(., na.rm = TRUE),
    "1. kvartil" = ~quantile(., 0.25, na.rm = TRUE),
    "Median" = ~median(., na.rm = TRUE),
    "Gennemsnit" = ~mean(., na.rm = TRUE),
    "3. kvartil" = ~quantile(., 0.75, na.rm = TRUE),
    "Maksimum" = ~max(., na.rm = TRUE),
    "Antal NA" = ~sum(is.na(.))
  ), .names = "{.col}__{.fn}")) %>%
  pivot_longer(cols = everything(),
               names_to = c("Variabel", "Statistik"),
               names_pattern = "^(.*)__([^_]+)$") %>%
  pivot_wider(names_from = Statistik, values_from = value)

# Printer til LaTeX
datasummary_df(
  summary_df,
  output = "latex",
  title = "Simpel deskriptiv statistik for uafhængige variable",
  fmt = 2
)

########################################################
# Fordeling af andel kvinder - 10 års løbende gennemsnit
########################################################

ggplot(D_whogov_manyindic_controls, aes(x = propensity_female_ministers_ra_10)) +
  geom_histogram(fill = "#e76e6b", color = "white") +
  labs(title = NULL, x = "propensity_female_ministers_ra_10", y = "Antal") +
  theme_minimal()

########################################################
# Tabel med fordelingen af det 10 års løbende gennemsnit
########################################################

vars <- c("propensity_female_ministers_ra_10")

# Laver en summary-tabel
summary_df <- D_whogov_manyindic_controls %>%
  select(all_of(vars)) %>%
  summarise(across(everything(), list(
    "Minimum" = ~min(., na.rm = TRUE),
    "1. kvartil" = ~quantile(., 0.25, na.rm = TRUE),
    "Median" = ~median(., na.rm = TRUE),
    "Gennemsnit" = ~mean(., na.rm = TRUE),
    "3. kvartil" = ~quantile(., 0.75, na.rm = TRUE),
    "Maksimum" = ~max(., na.rm = TRUE),
    "Antal NA" = ~sum(is.na(.))
  ), .names = "{.col}__{.fn}")) %>%
  pivot_longer(cols = everything(),
               names_to = c("Variabel", "Statistik"),
               names_pattern = "^(.*)__([^_]+)$") %>%
  pivot_wider(names_from = Statistik, values_from = value)

# Printer til LaTeX
datasummary_df(
  summary_df,
  output = "latex",
  title = "Simpel deskriptiv statistik for uafhængige variable",
  fmt = 2
)

########################################################################
# Laver graf for de forskellige løbende gennemsnit og deprecieringsrater
########################################################################

# Beregner gennemsnit for hvert år for hver variabel
yearly_avg <- D_whogov_manyindic_controls %>%
  group_by(year) %>%
  summarize(
    avg_propensity = mean(propensity_female_ministers, na.rm = TRUE),
    avg_stock_90 = mean(female_ministers_stock_90, na.rm = TRUE),
    avg_stock_95 = mean(female_ministers_stock_95, na.rm = TRUE),
    avg_stock_99 = mean(female_ministers_stock_99, na.rm = TRUE),
    avg_ra_10 = mean(propensity_female_ministers_ra_10, na.rm = TRUE),
    avg_ra_20 = mean(propensity_female_ministers_ra_20, na.rm = TRUE),
    avg_ra_30 = mean(propensity_female_ministers_ra_30, na.rm = TRUE)
  )

# Plot 1: α = 0.90
p1 <- ggplot(yearly_avg, aes(x = year)) +
  geom_line(aes(y = avg_propensity), color = "navy", size = 1) +
  geom_line(aes(y = avg_stock_90), color = "red", size = 1) +
  ylim(0, 0.4) +
  labs(title = "α = 0,10", y = "Andel", x = "År") +
  theme_minimal()

# Plot 2: α = 0.95
p2 <- ggplot(yearly_avg, aes(x = year)) +
  geom_line(aes(y = avg_propensity), color = "navy", size = 1) +
  geom_line(aes(y = avg_stock_95), color = "red", size = 1) +
  ylim(0, 0.4) +
  labs(title = "α = 0,05", y = "Andel", x = "År") +
  theme_minimal()

# Plot 3: α = 0.99
p3 <- ggplot(yearly_avg, aes(x = year)) +
  geom_line(aes(y = avg_propensity), color = "navy", size = 1) +
  geom_line(aes(y = avg_stock_99), color = "red", size = 1) +
  ylim(0, 0.4) +
  labs(title = "α = 0,01", y = "Andel", x = "År") +
  theme_minimal()

# Plot 4: RA 10
p4 <- ggplot(yearly_avg, aes(x = year)) +
  geom_line(aes(y = avg_propensity), color = "navy", size = 1) +
  geom_line(aes(y = avg_ra_10), color = "red", size = 1) +
  ylim(0, 0.4) +
  labs(title = "10 års løbende gennemsnit", y = "Andel", x = "År") +
  theme_minimal()

# Plot 5: RA 20
p5 <- ggplot(yearly_avg, aes(x = year)) +
  geom_line(aes(y = avg_propensity), color = "navy", size = 1) +
  geom_line(aes(y = avg_ra_20), color = "red", size = 1) +
  ylim(0, 0.4) +
  labs(title = "20 års løbende gennemsnit", y = "Andel", x = "År") +
  theme_minimal()

# Plot 6: RA 30
p6 <- ggplot(yearly_avg, aes(x = year)) +
  geom_line(aes(y = avg_propensity), color = "navy", size = 1) +
  geom_line(aes(y = avg_ra_30), color = "red", size = 1) +
  ylim(0, 0.4) +
  labs(title = "30 års løbende gennemsnit", y = "Andel", x = "År") +
  theme_minimal()

# Arragngerer all plot i et 3x2 grid
grid.arrange(p1, p4, p2, p5, p3, p6, ncol = 2)
title <- grid.arrange(
  p1, p4, p2, p5, p3, p6, 
  ncol = 2,
  bottom = "Mørkeblå = Årlig andel - Rød = Stock/løbende gennemsnit)"
)

#################################################################
# Laver plots for fordelingen af vores primære afhængige variable
#################################################################

# Opretter individuelle histogrammer med ggplot2
p1 <- ggplot(D_whogov_manyindic_controls, aes(x = wdi_wombuslawi)) +
  geom_histogram(fill = "#e76e6b", color = "white") +
  labs(title = "WBL-indeks", x = "wdi_wombuslawi", y = "Antal") +
  theme_minimal()

p2 <- ggplot(D_whogov_manyindic_controls, aes(x = gggi_eas)) +
  geom_histogram(fill = "#e76e6b", color = "white") +
  labs(title = "Uddannelseslighed", x = "gggi_eas", y = "Antal") +
  theme_minimal()

p3 <- ggplot(D_whogov_manyindic_controls, aes(x = wb_infantmortality_log)) +
  geom_histogram(fill = "#e76e6b", color = "white") +
  labs(title = "Log af spædbørnsdødelighed", x = "wb_infantmortality_log", y = "Antal") +
  theme_minimal()

p4 <- ggplot(D_whogov_manyindic_controls, aes(x = who_matmort_log)) +
  geom_histogram(fill = "#e76e6b", color = "white") +
  labs(title = "Log af mødredødelighed", x = "who_matmort_log", y = "Antal") +
  theme_minimal()

p5 <- ggplot(D_whogov_manyindic_controls, aes(x = maternity_leave_days)) +
  geom_histogram(fill = "#e76e6b", color = "white") +
  labs(title = "Barsel", x = "maternity_leave_days", y = "Antal") +
  theme_minimal()

# Kombinerer alle plots i et 2*4 grid (portrætformat)
grid.arrange(p1, p2, p3, p4, p5, nrow = 3, ncol = 2)

#######################################################################
# Laver tabeller for fordelingen af de forskellige afhængige variable.
#######################################################################
# Vælger de relevante variable
vars <- c("wdi_wombuslawi", "gggi_eas", "wb_infantmortality_log",
          "who_matmort_log", "maternity_leave_days")

# Laver en summary-tabel
summary_df <- D_whogov_manyindic_controls %>%
  select(all_of(vars)) %>%
  summarise(across(everything(), list(
    "Minimum" = ~min(., na.rm = TRUE),
    "1. kvartil" = ~quantile(., 0.25, na.rm = TRUE),
    "Median" = ~median(., na.rm = TRUE),
    "Gennemsnit" = ~mean(., na.rm = TRUE),
    "3. kvartil" = ~quantile(., 0.75, na.rm = TRUE),
    "Maksimum" = ~max(., na.rm = TRUE),
    "Antal NA" = ~sum(is.na(.))
  ), .names = "{.col}__{.fn}")) %>%
  pivot_longer(cols = everything(),
               names_to = c("Variabel", "Statistik"),
               names_pattern = "^(.*)__([^_]+)$") %>%
  pivot_wider(names_from = Statistik, values_from = value)

# Printer til LaTeX
datasummary_df(
  summary_df,
  output = "latex",
  title = "Simpel deskriptiv statistik for afhængige variable",
  fmt = 2
)

###################################################
# Og de samme histogrammer for robusthedsvariablene
###################################################

# Opretter individuelle histogrammer for de transformerede variable.
p1 <- ggplot(D_whogov_manyindic_controls, aes(x = wdi_wombuslawi_logit)) +
  geom_histogram(fill = "#e76e6b", color = "white") +
  labs(title = "WBL-indeks - logit", x = "wdi_wombuslawi_logit", y = "Antal") +
  theme_minimal()

p2 <- ggplot(D_whogov_manyindic_controls, aes(x = gggi_eas_logit)) +
  geom_histogram(fill = "#e76e6b", color = "white") +
  labs(title = "Uddannelseslighed - logit", x = "gggi_eas_logit", y = "Antal") +
  theme_minimal()

p3 <- ggplot(D_whogov_manyindic_controls, aes(x = wb_infantmortality)) +
  geom_histogram(fill = "#e76e6b", color = "white") +
  labs(title = "Spædbørnsdødelighed", x = "wb_infantmortality", y = "Antal") +
  theme_minimal()

p4 <- ggplot(D_whogov_manyindic_controls, aes(x = who_matmort)) +
  geom_histogram(fill = "#e76e6b", color = "white") +
  labs(title = "Mødredødelighed", x = "who_matmort", y = "Antal") +
  theme_minimal()

p5 <- ggplot(D_whogov_manyindic_controls, aes(x = maternity_leave_days_01_log)) +
  geom_histogram(fill = "#e76e6b", color = "white") +
  labs(title = "Barsel - log", x = "maternity_leave_days", y = "Antal") +
  theme_minimal()

# Kombiner alle plots i et 2*4 grid (portrætformat)
grid.arrange(p1, p2, p3, p4, p5, nrow = 3, ncol = 2)


#############################################
# Og laver tabel for deres summary statistics
#############################################

# Vælger de relevante variable
vars <- c("wdi_wombuslawi_logit", "gggi_eas_logit", "wb_infantmortality",
          "who_matmort", "maternity_leave_days_01_log")

# Laver en summary-tabel
summary_df <- D_whogov_manyindic_controls %>%
  select(all_of(vars)) %>%
  summarise(across(everything(), list(
    "Minimum" = ~min(., na.rm = TRUE),
    "1. kvartil" = ~quantile(., 0.25, na.rm = TRUE),
    "Median" = ~median(., na.rm = TRUE),
    "Gennemsnit" = ~mean(., na.rm = TRUE),
    "3. kvartil" = ~quantile(., 0.75, na.rm = TRUE),
    "Maksimum" = ~max(., na.rm = TRUE),
    "Antal NA" = ~sum(is.na(.))
  ), .names = "{.col}__{.fn}")) %>%
  pivot_longer(cols = everything(),
               names_to = c("Variabel", "Statistik"),
               names_pattern = "^(.*)__([^_]+)$") %>%
  pivot_wider(names_from = Statistik, values_from = value)

# Printer til LaTeX
datasummary_df(
  summary_df,
  output = "latex",
  title = "Simpel deskriptiv statistik for afhængige robusthedsvariable",
  fmt = 2
)

#############################################################################################
# Laver en graf for andelen af kvindelige ministre og andelen af kvindelige parlamentarikere.
#############################################################################################

# Udregner det globale gennemsnit for årene.
global_avg <- D_whogov_manyindic_controls %>%
  group_by(year) %>%
  summarize(
    avg_women_percentage = mean(v2lgfemleg, na.rm = TRUE),
    avg_propensity_female_ministers = mean(propensity_female_ministers, na.rm = TRUE)
  )
#Laver et label-datasæt for det sidste år i dataet.

label_data <- global_avg %>%
  filter(year == max(year)) %>%
  mutate(
    label_parl = "Parlamenter",
    label_cab = "Regeringer"
  )

# Udregner det globale gennemsnit for årene.
global_avg <- D_whogov_manyindic_controls %>%
  group_by(year) %>%
  summarize(
    avg_women_percentage = mean(v2lgfemleg, na.rm = TRUE),
    avg_propensity_female_ministers = mean(propensity_female_ministers, na.rm = TRUE)
  )

#Laver et label-datasæt for det sidste år i dataet.
label_data <- global_avg %>%
  filter(year == max(year)) %>%
  mutate(
    label_parl = "Parlamenter",
    label_cab = "Regeringer"
  )

# Plot
ggplot(global_avg, aes(x = year)) +
  geom_line(aes(y = avg_women_percentage, color = "Parlamenter"), size = 1) +
  geom_line(aes(y = avg_propensity_female_ministers, color = "Regeringer"), size = 1) +
  geom_text(
    data = label_data,
    aes(x = year + 0.5, y = avg_women_percentage, label = label_parl, color = "Parlamenter"),
    hjust = 0,
    size = 4
  ) +
  geom_text(
    data = label_data,
    aes(x = year + 0.5, y = avg_propensity_female_ministers, label = label_cab, color = "Regeringer"),
    hjust = 0,
    size = 4
  ) +
  labs(
    x = "År",
    y = "Andel",
    color = NULL
  ) +
  scale_color_manual(values = c("Parlamenter" = "#591876", "Regeringer" = "#e76e6b")) +
  theme_minimal() +
  theme(legend.position = "none") +  # Remove the legend since labels are on the lines
  coord_cartesian(ylim = c(0, 0.5)) +  # Sikrer at y-aksen starter ved 0
  xlim(min(global_avg$year), max(global_avg$year) + 5)  # Add space for labels to the right


######################################
# Fordeling baseret på indkomstgrupper
######################################

avg_by_income <- D_whogov_manyindic_controls %>%
  filter(!is.na(income)) %>%
  group_by(income, year) %>%
  summarize(
    avg_propensity = mean(propensity_female_ministers_ra_10, na.rm = TRUE),
    .groups = "drop"
  )

# Finder sidste år til x-aksen
max_year <- max(avg_by_income$year)

# Laver labels og farver til plottet.
income_colors <- c(
  "High income"         = "#1b9e77",
  "Upper middle income" = "#7570b3",
  "Lower middle income" = "#d95f02",
  "Low income"          = "#e7298a"
)
danske_labels <- c(
  "High income"         = "Højindkomst",
  "Upper middle income" = "Øvre mellemindkomst",
  "Lower middle income" = "Nedre mellemindkomst",
  "Low income"          = "Lavindkomst"
)

# Laver plot
ggplot(avg_by_income, aes(x = year, y = avg_propensity, color = income)) +
  geom_line(size = 1) +
  scale_color_manual(
    values       = income_colors,
    labels       = danske_labels,
    name         = "Indkomstgruppe",
    na.translate = FALSE       # Fjerner NA kategori.
  ) +
  scale_x_continuous(limits = c(1975, max_year)) +
  scale_y_continuous(limits = c(0, 0.5)) +
  labs(
    x = "År",
    y = "Andel kvindelige ministre"
  ) +
  theme_minimal(base_size = 12) +
  theme(legend.position = "bottom") +
  guides(color = guide_legend(nrow = 1, byrow = TRUE))

#################################################
# Laver graf for fordelingen fordelt på styreform
#################################################

# Beregner årligt gennemsnit opdelt på regimetype
avg_by_regime <- D_whogov_manyindic_controls %>%
  filter(!is.na(v2x_regime)) %>%
  group_by(v2x_regime, year) %>%
  summarize(
    avg_propensity = mean(propensity_female_ministers_ra_10, na.rm = TRUE),
    .groups = "drop"
  )


# Finder sidste år til x-aksen
max_year <- max(avg_by_regime$year)

# Laver farver og labels for regimetyper
regime_colors <- c(
  "0" = "#e7298a",  # lukket autokrati
  "1" = "#d95f02",  # elektoralt autokrati
  "2" = "#7570b3",  # elektoralt demokrati
  "3" = "#1b9e77"   # liberalt demokrati
)

regime_labels <- c(
  "0" = "Lukket autokrati",
  "1" = "Elektoralt autokrati",
  "2" = "Elektoralt demokrati",
  "3" = "Liberalt demokrati"
)

# Plot med andelen fordelt på regimetype
ggplot(avg_by_regime, aes(x = year, y = avg_propensity, color = factor(v2x_regime))) +
  geom_line(size = 1) +
  scale_color_manual(
    values       = regime_colors,
    labels       = regime_labels,
    name         = "Regimetype",
  ) +
  scale_x_continuous(limits = c(1975, max_year)) +
  scale_y_continuous(limits = c(0, 0.5)) +
  labs(
    x = "År",
    y = "Andel kvindelige ministre"
  ) +
  theme_minimal(base_size = 12) +
  theme(legend.position = "bottom") +
  guides(color = guide_legend(nrow = 1, byrow = TRUE))


##################################################################
# Laver et kort med procentandele af kvindelige ministre i år 2023
##################################################################

# Filtrerer til det mest nylige år i datasættet (2023)
D_2023 <- D_whogov_manyindic_controls %>%
  filter(year == 2023) %>%
  select(country_isocode, propensity_female_ministers_ra_10)

# Henter verdenskort som et sf-objekt
world_sf <- ne_countries(
  scale       = "small",    # svarer til 'low' opløsning
  returnclass = "sf"
)

# Merger med vores data
world_sf <- world_sf %>%
  left_join(D_2023, by = c("iso_a3_eh" = "country_isocode"))

# Opstiller plottet
ggplot(world_sf) +
  geom_sf(aes(fill = propensity_female_ministers_ra_10), color = "white") +
  scale_fill_viridis_c(option = "magma", na.value = "grey", name = "Andel") +
  theme_bw() +
  theme(
    legend.position = "right",
    panel.grid      = element_blank()
  )

#########################################################################
# Laver relevante tabeller til appendiks med andele af kvindelige ministre
#########################################################################

# Lande med laveste andel kvinder over hele perioden.
# Beregner gennemsnitlig andel kvindelige ministre pr. land
land_gns_propensity <- D_whogov_manyindic_controls %>%
  group_by(country_isocode) %>%
  summarise(gns_andel_kvindelige_ministre = mean(propensity_female_ministers, na.rm = TRUE)) %>%
  ungroup()

# Top 20 lande med højest gennemsnit
top_20 <- land_gns_propensity %>%
  arrange(desc(gns_andel_kvindelige_ministre)) %>%
  slice_head(n = 20)

# Bund 20 lande med lavest gennemsnit
bund_20 <- land_gns_propensity %>%
  arrange(gns_andel_kvindelige_ministre) %>%
  slice_head(n = 20)

# Eksporterer som LaTeX-tabeller
datasummary_df(top_20,
               output = "top20_kvindelige_ministre.tex",
               title = "Top 20: Lande med højest gennemsnitlig andel kvindelige ministre")

datasummary_df(bund_20,
               output = "bund20_kvindelige_ministre.tex",
               title = "Bund 20: Lande med lavest gennemsnitlig andel kvindelige ministre")

##########################################################################
# Laver beskrivende tidsserie-grafer for de forskellige afhængige variable
##########################################################################

# Laver seperat dataframe til plotsene
country_trends <- D_whogov_manyindic_controls %>%
  # Vælger kun de kolonner, vi skal bruge til trends-plottene
  select(country_isocode,
         year,
         wdi_wombuslawi,
         gggi_eas,
         wb_infantmortality_log,
         who_matmort_log,
         who_matmort,
         wb_infantmortality,
         maternity_leave_days) %>%
  # Vælger kun år, hvor mindst en indikator er tilgængelig:
  filter(if_any(wdi_wombuslawi:maternity_leave_days, ~ !is.na(.))) %>%
  arrange(country_isocode, year)

# 1) WBL-indeks (wdi_wombuslawi) ----------------------------------------
# Første og sidste år med data
first_year <- country_trends %>% filter(!is.na(wdi_wombuslawi)) %>% summarise(min(year)) %>% pull()
last_year  <- country_trends %>% filter(!is.na(wdi_wombuslawi)) %>% summarise(max(year)) %>% pull()

# Globalt gennemsnit og label
global_trend <- country_trends %>% group_by(year) %>% summarise(avg = mean(wdi_wombuslawi, na.rm = TRUE))
global_label <- global_trend %>% filter(year == max(year)) %>% mutate(label = "Globalt gennemsnit")



ggplot() +
  geom_line(data = country_trends, aes(year, wdi_wombuslawi, group = country_isocode),
            color = "grey70", size = 0.5, alpha = 0.7) +
  geom_line(data = global_trend,     aes(year, avg), color = "#e76e6b", size = 1.2) +
  geom_text(data = global_label,     aes(year + 0.3, avg, label = label),
            hjust = 0, size = 4) +
  scale_x_continuous(limits = c(first_year, last_year),
                     expand = expansion(add = c(0, 0.5))) +
  coord_cartesian(ylim = c(0, NA)) +
  labs(x = "År", y = "WBL-indeks") +
  theme_minimal(base_size = 12) +
  theme(legend.position = "none")

# 2) Uddannelseslighed (gggi_eas) --------------------------------------
first_year <- country_trends %>% filter(!is.na(gggi_eas)) %>% summarise(min(year)) %>% pull()
last_year  <- country_trends %>% filter(!is.na(gggi_eas)) %>% summarise(max(year)) %>% pull()

global_trend <- country_trends %>% group_by(year) %>% summarise(avg = mean(gggi_eas, na.rm = TRUE))
global_label <- global_trend    %>% filter(year == max(year)) %>% mutate(label = "Globalt gennemsnit")

ggplot() +
  geom_line(data = country_trends, aes(year, gggi_eas, group = country_isocode),
            color = "grey70", size = 0.5, alpha = 0.7) +
  geom_line(data = global_trend,   aes(year, avg), color = "#e76e6b", size = 1.2) +
  geom_text(data = global_label,   aes(year + 0.3, avg, label = label),
            hjust = 0, size = 4) +
  scale_x_continuous(limits = c(first_year, last_year),
                     expand = expansion(add = c(0, 0.5))) +
  coord_cartesian(ylim = c(0, NA)) +
  labs(x = "År", y = "Uddannelseslighed") +
  theme_minimal(base_size = 12) +
  theme(legend.position = "none")


# 3) Spædbørnsdødelighed (wb_infantmortality) ------------------------
first_year <- country_trends %>% filter(!is.na(wb_infantmortality)) %>% summarise(min(year)) %>% pull()
last_year  <- country_trends %>% filter(!is.na(wb_infantmortality)) %>% summarise(max(year)) %>% pull()

global_trend <- country_trends %>% group_by(year) %>% summarise(avg = mean(wb_infantmortality, na.rm = TRUE))
global_label <- global_trend    %>% filter(year == max(year)) %>% mutate(label = "Globalt gennemsnit")

spædbørnsdødelighed_u_log <- ggplot() +
  geom_line(data = country_trends, aes(year, wb_infantmortality, group = country_isocode),
            color = "grey70", size = 0.5, alpha = 0.7) +
  geom_line(data = global_trend,   aes(year, avg), color = "#e76e6b", size = 1.2) +
  geom_text(data = global_label,   aes(year + 0.3, avg, label = label),
            hjust = 0, size = 4) +
  scale_x_continuous(limits = c(first_year, last_year),
                     expand = expansion(add = c(0, 0.5))) +
  coord_cartesian(ylim = c(0, NA)) +
  labs(x = "År", y = "Spædbørnsdødelighed (per 1.000 fødsler)") +
  theme_minimal(base_size = 12) +
  theme(legend.position = "none")


spædbørnsdødelighed_u_log

# 4) Spædbørnsdødelighed (wb_infantmortality_log) ------------------------
first_year <- country_trends %>% filter(!is.na(wb_infantmortality_log)) %>% summarise(min(year)) %>% pull()
last_year  <- country_trends %>% filter(!is.na(wb_infantmortality_log)) %>% summarise(max(year)) %>% pull()

global_trend <- country_trends %>% group_by(year) %>% summarise(avg = mean(wb_infantmortality_log, na.rm = TRUE))
global_label <- global_trend    %>% filter(year == max(year)) %>% mutate(label = "Globalt gennemsnit")

spædbørnsdødelighed_m_log <- ggplot() +
  geom_line(data = country_trends, aes(year, wb_infantmortality_log, group = country_isocode),
            color = "grey70", size = 0.5, alpha = 0.7) +
  geom_line(data = global_trend,   aes(year, avg), color = "#e76e6b", size = 1.2) +
  geom_text(data = global_label,   aes(year + 0.3, avg, label = label),
            hjust = 0, size = 4) +
  scale_x_continuous(limits = c(first_year, last_year),
                     expand = expansion(add = c(0, 0.5))) +
  coord_cartesian(ylim = c(0, NA)) +
  labs(x = "År", y = "Log af spædbørnsdødelighed (per 1.000 fødsler)") +
  theme_minimal(base_size = 12) +
  theme(legend.position = "none")

spædbørnsdødelighed_m_log

# 5) Mødredødelighed (who_matmort) ------------------------------------
first_year <- country_trends %>% filter(!is.na(who_matmort)) %>% summarise(min(year)) %>% pull()
last_year  <- country_trends %>% filter(!is.na(who_matmort)) %>% summarise(max(year)) %>% pull()

global_trend <- country_trends %>% group_by(year) %>% summarise(avg = mean(who_matmort, na.rm = TRUE))
global_label <- global_trend %>% filter(year == max(year)) %>% mutate(label = "Globalt gennemsnit")

matmort_u_log <- ggplot() +
  geom_line(data = country_trends, aes(year, who_matmort, group = country_isocode),
            color = "grey70", size = 0.5, alpha = 0.7) +
  geom_line(data = global_trend, aes(year, avg),
            color = "#e76e6b", size = 1.2) +
  geom_text(data = global_label,
            aes(year + 0.3, avg, label = label),
            hjust = 0, size = 4) +
  scale_x_continuous(limits = c(first_year, last_year),
                     expand = expansion(add = c(0, 0.5))) +
  # drop coord_cartesian/ylim → lad ggplot klare det selv
  labs(x = "År", y = "Mødredødelighed (per 1.000 fødsler)") +
  theme_minimal(base_size = 12) +
  theme(legend.position = "none")

matmort_u_log

# 6) Mødredødelighed med log (who_matmort_log) ------------------------------------
first_year <- country_trends %>% filter(!is.na(who_matmort_log)) %>% summarise(min(year)) %>% pull()
last_year  <- country_trends %>% filter(!is.na(who_matmort_log)) %>% summarise(max(year)) %>% pull()

global_trend <- country_trends %>% group_by(year) %>% summarise(avg = mean(who_matmort_log, na.rm = TRUE))
global_label <- global_trend %>% filter(year == max(year)) %>% mutate(label = "Globalt gennemsnit")

matmort_m_log <- ggplot() +
  geom_line(data = country_trends, aes(year, who_matmort_log, group = country_isocode),
            color = "grey70", size = 0.5, alpha = 0.7) +
  geom_line(data = global_trend, aes(year, avg),
            color = "#e76e6b", size = 1.2) +
  geom_text(data = global_label,
            aes(year + 0.3, avg, label = label),
            hjust = 0, size = 4) +
  scale_x_continuous(limits = c(first_year, last_year),
                     expand = expansion(add = c(0, 0.5))) +
  # drop coord_cartesian/ylim → lad ggplot klare det selv
  labs(x = "År", y = "Log af mødredødelighed (per 1.000 fødsler)") +
  theme_minimal(base_size = 12) +
  theme(legend.position = "none")



# 7) Barsel (maternity_leave_days) -----------------------------
first_year <- country_trends %>% filter(!is.na(maternity_leave_days)) %>% summarise(min(year)) %>% pull()
last_year  <- country_trends %>% filter(!is.na(maternity_leave_days)) %>% summarise(max(year)) %>% pull()

global_trend <- country_trends %>% group_by(year) %>% summarise(avg = mean(maternity_leave_days, na.rm = TRUE))
global_label <- global_trend    %>% filter(year == max(year)) %>% mutate(label = "Globalt gennemsnit")

ggplot() +
  geom_line(data = country_trends, aes(year, maternity_leave_days, group = country_isocode),
            color = "grey70", size = 0.5, alpha = 0.7) +
  geom_line(data = global_trend,   aes(year, avg), color = "#e76e6b", size = 1.2) +
  geom_text(data = global_label,   aes(year + 0.3, avg, label = label),
            hjust = 0, size = 4) +
  scale_x_continuous(limits = c(first_year, last_year),
                     expand = expansion(add = c(0, 0.5))) +
  coord_cartesian(ylim = c(0, NA)) +
  labs(x = "År", y = "Barsel (dage)") +
  theme_minimal(base_size = 12) +
  theme(legend.position = "none")


#
##
###
####
##################################################
# PANELBALANCE OG ANALYSE
##################################################

panel_data <- pdata.frame(D_whogov_manyindic_controls, index = c("country_isocode", "year"))

# Denne linje konverterer datasættet D_whogov_manyindic_controls til et pdata.frame
# i plm-pakken ved at angive landekoder (country_isocode) og årstal (year)
# som henholdsvis tværsnits- og tidsdimension.

#
##
###
####
#####
######
########################################################
# Laver beskrivende grafer og tabeller for panelbalancen
########################################################

# Laver tabel over, hvilke år der er inkluderede i de afhængige variable.

# Liste over variable
variables <- c("wdi_wombuslawi", "gggi_eas", "wb_infantmortality_log", 
               "who_matmort_log", "maternity_leave_days")

# Funktion til at finde første og sidste år med data
get_year_range <- function(var) {
  years <- sort(unique(D_whogov_manyindic_controls$year[!is.na(D_whogov_manyindic_controls[[var]])]))
  if (length(years) == 0) {
    return(data.frame(Variable = var, First_Year = NA, Last_Year = NA))
  } else {
    return(data.frame(Variable = var, First_Year = min(years), Last_Year = max(years)))
  }
}

# Anvend funktionen på alle variable
year_ranges <- do.call(rbind, lapply(variables, get_year_range))

# Udskriv tabellen
print(year_ranges)


colnames(year_ranges) <- c("Variabel", "Første år", "Sidste år")

# Generer LaTeX-tabellen
datasummary_df(year_ranges, 
               title = "Årsintervaller for de afhængige variable", 
               output = "latex", 
               align = "lll", 
               escape = FALSE,
               fmt = 0)

###########################################################################################
# Beskrivende barplot, der viser % dækning i år, på tværs af de lande der er med i analysen.
###########################################################################################

# Afhængige variable
deps <- c(
  "wdi_wombuslawi", 
  "gggi_eas",
  "wb_infantmortality_log", 
  "who_matmort_log",
  "maternity_leave_days"
)

# Kontrolvariable
rhs_controls <- c(
  "propensity_female_ministers_ra_10_lag1", 
  "v2x_polyarchy_lag1", 
  "log_gni_pc_ppp_lag1",
  "v2x_corr_lag1", 
  "oil_rents_gdp_lag1",
  "v2lgfemleg_lag1", 
  "ln_pop_lag1",
  "female_lfpr_lag1", 
  "wdi_popurbagr_lag1"
)

# Laver liste til at gemme resultaterne i
model_results <- list()


# Definerer på samme måde som plm pakken, hvilke observationer der vil medtages i modellerne og plotter dem.
for (dep in deps) {
  dep_lag   <- paste0(dep, "_lag1") # laggede afhængige variable
  model_vars <- c(dep, dep_lag, rhs_controls) # Tilføjer dem til formlen
  
  # Identificerer complete cases
  pdata_model <- panel_data %>%
    select(country_isocode, year, all_of(model_vars)) %>%
    mutate(model_complete = complete.cases(across(all_of(model_vars))))
  
  # Identificerer år der indgår i modellerne
  used_years <- pdata_model %>%
    filter(model_complete) %>%
    pull(year) %>%
    unique()
  
  # Begrænser til disse år
  pdata_model <- pdata_model %>%
    filter(year %in% used_years)
  
  # Fjerner lande med færre end 2 komplette år (da disse ikke estimeres)
  pdata_model <- pdata_model %>%
    group_by(country_isocode) %>%
    mutate(n_country_obs = sum(model_complete)) %>%
    ungroup() %>%
    filter(n_country_obs >= 2)
  
  # Beregner dækning pr. land
  country_summary <- pdata_model %>%
    group_by(country_isocode) %>%
    summarise(
      n_complete = sum(model_complete),
      n_total    = n(),
      coverage   = ifelse(n_total > 0, n_complete / n_total, 0),
      .groups    = "drop"
    )
  
  # Inkluderer alle lande i datasættet.
  all_countries <- panel_data %>%
    distinct(country_isocode)
  
  country_summary <- all_countries %>%
    left_join(country_summary, by = "country_isocode") %>%
    mutate(
      n_complete = replace_na(n_complete, 0),
      n_total    = replace_na(n_total,    0),
      coverage   = replace_na(coverage,   0),
      kategori   = case_when(
        coverage == 1       ~ "100 %",
        coverage >= 0.80    ~ "80-99 %",
        coverage >= 0.60    ~ "60-79 %",
        coverage >= 0.40    ~ "40-59 %",
        coverage >= 0.20    ~ "20-39 %",
        coverage > 0        ~ "1–19 %",
        TRUE                ~ "0 % (ingen dækning)"
      ),
      afh_var = dep
    )
  
  model_results[[dep]] <- country_summary
}

# Samler alle modeller
all_models <- bind_rows(model_results)

# Inddeler i 5 dækningskategorier
plot_data_binned <- all_models %>%
  group_by(country_isocode, afh_var) %>%
  summarise(gns_dækning = mean(coverage, na.rm = TRUE), .groups = "drop") %>%
  mutate(dækning_kat = case_when(
    gns_dækning == 1       ~ "Fuld dækning (100 %)",
    gns_dækning >= 0.85    ~ "Meget høj (85–99 %)",
    gns_dækning >= 0.60    ~ "Høj (60–84 %)",
    gns_dækning >= 0.40    ~ "Middel (40–59 %)",
    gns_dækning >  0       ~ "Lav (1–39 %)",
    TRUE                   ~ "Ingen dækning (0 %)"
  ))

# Aggregerer antal lande pr. model og kategori
plot_data_bars <- plot_data_binned %>%
  group_by(afh_var, dækning_kat) %>%
  summarise(antal_lande = n(), .groups = "drop")

#  afhængige variable for Model 1–5 mapping
plot_data_bars$afh_var <- dplyr::recode(
  plot_data_bars$afh_var,
  "wdi_wombuslawi"              = "Model 1: WBL-indeks",
  "gggi_eas"                    = "Model 2: Uddannelseslighed",
  "wb_infantmortality_log"        = "Model 3: Spædbørnsdødelighed",
  "who_matmort_log"                 = "Model 4: Mødredødelighed",
  "maternity_leave_days" = "Model 5: Barsel"
)

# Fastlægger rækkefølgen på dækning kategorierne
plot_data_bars$dækning_kat <- factor(
  plot_data_bars$dækning_kat, 
  levels = c(
    "Fuld dækning (100 %)", 
    "Meget høj (85–99 %)", 
    "Høj (60–84 %)", 
    "Middel (40–59 %)", 
    "Lav (1–39 %)", 
    "Ingen dækning (0 %)"
  )
)

# Fastlægger faktor-rækkefølge for modellerne
plot_data_bars$afh_var <- factor(
  plot_data_bars$afh_var,
  levels = c(
    "Model 5: Barsel",
    "Model 4: Mødredødelighed",
    "Model 3: Spædbørnsdødelighed",
    "Model 2: Uddannelseslighed",
    "Model 1: WBL-indeks"
  )
)

# Definerer farver til plottet.
coverage_colors <- c(
  "#1a9850",  # mørk grøn
  "#66bd63",  # lys grøn
  "#a6d96a",  # gulgrøn
  "#fee08b",  # lys gul
  "#f46d43",  # orange
  "black"   # rød
)
names(coverage_colors) <- levels(plot_data_bars$dækning_kat)

# Laver grafen med ggplot
ggplot(plot_data_bars, aes(
  x = afh_var, 
  y = antal_lande, 
  fill = dækning_kat
)) +
  geom_bar(stat = "identity", position = position_stack(reverse = TRUE)) +
  coord_flip() +
  scale_fill_manual(values = coverage_colors) +
  scale_y_continuous(
    name   = "Antal lande",
    breaks = seq(0, max(180), by = 20),
    expand = expansion(mult = c(0, 0.02))
  ) +
  labs(
    x     = NULL,
    fill  = "Andel af år dækket",
    title = NULL
  ) +
  theme_minimal(base_size = 13)

##############################################################################
# Laver også kort der viser gennemsnitlig dækning på tværs af de fem modeller.
##############################################################################

# Beregner gennemsnitlig dækning pr. land (alle modeller vægtet ens (1/5))
land_gns_dækning <- all_models %>%
  group_by(country_isocode) %>%
  summarise(gns_dækning = mean(coverage, na.rm = TRUE), .groups = "drop")

# 2. Henter verdenskort og konverter til sf
world_sp <- getMap(resolution = "low")

world_sf <- ne_countries(scale = "medium", returnclass = "sf")

# 3. Joiner med landekoder
world_data <- world_sf %>%
  left_join(land_gns_dækning, by = c("iso_a3_eh" = "country_isocode"))

# 4. Plotter med veridis magma-farveskala
ggplot(world_data) +
  geom_sf(aes(fill = gns_dækning), color = "white", size = 0.1) +
  scale_fill_viridis(
    name     = "Gns. \ndækning",
    na.value = "grey90",
    labels   = scales::percent_format(accuracy = 1),
    option   = "magma"
  ) +
  coord_sf() +
  theme_minimal(base_size = 13) +
  theme(
    panel.grid.major = element_blank(),
    panel.grid.minor = element_blank(),
    panel.border     = element_rect(colour = "black", fill = NA)
  )

#################################################################################
# Opstiller tabel der beregner antal missing (der korresponderer til det plm gør)
#################################################################################

missingness_listwise <- map_df(deps, function(dep) {
  dep_lag    <- paste0(dep, "_lag1")
  model_vars <- c(dep, dep_lag, rhs_controls)
  
  # Starter med det fulde datasæt for vores variable
  pdata_model <- panel_data %>%
    select(country_isocode, year, all_of(model_vars)) %>%
    mutate(model_complete = complete.cases(across(all_of(model_vars))))
  
  # Finder de år hvor der er mindst én komplet case
  used_years <- pdata_model %>%
    filter(model_complete) %>%
    pull(year) %>%
    unique()
  
  pdata_model <- pdata_model %>%
    filter(year %in% used_years)
  
  # Fjerner lande med færre end 2 komplette år
  pdata_model <- pdata_model %>%
    group_by(country_isocode) %>%
    mutate(n_complete = sum(model_complete)) %>%
    ungroup() %>%
    filter(n_complete >= 2)
  
  # Beregner procentdelen af rækker, som er ufuldstændige i denne endelige sample
  pct_dropped <- mean(!pdata_model$model_complete) * 100
  
  tibble(
    afhængig_variabel = dep,
    pct_missingness   = pct_dropped
  )
})

# Oversæt til model-navne
missingness_table <- missingness_listwise %>%
  mutate(
    model = recode(afhængig_variabel,
                   "wdi_wombuslawi"        = "Model 1: WBL-indeks",
                   "gggi_eas"              = "Model 2: Uddannelseslighed",
                   "wb_infantmortality_log"= "Model 3: Spædbørnsdødelighed",
                   "who_matmort_log"       = "Model 4: Mødredødelighed",
                   "maternity_leave_days"  = "Model 5: Barsel"
    )
  ) %>%
  select(model, pct_missingness)
# Og printer til LaTeX
missingness_table %>%
  transmute(
    Model = model,
    `% Missingness` = round(pct_missingness, 2)
  ) %>%
  datasummary_df(
    output  = "latex",
    title   = "Andel ufuldstændige observationer ved listevis udeladelse",
    label   = "tab:missingness",
    fmt     = 2
  )

###################################################
# Laver tabeller med lavest dækning for hver model
###################################################

# deps og rhs_controls er defineret fra før.

# Beregner pct. complete cases pr. model og pr. land
missingness_by_country <- map_df(deps, function(dep) {
  dep_lag    <- paste0(dep, "_lag1")
  model_vars <- c(dep, dep_lag, rhs_controls)
  
  # Udvælg relevant datasæt og markér komplette cases
  pdata <- panel_data %>%
    select(country_isocode, year, all_of(model_vars)) %>%
    mutate(model_complete = complete.cases(across(all_of(model_vars))))
  
  # Filtrerer til år med mindst én komplet observation
  used_years <- pdata %>%
    filter(model_complete) %>%
    pull(year) %>%
    unique()
  
  pdata <- pdata %>%
    filter(year %in% used_years)
  
  # Fjerner lande med færre end 2 komplette år
  pdata <- pdata %>%
    group_by(country_isocode) %>%
    mutate(n_complete = sum(model_complete)) %>%
    ungroup() %>%
    filter(n_complete >= 2)
  
  # Beregner pct. dækning (complete cases) pr. land
  pdata %>%
    group_by(country_isocode) %>%
    summarise(pct_coverage = mean(model_complete) * 100, .groups = "drop") %>%
    mutate(afhængig_variabel = dep)
})

# Oversætter variablene til model-navne
missingness_by_country <- missingness_by_country %>%
  mutate(
    model = recode(afhængig_variabel,
                   "wdi_wombuslawi"         = "Model 1: WBL-indeks",
                   "gggi_eas"               = "Model 2: Uddannelseslighed",
                   "wb_infantmortality_log" = "Model 3: Spædbørnsdødelighed",
                   "who_matmort_log"        = "Model 4: Mødredødelighed",
                   "maternity_leave_days"   = "Model 5: Barsel")
  ) %>%
  select(model, country_isocode, pct_coverage)

# Vælger de 20 lande med lavest dækning / model
worst15 <- missingness_by_country %>%
  group_by(model) %>%
  arrange(pct_coverage) %>%
  slice_head(n = 20) %>%
  ungroup()


# Model 1
datasummary_df(
  worst20 %>%
    filter(model == "Model 1: WBL-indeks") %>%
    transmute(
      Land        = country_isocode,
      `% dækning` = round(pct_coverage, 2)
    ),
  output        = "latex",
  booktabs      = TRUE,
  latex_options = c("hold_position"),
  title         = "De 20 lande med lavest datasæt-dækning for Model 1: WBL-indeks",
  label         = "tab:worst20_model1_wbl_indeks",
  fmt           = 2
)

# Model 2
datasummary_df(
  worst20 %>%
    filter(model == "Model 2: Uddannelseslighed") %>%
    transmute(
      Land        = country_isocode,
      `% dækning` = round(pct_coverage, 2)
    ),
  output        = "latex",
  booktabs      = TRUE,
  latex_options = c("hold_position"),
  title         = "De 20 lande med lavest datasæt-dækning for Model 2: Uddannelseslighed",
  label         = "tab:worst20_model2_uddannelseslighed",
  fmt           = 2
)

# Model 3
datasummary_df(
  worst20 %>%
    filter(model == "Model 3: Spædbørnsdødelighed") %>%
    transmute(
      Land        = country_isocode,
      `% dækning` = round(pct_coverage, 2)
    ),
  output        = "latex",
  booktabs      = TRUE,
  latex_options = c("hold_position"),
  title         = "De 20 lande med lavest datasæt-dækning for Model 3: Spædbørnsdødelighed",
  label         = "tab:worst20_model3_spaedbornsdoedelighed",
  fmt           = 2
)

# Model 4
datasummary_df(
  worst20 %>%
    filter(model == "Model 4: Mødredødelighed") %>%
    transmute(
      Land        = country_isocode,
      `% dækning` = round(pct_coverage, 2)
    ),
  output        = "latex",
  booktabs      = TRUE,
  latex_options = c("hold_position"),
  title         = "De 20 lande med lavest datasæt-dækning for Model 4: Mødredødelighed",
  label         = "tab:worst20_model4_moedredoedelighed",
  fmt           = 2
)

# Model 5
datasummary_df(
  worst20 %>%
    filter(model == "Model 5: Barsel") %>%
    transmute(
      Land        = country_isocode,
      `% dækning` = round(pct_coverage, 2)
    ),
  output        = "latex",
  booktabs      = TRUE,
  latex_options = c("hold_position"),
  title         = "De 20 lande med lavest datasæt-dækning for Model 5: Barsel",
  label         = "tab:worst20_model5_barsel",
  fmt           = 2
)

#############################################################################
# Laver tabeller med lande med lavest og ingen dækning på tværs af modellerne
#############################################################################

land_gns_dækning_pct <- land_gns_dækning %>%
  mutate(gns_dækning = gns_dækning * 100)

# Lande uden nogen datadækning (0 %)
lande_uden_dækning <- land_gns_dækning_pct %>%
  filter(gns_dækning == 0) %>%
  arrange(country_isocode)

# De 20 lande med lavest ikke-nul dækning
lande_laveste_dækning <- land_gns_dækning_pct %>%
  filter(gns_dækning > 0) %>%
  arrange(gns_dækning) %>%
  slice_head(n = 20)

datasummary_df(lande_uden_dækning, 
               title = "Lande uden nogen datadækning", 
               output = "latex")

datasummary_df(lande_laveste_dækning, 
               title = "20 Lande med lavest gennemsnitlig datadækning", 
               output = "latex")


#
##
###
####
#####
######
#############################################################
#Kører vores tre hovedmodeller uden lagged afhængig variabel.
#############################################################

####################################################################################
#Kører vores hovedmodel ift. hypotese 1 uden lagged afhængig variabel og interaktion
####################################################################################

###########################
# Modeller uden interaktion
###########################

# WBL-indeks
WBL_model_no_int <- plm(
  wdi_wombuslawi ~ propensity_female_ministers_ra_10_lag1 +
    v2x_polyarchy_lag1 + log_gni_pc_ppp_lag1 + v2lgfemleg_lag1 +
    ln_pop_lag1 + female_lfpr_lag1 + wdi_popurbagr_lag1 +
    v2x_corr_lag1 + oil_rents_gdp_lag1,
  data   = panel_data,
  model  = "within",
  effect = "twoways"
)

# Uddannelseslighed
Udd_model_no_int <- plm(
  gggi_eas ~ propensity_female_ministers_ra_10_lag1 +
    v2x_polyarchy_lag1 + log_gni_pc_ppp_lag1 + v2lgfemleg_lag1 +
    ln_pop_lag1 + female_lfpr_lag1 + wdi_popurbagr_lag1 +
    v2x_corr_lag1 + oil_rents_gdp_lag1,
  data   = panel_data,
  model  = "within",
  effect = "twoways"
)

# Spædbørnsdødelighed
SD_model_no_int <- plm(
  wb_infantmortality_log ~ propensity_female_ministers_ra_10_lag1 +
    v2x_polyarchy_lag1 + log_gni_pc_ppp_lag1 + v2lgfemleg_lag1 +
    ln_pop_lag1 + female_lfpr_lag1 + wdi_popurbagr_lag1 +
    v2x_corr_lag1 + oil_rents_gdp_lag1,
  data   = panel_data,
  model  = "within",
  effect = "twoways"
)

# Mødredødelighed
MD_model_no_int <- plm(
  who_matmort_log ~ propensity_female_ministers_ra_10_lag1 +
    v2x_polyarchy_lag1 + log_gni_pc_ppp_lag1 + v2lgfemleg_lag1 +
    ln_pop_lag1 + female_lfpr_lag1 + wdi_popurbagr_lag1 +
    v2x_corr_lag1 + oil_rents_gdp_lag1,
  data   = panel_data,
  model  = "within",
  effect = "twoways"
)

# Barsel
Barsel_model_no_int <- plm(
  maternity_leave_days ~ propensity_female_ministers_ra_10_lag1 +
    v2x_polyarchy_lag1 + log_gni_pc_ppp_lag1 + v2lgfemleg_lag1 +
    ln_pop_lag1 + female_lfpr_lag1 + wdi_popurbagr_lag1 +
    v2x_corr_lag1 + oil_rents_gdp_lag1,
  data   = panel_data,
  model  = "within",
  effect = "twoways"
)


# Samler modeller i en liste
models_no_int <- list(
  WBL    = WBL_model_no_int,
  UDD    = Udd_model_no_int,
  SD     = SD_model_no_int,
  MD     = MD_model_no_int,
  Barsel = Barsel_model_no_int
)

# Beregner panel-korrigerede standardfejl
pcse_no_int <- lapply(models_no_int, function(m) {                    
  coeftest(m, vcov = vcovBK(m, cluster = "time")) # Clustered via "time" (korrigerer for panel-heteroskedasticitet og tværsektionel afhængighed), da det tilsvarer det, som Beck & Katz (1995) gør (Millo 2017: 9-10; Henningsen og Henningsen: 383).
})

# Samler goodness-of-fit og metadata
r2_no_int       <- sapply(models_no_int, function(m) round(summary(m)$r.squared["rsq"], 3))
adj2_no_int     <- sapply(models_no_int, function(m) round(summary(m)$r.squared["adjrsq"], 3))
df_no_int       <- sapply(models_no_int, function(m) summary(m)$df[2])
countries_no_int<- sapply(models_no_int, function(m) length(unique(attr(m$model, "index")[,1])))
obs_no_int      <- sapply(models_no_int, nobs)
years_no_int    <- sapply(models_no_int, function(m) {
  yrs <- unique(as.numeric(as.character(attr(m$model, "index")[,2])))
  paste(min(yrs), "-", max(yrs))
})

# Konverter til character for add_rows
add_no_int <- tribble(
  ~term,               ~WBL,  ~UDD,  ~SD,   ~MD,   ~Barsel,
  "R^2",               as.character(r2_no_int),
  "Justeret R^2",      as.character(adj2_no_int),
  "Frihedsgrader",     as.character(df_no_int),
  "Antal lande",       as.character(countries_no_int),
  "Antal observationer",as.character(obs_no_int),
  "Årsinterval",       years_no_int
)

# Print tabel 1
tabel_1_1 <- modelsummary(
  pcse_no_int,
  stars    = TRUE,
  title    = "Model uden interaktion – 10 års gns.; 1 års lag",
  coef_map = c(
    propensity_female_ministers_ra_10_lag1 = "Andel kvindelige ministre",
    v2x_polyarchy_lag1                    = "Demokrati-indeks",
    log_gni_pc_ppp_lag1                   = "Log BNI per indbygger",
    v2lgfemleg_lag1                       = "Andel kvinder i parlamentet",
    ln_pop_lag1                           = "Log befolkning",
    female_lfpr_lag1                      = "Andel kvinder på arbejdsmarkedet",
    wdi_popurbagr_lag1                    = "Urbanisering",
    v2x_corr_lag1                         = "Korruption",
    oil_rents_gdp_lag1                    = "Olie andel af BNP"
  ),
  output   = "latex",
  fmt      = 3,
  notes    = "Panel-korrigerede standardfejl i parentes.",
  gof_omit = ".+",
  add_rows = add_no_int <- tribble(
    ~term,             ~WBL,                ~UDD,                ~SD,                 ~MD,                 ~Barsel,
    "R^2",             as.character(r2_no_int[1]),    as.character(r2_no_int[2]),    as.character(r2_no_int[3]),    as.character(r2_no_int[4]),    as.character(r2_no_int[5]),
    "Justeret R^2",    as.character(adj2_no_int[1]),  as.character(adj2_no_int[2]),  as.character(adj2_no_int[3]),  as.character(adj2_no_int[4]),  as.character(adj2_no_int[5]),
    "Frihedsgrader",   as.character(df_no_int[1]),    as.character(df_no_int[2]),    as.character(df_no_int[3]),    as.character(df_no_int[4]),    as.character(df_no_int[5]),
    "Antal lande",     as.character(countries_no_int[1]), as.character(countries_no_int[2]), as.character(countries_no_int[3]), as.character(countries_no_int[4]), as.character(countries_no_int[5]),
    "Antal obs",       as.character(obs_no_int[1]),   as.character(obs_no_int[2]),   as.character(obs_no_int[3]),   as.character(obs_no_int[4]),   as.character(obs_no_int[5]),
    "År",              years_no_int[1],               years_no_int[2],               years_no_int[3],               years_no_int[4],               years_no_int[5]
  )
)
print(tabel_1_1)

#######################################################################
# Forudsætningstest for modeller uden interaktion før tilføjelse af LDV
#######################################################################
# Resultaterne af disse er indsat manuelt i latex

#########################################################
# Definerer funktionerne, så de nemmere kan køres fremover.
#########################################################

# Test for autokorrelation
run_autocorrelation_test <- function(model) {
  pbgtest(model)
}

# Test for tværsektionel afhængighed
run_cross_sectional_dependence_test <- function(model) {
  pcdtest(model, test = "cd")
}

# Breusch-Pagan test for heteroskedasticitet
run_heteroskedasticity_test <- function(model) {
  bptest(model)
}

# Funktion til at køre en Hausman-test for FE vs RE
run_hausman_test <- function(fe_model, re_model) {
  phtest(fe_model, re_model)
}

# Funktion til at køre multikollinearitetstjek med VIF
run_vif_test <- function(formula, data) {
  lm_model <- lm(formula, data = data)
  vif(lm_model)
}

get_ar1 <- function(model) {
  resids <- residuals(model)
  resids <- na.omit(as.numeric(resids))
  arima(resids, order = c(1, 0, 0))$coef[1]
}

##########################################################################
# Forudsætningstests for hypotese 1-modellerne uden LDV
##########################################################################
# Resultaterne af disse er indsat manuelt i latex

#----------------------------------------------------------------------
# Model 1: WBL
print(run_autocorrelation_test(WBL_model_no_int))
print(run_cross_sectional_dependence_test(WBL_model_no_int))
print(run_heteroskedasticity_test(WBL_model_no_int))
print(get_ar1(WBL_model_no_int))


# Hausman-test: Random vs Fixed Effects
model_wbl_re <- plm(
  wdi_wombuslawi ~ propensity_female_ministers_ra_10_lag1 + v2x_polyarchy_lag1 +
    log_gni_pc_ppp_lag1 + v2lgfemleg_lag1 + ln_pop_lag1 + female_lfpr_lag1 +
    wdi_popurbagr_lag1 + v2x_corr_lag1 + oil_rents_gdp_lag1,
  data  = panel_data,
  model = "random"
)

# Country fixed Effects til Hausman testen
model_wbl_fe <- plm(
  wdi_wombuslawi ~ propensity_female_ministers_ra_10_lag1 + v2x_polyarchy_lag1 +
    log_gni_pc_ppp_lag1 + v2lgfemleg_lag1 + ln_pop_lag1 + female_lfpr_lag1 +
    wdi_popurbagr_lag1 + v2x_corr_lag1 + oil_rents_gdp_lag1,
  data   = panel_data,
  model  = "within",
  effect = "individual"
)
#--- Hausman Test (RE vs FE) for Model 1: WBL ---
print(run_hausman_test(model_wbl_fe, model_wbl_re))

cat("\n--- VIF for Model 1: WBL ---\n")
print(run_vif_test(
  wdi_wombuslawi ~ propensity_female_ministers_ra_10_lag1 + v2x_polyarchy_lag1 +
    log_gni_pc_ppp_lag1 + v2lgfemleg_lag1 + ln_pop_lag1 + female_lfpr_lag1 +
    wdi_popurbagr_lag1 + v2x_corr_lag1 + oil_rents_gdp_lag1,
  panel_data
))

#----------------------------------------------------------------------
# Model 2: Uddannelseslighed
print(run_autocorrelation_test(Udd_model_no_int))
print(run_cross_sectional_dependence_test(Udd_model_no_int))
print(run_heteroskedasticity_test(Udd_model_no_int))
print(get_ar1(Udd_model_no_int))

# Random effects til Hausman testen
model_gggi_re <- plm(
  gggi_eas ~ propensity_female_ministers_ra_10_lag1 + v2x_polyarchy_lag1 +
    log_gni_pc_ppp_lag1 + v2lgfemleg_lag1 + ln_pop_lag1 + female_lfpr_lag1 +
    wdi_popurbagr_lag1 + v2x_corr_lag1 + oil_rents_gdp_lag1,
  data  = panel_data,
  model = "random"
)

# Country fixed effects til Hausman testen
model_gggi_fe <- plm(
  gggi_eas ~ propensity_female_ministers_ra_10_lag1 + v2x_polyarchy_lag1 +
    log_gni_pc_ppp_lag1 + v2lgfemleg_lag1 + ln_pop_lag1 + female_lfpr_lag1 +
    wdi_popurbagr_lag1 + v2x_corr_lag1 + oil_rents_gdp_lag1,
  data   = panel_data,
  model  = "within",
  effect = "individual"
)
#--- Hausman Test (RE vs FE) for Model 2: Uddannelseslighed ---
print(run_hausman_test(model_gggi_fe, model_gggi_re))

#--- VIF for Model 2: Uddannelseslighed ---
print(run_vif_test(
  gggi_eas ~ propensity_female_ministers_ra_10_lag1 + v2x_polyarchy_lag1 +
    log_gni_pc_ppp_lag1 + v2lgfemleg_lag1 + ln_pop_lag1 + female_lfpr_lag1 +
    wdi_popurbagr_lag1 + v2x_corr_lag1 + oil_rents_gdp_lag1,
  panel_data
))

#----------------------------------------------------------------------
# Model 3: Spædbørnsdødelighed
print(run_autocorrelation_test(SD_model_no_int))
print(run_cross_sectional_dependence_test(SD_model_no_int))
print(run_heteroskedasticity_test(SD_model_no_int))
print(get_ar1(SD_model_no_int))


# Random effects til Hausman testen
model_im_re <- plm(
  wb_infantmortality_log ~ propensity_female_ministers_ra_10_lag1 + v2x_polyarchy_lag1 +
    log_gni_pc_ppp_lag1 + v2lgfemleg_lag1 + ln_pop_lag1 + female_lfpr_lag1 +
    wdi_popurbagr_lag1 + v2x_corr_lag1 + oil_rents_gdp_lag1,
  data  = panel_data,
  model = "random"
)

# Country effects til Hausman testen
model_im_fe <- plm(
  wb_infantmortality_log ~ propensity_female_ministers_ra_10_lag1 + v2x_polyarchy_lag1 +
    log_gni_pc_ppp_lag1 + v2lgfemleg_lag1 + ln_pop_lag1 + female_lfpr_lag1 +
    wdi_popurbagr_lag1 + v2x_corr_lag1 + oil_rents_gdp_lag1,
  data   = panel_data,
  model  = "within",
  effect = "individual"
)
#--- Hausman Test (RE vs FE) for Model 3: Spædbørnsdødelighed ---
print(run_hausman_test(model_im_fe, model_im_re))

#--- VIF for Model 3: Spædbørnsdødelighed ---
print(run_vif_test(
  wb_infantmortality_log ~ propensity_female_ministers_ra_10_lag1 + v2x_polyarchy_lag1 +
    log_gni_pc_ppp_lag1 + v2lgfemleg_lag1 + ln_pop_lag1 + female_lfpr_lag1 +
    wdi_popurbagr_lag1 + v2x_corr_lag1 + oil_rents_gdp_lag1,
  panel_data
))

#----------------------------------------------------------------------
# Model 4: Mødredødelighed
print(run_autocorrelation_test(MD_model_no_int))
print(run_cross_sectional_dependence_test(MD_model_no_int))
print(run_heteroskedasticity_test(MD_model_no_int))
print(get_ar1(MD_model_no_int))


# Random effects til Hausman testen
model_mm_re <- plm(
  who_matmort_log ~ propensity_female_ministers_ra_10_lag1 + v2x_polyarchy_lag1 +
    log_gni_pc_ppp_lag1 + v2lgfemleg_lag1 + ln_pop_lag1 + female_lfpr_lag1 +
    wdi_popurbagr_lag1 + v2x_corr_lag1 + oil_rents_gdp_lag1,
  data  = panel_data,
  model = "random"
)

# Lande fixed Effects til Hausman testen
model_mm_fe <- plm(
  who_matmort_log ~ propensity_female_ministers_ra_10_lag1 + v2x_polyarchy_lag1 +
    log_gni_pc_ppp_lag1 + v2lgfemleg_lag1 + ln_pop_lag1 + female_lfpr_lag1 +
    wdi_popurbagr_lag1 + v2x_corr_lag1 + oil_rents_gdp_lag1,
  data   = panel_data,
  model  = "within",
  effect = "individual"
)
#--- Hausman Test (RE vs FE) for Model 4: Mødredødelighed --- 
print(run_hausman_test(model_mm_fe, model_mm_re))

#--- VIF for Model 4: Mødredødelighed --- 
print(run_vif_test(
  who_matmort_log ~ propensity_female_ministers_ra_10_lag1 + v2x_polyarchy_lag1 +
    log_gni_pc_ppp_lag1 + v2lgfemleg_lag1 + ln_pop_lag1 + female_lfpr_lag1 +
    wdi_popurbagr_lag1 + v2x_corr_lag1 + oil_rents_gdp_lag1,
  panel_data
))

#----------------------------------------------------------------------
# Model 5: Barsel
print(run_autocorrelation_test(Barsel_model_no_int))
print(run_cross_sectional_dependence_test(Barsel_model_no_int))
print(run_heteroskedasticity_test(Barsel_model_no_int))
print(get_ar1(Barsel_model_no_int))


# Random effects til Hausman testen
model_matleave_re <- plm(
  maternity_leave_days ~ propensity_female_ministers_ra_10_lag1 + v2x_polyarchy_lag1 +
    log_gni_pc_ppp_lag1 + v2lgfemleg_lag1 + ln_pop_lag1 + female_lfpr_lag1 +
    wdi_popurbagr_lag1 + v2x_corr_lag1 + oil_rents_gdp_lag1,
  data  = panel_data,
  model = "random"
)

# Country fixed effects til Hausman testen
model_matleave_fe <- plm(
  maternity_leave_days ~ propensity_female_ministers_ra_10_lag1 + v2x_polyarchy_lag1 +
    log_gni_pc_ppp_lag1 + v2lgfemleg_lag1 + ln_pop_lag1 + female_lfpr_lag1 +
    wdi_popurbagr_lag1 + v2x_corr_lag1 + oil_rents_gdp_lag1,
  data   = panel_data,
  model  = "within",
  effect = "individual"
)
#--- Hausman Test (RE vs FE) for Model 5: Barsel --- 
print(run_hausman_test(model_matleave_fe, model_matleave_re))

#--- VIF for Model 5: Barsel --- 
print(run_vif_test(
  maternity_leave_days ~ propensity_female_ministers_ra_10_lag1 + v2x_polyarchy_lag1 +
    log_gni_pc_ppp_lag1 + v2lgfemleg_lag1 + ln_pop_lag1 + female_lfpr_lag1 +
    wdi_popurbagr_lag1 + v2x_corr_lag1 + oil_rents_gdp_lag1,
  panel_data
))


#----------------------------------------------------------------------
create_residual_plots <- function(model, title) {
  residuals <- residuals(model)
  fitted <- fitted(model)
  
  plot_data <- data.frame(Fitted = fitted, Residuals = residuals)
  
  p <- ggplot(plot_data, aes(x = Fitted, y = Residuals)) +
    geom_point(alpha = 0.5) +
    geom_hline(yintercept = 0, linetype = "dashed", color = "red") +
    geom_smooth(method = "loess", se = FALSE, color = "blue") +
    labs(title = paste("", title),
         x = "Estimerede værdier",
         y = "Residualer") +
    theme_minimal()
  
  return(p)
}

# Opretter residualplots for hver model
p1 <- create_residual_plots(WBL_model_no_int,   "Model 1: WBL Indeks")
p2 <- create_residual_plots(Udd_model_no_int,   "Model 2: Uddannelseslighed")
p3 <- create_residual_plots(SD_model_no_int,    "Model 3: Spædbørnsdødelighed")
p4 <- create_residual_plots(MD_model_no_int,    "Model 4: Mødredødelighed")
p5 <- create_residual_plots(Barsel_model_no_int,"Model 5: Barsel")

# Arrangerer alle plots i et grid
grid.arrange(p1, p2, p3, p4, p5, ncol = 2)

#
##
###
####
#####
#######
#################################################
# Modeller med BNI-interaktion uden LDV
#################################################

# WBL med interaktion
WBL_model_gni_int <- plm(
  wdi_wombuslawi ~ propensity_female_ministers_ra_10_lag1 * log_gni_pc_ppp_lag1 +
    v2x_polyarchy_lag1 + v2lgfemleg_lag1 +
    ln_pop_lag1 + female_lfpr_lag1 + wdi_popurbagr_lag1 +
    v2x_corr_lag1 + oil_rents_gdp_lag1,
  data   = panel_data,
  model  = "within",
  effect = "twoways"
)

# UDD med BNI-interaktion
Udd_model_gni_int <- plm(
  gggi_eas ~ propensity_female_ministers_ra_10_lag1 * log_gni_pc_ppp_lag1 +
    v2x_polyarchy_lag1 + v2lgfemleg_lag1 +
    ln_pop_lag1 + female_lfpr_lag1 + wdi_popurbagr_lag1 +
    v2x_corr_lag1 + oil_rents_gdp_lag1,
  data   = panel_data,
  model  = "within",
  effect = "twoways"
)

# SD med BNI-interaktion
SD_model_gni_int <- plm(
  wb_infantmortality_log ~ propensity_female_ministers_ra_10_lag1 * log_gni_pc_ppp_lag1 +
    v2x_polyarchy_lag1 + v2lgfemleg_lag1 +
    ln_pop_lag1 + female_lfpr_lag1 + wdi_popurbagr_lag1 +
    v2x_corr_lag1 + oil_rents_gdp_lag1,
  data   = panel_data,
  model  = "within",
  effect = "twoways"
)

# MD med BNI-interaktion
MD_model_gni_int <- plm(
  who_matmort_log ~ propensity_female_ministers_ra_10_lag1 * log_gni_pc_ppp_lag1 +
    v2x_polyarchy_lag1 + v2lgfemleg_lag1 +
    ln_pop_lag1 + female_lfpr_lag1 + wdi_popurbagr_lag1 +
    v2x_corr_lag1 + oil_rents_gdp_lag1,
  data   = panel_data,
  model  = "within",
  effect = "twoways"
)

# Barsel med BNI-interaktion
Barsel_model_gni_int <- plm(
  maternity_leave_days ~ propensity_female_ministers_ra_10_lag1 * log_gni_pc_ppp_lag1 +
    v2x_polyarchy_lag1 + v2lgfemleg_lag1 +
    ln_pop_lag1 + female_lfpr_lag1 + wdi_popurbagr_lag1 +
    v2x_corr_lag1 + oil_rents_gdp_lag1,
  data   = panel_data,
  model  = "within",
  effect = "twoways"
)

# Samler og udregner PCSE + GOF
models_gni_int <- list(
  WBL    = WBL_model_gni_int,
  UDD    = Udd_model_gni_int,
  SD     = SD_model_gni_int,
  MD     = MD_model_gni_int,
  Barsel = Barsel_model_gni_int
)
pcse_gni_int       <- lapply(models_gni_int, function(m) coeftest(m, vcov = vcovBK(m, cluster = "time")))
r2_gni_int         <- sapply(models_gni_int, function(m) round(summary(m)$r.squared["rsq"], 3))
adj2_gni_int       <- sapply(models_gni_int, function(m) round(summary(m)$r.squared["adjrsq"], 3))
df_gni_int         <- sapply(models_gni_int, function(m) summary(m)$df[2])
countries_gni_int  <- sapply(models_gni_int, function(m) length(unique(attr(m$model, "index")[,1])))
obs_gni_int        <- sapply(models_gni_int, nobs)
years_gni_int      <- sapply(models_gni_int, function(m) {
  yrs <- unique(as.numeric(as.character(attr(m$model, "index")[,2])))
  paste(min(yrs), "-", max(yrs))
})

add_gni_int <- tribble(
  ~term,               ~WBL,  ~UDD,  ~SD,   ~MD,   ~Barsel,
  "R^2",               as.character(r2_gni_int),
  "Justeret R^2",      as.character(adj2_gni_int),
  "Frihedsgrader",     as.character(df_gni_int),
  "Antal lande",       as.character(countries_gni_int),
  "Antal observationer",as.character(obs_gni_int),
  "Årsinterval",       years_gni_int
)

tabel_2_1 <- modelsummary(
  pcse_gni_int,
  stars    = TRUE,
  title    = "Model med BNI-interaktion   10 års gns.; 1 års lag",
  coef_map = c(
    propensity_female_ministers_ra_10_lag1            = "Andel kvindelige ministre",
    log_gni_pc_ppp_lag1                               = "Log BNI per indbygger",
    "propensity_female_ministers_ra_10_lag1:log_gni_pc_ppp_lag1" = "Ministre × Log BNI",
    v2x_polyarchy_lag1                                = "Demokrati-indeks",
    v2lgfemleg_lag1                                   = "Andel kvinder i parlamentet",
    ln_pop_lag1                                       = "Log befolkning",
    female_lfpr_lag1                                  = "Andel kvinder på arbejdsmarkedet",
    wdi_popurbagr_lag1                                = "Urbanisering",
    v2x_corr_lag1                                     = "Korruption",
    oil_rents_gdp_lag1                                = "Olie andel af BNP"
  ),
  output   = "latex",
  fmt      = 3,
  notes    = c("Panel-korrigerede standardfejl i parentes.",
               "Interaktion: ministre × log BNI"),
  gof_omit = ".+",
  add_rows = add_gni_int <- tribble(
    ~term,             ~WBL,                     ~UDD,                     ~SD,                      ~MD,                      ~Barsel,
    "R^2",             as.character(r2_gni_int[1]), as.character(r2_gni_int[2]), as.character(r2_gni_int[3]), as.character(r2_gni_int[4]), as.character(r2_gni_int[5]),
    "Justeret R^2",    as.character(adj2_gni_int[1]), as.character(adj2_gni_int[2]), as.character(adj2_gni_int[3]), as.character(adj2_gni_int[4]), as.character(adj2_gni_int[5]),
    "Frihedsgrader",   as.character(df_gni_int[1]), as.character(df_gni_int[2]), as.character(df_gni_int[3]), as.character(df_gni_int[4]), as.character(df_gni_int[5]),
    "Antal lande",     as.character(countries_gni_int[1]), as.character(countries_gni_int[2]), as.character(countries_gni_int[3]), as.character(countries_gni_int[4]), as.character(countries_gni_int[5]),
    "Antal obs",       as.character(obs_gni_int[1]), as.character(obs_gni_int[2]), as.character(obs_gni_int[3]), as.character(obs_gni_int[4]), as.character(obs_gni_int[5]),
    "År",              years_gni_int[1],          years_gni_int[2],          years_gni_int[3],          years_gni_int[4],          years_gni_int[5]
  )
)
print(tabel_2_1)


##########################################
# Nu forudsætningstest for BNI interaktion
##########################################
# Resultaterne af disse er indsat manuelt i latex


#----------------------------------------------------------------------
# Model 1: WBL
print(run_autocorrelation_test(WBL_model_gni_int))
print(run_cross_sectional_dependence_test(WBL_model_gni_int))
print(run_heteroskedasticity_test(WBL_model_gni_int))
print(get_ar1(WBL_model_gni_int))

# Random Effects model til Hausman-testen
model_wbl_re <- plm(wdi_wombuslawi ~ propensity_female_ministers_ra_10_lag1 * log_gni_pc_ppp_lag1 + v2x_polyarchy_lag1 +
                      v2x_corr_lag1 + oil_rents_gdp_lag1 + 
                      v2lgfemleg_lag1 +
                      ln_pop_lag1 + female_lfpr_lag1 +
                      wdi_popurbagr_lag1,
                    data = panel_data, model = "random")
# Country fixed effects modellen til Hausman
model_wbl_fe <- plm(wdi_wombuslawi ~ propensity_female_ministers_ra_10_lag1 * log_gni_pc_ppp_lag1 + v2x_polyarchy_lag1 +
                      v2x_corr_lag1 + oil_rents_gdp_lag1 + 
                      v2lgfemleg_lag1 +
                      ln_pop_lag1 + female_lfpr_lag1 +
                      wdi_popurbagr_lag1,
                    data = panel_data, model = "within", effect = "individual")

#--- Hausman Test (RE vs FE) for Model 1: WBL ---
print(run_hausman_test(model_wbl_fe, model_wbl_re))


#-----------VIF test--------------
print(run_vif_test(wdi_wombuslawi ~ propensity_female_ministers_ra_10_lag1 * log_gni_pc_ppp_lag1 + v2x_polyarchy_lag1 +
                     v2x_corr_lag1 + oil_rents_gdp_lag1 + 
                     v2lgfemleg_lag1 +
                     ln_pop_lag1 + female_lfpr_lag1 +
                     wdi_popurbagr_lag1, panel_data))

#----------------------------------------------------------------------
# Model 2: Uddannelseslighed
print(run_autocorrelation_test(Udd_model_gni_int))
print(run_cross_sectional_dependence_test(Udd_model_gni_int))
print(run_heteroskedasticity_test(Udd_model_gni_int))
print(get_ar1(Udd_model_gni_int))


# Random Effects model for Hausman-testen
model_gggi_eas_re <- plm(gggi_eas ~ propensity_female_ministers_ra_10_lag1 * log_gni_pc_ppp_lag1 + v2x_polyarchy_lag1 +
                           v2x_corr_lag1 + oil_rents_gdp_lag1 + 
                           v2lgfemleg_lag1 +
                           ln_pop_lag1 + female_lfpr_lag1 +
                           wdi_popurbagr_lag1,
                         data = panel_data, model = "random")
# Country fixed effects modellen til Hausman
model_gggi_eas_fe <- plm(gggi_eas ~ propensity_female_ministers_ra_10_lag1 * log_gni_pc_ppp_lag1 + v2x_polyarchy_lag1 +
                           v2x_corr_lag1 + oil_rents_gdp_lag1 + 
                           v2lgfemleg_lag1 +
                           ln_pop_lag1 + female_lfpr_lag1 +
                           wdi_popurbagr_lag1,
                         data = panel_data, model = "within", effect = "individual")

#--- Hausman Test (RE vs FE) for Model 2: Uddannelseslighed --
print(run_hausman_test(model_gggi_eas_fe, model_gggi_eas_re))


#-----------VIF test--------------
print(run_vif_test(gggi_eas ~ propensity_female_ministers_ra_10_lag1 * log_gni_pc_ppp_lag1 + v2x_polyarchy_lag1 +
                     v2x_corr_lag1 + oil_rents_gdp_lag1 + 
                     v2lgfemleg_lag1 +
                     ln_pop_lag1 + female_lfpr_lag1 +
                     wdi_popurbagr_lag1, panel_data))

#----------------------------------------------------------------------
# Model 3: Spædbørnsdødelighed
print(run_autocorrelation_test(SD_model_gni_int))
print(run_cross_sectional_dependence_test(SD_model_gni_int))
print(run_heteroskedasticity_test(SD_model_gni_int))
print(get_ar1(SD_model_gni_int))


# Random Effects model for Hausman-testen
model_im_re <- plm(wb_infantmortality_log ~ propensity_female_ministers_ra_10_lag1 * log_gni_pc_ppp_lag1 + v2x_polyarchy_lag1 +
                     v2x_corr_lag1 + oil_rents_gdp_lag1 + 
                     v2lgfemleg_lag1 +
                     ln_pop_lag1 + female_lfpr_lag1 +
                     wdi_popurbagr_lag1,
                   data = panel_data, model = "random")
# Country fixed effects modellen til Hausman
model_im_fe <- plm(wb_infantmortality_log ~ propensity_female_ministers_ra_10_lag1 * log_gni_pc_ppp_lag1 + v2x_polyarchy_lag1 +
                     v2x_corr_lag1 + oil_rents_gdp_lag1 + 
                     v2lgfemleg_lag1 +
                     ln_pop_lag1 + female_lfpr_lag1 +
                     wdi_popurbagr_lag1,
                   data = panel_data, model = "within", effect = "individual")

#--- Hausman Test (RE vs FE) for Model 3: Spædbørnsdødelighed ---
print(run_hausman_test(model_im_fe, model_im_re))

#-----------VIF test--------------
print(run_vif_test(wb_infantmortality_log ~ propensity_female_ministers_ra_10_lag1 * log_gni_pc_ppp_lag1 + v2x_polyarchy_lag1 +
                     v2x_corr_lag1 + oil_rents_gdp_lag1 + 
                     v2lgfemleg_lag1 +
                     ln_pop_lag1 + female_lfpr_lag1 +
                     wdi_popurbagr_lag1, panel_data))

#----------------------------------------------------------------------
# Model 4: Mødredødelighed
print(run_autocorrelation_test(MD_model_gni_int))
print(run_cross_sectional_dependence_test(MD_model_gni_int))
print(run_heteroskedasticity_test(MD_model_gni_int))
print(get_ar1(MD_model_gni_int))


# Random Effects model for Hausman-testen
model_mm_re <- plm(who_matmort_log ~ propensity_female_ministers_ra_10_lag1 * log_gni_pc_ppp_lag1 + v2x_polyarchy_lag1 +
                     v2x_corr_lag1 + oil_rents_gdp_lag1 + 
                     v2lgfemleg_lag1 +
                     ln_pop_lag1 + female_lfpr_lag1 +
                     wdi_popurbagr_lag1,
                   data = panel_data, model = "random")
# Country fixed effects modellen til Hausman
model_mm_fe <- plm(who_matmort_log ~ propensity_female_ministers_ra_10_lag1 * log_gni_pc_ppp_lag1 + v2x_polyarchy_lag1 +
                     v2x_corr_lag1 + oil_rents_gdp_lag1 + 
                     v2lgfemleg_lag1 +
                     ln_pop_lag1 + female_lfpr_lag1 +
                     wdi_popurbagr_lag1,
                   data = panel_data, model = "within", effect = "individual")

#-- Hausman Test (RE vs FE) for Model 4: Mødredødelighed ---
print(run_hausman_test(model_mm_fe, model_mm_re))

#-----------VIF test--------------
print(run_vif_test(who_matmort_log ~ propensity_female_ministers_ra_10_lag1 * log_gni_pc_ppp_lag1 + v2x_polyarchy_lag1 +
                     v2x_corr_lag1 + oil_rents_gdp_lag1 + 
                     v2lgfemleg_lag1 +
                     ln_pop_lag1 + female_lfpr_lag1 +
                     wdi_popurbagr_lag1, panel_data))

#----------------------------------------------------------------------
# Model 5: Barsel
print(run_autocorrelation_test(Barsel_model_gni_int))
print(run_cross_sectional_dependence_test(Barsel_model_gni_int))
print(run_heteroskedasticity_test(Barsel_model_gni_int))
print(get_ar1(Barsel_model_gni_int))

# Random Effects model for Hausman-testen
model_matleave_re <- plm(maternity_leave_days ~ propensity_female_ministers_ra_10_lag1 * log_gni_pc_ppp_lag1 + v2x_polyarchy_lag1 +
                           v2x_corr_lag1 + oil_rents_gdp_lag1 + 
                           v2lgfemleg_lag1 +
                           ln_pop_lag1 + female_lfpr_lag1 +
                           wdi_popurbagr_lag1,
                         data = panel_data, model = "random")

# Country fixed effects modellen til Hausman
model_matleave_fe <- plm(maternity_leave_days ~ propensity_female_ministers_ra_10_lag1 * log_gni_pc_ppp_lag1 + v2x_polyarchy_lag1 +
                           v2x_corr_lag1 + oil_rents_gdp_lag1 + 
                           v2lgfemleg_lag1 +
                           ln_pop_lag1 + female_lfpr_lag1 +
                           wdi_popurbagr_lag1,
                         data = panel_data, model = "within", effect = "individual")

#-- Hausman Test (RE vs FE) for Model 5: Barsel ---
print(run_hausman_test(model_matleave_fe, model_matleave_re))

print(run_vif_test(maternity_leave_days ~ propensity_female_ministers_ra_10_lag1 * log_gni_pc_ppp_lag1 + v2x_polyarchy_lag1 +
                     v2x_corr_lag1 + oil_rents_gdp_lag1 + 
                     v2lgfemleg_lag1 +
                     ln_pop_lag1 + female_lfpr_lag1 +
                     wdi_popurbagr_lag1, panel_data))

#----------------------------------------------------------------------
# Opretter residualplots for hver model
p1 <- create_residual_plots(WBL_model_gni_int,    "Model 1: WBL Indeks")
p2 <- create_residual_plots(Udd_model_gni_int,    "Model 2: Uddannelseslighed")
p3 <- create_residual_plots(SD_model_gni_int,     "Model 3: Spædbørnsdødelighed")
p4 <- create_residual_plots(MD_model_gni_int,     "Model 4: Mødredødelighed")
p5 <- create_residual_plots(Barsel_model_gni_int, "Model 5: Barsel")

# Kombinerer alle plots i et grid
all_plots <- grid.arrange(p1, p2, p3, p4, p5, ncol = 2)

#################################################################
# Marginal effekt plots for BNI-interaktion
#################################################################

# Model 1: Women Business & Law Indeks
marginal_effects_df_wbl <- slopes(
  WBL_model_gni_int, 
  variables = "propensity_female_ministers_ra_10_lag1", 
  newdata = datagrid(log_gni_pc_ppp_lag1 = seq(
    min(panel_data$log_gni_pc_ppp_lag1, na.rm = TRUE), 
    max(panel_data$log_gni_pc_ppp_lag1, na.rm = TRUE), 
    length.out = 100)
  ),
  vcov = vcovBK(WBL_model_gni_int, cluster = "time") # Beregner PCSE til plottet.
) 

plot_wbl <- ggplot(marginal_effects_df_wbl, aes(x = log_gni_pc_ppp_lag1, y = estimate)) +
  geom_line(size = 1) +
  geom_ribbon(aes(ymin = conf.low, ymax = conf.high), alpha = 0.2) +
  geom_hline(yintercept = 0, linetype = "dashed") +
  labs(
    x = "Log BNI per capita (PPP)",
    y = "Marginal effekt",
    title = "Model 1: WBL-indeks"
  ) +
  theme_minimal()

# Model 2: Uddannelseslighed
marginal_effects_df_gggi <- slopes(
  Udd_model_gni_int, 
  variables = "propensity_female_ministers_ra_10_lag1", 
  newdata = datagrid(log_gni_pc_ppp_lag1 = seq(
    min(panel_data$log_gni_pc_ppp_lag1, na.rm = TRUE), 
    max(panel_data$log_gni_pc_ppp_lag1, na.rm = TRUE), 
    length.out = 100)
  ),
  vcov = vcovBK(Udd_model_gni_int, cluster = "time")
) 

plot_gggi <- ggplot(marginal_effects_df_gggi, aes(x = log_gni_pc_ppp_lag1, y = estimate)) +
  geom_line(size = 1) +
  geom_ribbon(aes(ymin = conf.low, ymax = conf.high), alpha = 0.2) +
  geom_hline(yintercept = 0, linetype = "dashed") +
  labs(
    x = "Log BNI per capita (PPP)",
    y = "Marginal effekt",
    title = "Model 2: Uddannelseslighed"
  ) +
  theme_minimal()

# Model 3: Spædbørnsdødelighed
marginal_effects_df_im <- slopes(
  SD_model_gni_int, 
  variables = "propensity_female_ministers_ra_10_lag1", 
  newdata = datagrid(log_gni_pc_ppp_lag1 = seq(
    min(panel_data$log_gni_pc_ppp_lag1, na.rm = TRUE), 
    max(panel_data$log_gni_pc_ppp_lag1, na.rm = TRUE), 
    length.out = 100)
  ),
  vcov = vcovBK(SD_model_gni_int, cluster = "time")
) 

plot_im <- ggplot(marginal_effects_df_im, aes(x = log_gni_pc_ppp_lag1, y = estimate)) +
  geom_line(size = 1) +
  geom_ribbon(aes(ymin = conf.low, ymax = conf.high), alpha = 0.2) +
  geom_hline(yintercept = 0, linetype = "dashed") +
  labs(
    x = "Log BNI per capita (PPP)",
    y = "Marginal effekt",
    title = "Model 3: Spædbørnsdødelighed"
  ) +
  theme_minimal()

# Model 4: Mødredødelighed
marginal_effects_df_mm <- slopes(
  MD_model_gni_int, 
  variables = "propensity_female_ministers_ra_10_lag1", 
  newdata = datagrid(log_gni_pc_ppp_lag1 = seq(
    min(panel_data$log_gni_pc_ppp_lag1, na.rm = TRUE), 
    max(panel_data$log_gni_pc_ppp_lag1, na.rm = TRUE), 
    length.out = 100)
  ),
  vcov = vcovBK(MD_model_gni_int, cluster = "time")
) 

plot_mm <- ggplot(marginal_effects_df_mm, aes(x = log_gni_pc_ppp_lag1, y = estimate)) +
  geom_line(size = 1) +
  geom_ribbon(aes(ymin = conf.low, ymax = conf.high), alpha = 0.2) +
  geom_hline(yintercept = 0, linetype = "dashed") +
  labs(
    x = "Log BNI per capita (PPP)",
    y = "Marginal effekt",
    title = "Model 4: Mødredødelighed"
  ) +
  theme_minimal()

# Model 5: Barsel
marginal_effects_df_matleave <- slopes(
  Barsel_model_gni_int, 
  variables = "propensity_female_ministers_ra_10_lag1", 
  newdata = datagrid(log_gni_pc_ppp_lag1 = seq(
    min(panel_data$log_gni_pc_ppp_lag1, na.rm = TRUE), 
    max(panel_data$log_gni_pc_ppp_lag1, na.rm = TRUE), 
    length.out = 100)
  ),
  vcov = vcovBK(Barsel_model_gni_int, cluster = "time")
) 

plot_matleave <- ggplot(marginal_effects_df_matleave, aes(x = log_gni_pc_ppp_lag1, y = estimate)) +
  geom_line(size = 1) +
  geom_ribbon(aes(ymin = conf.low, ymax = conf.high), alpha = 0.2) +
  geom_hline(yintercept = 0, linetype = "dashed") +
  labs(
    x = "Log BNI per capita (PPP)",
    y = "Marginal effekt",
    title = "Model 5: Barsel"
  ) +
  theme_minimal()

# Kombinerer alle plots vha. gridExtra
all_plots <- grid.arrange(
  plot_wbl, plot_gggi,
  plot_im,  plot_mm,
  plot_matleave,
  ncol = 2
)

# Printer plottet
print(all_plots)


#
##
###
####
######
####################################
# Modeller med demokrati-interaktion
####################################

# WBL med demokrati-interaktion
WBL_model_poly_int <- plm(
  wdi_wombuslawi ~ propensity_female_ministers_ra_10_lag1 * v2x_polyarchy_lag1 +
    log_gni_pc_ppp_lag1 + v2lgfemleg_lag1 +
    ln_pop_lag1 + female_lfpr_lag1 + wdi_popurbagr_lag1 +
    v2x_corr_lag1 + oil_rents_gdp_lag1,
  data   = panel_data,
  model  = "within",
  effect = "twoways"
)

# UDD med demokrati-interaktion
Udd_model_poly_int <- plm(
  gggi_eas ~ propensity_female_ministers_ra_10_lag1 * v2x_polyarchy_lag1 +
    log_gni_pc_ppp_lag1 + v2lgfemleg_lag1 +
    ln_pop_lag1 + female_lfpr_lag1 + wdi_popurbagr_lag1 +
    v2x_corr_lag1 + oil_rents_gdp_lag1,
  data   = panel_data,
  model  = "within",
  effect = "twoways"
)

# SD med demokrati-interaktion
SD_model_poly_int <- plm(
  wb_infantmortality_log ~ propensity_female_ministers_ra_10_lag1 * v2x_polyarchy_lag1 +
    log_gni_pc_ppp_lag1 + v2lgfemleg_lag1 +
    ln_pop_lag1 + female_lfpr_lag1 + wdi_popurbagr_lag1 +
    v2x_corr_lag1 + oil_rents_gdp_lag1,
  data   = panel_data,
  model  = "within",
  effect = "twoways"
)

# MD med demokrati-interaktion
MD_model_poly_int <- plm(
  who_matmort_log ~ propensity_female_ministers_ra_10_lag1 * v2x_polyarchy_lag1 +
    log_gni_pc_ppp_lag1 + v2lgfemleg_lag1 +
    ln_pop_lag1 + female_lfpr_lag1 + wdi_popurbagr_lag1 +
    v2x_corr_lag1 + oil_rents_gdp_lag1,
  data   = panel_data,
  model  = "within",
  effect = "twoways"
)

# Barsel med demokrati-interaktion
Barsel_model_poly_int <- plm(
  maternity_leave_days ~ propensity_female_ministers_ra_10_lag1 * v2x_polyarchy_lag1 +
    log_gni_pc_ppp_lag1 + v2lgfemleg_lag1 +
    ln_pop_lag1 + female_lfpr_lag1 + wdi_popurbagr_lag1 +
    v2x_corr_lag1 + oil_rents_gdp_lag1,
  data   = panel_data,
  model  = "within",
  effect = "twoways"
)

# Samler og udregner pcse + GOF
models_poly_int <- list(
  WBL    = WBL_model_poly_int,
  UDD    = Udd_model_poly_int,
  SD     = SD_model_poly_int,
  MD     = MD_model_poly_int,
  Barsel = Barsel_model_poly_int
)
pcse_poly_int       <- lapply(models_poly_int, function(m) coeftest(m, vcov = vcovBK(m, cluster = "time")))
r2_poly_int         <- sapply(models_poly_int, function(m) round(summary(m)$r.squared["rsq"], 3))
adj2_poly_int       <- sapply(models_poly_int, function(m) round(summary(m)$r.squared["adjrsq"], 3))
df_poly_int         <- sapply(models_poly_int, function(m) summary(m)$df[2])
countries_poly_int  <- sapply(models_poly_int, function(m) length(unique(attr(m$model, "index")[,1])))
obs_poly_int        <- sapply(models_poly_int, nobs)
years_poly_int      <- sapply(models_poly_int, function(m) {
  yrs <- unique(as.numeric(as.character(attr(m$model, "index")[,2])))
  paste(min(yrs), "-", max(yrs))
})

add_poly_int <- tribble(
  ~term,               ~WBL,  ~UDD,  ~SD,   ~MD,   ~Barsel,
  "R^2",               as.character(r2_poly_int),
  "Justeret R^2",      as.character(adj2_poly_int),
  "Frihedsgrader",     as.character(df_poly_int),
  "Antal lande",       as.character(countries_poly_int),
  "Antal observationer",as.character(obs_poly_int),
  "Årsinterval",       years_poly_int
)

tabel_3_1 <- modelsummary(
  pcse_poly_int,
  stars    = TRUE,
  title    = "Model med demokrati-interaktion – 10 års gns.; 1 års lag",
  coef_map = c(
    propensity_female_ministers_ra_10_lag1               = "Andel kvindelige ministre",
    v2x_polyarchy_lag1                                   = "Demokrati-indeks",
    "propensity_female_ministers_ra_10_lag1:v2x_polyarchy_lag1" = "Ministre × Demokrati",
    log_gni_pc_ppp_lag1                                  = "Log BNI per indbygger",
    v2lgfemleg_lag1                                      = "Andel kvinder i parlamentet",
    ln_pop_lag1                                          = "Log befolkning",
    female_lfpr_lag1                                     = "Andel kvinder på arbejdsmarkedet",
    wdi_popurbagr_lag1                                   = "Urbanisering",
    v2x_corr_lag1                                        = "Korruption",
    oil_rents_gdp_lag1                                   = "Olie andel af BNP"
  ),
  output   = "latex",
  fmt      = 3,
  notes    = c("Panel-korrigerede standardfejl i parentes.",
               "Interaktion: ministre × demokrati-indeks"),
  gof_omit = ".+",
  add_rows = add_poly_int <- tribble(
    ~term,             ~WBL,                         ~UDD,                         ~SD,                          ~MD,                          ~Barsel,
    "R^2",             as.character(r2_poly_int[1]), as.character(r2_poly_int[2]), as.character(r2_poly_int[3]), as.character(r2_poly_int[4]), as.character(r2_poly_int[5]),
    "Justeret R^2",    as.character(adj2_poly_int[1]), as.character(adj2_poly_int[2]), as.character(adj2_poly_int[3]), as.character(adj2_poly_int[4]), as.character(adj2_poly_int[5]),
    "Frihedsgrader",   as.character(df_poly_int[1]), as.character(df_poly_int[2]), as.character(df_poly_int[3]), as.character(df_poly_int[4]), as.character(df_poly_int[5]),
    "Antal lande",     as.character(countries_poly_int[1]), as.character(countries_poly_int[2]), as.character(countries_poly_int[3]), as.character(countries_poly_int[4]), as.character(countries_poly_int[5]),
    "Antal obs",       as.character(obs_poly_int[1]), as.character(obs_poly_int[2]), as.character(obs_poly_int[3]), as.character(obs_poly_int[4]), as.character(obs_poly_int[5]),
    "År",              years_poly_int[1],            years_poly_int[2],            years_poly_int[3],            years_poly_int[4],            years_poly_int[5]
  )
)
print(tabel_3_1)


##################################################################################
# Nu forudsætningstests for model med polyarki-interaktion (før tilføjelse af LDV)
##################################################################################
# Resultaterne af disse er indsat manuelt i latex

# Model 1: WBL
print(run_autocorrelation_test(WBL_model_poly_int))
print(run_cross_sectional_dependence_test(WBL_model_poly_int))
print(run_heteroskedasticity_test(WBL_model_poly_int))
print(get_ar1(WBL_model_poly_int))

# Random Effects model til Hausman-testen
model_wbl_re <- plm(
  wdi_wombuslawi ~ propensity_female_ministers_ra_10_lag1 * v2x_polyarchy_lag1 +
    log_gni_pc_ppp_lag1 + v2x_corr_lag1 + oil_rents_gdp_lag1 +
    v2lgfemleg_lag1 + ln_pop_lag1 + female_lfpr_lag1 +
    wdi_popurbagr_lag1,
  data  = panel_data, model = "random"
)

# Country fixed effects modellen til Hausman
model_wbl_fe <- plm(
  wdi_wombuslawi ~ propensity_female_ministers_ra_10_lag1 * v2x_polyarchy_lag1 +
    log_gni_pc_ppp_lag1 + v2x_corr_lag1 + oil_rents_gdp_lag1 +
    v2lgfemleg_lag1 + ln_pop_lag1 + female_lfpr_lag1 +
    wdi_popurbagr_lag1,
  data   = panel_data, model = "within", effect = "individual"
)

#--- Hausman Test (RE vs FE) for Model 1: WBL ---
print(run_hausman_test(model_wbl_fe, model_wbl_re))


#------VIF test----------
print(run_vif_test(
  formula(WBL_model_poly_int),
  panel_data
))

#----------------------------------------------------------------------
# Model 2: Uddannelseslighed
print(run_autocorrelation_test(Udd_model_poly_int))
print(run_cross_sectional_dependence_test(Udd_model_poly_int))
print(run_heteroskedasticity_test(Udd_model_poly_int))
print(get_ar1(Udd_model_poly_int))

#Random effects modellen til Hausman
model_gggi_eas_re <- plm(
  gggi_eas ~ propensity_female_ministers_ra_10_lag1 * v2x_polyarchy_lag1 +
    log_gni_pc_ppp_lag1 + v2x_corr_lag1 + oil_rents_gdp_lag1 +
    v2lgfemleg_lag1 + ln_pop_lag1 + female_lfpr_lag1 +
    wdi_popurbagr_lag1,
  data  = panel_data, model = "random"
)

# Country fixed effects modellen til Hausman
model_gggi_eas_fe <- plm(
  gggi_eas ~ propensity_female_ministers_ra_10_lag1 * v2x_polyarchy_lag1 +
    log_gni_pc_ppp_lag1 + v2x_corr_lag1 + oil_rents_gdp_lag1 +
    v2lgfemleg_lag1 + ln_pop_lag1 + female_lfpr_lag1 +
    wdi_popurbagr_lag1,
  data   = panel_data, model = "within", effect = "individual"
)

#--- Hausman Test (RE vs FE) for Model 2: Uddannelseslighed ---
print(run_hausman_test(model_gggi_eas_fe, model_gggi_eas_re))

#------VIF test----------
print(run_vif_test(
  formula(Udd_model_poly_int),
  panel_data
))

#----------------------------------------------------------------------
# Model 3: Spædbørnsdødelighed
print(run_autocorrelation_test(SD_model_poly_int))
print(run_cross_sectional_dependence_test(SD_model_poly_int))
print(run_heteroskedasticity_test(SD_model_poly_int))
print(get_ar1(SD_model_poly_int))


#Random effects modellen til Hausman
model_im_re <- plm(
  wb_infantmortality_log ~ propensity_female_ministers_ra_10_lag1 * v2x_polyarchy_lag1 +
    log_gni_pc_ppp_lag1 + v2x_corr_lag1 + oil_rents_gdp_lag1 +
    v2lgfemleg_lag1 + ln_pop_lag1 + female_lfpr_lag1 +
    wdi_popurbagr_lag1,
  data  = panel_data, model = "random"
)

# Country fixed effects modellen til Hausman
model_im_fe <- plm(
  wb_infantmortality_log ~ propensity_female_ministers_ra_10_lag1 * v2x_polyarchy_lag1 +
    log_gni_pc_ppp_lag1 + v2x_corr_lag1 + oil_rents_gdp_lag1 +
    v2lgfemleg_lag1 + ln_pop_lag1 + female_lfpr_lag1 +
    wdi_popurbagr_lag1,
  data   = panel_data, model = "within", effect = "individual"
)

#--- Hausman Test (RE vs FE) for Model 3: Spædbørnsdødelighed ---
print(run_hausman_test(model_im_fe, model_im_re))


#------VIF test----------
print(run_vif_test(
  formula(SD_model_poly_int),
  panel_data
))

#----------------------------------------------------------------------
# Model 4: Mødredødelighed
print(run_autocorrelation_test(MD_model_poly_int))
print(run_cross_sectional_dependence_test(MD_model_poly_int))
print(run_heteroskedasticity_test(MD_model_poly_int))
print(get_ar1(MD_model_poly_int))

#Random effects modellen til Hausman
model_mm_re <- plm(
  who_matmort_log ~ propensity_female_ministers_ra_10_lag1 * v2x_polyarchy_lag1 +
    log_gni_pc_ppp_lag1 + v2x_corr_lag1 + oil_rents_gdp_lag1 +
    v2lgfemleg_lag1 + ln_pop_lag1 + female_lfpr_lag1 +
    wdi_popurbagr_lag1,
  data  = panel_data, model = "random"
)

# Country fixed effects modellen til Hausman
model_mm_fe <- plm(
  who_matmort_log ~ propensity_female_ministers_ra_10_lag1 * v2x_polyarchy_lag1 +
    log_gni_pc_ppp_lag1 + v2x_corr_lag1 + oil_rents_gdp_lag1 +
    v2lgfemleg_lag1 + ln_pop_lag1 + female_lfpr_lag1 +
    wdi_popurbagr_lag1,
  data   = panel_data, model = "within", effect = "individual"
)


#--- Hausman Test (RE vs FE) for Model 4: Mødredødelighed ---
print(run_hausman_test(model_mm_fe, model_mm_re))


#------VIF test----------
print(run_vif_test(
  formula(MD_model_poly_int),
  panel_data
))

#----------------------------------------------------------------------
# Model 5: Barsel
print(run_autocorrelation_test(Barsel_model_poly_int))
print(run_cross_sectional_dependence_test(Barsel_model_poly_int))
print(run_heteroskedasticity_test(Barsel_model_poly_int))
print(get_ar1(Barsel_model_poly_int))

#Random effects modellen til Hausman
model_matleave_re <- plm(maternity_leave_days ~ propensity_female_ministers_ra_10_lag1 * v2x_polyarchy_lag1 + log_gni_pc_ppp_lag1 +
                           v2x_corr_lag1 + oil_rents_gdp_lag1 + 
                           v2lgfemleg_lag1 +
                           ln_pop_lag1 + female_lfpr_lag1 +
                           wdi_popurbagr_lag1,
                         data = panel_data, model = "random")
# Country fixed effects modellen til Hausman
model_matleave_fe <- plm(maternity_leave_days ~ propensity_female_ministers_ra_10_lag1 * v2x_polyarchy_lag1 + log_gni_pc_ppp_lag1 + 
                           v2x_corr_lag1 + oil_rents_gdp_lag1 + 
                           v2lgfemleg_lag1 +
                           ln_pop_lag1 + female_lfpr_lag1 +
                           wdi_popurbagr_lag1,
                         data = panel_data, model = "within", effect = "individual")

#--- Hausman Test (RE vs FE) for Model 5: Barsel ---
print(run_hausman_test(model_matleave_fe, model_matleave_re))


#------VIF test----------
print(run_vif_test(
  formula(Barsel_model_poly_int),
  panel_data
))

#----------------------------------------------------------------------
# Residualplots for polyarki-interaktionsmodellerne
p1 <- create_residual_plots(WBL_model_poly_int,    "Model 1: WBL Indeks")
p2 <- create_residual_plots(Udd_model_poly_int,    "Model 2: Uddannelseslighed")
p3 <- create_residual_plots(SD_model_poly_int,     "Model 3: Spædbørnsdødelighed")
p4 <- create_residual_plots(MD_model_poly_int,     "Model 4: Mødredødelighed")
p5 <- create_residual_plots(Barsel_model_poly_int,"Model 5: Barsel")

all_plots <- grid.arrange(p1, p2, p3, p4, p5, ncol = 2)

# Printer plottet
all_plots


################################################
# Marginal effekt plots for polyarki-interaktion
################################################

# Model 1: WBL
marginal_effects_df_wbl <- slopes(
  WBL_model_poly_int, 
  variables = "propensity_female_ministers_ra_10_lag1", 
  newdata = datagrid(v2x_polyarchy_lag1 = seq(
    min(panel_data$v2x_polyarchy_lag1, na.rm = TRUE), 
    max(panel_data$v2x_polyarchy_lag1, na.rm = TRUE), 
    length.out = 100)
  ),
  vcov = vcovBK(WBL_model_poly_int, cluster = "time")
) 

plot_wbl <- ggplot(marginal_effects_df_wbl, aes(x = v2x_polyarchy_lag1, y = estimate)) +
  geom_line(size = 1) +
  geom_ribbon(aes(ymin = conf.low, ymax = conf.high), alpha = 0.2) +
  geom_hline(yintercept = 0, linetype = "dashed") +
  labs(
    x = "Polyarki indeks",
    y = "Marginal effekt",
    title = "Model 1: WBL-indeks"
  ) +
  theme_minimal()

# Model 2: Uddannelseslighed
marginal_effects_df_gggi <- slopes(
  Udd_model_poly_int, 
  variables = "propensity_female_ministers_ra_10_lag1", 
  newdata = datagrid(v2x_polyarchy_lag1 = seq(
    min(panel_data$v2x_polyarchy_lag1, na.rm = TRUE), 
    max(panel_data$v2x_polyarchy_lag1, na.rm = TRUE), 
    length.out = 100)
  ),
  vcov = vcovBK(Udd_model_poly_int, cluster = "time")
) 

plot_gggi <- ggplot(marginal_effects_df_gggi, aes(x = v2x_polyarchy_lag1, y = estimate)) +
  geom_line(size = 1) +
  geom_ribbon(aes(ymin = conf.low, ymax = conf.high), alpha = 0.2) +
  geom_hline(yintercept = 0, linetype = "dashed") +
  labs(
    x = "Polyarki indeks",
    y = "Marginal effekt",
    title = "Model 2: Uddannelseslighed"
  ) +
  theme_minimal()

# Model 3: Spædbørnsdødelighed
marginal_effects_df_im <- slopes(
  SD_model_poly_int, 
  variables = "propensity_female_ministers_ra_10_lag1", 
  newdata = datagrid(v2x_polyarchy_lag1 = seq(
    min(panel_data$v2x_polyarchy_lag1, na.rm = TRUE), 
    max(panel_data$v2x_polyarchy_lag1, na.rm = TRUE), 
    length.out = 100)
  ),
  vcov = vcovBK(SD_model_poly_int, cluster = "time")
) 

plot_im <- ggplot(marginal_effects_df_im, aes(x = v2x_polyarchy_lag1, y = estimate)) +
  geom_line(size = 1) +
  geom_ribbon(aes(ymin = conf.low, ymax = conf.high), alpha = 0.2) +
  geom_hline(yintercept = 0, linetype = "dashed") +
  labs(
    x = "Polyarki indeks",
    y = "Marginal effekt",
    title = "Model 3: Spædbørnsdødelighed"
  ) +
  theme_minimal()

# Model 4: Mødredødelighed
marginal_effects_df_mm <- slopes(
  MD_model_poly_int, 
  variables = "propensity_female_ministers_ra_10_lag1", 
  newdata = datagrid(v2x_polyarchy_lag1 = seq(
    min(panel_data$v2x_polyarchy_lag1, na.rm = TRUE), 
    max(panel_data$v2x_polyarchy_lag1, na.rm = TRUE), 
    length.out = 100)
  ),
  vcov = vcovBK(MD_model_poly_int, cluster = "time")
) 

plot_mm <- ggplot(marginal_effects_df_mm, aes(x = v2x_polyarchy_lag1, y = estimate)) +
  geom_line(size = 1) +
  geom_ribbon(aes(ymin = conf.low, ymax = conf.high), alpha = 0.2) +
  geom_hline(yintercept = 0, linetype = "dashed") +
  labs(
    x = "Polyarki indeks",
    y = "Marginal effekt",
    title = "Model 4: Mødredødelighed"
  ) +
  theme_minimal()

# Model 5: Barsel
marginal_effects_df_matleave <- slopes(
  Barsel_model_poly_int, 
  variables = "propensity_female_ministers_ra_10_lag1", 
  newdata = datagrid(v2x_polyarchy_lag1 = seq(
    min(panel_data$v2x_polyarchy_lag1, na.rm = TRUE), 
    max(panel_data$v2x_polyarchy_lag1, na.rm = TRUE), 
    length.out = 100)
  ),
  vcov = vcovBK(Barsel_model_poly_int, cluster = "time")
) 

plot_matleave <- ggplot(marginal_effects_df_matleave, aes(x = v2x_polyarchy_lag1, y = estimate)) +
  geom_line(size = 1) +
  geom_ribbon(aes(ymin = conf.low, ymax = conf.high), alpha = 0.2) +
  geom_hline(yintercept = 0, linetype = "dashed") +
  labs(
    x = "Polyarki indeks",
    y = "Marginal effekt",
    title = "Model 5: Barsel"
  ) +
  theme_minimal()

all_plots <- grid.arrange(
  plot_wbl, plot_gggi,
  plot_im,  plot_mm,
  plot_matleave,
  ncol = 2
)

print(all_plots)


#
##
###
####
#####
######
#############################################################################
### Kører alle tre hovedmodeller til analysen med laggede afhængige variable.
#############################################################################

# Model 1: WBL med lagged DV
WBL_ldv <- plm(
  wdi_wombuslawi ~ propensity_female_ministers_ra_10_lag1 +
    v2x_polyarchy_lag1 + log_gni_pc_ppp_lag1 + v2lgfemleg_lag1 +
    ln_pop_lag1 + female_lfpr_lag1 + wdi_popurbagr_lag1 +
    v2x_corr_lag1 + oil_rents_gdp_lag1 + wdi_wombuslawi_lag1,
  data   = panel_data,
  model  = "within",
  effect = "twoways"
)

# Model 2: Uddannelseslighed med lagged DV
Udd_ldv <- plm(
  gggi_eas ~ propensity_female_ministers_ra_10_lag1 +
    v2x_polyarchy_lag1 + log_gni_pc_ppp_lag1 + v2lgfemleg_lag1 +
    ln_pop_lag1 + female_lfpr_lag1 + wdi_popurbagr_lag1 +
    v2x_corr_lag1 + oil_rents_gdp_lag1 + gggi_eas_lag1,
  data   = panel_data,
  model  = "within",
  effect = "twoways"
)

# Model 3: Spædbørnsdødelighed med lagged DV
SD_ldv <- plm(
  wb_infantmortality_log ~ propensity_female_ministers_ra_10_lag1 +
    v2x_polyarchy_lag1 + log_gni_pc_ppp_lag1 + v2lgfemleg_lag1 +
    ln_pop_lag1 + female_lfpr_lag1 + wdi_popurbagr_lag1 +
    v2x_corr_lag1 + oil_rents_gdp_lag1 + wb_infantmortality_log_lag1,
  data   = panel_data,
  model  = "within",
  effect = "twoways"
)

# Model 4: Mødredødelighed med lagged DV
MD_ldv <- plm(
  who_matmort_log ~ propensity_female_ministers_ra_10_lag1 +
    v2x_polyarchy_lag1 + log_gni_pc_ppp_lag1 + v2lgfemleg_lag1 +
    ln_pop_lag1 + female_lfpr_lag1 + wdi_popurbagr_lag1 +
    v2x_corr_lag1 + oil_rents_gdp_lag1 + who_matmort_log_lag1,
  data   = panel_data,
  model  = "within",
  effect = "twoways"
)

# Model 5: Barsel med lagged DV
Barsel_ldv <- plm(
  maternity_leave_days ~ propensity_female_ministers_ra_10_lag1 +
    v2x_polyarchy_lag1 + log_gni_pc_ppp_lag1 + v2lgfemleg_lag1 +
    ln_pop_lag1 + female_lfpr_lag1 + wdi_popurbagr_lag1 +
    v2x_corr_lag1 + oil_rents_gdp_lag1 + maternity_leave_days_lag1,
  data   = panel_data,
  model  = "within",
  effect = "twoways"
)

# Panel-korrigerede standardfejl (PCSE)
models_ldv <- list(
  WBL    = WBL_ldv,
  Udd    = Udd_ldv,
  SD     = SD_ldv,
  MD     = MD_ldv,
  Barsel = Barsel_ldv
)

pcse_ldv <- lapply(models_ldv, function(m) {
  coeftest(m, vcov = vcovBK(m, cluster = "time"))
})


# Udtrækker GOF-statistikker og metadata
extract_stats <- function(m) {
  s  <- summary(m)
  yrs<- unique(as.numeric(as.character(attr(m$model,"index")[,2])))
  list(
    r2       = round(s$r.squared["rsq"], 3),
    adj_r2   = round(s$r.squared["adjrsq"], 3),
    df       = s$df[2],
    countries= length(unique(attr(m$model,"index")[,1])),
    obs      = nobs(m),
    years    = paste(min(yrs), "-", max(yrs))
  )
}

stats_ldv <- lapply(models_ldv, extract_stats)
stats_char <- list(
  r2        = sapply(stats_ldv, function(x) as.character(x$r2)),
  adj_r2    = sapply(stats_ldv, function(x) as.character(x$adj_r2)),
  df        = sapply(stats_ldv, function(x) as.character(x$df)),
  countries = sapply(stats_ldv, function(x) as.character(x$countries)),
  obs       = sapply(stats_ldv, function(x) as.character(x$obs)),
  years     = sapply(stats_ldv, function(x) x$years)
)

# Laver LaTeX-tabel med modelsummary
tabel_lagged_dv <- modelsummary(
  pcse_ldv,
  stars    = TRUE,
  title    = "Modeller med lagged afhængig variabel – 10 års gns.; 1 års lag",
  coef_map = c(
    "propensity_female_ministers_ra_10_lag1" = "Andel kvindelige ministre",
    "v2x_polyarchy_lag1"                    = "Demokrati-indeks",
    "log_gni_pc_ppp_lag1"                   = "Log BNI per indbygger",
    "v2lgfemleg_lag1"                       = "Andel kvinder i parlamentet",
    "ln_pop_lag1"                           = "Log befolkning",
    "female_lfpr_lag1"                      = "Andel kvinder på arbejdsmarkedet",
    "wdi_popurbagr_lag1"                    = "Urbanisering",
    "v2x_corr_lag1"                         = "Korruption",
    "oil_rents_gdp_lag1"                    = "Olie andel af BNP",
    "wdi_wombuslawi_lag1"                   = "WBL (t-1)",
    "gggi_eas_lag1"                         = "Uddannelseslighed (t-1)",
    "wb_infantmortality_log_lag1"           = "Spædbørnsdødelighed (t-1)",
    "who_matmort_log_lag1"                  = "Mødredødelighed (t-1)",
    "maternity_leave_days_lag1"             = "Barsel (t-1)"
  ),
  output   = "latex",
  fmt      = 3,
  notes    = "Panel-korrigerede standardfejl i parentes.",
  gof_omit = ".+",
  add_rows = tribble(
    ~term,            ~WBL,  ~Udd,  ~SD,   ~MD,    ~Barsel,
    "R^2",            stats_char$r2[1],      stats_char$r2[2],      stats_char$r2[3],      stats_char$r2[4],      stats_char$r2[5],
    "Justeret R^2",   stats_char$adj_r2[1],  stats_char$adj_r2[2],  stats_char$adj_r2[3],  stats_char$adj_r2[4],  stats_char$adj_r2[5],
    "Frihedsgrader",  stats_char$df[1],      stats_char$df[2],      stats_char$df[3],      stats_char$df[4],      stats_char$df[5],
    "Antal lande",    stats_char$countries[1],stats_char$countries[2],stats_char$countries[3],stats_char$countries[4],stats_char$countries[5],
    "Antal obs",      stats_char$obs[1],     stats_char$obs[2],     stats_char$obs[3],     stats_char$obs[4],     stats_char$obs[5],
    "År",             stats_char$years[1],   stats_char$years[2],   stats_char$years[3],   stats_char$years[4],   stats_char$years[5]
  )
)

print(tabel_lagged_dv)

#
##
###
####
#####################################################################
# Estimerer BNI-interaktions-modeller med lagged afhængig variabel
#####################################################################

# Model 1: WBL * BNI + lagged DV
WBL_model_gni_int_ldv <- plm(
  wdi_wombuslawi ~ propensity_female_ministers_ra_10_lag1 * log_gni_pc_ppp_lag1 +
    v2x_polyarchy_lag1 + v2lgfemleg_lag1 +
    ln_pop_lag1 + female_lfpr_lag1 + wdi_popurbagr_lag1 +
    v2x_corr_lag1 + oil_rents_gdp_lag1 +
    wdi_wombuslawi_lag1,
  data   = panel_data,
  model  = "within",
  effect = "twoways"
)

# Model 2: Uddannelseslighed * BNI + lagged DV
Udd_model_gni_int_ldv <- plm(
  gggi_eas ~ propensity_female_ministers_ra_10_lag1 * log_gni_pc_ppp_lag1 +
    v2x_polyarchy_lag1 + v2lgfemleg_lag1 +
    ln_pop_lag1 + female_lfpr_lag1 + wdi_popurbagr_lag1 +
    v2x_corr_lag1 + oil_rents_gdp_lag1 +
    gggi_eas_lag1,
  data   = panel_data,
  model  = "within",
  effect = "twoways"
)

# Model 3: Spædbørnsdødelighed * BNI + lagged DV
SD_model_gni_int_ldv <- plm(
  wb_infantmortality_log ~ propensity_female_ministers_ra_10_lag1 * log_gni_pc_ppp_lag1 +
    v2x_polyarchy_lag1 + v2lgfemleg_lag1 +
    ln_pop_lag1 + female_lfpr_lag1 + wdi_popurbagr_lag1 +
    v2x_corr_lag1 + oil_rents_gdp_lag1 +
    wb_infantmortality_log_lag1,
  data   = panel_data,
  model  = "within",
  effect = "twoways"
)

# Model 4: Mødredødelighed * BNI + lagged DV
MD_model_gni_int_ldv <- plm(
  who_matmort_log ~ propensity_female_ministers_ra_10_lag1 * log_gni_pc_ppp_lag1 +
    v2x_polyarchy_lag1 + v2lgfemleg_lag1 +
    ln_pop_lag1 + female_lfpr_lag1 + wdi_popurbagr_lag1 +
    v2x_corr_lag1 + oil_rents_gdp_lag1 +
    who_matmort_log_lag1,
  data   = panel_data,
  model  = "within",
  effect = "twoways"
)

# Model 5: Barsel * BNI + lagged DV
Barsel_model_gni_int_ldv <- plm(
  maternity_leave_days ~ propensity_female_ministers_ra_10_lag1 * log_gni_pc_ppp_lag1 +
    v2x_polyarchy_lag1 + v2lgfemleg_lag1 +
    ln_pop_lag1 + female_lfpr_lag1 + wdi_popurbagr_lag1 +
    v2x_corr_lag1 + oil_rents_gdp_lag1 +
    maternity_leave_days_lag1,
  data   = panel_data,
  model  = "within",
  effect = "twoways"
)


# Panel-korrigerede standardfejl (PCSE)
models_gni_ldv <- list(
  WBL    = WBL_model_gni_int_ldv,
  Udd    = Udd_model_gni_int_ldv,
  SD     = SD_model_gni_int_ldv,
  MD     = MD_model_gni_int_ldv,
  Barsel = Barsel_model_gni_int_ldv
)

pcse_gni_ldv <- lapply(models_gni_ldv, function(m) {
  coeftest(m, vcov = vcovBK(m, cluster = "time"))
})


# Goodness-of-fit og metadata
extract_stats <- function(m) {
  s   <- summary(m)
  yrs <- unique(as.numeric(as.character(attr(m$model, "index")[,2])))
  list(
    r2     = round(s$r.squared["rsq"], 3),
    adj_r2 = round(s$r.squared["adjrsq"],3),
    df     = s$df[2],
    countries = length(unique(attr(m$model,"index")[,1])),
    obs    = nobs(m),
    years  = paste(min(yrs), "-", max(yrs))
  )
}
stats_gni_ldv <- lapply(models_gni_ldv, extract_stats)

stats_char_gni_ldv <- list(
  r2        = sapply(stats_gni_ldv, function(x) as.character(x$r2)),
  adj_r2    = sapply(stats_gni_ldv, function(x) as.character(x$adj_r2)),
  df        = sapply(stats_gni_ldv, function(x) as.character(x$df)),
  countries = sapply(stats_gni_ldv, function(x) as.character(x$countries)),
  obs       = sapply(stats_gni_ldv, function(x) as.character(x$obs)),
  years     = sapply(stats_gni_ldv, function(x) x$years)
)


# Laver LaTeX-tabel
tabel_2_lagd <- modelsummary(
  pcse_gni_ldv,
  stars    = TRUE,
  title    = "Model med BNI-interaktion og lagged afhængig variabel – 10 års gns.; 1 års lag",
  coef_map = c(
    "propensity_female_ministers_ra_10_lag1"                             = "Andel kvindelige ministre",
    "log_gni_pc_ppp_lag1"                                                = "Log BNI per indbygger",
    "propensity_female_ministers_ra_10_lag1:log_gni_pc_ppp_lag1"         = "Interaktion: ministre × BNI",
    "v2x_polyarchy_lag1"                                                 = "Demokrati-indeks",
    "v2lgfemleg_lag1"                                                    = "Andel kvinder i parlamentet",
    "ln_pop_lag1"                                                        = "Log befolkning",
    "female_lfpr_lag1"                                                   = "Andel kvinder på arbejdsmarkedet",
    "wdi_popurbagr_lag1"                                                 = "Urbanisering",
    "v2x_corr_lag1"                                                      = "Korruption",
    "oil_rents_gdp_lag1"                                                 = "Olie andel af BNP",
    "wdi_wombuslawi_lag1"                                                = "WBL (t-1)",
    "gggi_eas_lag1"                                                      = "Uddannelseslighed (t-1)",
    "wb_infantmortality_log_lag1"                                        = "Spædbørnsdødelighed (t-1)",
    "who_matmort_log_lag1"                                               = "Mødredødelighed (t-1)",
    "maternity_leave_days_lag1"                                          = "Barsel (t-1)"
  ),
  output   = "latex",
  fmt      = 3,
  notes    = "Panel-korrigerede standardfejl i parentes.",
  gof_omit = ".+",
  add_rows = tribble(
    ~term,            ~WBL,         ~Udd,         ~SD,           ~MD,           ~Barsel,
    "R^2",            stats_char_gni_ldv$r2[1],      stats_char_gni_ldv$r2[2],
    stats_char_gni_ldv$r2[3],      stats_char_gni_ldv$r2[4],      stats_char_gni_ldv$r2[5],
    "Justeret R^2",   stats_char_gni_ldv$adj_r2[1],  stats_char_gni_ldv$adj_r2[2],
    stats_char_gni_ldv$adj_r2[3],  stats_char_gni_ldv$adj_r2[4],  stats_char_gni_ldv$adj_r2[5],
    "Frihedsgrader",  stats_char_gni_ldv$df[1],      stats_char_gni_ldv$df[2],
    stats_char_gni_ldv$df[3],      stats_char_gni_ldv$df[4],      stats_char_gni_ldv$df[5],
    "Antal lande",    stats_char_gni_ldv$countries[1],stats_char_gni_ldv$countries[2],
    stats_char_gni_ldv$countries[3],stats_char_gni_ldv$countries[4],stats_char_gni_ldv$countries[5],
    "Antal obs",      stats_char_gni_ldv$obs[1],     stats_char_gni_ldv$obs[2],
    stats_char_gni_ldv$obs[3],     stats_char_gni_ldv$obs[4],     stats_char_gni_ldv$obs[5],
    "År",             stats_char_gni_ldv$years[1],   stats_char_gni_ldv$years[2],
    stats_char_gni_ldv$years[3],   stats_char_gni_ldv$years[4],   stats_char_gni_ldv$years[5]
  )
)

# Udskriver resultattabellen.
print(tabel_2_lagd)


#
##
###
####
############################################################
# Estimerer demokrati-interaktions-modeller med lagged DV
############################################################

# Model 1: WBL * demokrati + lagged DV
WBL_model_poly_int_ldv <- plm(
  wdi_wombuslawi ~ propensity_female_ministers_ra_10_lag1 * v2x_polyarchy_lag1 +
    log_gni_pc_ppp_lag1 + v2lgfemleg_lag1 +
    ln_pop_lag1 + female_lfpr_lag1 + wdi_popurbagr_lag1 +
    v2x_corr_lag1 + oil_rents_gdp_lag1 +
    wdi_wombuslawi_lag1,
  data   = panel_data,
  model  = "within",
  effect = "twoways"
)

# Model 2: Uddannelseslighed * demokrati + lagged DV
Udd_model_poly_int_ldv <- plm(
  gggi_eas ~ propensity_female_ministers_ra_10_lag1 * v2x_polyarchy_lag1 +
    log_gni_pc_ppp_lag1 + v2lgfemleg_lag1 +
    ln_pop_lag1 + female_lfpr_lag1 + wdi_popurbagr_lag1 +
    v2x_corr_lag1 + oil_rents_gdp_lag1 +
    gggi_eas_lag1,
  data   = panel_data,
  model  = "within",
  effect = "twoways"
)

# Model 3: Spædbørnsdødelighed * demokrati + lagged DV
SD_model_poly_int_ldv <- plm(
  wb_infantmortality_log ~ propensity_female_ministers_ra_10_lag1 * v2x_polyarchy_lag1 +
    log_gni_pc_ppp_lag1 + v2lgfemleg_lag1 +
    ln_pop_lag1 + female_lfpr_lag1 + wdi_popurbagr_lag1 +
    v2x_corr_lag1 + oil_rents_gdp_lag1 +
    wb_infantmortality_log_lag1,
  data   = panel_data,
  model  = "within",
  effect = "twoways"
)

# Model 4: Mødredødelighed * demokrati + lagged DV
MD_model_poly_int_ldv <- plm(
  who_matmort_log ~ propensity_female_ministers_ra_10_lag1 * v2x_polyarchy_lag1 +
    log_gni_pc_ppp_lag1 + v2lgfemleg_lag1 +
    ln_pop_lag1 + female_lfpr_lag1 + wdi_popurbagr_lag1 +
    v2x_corr_lag1 + oil_rents_gdp_lag1 +
    who_matmort_log_lag1,
  data   = panel_data,
  model  = "within",
  effect = "twoways"
)

# Model 5: Barsel * demokrati + lagged DV
Barsel_model_poly_int_ldv <- plm(
  maternity_leave_days ~ propensity_female_ministers_ra_10_lag1 * v2x_polyarchy_lag1 +
    log_gni_pc_ppp_lag1 + v2lgfemleg_lag1 +
    ln_pop_lag1 + female_lfpr_lag1 + wdi_popurbagr_lag1 +
    v2x_corr_lag1 + oil_rents_gdp_lag1 +
    maternity_leave_days_lag1,
  data   = panel_data,
  model  = "within",
  effect = "twoways"
)


# Panel-korrigerede standardfejl (PCSE)
models_poly_ldv <- list(
  WBL    = WBL_model_poly_int_ldv,
  Udd    = Udd_model_poly_int_ldv,
  SD     = SD_model_poly_int_ldv,
  MD     = MD_model_poly_int_ldv,
  Barsel = Barsel_model_poly_int_ldv
)

pcse_poly_ldv <- lapply(models_poly_ldv, function(m) {
  coeftest(m, vcov = vcovBK(m, cluster = "time"))
})


# Goodness-of-fit og metadata
extract_stats <- function(m) {
  s   <- summary(m)
  yrs <- unique(as.numeric(as.character(attr(m$model, "index")[,2])))
  list(
    r2        = round(s$r.squared["rsq"], 3),
    adj_r2    = round(s$r.squared["adjrsq"], 3),
    df        = s$df[2],
    countries = length(unique(attr(m$model,"index")[,1])),
    obs       = nobs(m),
    years     = paste(min(yrs), "-", max(yrs))
  )
}
stats_poly_ldv <- lapply(models_poly_ldv, extract_stats)

stats_char_poly_ldv <- list(
  r2        = sapply(stats_poly_ldv, function(x) as.character(x$r2)),
  adj_r2    = sapply(stats_poly_ldv, function(x) as.character(x$adj_r2)),
  df        = sapply(stats_poly_ldv, function(x) as.character(x$df)),
  countries = sapply(stats_poly_ldv, function(x) as.character(x$countries)),
  obs       = sapply(stats_poly_ldv, function(x) as.character(x$obs)),
  years     = sapply(stats_poly_ldv, function(x) x$years)
)


# Laver LaTeX-tabel
tabel_3_lagd <- modelsummary(
  pcse_poly_ldv,
  stars    = TRUE,
  title    = "Model med demokrati-interaktion og lagged afhængig variabel – 10 års gns.; 1 års lag",
  coef_map = c(
    "propensity_female_ministers_ra_10_lag1"                           = "Andel kvindelige ministre",
    "v2x_polyarchy_lag1"                                               = "Demokrati-indeks",
    "propensity_female_ministers_ra_10_lag1:v2x_polyarchy_lag1"        = "Interaktion: ministre × demokrati",
    "log_gni_pc_ppp_lag1"                                              = "Log BNI per indbygger",
    "v2lgfemleg_lag1"                                                  = "Andel kvinder i parlamentet",
    "ln_pop_lag1"                                                      = "Log befolkning",
    "female_lfpr_lag1"                                                 = "Andel kvinder på arbejdsmarkedet",
    "wdi_popurbagr_lag1"                                               = "Urbanisering",
    "v2x_corr_lag1"                                                    = "Korruption",
    "oil_rents_gdp_lag1"                                               = "Olie andel af BNP",
    "wdi_wombuslawi_lag1"                                              = "WBL (t-1)",
    "gggi_eas_lag1"                                                    = "Uddannelseslighed (t-1)",
    "wb_infantmortality_log_lag1"                                      = "Spædbørnsdødelighed (t-1)",
    "who_matmort_log_lag1"                                             = "Mødredødelighed (t-1)",
    "maternity_leave_days_lag1"                                        = "Barsel (t-1)"
  ),
  output   = "latex",
  fmt      = 3,
  notes    = "Panel-korrigerede standardfejl i parentes.",
  gof_omit = ".+",
  add_rows = tribble(
    ~term,             ~WBL,         ~Udd,         ~SD,           ~MD,           ~Barsel,
    "R^2",             stats_char_poly_ldv$r2[1],      stats_char_poly_ldv$r2[2],
    stats_char_poly_ldv$r2[3],      stats_char_poly_ldv$r2[4],      stats_char_poly_ldv$r2[5],
    "Justeret R^2",    stats_char_poly_ldv$adj_r2[1],  stats_char_poly_ldv$adj_r2[2],
    stats_char_poly_ldv$adj_r2[3],  stats_char_poly_ldv$adj_r2[4],  stats_char_poly_ldv$adj_r2[5],
    "Frihedsgrader",   stats_char_poly_ldv$df[1],      stats_char_poly_ldv$df[2],
    stats_char_poly_ldv$df[3],      stats_char_poly_ldv$df[4],      stats_char_poly_ldv$df[5],
    "Antal lande",     stats_char_poly_ldv$countries[1],stats_char_poly_ldv$countries[2],
    stats_char_poly_ldv$countries[3],stats_char_poly_ldv$countries[4],stats_char_poly_ldv$countries[5],
    "Antal obs",       stats_char_poly_ldv$obs[1],     stats_char_poly_ldv$obs[2],
    stats_char_poly_ldv$obs[3],     stats_char_poly_ldv$obs[4],     stats_char_poly_ldv$obs[5],
    "År",              stats_char_poly_ldv$years[1],   stats_char_poly_ldv$years[2],
    stats_char_poly_ldv$years[3],   stats_char_poly_ldv$years[4],   stats_char_poly_ldv$years[5]
  )
)

# Udskriver resultattabellen.
print(tabel_3_lagd)


#
##
###
####
#####
######
#######
##################################################################################################################
# Residualplot, effektplots samt udtrækning af AR1 koefficienter for hovedmodeller med lagged dependent variable.:
##################################################################################################################

##################################
# Først for model uden interaktion
##################################

# Residualplots:

# Opret residualplots for hver model
p1 <- create_residual_plots(WBL_ldv,    "Model 1: WBL Indeks")
p2 <- create_residual_plots(Udd_ldv,    "Model 2: Uddannelseslighed")
p3 <- create_residual_plots(SD_ldv,     "Model 3: Spædbørnsdødelighed")
p4 <- create_residual_plots(MD_ldv,     "Model 4: Mødredødelighed")
p5 <- create_residual_plots(Barsel_ldv, "Model 5: Barsel")

# Kombinerer alle plots i et grid
all_plots <- grid.arrange(p1, p2, p3, p4, p5, ncol = 2)
print(all_plots)

#######################################################################
# Beregner AR1 koefficienten og beregner Breusch-Godfrey test for at 
# undersøge hvor meget autokorrelation der er efter inkludering af LDV.
#######################################################################

#Ar1 med LDV
get_ar1(WBL_ldv)
get_ar1(Udd_ldv)
get_ar1(SD_ldv)
get_ar1(MD_ldv)
get_ar1(Barsel_ldv)

print(run_autocorrelation_test(WBL_ldv))
print(run_autocorrelation_test(Udd_ldv))
print(run_autocorrelation_test(SD_ldv))
print(run_autocorrelation_test(MD_ldv))
print(run_autocorrelation_test(Barsel_ldv))

# Resultaterne af disse er indsat manuelt i latex

##################################################
# Effektplot: Første fire modeller og Barsel
##################################################

# Beregner panel-korrigerede standardfejl (PCSE) for modeller med LDV
model_wbl_pcse_ldv    <- coeftest(WBL_ldv,    vcov = vcovBK(WBL_ldv,    cluster = "time"))
model_udd_pcse_ldv    <- coeftest(Udd_ldv,    vcov = vcovBK(Udd_ldv,    cluster = "time"))
model_sd_pcse_ldv     <- coeftest(SD_ldv,     vcov = vcovBK(SD_ldv,     cluster = "time"))
model_md_pcse_ldv     <- coeftest(MD_ldv,     vcov = vcovBK(MD_ldv,     cluster = "time"))
model_barsel_pcse_ldv <- coeftest(Barsel_ldv, vcov = vcovBK(Barsel_ldv, cluster = "time"))

# Funktion til at udtrække estimeret koefficient og 95% konfidensintervaller
extract_coef_data <- function(model_object, outcome_variable, ldv_included) {
  broom::tidy(model_object) %>%
    filter(term == "propensity_female_ministers_ra_10_lag1") %>%
    mutate(
      outcome_variable = outcome_variable,
      ldv_included     = ldv_included,
      conf.low  = estimate - 1.96 * std.error,
      conf.high = estimate + 1.96 * std.error
    ) %>%
    select(outcome_variable, ldv_included, estimate, conf.low, conf.high)
}

# Farvepalette og variabel-navne
ldv_colors <- c("Med LDV" = "#591876")

first_vars <- c("WBL", "Uddannelseslighed", "Spædbørnsdødelighed", "Mødredødelighed")
second_var <- "Barsel"

# Samler kun data for modeller med LDV
koef_data <- bind_rows(
  extract_coef_data(model_wbl_pcse_ldv,    "WBL",                "Med LDV"),
  extract_coef_data(model_udd_pcse_ldv,    "Uddannelseslighed",         "Med LDV"),
  extract_coef_data(model_sd_pcse_ldv,     "Spædbørnsdødelighed","Med LDV"),
  extract_coef_data(model_md_pcse_ldv,     "Mødredødelighed",    "Med LDV"),
  extract_coef_data(model_barsel_pcse_ldv, "Barsel",             "Med LDV")
)

# Opdeler i to grupper: første fire outcomes og Barsel
koef_data_first <- koef_data %>%
  filter(outcome_variable %in% first_vars) %>%
  mutate(outcome_variable = factor(outcome_variable, levels = rev(first_vars)))

koef_data_second <- koef_data %>%
  filter(outcome_variable == second_var) %>%
  mutate(outcome_variable = factor(outcome_variable, levels = second_var))

# Effektplot 1: De første fire outcome-variable
effect_plot1 <- ggplot(koef_data_first, aes(x = estimate, y = outcome_variable, color = ldv_included)) +
  geom_vline(xintercept = 0, linetype = "dashed") +
  geom_errorbarh(aes(xmin = conf.low, xmax = conf.high),
                 height = 0.2) +
  geom_point(size = 3) +
  scale_color_manual(values = ldv_colors, name = "") +
  labs(x = "Koefficient", y = NULL) +
  theme_minimal() +
  theme(
    axis.text.y      = element_text(face = "bold"),
    legend.position  = "none",
    panel.grid.minor = element_blank()
  )

# Effektplot 2: Kun Barsel
effect_plot2 <- ggplot(koef_data_second, aes(x = estimate, y = outcome_variable, color = ldv_included)) +
  geom_vline(xintercept = 0, linetype = "dashed") +
  geom_errorbarh(aes(xmin = conf.low, xmax = conf.high),
                 height = 0.2) +
  geom_point(size = 3) +
  scale_color_manual(values = ldv_colors, name = "") +
  labs(x = "Koefficient", y = NULL) +
  theme_minimal() +
  theme(
    axis.text.y      = element_text(face = "bold"),
    legend.position  = "none",
    panel.grid.minor = element_blank()
  )

# Udskriv graferne
print(effect_plot1)
print(effect_plot2)

###############################################
# Nu til appendiks - sammenligning med/uden LDV
###############################################

# Beregner panel-korrigerede standardfejl (PCSE) uden for tabel settingen.

# Uden LDV
model_wbl_pcse_no_lag    <- coeftest(WBL_model_no_int,    vcov = vcovBK(WBL_model_no_int,    cluster = "time"))
model_udd_pcse_no_lag    <- coeftest(Udd_model_no_int,    vcov = vcovBK(Udd_model_no_int,    cluster = "time"))
model_sd_pcse_no_lag     <- coeftest(SD_model_no_int,     vcov = vcovBK(SD_model_no_int,     cluster = "time"))
model_md_pcse_no_lag     <- coeftest(MD_model_no_int,     vcov = vcovBK(MD_model_no_int,     cluster = "time"))
model_barsel_pcse_no_lag <- coeftest(Barsel_model_no_int, vcov = vcovBK(Barsel_model_no_int, cluster = "time"))

# Farvepalette og variabel-navne
ldv_colors <- c(
  "Uden LDV" = "#e76e6b",
  "Med LDV"  = "#591876"
)

# Sætter data sammen for både uden og med LDV
koef_data <- bind_rows(
  extract_coef_data(model_wbl_pcse_no_lag,    "WBL",                "Uden LDV"),
  extract_coef_data(model_udd_pcse_no_lag,    "Uddannelseslighed",  "Uden LDV"),
  extract_coef_data(model_sd_pcse_no_lag,     "Spædbørnsdødelighed","Uden LDV"),
  extract_coef_data(model_md_pcse_no_lag,     "Mødredødelighed",    "Uden LDV"),
  extract_coef_data(model_barsel_pcse_no_lag, "Barsel",        "Uden LDV"),
  
  extract_coef_data(model_wbl_pcse_ldv,    "WBL",                "Med LDV"),
  extract_coef_data(model_udd_pcse_ldv,    "Uddannelseslighed",  "Med LDV"),
  extract_coef_data(model_sd_pcse_ldv,     "Spædbørnsdødelighed","Med LDV"),
  extract_coef_data(model_md_pcse_ldv,     "Mødredødelighed",    "Med LDV"),
  extract_coef_data(model_barsel_pcse_ldv, "Barsel",        "Med LDV")
)

koef_data_first <- koef_data %>%
  filter(outcome_variable %in% first_vars) %>%
  mutate(outcome_variable = factor(outcome_variable, levels = rev(first_vars)))

koef_data_second <- koef_data %>%
  filter(outcome_variable == second_var) %>%
  mutate(outcome_variable = factor(outcome_variable, levels = second_var))


# Effektplots:

# Plot 1: De første fire outcome-variable
effect_plot1 <- ggplot(koef_data_first, aes(x = estimate, y = outcome_variable, color = ldv_included)) +
  geom_vline(xintercept = 0, linetype = "dashed") +
  geom_errorbarh(aes(xmin = conf.low, xmax = conf.high),
                 height = 0.2, position = position_dodge(0.6)) +
  geom_point(size = 3, position = position_dodge(0.6)) +
  scale_color_manual(values = ldv_colors, name = "") +
  labs(x = "Koefficient", y = NULL) +
  theme_minimal() +
  theme(
    axis.text.y      = element_text(face = "bold"),
    legend.position  = "bottom",
    panel.grid.minor = element_blank()
  )

# Plot 2: Kun Barsel
effect_plot2 <- ggplot(koef_data_second, aes(x = estimate, y = outcome_variable, color = ldv_included)) +
  geom_vline(xintercept = 0, linetype = "dashed") +
  geom_errorbarh(aes(xmin = conf.low, xmax = conf.high),
                 height = 0.2, position = position_dodge(0.6)) +
  geom_point(size = 3, position = position_dodge(0.6)) +
  scale_color_manual(values = ldv_colors, name = "") +
  labs(x = "Koefficient", y = NULL) +
  theme_minimal() +
  theme(
    axis.text.y      = element_text(face = "bold"),
    legend.position  = "bottom",
    panel.grid.minor = element_blank()
  )

# Udskriv graferne
print(effect_plot1)
print(effect_plot2)


############################################################################
# Laver nu residual-, og marginal effekt plots for BNI interaktionen med LDV
############################################################################

# Residualplots for BNI-interaktionsmodellerne med LDV

# Opret residualplots for hver model
p1 <- create_residual_plots(WBL_model_gni_int_ldv,    "Model 1: WBL Indeks")
p2 <- create_residual_plots(Udd_model_gni_int_ldv,    "Model 2: Uddannelseslighed")
p3 <- create_residual_plots(SD_model_gni_int_ldv,     "Model 3: Spædbørnsdødelighed")
p4 <- create_residual_plots(MD_model_gni_int_ldv,     "Model 4: Mødredødelighed")
p5 <- create_residual_plots(Barsel_model_gni_int_ldv, "Model 5: Barsel")

# Kombinerer alle plots i et grid
all_plots <- grid.arrange(p1, p2, p3, p4, p5, ncol = 2)
print(all_plots)

############################################
# AR1 og autokorrelationstest for modellerne
############################################
#AR1 Med LDV
get_ar1(WBL_model_gni_int_ldv)
get_ar1(Udd_model_gni_int_ldv)
get_ar1(SD_model_gni_int_ldv)
get_ar1(MD_model_gni_int_ldv)
get_ar1(Barsel_model_gni_int_ldv)


print(run_autocorrelation_test(WBL_model_gni_int_ldv))
print(run_autocorrelation_test(Udd_model_gni_int_ldv))
print(run_autocorrelation_test(SD_model_gni_int_ldv))
print(run_autocorrelation_test(MD_model_gni_int_ldv))
print(run_autocorrelation_test(Barsel_model_gni_int_ldv))

# Resultaterne af disse er indsat manuelt i latex

#######################################################
# Marginal effekt plots for BNI-interaktionen (med LDV)
#######################################################

# Model 1: WBL
marginal_effects_df_wbl <- slopes(
  WBL_model_gni_int_ldv,
  variables = "propensity_female_ministers_ra_10_lag1",
  newdata = datagrid(log_gni_pc_ppp_lag1 = seq(
    min(panel_data$log_gni_pc_ppp_lag1, na.rm = TRUE),
    max(panel_data$log_gni_pc_ppp_lag1, na.rm = TRUE),
    length.out = 100)
  ),
  vcov = vcovBK(WBL_model_gni_int_ldv, cluster = "time")
)

plot_wbl <- ggplot(marginal_effects_df_wbl, aes(x = log_gni_pc_ppp_lag1, y = estimate)) +
  geom_line(size = 1) +
  geom_ribbon(aes(ymin = conf.low, ymax = conf.high), alpha = 0.2) +
  geom_hline(yintercept = 0, linetype = "dashed") +
  labs(
    x     = "Log BNI per capita (PPP)",
    y     = "Marginal effekt",
    title = "Model 1: WBL-indeks"
  ) +
  theme_minimal()

# Model 2: Uddannelseslighed
marginal_effects_df_gggi <- slopes(
  Udd_model_gni_int_ldv,
  variables = "propensity_female_ministers_ra_10_lag1",
  newdata = datagrid(log_gni_pc_ppp_lag1 = seq(
    min(panel_data$log_gni_pc_ppp_lag1, na.rm = TRUE),
    max(panel_data$log_gni_pc_ppp_lag1, na.rm = TRUE),
    length.out = 100)
  ),
  vcov = vcovBK(Udd_model_gni_int_ldv, cluster = "time")
)

plot_gggi <- ggplot(marginal_effects_df_gggi, aes(x = log_gni_pc_ppp_lag1, y = estimate)) +
  geom_line(size = 1) +
  geom_ribbon(aes(ymin = conf.low, ymax = conf.high), alpha = 0.2) +
  geom_hline(yintercept = 0, linetype = "dashed") +
  labs(
    x     = "Log BNI per capita (PPP)",
    y     = "Marginal effekt",
    title = "Model 2: Uddannelseslighed"
  ) +
  theme_minimal()

# Model 3: Spædbørnsdødelighed
marginal_effects_df_im <- slopes(
  SD_model_gni_int_ldv,
  variables = "propensity_female_ministers_ra_10_lag1",
  newdata = datagrid(log_gni_pc_ppp_lag1 = seq(
    min(panel_data$log_gni_pc_ppp_lag1, na.rm = TRUE),
    max(panel_data$log_gni_pc_ppp_lag1, na.rm = TRUE),
    length.out = 100)
  ),
  vcov = vcovBK(SD_model_gni_int_ldv, cluster = "time")
)

plot_im <- ggplot(marginal_effects_df_im, aes(x = log_gni_pc_ppp_lag1, y = estimate)) +
  geom_line(size = 1) +
  geom_ribbon(aes(ymin = conf.low, ymax = conf.high), alpha = 0.2) +
  geom_hline(yintercept = 0, linetype = "dashed") +
  labs(
    x     = "Log BNI per capita (PPP)",
    y     = "Marginal effekt",
    title = "Model 3: Spædbørnsdødelighed"
  ) +
  theme_minimal()

# Model 4: Mødredødelighed
marginal_effects_df_mm <- slopes(
  MD_model_gni_int_ldv,
  variables = "propensity_female_ministers_ra_10_lag1",
  newdata = datagrid(log_gni_pc_ppp_lag1 = seq(
    min(panel_data$log_gni_pc_ppp_lag1, na.rm = TRUE),
    max(panel_data$log_gni_pc_ppp_lag1, na.rm = TRUE),
    length.out = 100)
  ),
  vcov = vcovBK(MD_model_gni_int_ldv, cluster = "time")
)

plot_mm <- ggplot(marginal_effects_df_mm, aes(x = log_gni_pc_ppp_lag1, y = estimate)) +
  geom_line(size = 1) +
  geom_ribbon(aes(ymin = conf.low, ymax = conf.high), alpha = 0.2) +
  geom_hline(yintercept = 0, linetype = "dashed") +
  labs(
    x     = "Log BNI per capita (PPP)",
    y     = "Marginal effekt",
    title = "Model 4: Mødredødelighed"
  ) +
  theme_minimal()

# Model 5: Barsel
marginal_effects_df_matleave <- slopes(
  Barsel_model_gni_int_ldv,
  variables = "propensity_female_ministers_ra_10_lag1",
  newdata = datagrid(log_gni_pc_ppp_lag1 = seq(
    min(panel_data$log_gni_pc_ppp_lag1, na.rm = TRUE),
    max(panel_data$log_gni_pc_ppp_lag1, na.rm = TRUE),
    length.out = 100)
  ),
  vcov = vcovBK(Barsel_model_gni_int_ldv, cluster = "time")
)

plot_matleave <- ggplot(marginal_effects_df_matleave, aes(x = log_gni_pc_ppp_lag1, y = estimate)) +
  geom_line(size = 1) +
  geom_ribbon(aes(ymin = conf.low, ymax = conf.high), alpha = 0.2) +
  geom_hline(yintercept = 0, linetype = "dashed") +
  labs(
    x     = "Log BNI per capita (PPP)",
    y     = "Marginal effekt",
    title = "Model 5: Barsel"
  ) +
  theme_minimal()

# Kombinerer alle marginal effekt plots
all_plots <- grid.arrange(plot_wbl, plot_gggi, plot_im, plot_mm, plot_matleave, ncol = 2)
print(all_plots)

#####################################################################################
# Laver nu residual- og marginal effekt plots for LDV model med  polyarki interaktion samt udtrækning af AR1 koefficienter:
#####################################################################################

# Residualplots for demokrati-interaktionsmodellerne med LDV:

# Opret residualplots for hver model
p1 <- create_residual_plots(WBL_model_poly_int_ldv,    "Model 1: WBL Indeks")
p2 <- create_residual_plots(Udd_model_poly_int_ldv,    "Model 2: Uddannelseslighed")
p3 <- create_residual_plots(SD_model_poly_int_ldv,     "Model 3: Spædbørnsdødelighed")
p4 <- create_residual_plots(MD_model_poly_int_ldv,     "Model 4: Mødredødelighed")
p5 <- create_residual_plots(Barsel_model_poly_int_ldv, "Model 5: Barsel")

# Kombinerer alle plots i et grid
all_plots <- grid.arrange(p1, p2, p3, p4, p5, ncol = 2)
print(all_plots)

############################################
# AR1 og autokorrelationstest for modellerne
############################################
#med LDV
get_ar1(WBL_model_poly_int_ldv)
get_ar1(Udd_model_poly_int_ldv)
get_ar1(SD_model_poly_int_ldv)
get_ar1(MD_model_poly_int_ldv)
get_ar1(Barsel_model_poly_int_ldv)


print(run_autocorrelation_test(WBL_model_poly_int_ldv))
print(run_autocorrelation_test(Udd_model_poly_int_ldv))
print(run_autocorrelation_test(SD_model_poly_int_ldv))
print(run_autocorrelation_test(MD_model_poly_int_ldv))
print(run_autocorrelation_test(Barsel_model_poly_int_ldv))

# Resultaterne af disse er indsat manuelt i latex

######################################################################
# Marginal effekt plots med v2x_polyarchy (demokrati-interaktion, LDV)
######################################################################

# Model 1: WBL
marginal_effects_df_wbl <- slopes(
  WBL_model_poly_int_ldv,
  variables = "propensity_female_ministers_ra_10_lag1",
  newdata = datagrid(v2x_polyarchy_lag1 = seq(
    min(panel_data$v2x_polyarchy_lag1, na.rm = TRUE),
    max(panel_data$v2x_polyarchy_lag1, na.rm = TRUE),
    length.out = 100)
  ),
  vcov = vcovBK(WBL_model_poly_int_ldv, cluster = "time")
)
plot_wbl <- ggplot(marginal_effects_df_wbl, aes(x = v2x_polyarchy_lag1, y = estimate)) +
  geom_line(size = 1) +
  geom_ribbon(aes(ymin = conf.low, ymax = conf.high), alpha = 0.2) +
  geom_hline(yintercept = 0, linetype = "dashed") +
  labs(
    x     = "Polyarki indeks",
    y     = "Marginal effekt",
    title = "Model 1: WBL-indeks"
  ) +
  theme_minimal()

# Model 2: Uddannelseslighed
marginal_effects_df_gggi <- slopes(
  Udd_model_poly_int_ldv,
  variables = "propensity_female_ministers_ra_10_lag1",
  newdata = datagrid(v2x_polyarchy_lag1 = seq(
    min(panel_data$v2x_polyarchy_lag1, na.rm = TRUE),
    max(panel_data$v2x_polyarchy_lag1, na.rm = TRUE),
    length.out = 100)
  ),
  vcov = vcovBK(Udd_model_poly_int_ldv, cluster = "time")
)
plot_gggi <- ggplot(marginal_effects_df_gggi, aes(x = v2x_polyarchy_lag1, y = estimate)) +
  geom_line(size = 1) +
  geom_ribbon(aes(ymin = conf.low, ymax = conf.high), alpha = 0.2) +
  geom_hline(yintercept = 0, linetype = "dashed") +
  labs(
    x     = "Polyarki indeks",
    y     = "Marginal effekt",
    title = "Model 2: Uddannelseslighed"
  ) +
  theme_minimal()

# Model 3: Spædbørnsdødelighed
marginal_effects_df_im <- slopes(
  SD_model_poly_int_ldv,
  variables = "propensity_female_ministers_ra_10_lag1",
  newdata = datagrid(v2x_polyarchy_lag1 = seq(
    min(panel_data$v2x_polyarchy_lag1, na.rm = TRUE),
    max(panel_data$v2x_polyarchy_lag1, na.rm = TRUE),
    length.out = 100)
  ),
  vcov = vcovBK(SD_model_poly_int_ldv, cluster = "time")
)
plot_im <- ggplot(marginal_effects_df_im, aes(x = v2x_polyarchy_lag1, y = estimate)) +
  geom_line(size = 1) +
  geom_ribbon(aes(ymin = conf.low, ymax = conf.high), alpha = 0.2) +
  geom_hline(yintercept = 0, linetype = "dashed") +
  labs(
    x     = "Polyarki indeks",
    y     = "Marginal effekt",
    title = "Model 3: Spædbørnsdødelighed"
  ) +
  theme_minimal()

# Model 4: Mødredødelighed
marginal_effects_df_mm <- slopes(
  MD_model_poly_int_ldv,
  variables = "propensity_female_ministers_ra_10_lag1",
  newdata = datagrid(v2x_polyarchy_lag1 = seq(
    min(panel_data$v2x_polyarchy_lag1, na.rm = TRUE),
    max(panel_data$v2x_polyarchy_lag1, na.rm = TRUE),
    length.out = 100)
  ),
  vcov = vcovBK(MD_model_poly_int_ldv, cluster = "time")
)
plot_mm <- ggplot(marginal_effects_df_mm, aes(x = v2x_polyarchy_lag1, y = estimate)) +
  geom_line(size = 1) +
  geom_ribbon(aes(ymin = conf.low, ymax = conf.high), alpha = 0.2) +
  geom_hline(yintercept = 0, linetype = "dashed") +
  labs(
    x     = "Polyarki indeks",
    y     = "Marginal effekt",
    title = "Model 4: Mødredødelighed"
  ) +
  theme_minimal()

# Model 5: Barsel
marginal_effects_df_matleave <- slopes(
  Barsel_model_poly_int_ldv,
  variables = "propensity_female_ministers_ra_10_lag1",
  newdata = datagrid(v2x_polyarchy_lag1 = seq(
    min(panel_data$v2x_polyarchy_lag1, na.rm = TRUE),
    max(panel_data$v2x_polyarchy_lag1, na.rm = TRUE),
    length.out = 100)
  ),
  vcov = vcovBK(Barsel_model_poly_int_ldv, cluster = "time")
)
plot_matleave <- ggplot(marginal_effects_df_matleave, aes(x = v2x_polyarchy_lag1, y = estimate)) +
  geom_line(size = 1) +
  geom_ribbon(aes(ymin = conf.low, ymax = conf.high), alpha = 0.2) +
  geom_hline(yintercept = 0, linetype = "dashed") +
  labs(
    x     = "Polyarki indeks",
    y     = "Marginal effekt",
    title = "Model 5: Barsel"
  ) +
  theme_minimal()

# Kombiner alle marginal effekt plots
all_plots <- grid.arrange(plot_wbl, plot_gggi, plot_im, plot_mm, plot_matleave, ncol = 2)
print(all_plots)


#
##
###
####
#####
######
###########################
# ROBUSTHEDSTJEK###########
###########################

###############################################################################
# For ikke at gentage koden unødigt, definerer vi en generisk funktion 
# til at køre robusthedsmodellerne med og uden LDV, og med de tre interaktioner
###############################################################################

#####################
# Opstiller funktion
#####################

run_panel_models_generic <- function(data_filtered, group_name,
                                     iv_variable = "propensity_female_ministers_ra_10",
                                     interaction_term = NULL,
                                     include_ldv = TRUE,
                                     lag_suffix = 1,
                                     ra_label = "10 års løbende gennemsnit",
                                     title_prefix = "Model") {
  
  panel_data_filtered <- pdata.frame(data_filtered, index = c("country_isocode", "year"))
  
  # Definerer de afhængige og laggede afhængige variable
  dvs <- c("wdi_wombuslawi", "gggi_eas", 
           "wb_infantmortality_log", "who_matmort_log", "maternity_leave_days")
  ldvs <- paste0(dvs, "_lag1")
  
  # Kontroller
  controls <- c("v2x_polyarchy", "log_gni_pc_ppp", "v2lgfemleg",
                "ln_pop", "female_lfpr", "wdi_popurbagr",
                "v2x_corr", "oil_rents_gdp")
  
  # Lag-suffix som streng
  lag_suffix_str <- paste0("_lag", lag_suffix)
  
  # Tilføj lag til IV hvis ikke allerede inkluderet
  iv_lagged <- if (!grepl(paste0("_lag", lag_suffix, "$"), iv_variable)) {
    paste0(iv_variable, "_lag", lag_suffix)
  } else {
    iv_variable
  }
  
  # Interaktionsterm med korrekt suffix
  interaction_term_lagged <- if (!is.null(interaction_term)) paste0(interaction_term, lag_suffix_str) else NULL
  
  # Definerer højreside: med eller uden interaktion
  iv_part <- if (!is.null(interaction_term)) {
    paste0(iv_lagged, " * ", interaction_term_lagged)
  } else {
    iv_lagged
  }
  
  # Kontroller med lag
  controls_lagged <- paste0(controls, lag_suffix_str)
  
  # Formler
  model_formulas <- setNames(lapply(seq_along(dvs), function(i) {
    rhs <- c(iv_part, setdiff(controls_lagged, interaction_term_lagged))
    if (include_ldv) rhs <- c(rhs, ldvs[i])
    as.formula(paste(dvs[i], "~", paste(rhs, collapse = " + ")))
  }), c("WBL", "Udd", "SD", "MD", "Barsel"))
  
  # Estimering
  models <- lapply(model_formulas, function(fm) {
    plm(fm, data = panel_data_filtered, model = "within", effect = "twoways")
  })
  pcse_models <- lapply(models, function(m) coeftest(m, vcov = vcovBK(m, cluster = "time"))) # Panelkorrigerede standardfejl
  
  # Udtræk statistik
  extract_model_stats <- function(model) {
    summary_stats <- summary(model)
    year_range <- unique(as.numeric(as.character(attr(model$model, "index")[,2])))
    list(
      r2 = round(summary_stats$r.squared["rsq"], 3),
      adj_r2 = round(summary_stats$r.squared["adjrsq"], 3),
      df = summary_stats$df[2],
      countries = length(unique(attr(model$model, "index")[,1])),
      obs = nobs(model),
      years = paste(min(year_range), "-", max(year_range))
    )
  }
  model_stats <- lapply(models, extract_model_stats)
  model_stats_char <- lapply(model_stats, function(x) sapply(x, as.character))
  
  # Labels til IV og interaktion
  iv_labels <- c(
    "propensity_female_ministers" = "Andel kvindelige ministre (årlig andel)",
    "propensity_female_ministers_ra_10" = "Andel kvindelige ministre (10-årigt gennemsnit)",
    "propensity_female_ministers_ra_20" = "Andel kvindelige ministre (20-årigt gennemsnit)",
    "propensity_female_ministers_ra_30" = "Andel kvindelige ministre (30-årigt gennemsnit)",
    "female_ministers_stock_90" = "Kvindelige ministre (kum. 90%)",
    "female_ministers_stock_95" = "Kvindelige ministre (kum. 95%)",
    "female_ministers_stock_99" = "Kvindelige ministre (kum. 99%)"
  )
  iv_base <- sub("_lag[0-9]+$", "", iv_variable)
  iv_label <- iv_labels[[iv_base]]
  if (is.null(iv_label)) iv_label <- "Andel kvindelige ministre"
  
  # Opstiller coef_map
  map_list <- list(setNames(iv_label, iv_lagged))
  if (!is.null(interaction_term)) {
    inter_var_name <- interaction_term_lagged
    inter_term_name <- paste0(iv_lagged, ":", inter_var_name)
    inter_label <- switch(interaction_term,
                          "v2x_polyarchy" = "Demokrati indeks",
                          "log_gni_pc_ppp" = "Log BNI per indbygger",
                          inter_var_name)
    map_list[[2]] <- setNames(inter_label, inter_var_name)
    map_list[[3]] <- setNames("Interaktion", inter_term_name)
  }
  
  controls_no_inter <- setdiff(controls, interaction_term)
  control_labels <- c("Demokrati indeks", "Log BNI per indbygger", "Andel kvinder i parlamentet",
                      "Log befolkning", "Andel kvinder på arbejdsmarkedet", "Urbanisering",
                      "Korruption", "Olie andel af BNP")
  controls_lagged_filtered <- paste0(controls_no_inter, lag_suffix_str)
  map_list[[length(map_list) + 1]] <- setNames(control_labels[controls %in% controls_no_inter], controls_lagged_filtered)
  if (include_ldv) {
    map_list[[length(map_list) + 1]] <- setNames(
      c("WBL (t-1)", "Uddannelseslighed (t-1)",
        "Spædbørnsdødelighed (t-1)", "Mødredødelighed (t-1)", "Barsel (t-1)"),
      ldvs
    )
  }
  base_map <- do.call(c, map_list)
  
  # Genererer LaTeX output
  latex_output <- modelsummary(
    pcse_models,
    stars = TRUE,
    title = paste0(title_prefix, " - ", ra_label,
                   ", uafhængige variabler lag ", lag_suffix,
                   if (include_ldv) ", LDV (t-1)" else ""),
    coef_map = base_map,
    output = "latex",
    fmt = 3,
    notes = list("Panel-korrigerede standardfejl i parentes."),
    gof_omit = '.+',
    add_rows = tribble(
      ~term, ~model1, ~model2, ~model3, ~model4, ~model5,
      "R^2", model_stats_char[[1]]['r2'], model_stats_char[[2]]['r2'],
      model_stats_char[[3]]['r2'], model_stats_char[[4]]['r2'], model_stats_char[[5]]['r2'],
      "Justeret R^2", model_stats_char[[1]]['adj_r2'], model_stats_char[[2]]['adj_r2'],
      model_stats_char[[3]]['adj_r2'], model_stats_char[[4]]['adj_r2'], model_stats_char[[5]]['adj_r2'],
      "Frihedsgrader", model_stats_char[[1]]['df'], model_stats_char[[2]]['df'],
      model_stats_char[[3]]['df'], model_stats_char[[4]]['df'], model_stats_char[[5]]['df'],
      "Antal lande", model_stats_char[[1]]['countries'], model_stats_char[[2]]['countries'],
      model_stats_char[[3]]['countries'], model_stats_char[[4]]['countries'], model_stats_char[[5]]['countries'],
      "Antal obs", model_stats_char[[1]]['obs'], model_stats_char[[2]]['obs'],
      model_stats_char[[3]]['obs'], model_stats_char[[4]]['obs'], model_stats_char[[5]]['obs'],
      "År", model_stats_char[[1]]['years'], model_stats_char[[2]]['years'],
      model_stats_char[[3]]['years'], model_stats_char[[4]]['years'], model_stats_char[[5]]['years']
    )
  )
  
  # Gemmer til .tex-fil i mappen "robust_output" (i arbejdsmappen)
  dir.create("robust_output", showWarnings = FALSE)
  file_safe_title <- gsub("[^a-zA-Z0-9]", "_", paste0(title_prefix, "_", ra_label, "_lag", lag_suffix,
                                                      if (!include_ldv) "_uden_LDV" else ""))
  file_path <- file.path("robust_output", paste0(file_safe_title, ".tex"))
  cat(latex_output, file = file_path)
  
  return(latex_output)
}

# Definerer de to interaktioner, og den uden interaktion.
interaction_types <- list(
  list(term = NULL,                 prefix = "Uden interaktion"),
  list(term = "v2x_polyarchy",      prefix = "Demokrati"),
  list(term = "log_gni_pc_ppp",     prefix = "BNI")
)

# Definerer de forskellige robusthedsmodeller. Medtager også hovedmodellerne, for at tjekke at den opstillede funktion kører modellerne korrekt.
iv_specs <- list(
  list(iv = "propensity_female_ministers", label = "Simpel andel", lags = 1, include_ldv = TRUE), # Simpel årlig andel, med 1 års lag inkl. LDV
  list(iv = "propensity_female_ministers", label = "Simpel andel", lags = 1, include_ldv = FALSE), # Simpel årlig andel, med 1 års lag ekskl. LDV
  list(iv = "propensity_female_ministers_ra_10", label = "10 års løbende gennemsnit", lags = 1, include_ldv = FALSE), # Hovedmodellerne uden LDV, og forskellige lags. Kører hovedmodellerne med LDV, for at tjekke at resultaterne bliver de samme.
  list(iv = "propensity_female_ministers_ra_10", label = "10 års løbende gennemsnit", lags = c(1, 2, 3, 5), include_ldv = TRUE), # Hovedmodellerne med LDV, og forskellige lags. ^RESULTATERNE ER DE SAMME^.
  list(iv = "propensity_female_ministers_ra_20", label = "20 års løbende gennnemsnit", lags = 1, include_ldv = TRUE), # 20 års løbende gennemsnit
  list(iv = "propensity_female_ministers_ra_30", label = "30 års løbende gennemsnit", lags = 1, include_ldv = TRUE), # 30 års løbende gennemsnit
  list(iv = "female_ministers_stock_90", label = "Kumulativ 90", lags = 1, include_ldv = TRUE), # 10% deprecieringsrate
  list(iv = "female_ministers_stock_95", label = "Kumulativ 95", lags = 1, include_ldv = TRUE), # 5% deprecieringsrate
  list(iv = "female_ministers_stock_99", label = "Kumulativ 99", lags = 1, include_ldv = TRUE) # 1% deprecieringsrate
)



# Kører dem med følgende:

for (spec in iv_specs) {
  for (lag in spec$lags) {
    for (inter in interaction_types) {
      message <- paste0(
        "Kører: ", spec$iv,
        " – lag ", lag,
        " – ", inter$prefix,
        if (!spec$include_ldv) " (uden LDV)" else ""
      )
      cat("\n", message, "\n")
      
      run_panel_models_generic( # vv Specificerer de forskellige "options".
        data_filtered   = panel_data,
        group_name      = "All",
        iv_variable     = spec$iv,
        interaction_term= inter$term,
        include_ldv     = spec$include_ldv,
        lag_suffix      = lag,
        ra_label        = spec$label,
        title_prefix    = inter$prefix
      )
    }
  }
}

##############################################################################
# Laver nu robusthedsmodeller med logit, uden log og med log transformationer.
##############################################################################

run_logit_models_with_interaction <- function(data_filtered, group_name, interaction_type = "none") {
  panel_data_filtered <- pdata.frame(data_filtered, index = c("country_isocode", "year"))
  
  # Valg af interaktion
  interaction_term <- switch(interaction_type,
                             "none" = NULL,
                             "gni" = "log_gni_pc_ppp_lag1",
                             "polyarchy" = "v2x_polyarchy_lag1")
  
  iv <- "propensity_female_ministers_ra_10_lag1"
  iv_label <- "Andel kvindelige ministre (løbende gns.)"
  iv_interaction <- if (!is.null(interaction_term)) paste0(iv, " * ", interaction_term) else iv
  
  # Outcome + LDV
  outcomes <- c("wdi_wombuslawi_logit",
                "gggi_eas_logit",
                "wb_infantmortality",
                "who_matmort",
                "maternity_leave_days_01_log")
  ldvs <- paste0(outcomes, "_lag1")
  
  # Kontroller
  controls <- c("v2x_polyarchy_lag1", "log_gni_pc_ppp_lag1", "v2lgfemleg_lag1",
                "ln_pop_lag1", "female_lfpr_lag1", "wdi_popurbagr_lag1", 
                "v2x_corr_lag1", "oil_rents_gdp_lag1")
  
  rhs_vars <- setdiff(controls, interaction_term)
  
  # Modelformler
  model_formulas <- setNames(lapply(seq_along(outcomes), function(i) {
    rhs <- c(iv_interaction, rhs_vars, ldvs[i])
    as.formula(paste(outcomes[i], "~", paste(rhs, collapse = " + ")))
  }), c("WBL", "Udd", "SD", "MD", "Barsel"))
  
  # Estimerer modeller og beregner PCSE
  models <- lapply(model_formulas, function(fm) {
    plm(fm, data = panel_data_filtered, model = "within", effect = "twoways")
  })
  pcse_models <- lapply(models, function(model) coeftest(model, vcov = vcovBK(model, cluster = "time")))
  
  # Statistik
  extract_model_stats <- function(model) {
    summary_stats <- summary(model)
    year_range <- unique(as.numeric(as.character(attr(model$model, "index")[, 2])))
    list(
      r2 = round(summary_stats$r.squared["rsq"], 3),
      adj_r2 = round(summary_stats$r.squared["adjrsq"], 3),
      df = summary_stats$df[2],
      countries = length(unique(attr(model$model, "index")[, 1])),
      obs = nobs(model),
      years = paste(min(year_range), "-", max(year_range))
    )
  }
  model_stats <- lapply(models, extract_model_stats)
  model_stats_char <- lapply(model_stats, function(x) sapply(x, as.character))
  
  # Labelnavne
  coef_map <- c(
    propensity_female_ministers_ra_10_lag1 = iv_label,
    v2x_polyarchy_lag1 = "Demokrati indeks",
    log_gni_pc_ppp_lag1 = "Log BNI per indbygger",
    v2lgfemleg_lag1 = "Andel kvinder i parlamentet",
    ln_pop_lag1 = "Log befolkning",
    female_lfpr_lag1 = "Andel kvinder på arbejdsmarkedet",
    wdi_popurbagr_lag1 = "Urbanisering",
    v2x_corr_lag1 = "Korruption",
    oil_rents_gdp_lag1 = "Olie andel af BNP",
    wdi_wombuslawi_logit_lag1 = "WBL (t-1)",
    gggi_eas_logit_lag1 = "Uddannelseslighed (t-1)",
    wb_infantmortality_lag1 = "Spædbørnsdødelighed (t-1)",
    who_matmort_lag1 = "Mødredødelighed (t-1)",
    maternity_leave_days_01_log_lag1 = "Barsel (t-1)"
  )
  
  # Tilføj interaktion til labels
  if (!is.null(interaction_term)) {
    coef_map[interaction_term] <- switch(interaction_term,
                                         "log_gni_pc_ppp_lag1" = "Log BNI per indbygger",
                                         "v2x_polyarchy_lag1" = "Demokrati indeks")
    coef_map[paste0(iv, ":", interaction_term)] <- paste("Interaktion: Kvindelige ministre ×",
                                                         coef_map[[interaction_term]])
  }
  
  # Titel
  title_text <- switch(interaction_type,
                       "none" = "Model med LDV uden interaktion - logit og log transformationer",
                       "gni" = "Model med BNI-interaktion med LDV - logit og log transformationer",
                       "polyarchy" = "Model med demokrati-interaktion med LDV - logit og log transformationer")
  
  # Generér output
  return(
    modelsummary(pcse_models,
                 stars = TRUE,
                 title = title_text,
                 coef_map = coef_map,
                 output = "latex",
                 fmt = 3,
                 notes = list("Panel-korrigerede standardfejl i parentes."),
                 gof_omit = '.+',
                 add_rows = tribble(
                   ~term, ~model1, ~model2, ~model3, ~model4, ~model5,
                   "R^2",       model_stats_char[[1]]["r2"], model_stats_char[[2]]["r2"], model_stats_char[[3]]["r2"], model_stats_char[[4]]["r2"], model_stats_char[[5]]["r2"],
                   "Justeret R^2", model_stats_char[[1]]["adj_r2"], model_stats_char[[2]]["adj_r2"], model_stats_char[[3]]["adj_r2"], model_stats_char[[4]]["adj_r2"], model_stats_char[[5]]["adj_r2"],
                   "Frihedsgrader", model_stats_char[[1]]["df"],   model_stats_char[[2]]["df"],   model_stats_char[[3]]["df"],   model_stats_char[[4]]["df"],   model_stats_char[[5]]["df"],
                   "Antal lande",   model_stats_char[[1]]["countries"], model_stats_char[[2]]["countries"], model_stats_char[[3]]["countries"], model_stats_char[[4]]["countries"], model_stats_char[[5]]["countries"],
                   "Antal obs",     model_stats_char[[1]]["obs"], model_stats_char[[2]]["obs"], model_stats_char[[3]]["obs"], model_stats_char[[4]]["obs"], model_stats_char[[5]]["obs"],
                   "År",            model_stats_char[[1]]["years"], model_stats_char[[2]]["years"], model_stats_char[[3]]["years"], model_stats_char[[4]]["years"], model_stats_char[[5]]["years"]
                 )
    )
  )
}

# Uden interaktion
latex_tabel_1 <- run_logit_models_with_interaction(panel_data, "All", interaction_type = "none")
print(latex_tabel_1)

# Med BNI-interaktion
latex_tabel_2 <- run_logit_models_with_interaction(panel_data, "All", interaction_type = "gni")
print(latex_tabel_2)

# Med demokrati-interaktion
latex_tabel_3 <- run_logit_models_with_interaction(panel_data, "All", interaction_type = "polyarchy")
print(latex_tabel_3)


######################################################################################
# Laver residualplot for robusthedsmodellerne med/uden transformationer for hypotese 1
######################################################################################

model_wbl_plm_trnsfm <- plm(
  wdi_wombuslawi_logit ~ propensity_female_ministers_ra_10_lag1 + v2x_polyarchy_lag1 +
    log_gni_pc_ppp_lag1 +
    v2x_corr_lag1 + oil_rents_gdp_lag1 +
    v2lgfemleg_lag1 +
    ln_pop_lag1 +
    female_lfpr_lag1 + wdi_popurbagr_lag1 + wdi_wombuslawi_logit_lag1,
  data = panel_data, model = "within", effect = "twoways"
)

# Model 2: Uddannelseslighed
model_gggi_eas_plm_trnsfm <- plm(
  gggi_eas_logit ~ propensity_female_ministers_ra_10_lag1 + v2x_polyarchy_lag1 +
    log_gni_pc_ppp_lag1 +
    v2x_corr_lag1 + oil_rents_gdp_lag1 +
    v2lgfemleg_lag1 +
    ln_pop_lag1 +
    female_lfpr_lag1 + wdi_popurbagr_lag1 + gggi_eas_logit_lag1,
  data = panel_data, model = "within", effect = "twoways"
)

# Model 3: Spædbørnsdødelighed
model_im_plm_trnsfm <- plm(
  wb_infantmortality ~ propensity_female_ministers_ra_10_lag1 + v2x_polyarchy_lag1 +
    log_gni_pc_ppp_lag1 +
    v2x_corr_lag1 + oil_rents_gdp_lag1 +
    v2lgfemleg_lag1 +
    ln_pop_lag1 +
    female_lfpr_lag1 + wdi_popurbagr_lag1 + wb_infantmortality_lag1,
  data = panel_data, model = "within", effect = "twoways"
)

# Model 4: Mødredødelighed
model_mm_plm_trnsfm <- plm(
  who_matmort ~ propensity_female_ministers_ra_10_lag1 + v2x_polyarchy_lag1 +
    log_gni_pc_ppp_lag1 +
    v2x_corr_lag1 + oil_rents_gdp_lag1 +
    v2lgfemleg_lag1 +
    ln_pop_lag1 +
    female_lfpr_lag1 + wdi_popurbagr_lag1 + who_matmort_lag1,
  data = panel_data, model = "within", effect = "twoways"
)

# Model 5: Barsel
model_matleave_plm_trnsfm <- plm(
  maternity_leave_days_01_log ~ propensity_female_ministers_ra_10_lag1 + v2x_polyarchy_lag1 +
    log_gni_pc_ppp_lag1 +
    v2x_corr_lag1 + oil_rents_gdp_lag1 +
    v2lgfemleg_lag1 +
    ln_pop_lag1 +
    female_lfpr_lag1 + wdi_popurbagr_lag1 + maternity_leave_days_01_log_lag1,
  data = panel_data, model = "within", effect = "twoways"
)

# Residualplots for robusthedsmodeller med logit, log og uden log
p1_int <- create_residual_plots(model_wbl_plm_trnsfm, "M1 (logit): WBL Indeks")
p2_int <- create_residual_plots(model_gggi_eas_plm_trnsfm, "M2 (logit): Uddannelseslighed")
p3_int <- create_residual_plots(model_im_plm_trnsfm, "M3 (u. log): Spædbørnsdødelighed")
p4_int <- create_residual_plots(model_mm_plm_trnsfm, "M4 (u. log): Mødredødelighed")
p5_int <- create_residual_plots(model_matleave_plm_trnsfm, "M5 (log): Barsel")

all_plots_int <- grid.arrange(p1_int, p2_int, p3_int, p4_int, p5_int, ncol = 2)




##########################################################
# Residualplot med/uden transformationer - BNI interaktion
##########################################################

# Estimerer WBL-model (logit-transformation)
model_wbl_plm_gni <- plm(
  wdi_wombuslawi_logit ~ propensity_female_ministers_ra_10_lag1 *
    log_gni_pc_ppp_lag1 +
    v2x_polyarchy_lag1 +
    v2x_corr_lag1 + oil_rents_gdp_lag1 +
    v2lgfemleg_lag1 +
    ln_pop_lag1 +
    female_lfpr_lag1 + wdi_popurbagr_lag1 + wdi_wombuslawi_logit_lag1,
  data = panel_data, model = "within", effect = "twoways"
)

# Estimerer UDD-model (logit-transformation)
model_gggi_eas_plm_gni <- plm(
  gggi_eas_logit ~ propensity_female_ministers_ra_10_lag1 *
    log_gni_pc_ppp_lag1 +
    v2x_polyarchy_lag1 +
    v2x_corr_lag1 + oil_rents_gdp_lag1 +
    v2lgfemleg_lag1 +
    ln_pop_lag1 +
    female_lfpr_lag1 + wdi_popurbagr_lag1 + gggi_eas_logit_lag1,
  data = panel_data, model = "within", effect = "twoways"
)

# Estimerer SD-model (uden log-transformation)
model_im_plm_gni <- plm(
  wb_infantmortality ~ propensity_female_ministers_ra_10_lag1 *
    log_gni_pc_ppp_lag1 +
    v2x_polyarchy_lag1 +
    v2x_corr_lag1 + oil_rents_gdp_lag1 +
    v2lgfemleg_lag1 +
    ln_pop_lag1 +
    female_lfpr_lag1 + wdi_popurbagr_lag1 + wb_infantmortality_lag1,
  data = panel_data, model = "within", effect = "twoways"
)

# Estimerer MD-model (uden log-transformation)
model_mm_plm_gni <- plm(
  who_matmort ~ propensity_female_ministers_ra_10_lag1 *
    log_gni_pc_ppp_lag1 +
    v2x_polyarchy_lag1 +
    v2x_corr_lag1 + oil_rents_gdp_lag1 +
    v2lgfemleg_lag1 +
    ln_pop_lag1 +
    female_lfpr_lag1 + wdi_popurbagr_lag1 + who_matmort_lag1,
  data = panel_data, model = "within", effect = "twoways"
)

# Estimerer Barsel-model (log-transformation)
model_matleave_plm_gni <- plm(
  maternity_leave_days_01_log ~ propensity_female_ministers_ra_10_lag1 *
    log_gni_pc_ppp_lag1 +
    v2x_polyarchy_lag1 +
    v2x_corr_lag1 + oil_rents_gdp_lag1 +
    v2lgfemleg_lag1 +
    ln_pop_lag1 +
    female_lfpr_lag1 + wdi_popurbagr_lag1 + maternity_leave_days_01_log_lag1,
  data = panel_data, model = "within", effect = "twoways"
)

# Laver residualplots for GNI-interaktion
p1_gni <- create_residual_plots(model_wbl_plm_gni,      "M1 (logit): WBL Indeks")
p2_gni <- create_residual_plots(model_gggi_eas_plm_gni, "M2 (logit): Uddannelseslighed")
p3_gni <- create_residual_plots(model_im_plm_gni,       "M3 (u. log): Spædbørnsdødelighed")
p4_gni <- create_residual_plots(model_mm_plm_gni,       "M4 (u. log): Mødredødelighed")
p5_gni <- create_residual_plots(model_matleave_plm_gni, "M5 (log): Barsel")

all_plots_gni <- grid.arrange(p1_gni, p2_gni, p3_gni, p4_gni, p5_gni, ncol = 2)



###############################################################
# Residualplot med/uden transformationer - Polyarki interaktion
###############################################################

# Estimerer WBL-model (logit-transformation)
model_wbl_plm_int <- plm(
  wdi_wombuslawi_logit ~ propensity_female_ministers_ra_10_lag1 *
    v2x_polyarchy_lag1 +
    log_gni_pc_ppp_lag1 +
    v2x_corr_lag1 + oil_rents_gdp_lag1 +
    v2lgfemleg_lag1 +
    ln_pop_lag1 +
    female_lfpr_lag1 + wdi_popurbagr_lag1 + wdi_wombuslawi_logit_lag1,
  data = panel_data, model = "within", effect = "twoways"
)

# Estimerer UDD-model (logit-transformation)
model_gggi_eas_plm_int <- plm(
  gggi_eas_logit ~ propensity_female_ministers_ra_10_lag1 *
    v2x_polyarchy_lag1 +
    log_gni_pc_ppp_lag1 +
    v2x_corr_lag1 + oil_rents_gdp_lag1 +
    v2lgfemleg_lag1 +
    ln_pop_lag1 +
    female_lfpr_lag1 + wdi_popurbagr_lag1 + gggi_eas_logit_lag1,
  data = panel_data, model = "within", effect = "twoways"
)

# Estimerer SD-model (uden log-transformation)
model_im_plm_int <- plm(
  wb_infantmortality ~ propensity_female_ministers_ra_10_lag1 *
    v2x_polyarchy_lag1 +
    log_gni_pc_ppp_lag1 +
    v2x_corr_lag1 + oil_rents_gdp_lag1 +
    v2lgfemleg_lag1 +
    ln_pop_lag1 +
    female_lfpr_lag1 + wdi_popurbagr_lag1 + wb_infantmortality_lag1,
  data = panel_data, model = "within", effect = "twoways"
)

# Estimerer MD-model (uden log-transformation)
model_mm_plm_int <- plm(
  who_matmort ~ propensity_female_ministers_ra_10_lag1 *
    v2x_polyarchy_lag1 +
    log_gni_pc_ppp_lag1 +
    v2x_corr_lag1 + oil_rents_gdp_lag1 +
    v2lgfemleg_lag1 +
    ln_pop_lag1 +
    female_lfpr_lag1 + wdi_popurbagr_lag1 + who_matmort_lag1,
  data = panel_data, model = "within", effect = "twoways"
)

# Estimerer Barsel-model (log-transformation)
model_matleave_plm_int <- plm(
  maternity_leave_days_01_log ~ propensity_female_ministers_ra_10_lag1 *
    v2x_polyarchy_lag1 +
    log_gni_pc_ppp_lag1 +
    v2x_corr_lag1 + oil_rents_gdp_lag1 +
    v2lgfemleg_lag1 +
    ln_pop_lag1 +
    female_lfpr_lag1 + wdi_popurbagr_lag1 + maternity_leave_days_01_log_lag1,
  data = panel_data, model = "within", effect = "twoways"
)

# Laver residualplots for robusthed
p1_int <- create_residual_plots(model_wbl_plm_int,       "M1 (logit): WBL Indeks")
p2_int <- create_residual_plots(model_gggi_eas_plm_int,  "M2 (logit): Uddannelseslighed")
p3_int <- create_residual_plots(model_im_plm_int,        "M3 (u. log): Spædbørnsdødelighed")
p4_int <- create_residual_plots(model_mm_plm_int,        "M4 (u. log): Mødredødelighed")
p5_int <- create_residual_plots(model_matleave_plm_int,  "M5 (log): Barsel")

all_plots_int <- grid.arrange(p1_int, p2_int, p3_int, p4_int, p5_int, ncol = 2)


#
##
###
####
#####
######
#########################################
## Kører nu Prais-Winsten robusthedsmodel
#########################################

##########################################################################################
# Disse køres uden for funktioner og sættes manuelt ind i LaTeX, da pakken er lidt ustabil
##########################################################################################

# Laver seperat paneldatasæt til Prais-Winsten analysen hvor year er som integer.
panel_data_pw <- panel_data  
panel_data_pw$year <- as.integer(panel_data$year)

# Kører modellerne med med panelspecifik AR(1) korrektion.

# Først uden interaktion.
pw_wbl <- panelAR(wdi_wombuslawi ~ propensity_female_ministers_ra_10_lag1 + 
                    v2x_polyarchy_lag1 + log_gni_pc_ppp_lag1 + v2lgfemleg_lag1 + 
                    ln_pop_lag1 + female_lfpr_lag1 + wdi_popurbagr_lag1 + 
                    v2x_corr_lag1 + oil_rents_gdp_lag1,
                  data=panel_data_pw,
                  panelVar='country_isocode',
                  timeVar='year',
                  autoCorr='ar1',  # Generel AR1 korrektion, da vi ikke har super langt t (psar1 også mulig, hvormed der fås panelspecifik AR1 korrektion).
                  panelCorrMethod='pcse',
                  rho.na.rm=TRUE,
                  panel.weight='t-1',
                  bound.rho=TRUE)

pw_udd <- panelAR(gggi_eas ~ propensity_female_ministers_ra_10_lag1 + propensity_female_ministers_ra_10_lag1 + 
                    v2x_polyarchy_lag1 + log_gni_pc_ppp_lag1 + v2lgfemleg_lag1 + 
                    ln_pop_lag1 + female_lfpr_lag1 + wdi_popurbagr_lag1 + 
                    v2x_corr_lag1 + oil_rents_gdp_lag1,
                  data=panel_data_pw,
                  panelVar='country_isocode',
                  timeVar='year',
                  autoCorr='ar1',
                  panelCorrMethod='pcse',
                  rho.na.rm=TRUE,
                  panel.weight='t-1',
                  bound.rho=TRUE)

pw_inf <- panelAR(wb_infantmortality_log ~ propensity_female_ministers_ra_10_lag1 + 
                    v2x_polyarchy_lag1 + log_gni_pc_ppp_lag1 + v2lgfemleg_lag1 + 
                    ln_pop_lag1 + female_lfpr_lag1 + wdi_popurbagr_lag1 + 
                    v2x_corr_lag1 + oil_rents_gdp_lag1,
                  data=panel_data_pw,
                  panelVar='country_isocode',
                  timeVar='year',
                  autoCorr='ar1',
                  panelCorrMethod='pcse',
                  rho.na.rm=TRUE,
                  panel.weight='t-1',
                  bound.rho=TRUE)

pw_matmort <- panelAR(who_matmort_log ~ propensity_female_ministers_ra_10_lag1 + 
                        v2x_polyarchy_lag1 + log_gni_pc_ppp_lag1 + v2lgfemleg_lag1 + 
                        ln_pop_lag1 + female_lfpr_lag1 + wdi_popurbagr_lag1 + 
                        v2x_corr_lag1 + oil_rents_gdp_lag1,
                      data=panel_data_pw,
                      panelVar='country_isocode',
                      timeVar='year',
                      autoCorr='ar1',
                      panelCorrMethod='pcse',
                      rho.na.rm=TRUE,
                      panel.weight='t-1',
                      bound.rho=TRUE)

pw_matleave <- panelAR(maternity_leave_days ~ propensity_female_ministers_ra_10_lag1 + 
                         v2x_polyarchy_lag1 + log_gni_pc_ppp_lag1 + v2lgfemleg_lag1 + 
                         ln_pop_lag1 + female_lfpr_lag1 + wdi_popurbagr_lag1 + 
                         v2x_corr_lag1 + oil_rents_gdp_lag1,
                       data=panel_data_pw,
                       panelVar='country_isocode',
                       timeVar='year',
                       autoCorr='ar1',
                       panelCorrMethod='pcse',
                       rho.na.rm=TRUE,
                       panel.weight='t-1',
                       bound.rho=TRUE)


summary(pw_wbl)
summary(pw_udd)
summary(pw_inf)
summary(pw_matmort)
summary(pw_matleave)

# Resultaterne er indsat manuelt i LaTeX


########################  
#Nu med BNI interaktion.
########################  

pw_wbl_bni <- panelAR(wdi_wombuslawi ~ propensity_female_ministers_ra_10_lag1 * log_gni_pc_ppp_lag1 + 
                        v2x_polyarchy_lag1 + v2lgfemleg_lag1 + 
                        ln_pop_lag1 + female_lfpr_lag1 + wdi_popurbagr_lag1 + 
                        v2x_corr_lag1 + oil_rents_gdp_lag1,
                      data=panel_data_pw,
                      panelVar='country_isocode',
                      timeVar='year',
                      autoCorr='ar1',
                      panelCorrMethod='pcse',
                      rho.na.rm=TRUE,
                      panel.weight='t-1',
                      bound.rho=TRUE)




pw_udd_bni <- panelAR(gggi_eas ~ propensity_female_ministers_ra_10_lag1 * log_gni_pc_ppp_lag1 + 
                        v2x_polyarchy_lag1 + v2lgfemleg_lag1 + 
                        ln_pop_lag1 + female_lfpr_lag1 + wdi_popurbagr_lag1 + 
                        v2x_corr_lag1 + oil_rents_gdp_lag1,
                      data=panel_data_pw,
                      panelVar='country_isocode',
                      timeVar='year',
                      autoCorr='ar1',
                      panelCorrMethod='pcse',
                      rho.na.rm=TRUE,
                      panel.weight='t-1',
                      bound.rho=TRUE)


pw_inf_bni <- panelAR(wb_infantmortality_log ~ propensity_female_ministers_ra_10_lag1 * log_gni_pc_ppp_lag1 + 
                        v2x_polyarchy_lag1 + v2lgfemleg_lag1 + 
                        ln_pop_lag1 + female_lfpr_lag1 + wdi_popurbagr_lag1 + 
                        v2x_corr_lag1 + oil_rents_gdp_lag1,
                      data=panel_data_pw,
                      panelVar='country_isocode',
                      timeVar='year',
                      autoCorr='ar1',
                      panelCorrMethod='pcse',
                      rho.na.rm=TRUE,
                      panel.weight='t-1',
                      bound.rho=TRUE)


pw_matmort_bni <- panelAR(who_matmort_log ~ propensity_female_ministers_ra_10_lag1 * log_gni_pc_ppp_lag1 + 
                            v2x_polyarchy_lag1 + v2lgfemleg_lag1 + 
                            ln_pop_lag1 + female_lfpr_lag1 + wdi_popurbagr_lag1 + 
                            v2x_corr_lag1 + oil_rents_gdp_lag1,
                          data=panel_data_pw,
                          panelVar='country_isocode',
                          timeVar='year',
                          autoCorr='ar1',
                          panelCorrMethod='pcse',
                          rho.na.rm=TRUE,
                          panel.weight='t-1',
                          bound.rho=TRUE)



pw_matleave_bni <- panelAR(maternity_leave_days ~ propensity_female_ministers_ra_10_lag1 * log_gni_pc_ppp_lag1 + 
                             v2x_polyarchy_lag1 + v2lgfemleg_lag1 + 
                             ln_pop_lag1 + female_lfpr_lag1 + wdi_popurbagr_lag1 + 
                             v2x_corr_lag1 + oil_rents_gdp_lag1,
                           data=panel_data_pw,
                           panelVar='country_isocode',
                           timeVar='year',
                           autoCorr='ar1',
                           panelCorrMethod='pcse',
                           rho.na.rm=TRUE,
                           panel.weight='t-1',
                           bound.rho=TRUE)


summary(pw_wbl_bni)  
summary(pw_udd_bni)
summary(pw_inf_bni)
summary(pw_matmort_bni)
summary(pw_matleave_bni)

# Resultaterne er indsat manuelt i LaTeX

#############################
#Nu med polyarki interaktion.
#############################  


pw_wbl_demokrati <- panelAR(wdi_wombuslawi ~ propensity_female_ministers_ra_10_lag1 * v2x_polyarchy_lag1 + 
                              log_gni_pc_ppp_lag1 + v2lgfemleg_lag1 + 
                              ln_pop_lag1 + female_lfpr_lag1 + wdi_popurbagr_lag1 + 
                              v2x_corr_lag1 + oil_rents_gdp_lag1,
                            data=panel_data_pw,
                            panelVar='country_isocode',
                            timeVar='year',
                            autoCorr='ar1',
                            panelCorrMethod='pcse',
                            rho.na.rm=TRUE,
                            panel.weight='t-1',
                            bound.rho=TRUE)

pw_udd_demokrati <- panelAR(gggi_eas ~ propensity_female_ministers_ra_10_lag1 * v2x_polyarchy_lag1 + 
                              log_gni_pc_ppp_lag1 + v2lgfemleg_lag1 + 
                              ln_pop_lag1 + female_lfpr_lag1 + wdi_popurbagr_lag1 + 
                              v2x_corr_lag1 + oil_rents_gdp_lag1,
                            data=panel_data_pw,
                            panelVar='country_isocode',
                            timeVar='year',
                            autoCorr='ar1',
                            panelCorrMethod='pcse',
                            rho.na.rm=TRUE,
                            panel.weight='t-1',
                            bound.rho=TRUE)



pw_inf_demokrati <- panelAR(wb_infantmortality_log ~ propensity_female_ministers_ra_10_lag1 * v2x_polyarchy_lag1 + 
                              log_gni_pc_ppp_lag1 + v2lgfemleg_lag1 + 
                              ln_pop_lag1 + female_lfpr_lag1 + wdi_popurbagr_lag1 + 
                              v2x_corr_lag1 + oil_rents_gdp_lag1,
                            data=panel_data_pw,
                            panelVar='country_isocode',
                            timeVar='year',
                            autoCorr='ar1',
                            panelCorrMethod='pcse',
                            rho.na.rm=TRUE,
                            panel.weight='t-1',
                            bound.rho=TRUE)



pw_matmort_demokrati <- panelAR(who_matmort_log ~ propensity_female_ministers_ra_10_lag1 * v2x_polyarchy_lag1 + 
                                  log_gni_pc_ppp_lag1 + v2lgfemleg_lag1 + 
                                  ln_pop_lag1 + female_lfpr_lag1 + wdi_popurbagr_lag1 + 
                                  v2x_corr_lag1 + oil_rents_gdp_lag1,
                                data=panel_data_pw,
                                panelVar='country_isocode',
                                timeVar='year',
                                autoCorr='ar1',
                                panelCorrMethod='pcse',
                                rho.na.rm=TRUE,
                                panel.weight='t-1',
                                bound.rho=TRUE)



pw_matleave_demokrati <- panelAR(maternity_leave_days ~ propensity_female_ministers_ra_10_lag1 * v2x_polyarchy_lag1 + 
                                   log_gni_pc_ppp_lag1 + v2lgfemleg_lag1 + 
                                   ln_pop_lag1 + female_lfpr_lag1 + wdi_popurbagr_lag1 + 
                                   v2x_corr_lag1 + oil_rents_gdp_lag1,
                                 data=panel_data_pw,
                                 panelVar='country_isocode',
                                 timeVar='year',
                                 autoCorr='ar1',
                                 panelCorrMethod='pcse',
                                 rho.na.rm=TRUE,
                                 panel.weight='t-1',
                                 bound.rho=TRUE)


summary(pw_wbl_demokrati)
summary(pw_udd_demokrati)
summary(pw_inf_demokrati)
summary(pw_matmort_demokrati)
summary(pw_matleave_demokrati)

# Resultaterne er indsat manuelt i LaTeX


#
##
###
####
#####
######
#############################################
## Laver robusthedstjek med Beta-regression
#############################################

## Kører Beta-regressionsmodellerne.

model_wdi_wombuslawi_beta <- glmmTMB(wdi_wombuslawi_br ~ 
                                       propensity_female_ministers_ra_10_lag1 +
                                       v2x_polyarchy_lag1 + log_gni_pc_ppp_lag1 + 
                                       v2x_corr_lag1 + oil_rents_gdp_lag1 + 
                                       v2lgfemleg_lag1 + ln_pop_lag1 + 
                                       female_lfpr_lag1 + wdi_popurbagr_lag1 +
                                       factor(country_isocode) + factor(year),
                                     data = panel_data,
                                     family = beta_family(link = "logit"))
summary(model_wdi_wombuslawi_beta)

model_gggi_eas_beta <- glmmTMB(gggi_eas_br ~ 
                                 propensity_female_ministers_ra_10_lag1 +
                                 v2x_polyarchy_lag1 + log_gni_pc_ppp_lag1 + 
                                 v2x_corr_lag1 + oil_rents_gdp_lag1 + 
                                 v2lgfemleg_lag1 + ln_pop_lag1 + 
                                 female_lfpr_lag1 + wdi_popurbagr_lag1 +
                                 factor(country_isocode) + factor(year),
                               data = panel_data,
                               family = beta_family(link = "logit"))
summary(model_gggi_eas_beta)

# Resultaterne er indsat manuelt i LaTeX


#######################
#Nu med BNI interaktion
#######################



model_wdi_wombuslawi_beta <- glmmTMB(wdi_wombuslawi_br ~ 
                                       propensity_female_ministers_ra_10_lag1 * log_gni_pc_ppp_lag1 + 
                                       v2x_polyarchy_lag1 + 
                                       v2x_corr_lag1 + oil_rents_gdp_lag1 + 
                                       v2lgfemleg_lag1 + ln_pop_lag1 + 
                                       female_lfpr_lag1 + wdi_popurbagr_lag1 +
                                       factor(country_isocode) + factor(year),
                                     data = panel_data,
                                     family = beta_family(link = "logit"))
summary(model_wdi_wombuslawi_beta)

print(coef(summary(model_wdi_wombuslawi_beta))$cond, digits = 3)


model_gggi_eas_beta <- glmmTMB(gggi_eas_br ~ 
                                 propensity_female_ministers_ra_10_lag1 * log_gni_pc_ppp_lag1 + 
                                 v2x_polyarchy_lag1 + 
                                 v2x_corr_lag1 + oil_rents_gdp_lag1 + 
                                 v2lgfemleg_lag1 + ln_pop_lag1 + 
                                 female_lfpr_lag1 + wdi_popurbagr_lag1 +
                                 factor(country_isocode) + factor(year),
                               data = panel_data,
                               family = beta_family(link = "logit"))
summary(model_gggi_eas_beta)

print(coef(summary(model_gggi_eas_beta))$cond, digits = 3)


# Resultaterne er indsat manuelt i LaTeX

############################
#Nu med polyarki interaktion
############################


model_wdi_wombuslawi_beta <- glmmTMB(wdi_wombuslawi_br ~ 
                                       propensity_female_ministers_ra_10_lag1 *
                                       v2x_polyarchy_lag1 + log_gni_pc_ppp_lag1 + 
                                       v2x_corr_lag1 + oil_rents_gdp_lag1 + 
                                       v2lgfemleg_lag1 + ln_pop_lag1 + 
                                       female_lfpr_lag1 + wdi_popurbagr_lag1 +
                                       factor(country_isocode) + factor(year),
                                     data = panel_data,
                                     family = beta_family(link = "logit"))
summary(model_wdi_wombuslawi_beta)

print(coef(summary(model_wdi_wombuslawi_beta))$cond, digits = 3)

model_gggi_eas_beta <- glmmTMB(gggi_eas_br ~ 
                                 propensity_female_ministers_ra_10_lag1 *
                                 v2x_polyarchy_lag1 + log_gni_pc_ppp_lag1 + 
                                 v2x_corr_lag1 + oil_rents_gdp_lag1 + 
                                 v2lgfemleg_lag1 + ln_pop_lag1 + 
                                 female_lfpr_lag1 + wdi_popurbagr_lag1 +
                                 factor(country_isocode) + factor(year),
                               data = panel_data,
                               family = beta_family(link = "logit"))
summary(model_gggi_eas_beta)

print(coef(summary(model_gggi_eas_beta))$cond, digits = 3)

# Resultaterne er indsat manuelt i LaTeX


