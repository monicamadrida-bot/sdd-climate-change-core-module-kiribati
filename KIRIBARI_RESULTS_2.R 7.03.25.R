#########################################
###  Analysis Kiribati Islands Survey ###
###  02-02-2025                   #######
#########################################
rm(list = ls())

library("haven")
library("labelled")
library("readr")
library("dplyr")
library("descr")

#Folder with 0data
setwd("C:/Users/LENOVO/Documents/2024/Documents/2024/SPC/KIRIBATI/Nueva carpeta/NEW DATABASE")

####################
######tables####

#h25_Natural_disaster<-read_dta("h25_Natural_disaster.dta");nrow(h25_Natural_disaster)
#nrow(h25_Natural_disaster[duplicated(h25_Natural_disaster$interview__key),])
#h25_Natural_disaster_roster<-read_dta("h25_Natural_disaster_roster.dta");nrow(h25_Natural_disaster_roster)
#nrow(h25_Natural_disaster_roster[duplicated(paste0(h25_Natural_disaster_roster$interview__key, h25_Natural_disaster_roster$n_disaster_roster__id)),])
KIR_HIES_2023_SWeights_CC<-read_dta("KIR_HIES_2023_SWeights_CC.dta");nrow(KIR_HIES_2023_SWeights_CC)
nrow(KIR_HIES_2023_SWeights_CC[duplicated(KIR_HIES_2023_SWeights_CC$interview__key),])
KIR_2023HIES_person<-read_dta("KIR_2023HIES_person.dta");nrow(KIR_2023HIES_person)
nrow(KIR_2023HIES_person[duplicated(paste0(KIR_2023HIES_person$interview__key,KIR_2023HIES_person$hm_basic__id)),])

######New tables####

h25_Natural_disaster2<-read_dta("Wh25_Natural_disaster.dta");nrow(h25_Natural_disaster2)
nrow(h25_Natural_disaster2[duplicated(h25_Natural_disaster2$interview__key),])
h25_Natural_disaster_roste2<-read_dta("Wh25_Natural_disaster_roster.dta");nrow(h25_Natural_disaster_roste2)
nrow(h25_Natural_disaster_roste2[duplicated(paste0(h25_Natural_disaster_roste2$interview__key, h25_Natural_disaster_roste2$n_disaster_roster__id)),])

#lugar nuevo 
setwd("C:/Users/LENOVO/Documents/2024/Documents/2024/SPC/KIRIBATI/Nueva carpeta/CORRELATED ANALISYS")

######Complete tables####
profile<-read_dta("p1_Profile.dta");nrow(profile);colnames(profile)
profile_p<-profile[,c("interview__key","hm_basic__id","sex","age","age_grp5","usual_residence","reason_nothome","current_res_oth")]
Health<-read_dta("p3_Health.dta");nrow(Health);colnames(Health)
Health_p<-Health[,c("interview__key","hm_basic__id","sex","age_grp5",
                    "p304__1","p304__2","p304__3","p304__4","p304__5","p304__6","p304__7","p304__8","p304__9","p304__10","p304__11","p304__12","p304__13","p304an")]
Labour_Force<-read_dta("p8_LabourForce.dta");nrow(Labour_Force);colnames(Labour_Force)
Labour_Force_p<-Labour_Force[,c("interview__key","hm_basic__id","sex","age","age_grp5","usual_residence","reason_nothome","p801","p802","p803")]
Labour_Force_p_2<-Labour_Force[,c("interview__key","hm_basic__id","sex","age","age_grp5","p872__1","p872__2","p872__3","p872__4","p872__5","p872__6","p872__7")]

h11_dwelling<-read_dta("h11_dwelling.dta");nrow(h11_dwelling); colnames(h11_dwelling)
h11_dwelling_p<-h11_dwelling[c("interview__key","island","h11_resp","h1101","h1101n","h1102","h1102n","h1103","h1103n","h1104","h1104n")]

####################
######Functions####
stochastic_rounding <- function(var) {
  # Separate the integer and decimal parts
  integer_part <- floor(var)
  decimal <- var - integer_part
  # Stochastic rounding
  set.seed(123)  # For reproducibility
  rounded_values <- integer_part + (runif(length(var)) < decimal)
  # Calculate sums before adjustment
  initial_sum <- sum(var)
  sum_after_rounding <- sum(rounded_values)
  # Adjust values if the sum differs
  difference <- round(initial_sum - sum_after_rounding)
  if (difference != 0) {
    if (difference > 0) {
      # Find the indices of the largest decimal parts
      indices_to_adjust <- order(decimal, decreasing = TRUE)[1:difference]
    } else {
      # Find the indices of the smallest decimal parts
      indices_to_adjust <- order(decimal, decreasing = FALSE)[1:abs(difference)]
    }
    # Adjust the rounded values
    rounded_values[indices_to_adjust] <- rounded_values[indices_to_adjust] + sign(difference)
  }
  return(rounded_values)
}

######################
######Preprocessing####
h25_Natural_disaster_c<-merge(h25_Natural_disaster2,KIR_HIES_2023_SWeights_CC, by = "interview__key", all.x = TRUE);nrow(h25_Natural_disaster2)
h25_Natural_disaster_c<-h25_Natural_disaster_c[!is.na(h25_Natural_disaster_c$fweight),];nrow(h25_Natural_disaster_c)
h25_Natural_disaster_c$tot_disaster<-rep(0,nrow(h25_Natural_disaster_c))
for(i in 1:nrow(h25_Natural_disaster_c)){
  h25_Natural_disaster_c$tot_disaster[i]<-sum(h25_Natural_disaster_c[,c(4:12)], na.rm = TRUE)}

h25_Natural_disaster_roster_c<-merge(h25_Natural_disaster_roste2, KIR_HIES_2023_SWeights_CC, by = "interview__key", all.x = TRUE);nrow(h25_Natural_disaster_roste2)
res_h25_Natural_disaster_roster_c<-data.frame(h25_Natural_disaster_roster_c%>%group_by(interview__key)%>%summarise(total = n(), fweight = max(fweight, na.rm = TRUE)))

dwellings_ND<-h25_Natural_disaster_c[,c("interview__key","tot_disaster")]
KIR_2023HIES_person_c<-merge(KIR_2023HIES_person, dwellings_ND, by =  "interview__key", all.x = TRUE);nrow(KIR_2023HIES_person_c)
KIR_2023HIES_person_c<-KIR_2023HIES_person_c[!is.na(KIR_2023HIES_person_c$tot_disaster),];nrow(KIR_2023HIES_person_c)

h25_Natural_disaster_c_2<-h25_Natural_disaster_c[,c("interview__key","tot_disaster")]
profile1<-merge(profile,h25_Natural_disaster_c_2, by = "interview__key", all.x = TRUE);nrow(profile)
KIR_2023HIES_person_fex<-KIR_2023HIES_person[,c("interview__key", "hm_basic__id","fweight")]
profile1_2<-merge(profile1, KIR_2023HIES_person_fex, by = c("interview__key","hm_basic__id"), all.x = TRUE)
h25_Natural_disaster_roster_c_home<-data.frame(h25_Natural_disaster_roster_c%>%group_by(interview__key)%>%summarise(tot_roaster = n()))
profile1_3<-merge(profile1_2,h25_Natural_disaster_roster_c_home, by = "interview__key", all.x = TRUE);nrow(profile1_3)

Health_p<-merge(Health_p, h25_Natural_disaster_c_2, by = "interview__key", all.x = TRUE);nrow(Health_p)
Health_p<-merge(Health_p, KIR_2023HIES_person_fex, by = c("interview__key","hm_basic__id"), all.x = TRUE);nrow(Health_p)
Health_p<-merge(Health_p, h25_Natural_disaster_roster_c_home, by = "interview__key", all.x = TRUE);nrow(Health_p)

Labour_Force_p<-merge(Labour_Force_p,h25_Natural_disaster_c_2,by = "interview__key", all.x = TRUE);nrow(Labour_Force_p)
Labour_Force_p<-merge(Labour_Force_p,KIR_2023HIES_person_fex,by = c("interview__key","hm_basic__id"), all.x = TRUE);nrow(Labour_Force_p)
Labour_Force_p<-merge(Labour_Force_p,h25_Natural_disaster_roster_c_home,by = "interview__key", all.x = TRUE);nrow(Labour_Force_p)

Labour_Force_p_2<-merge(Labour_Force_p_2,h25_Natural_disaster_c_2,by = "interview__key", all.x = TRUE);nrow(Labour_Force_p_2)
Labour_Force_p_2<-merge(Labour_Force_p_2,KIR_2023HIES_person_fex,by = c("interview__key","hm_basic__id"), all.x = TRUE);nrow(Labour_Force_p_2)
Labour_Force_p_2<-merge(Labour_Force_p_2,h25_Natural_disaster_roster_c_home,by = "interview__key", all.x = TRUE);nrow(Labour_Force_p_2)

h11_dwelling_p<-merge(h11_dwelling_p, h25_Natural_disaster_c_2, by = "interview__key", all.x = TRUE);nrow(h11_dwelling_p)
h11_dwelling_p<-merge(h11_dwelling_p, KIR_HIES_2023_SWeights_CC, by = "interview__key", all.x = TRUE);nrow(h11_dwelling_p)
h11_dwelling_p<-merge(h11_dwelling_p, h25_Natural_disaster_roster_c_home, by = "interview__key", all.x = TRUE);nrow(h11_dwelling_p)
h11_dwelling_p_1<-h11_dwelling_p[!is.na(h11_dwelling_p$fweight),]
nrow(h11_dwelling_p_1)
sum(h11_dwelling_p_1$fweight)

#########################
######General results####
n_HH_s<-nrow(h25_Natural_disaster_c);n_HH_s
household_roster<-h25_Natural_disaster_roster_c[!duplicated(h25_Natural_disaster_roster_c$interview__key),c("interview__key","fweight")]
n_HH_roster_s <- nrow(h25_Natural_disaster_roster_c);n_HH_roster_s
n_HH_roster_unique <- nrow(household_roster);n_HH_roster_unique
n_HH <- round(sum(h25_Natural_disaster_c$fweight, na.rm = TRUE),0);n_HH
n_HH_roster <- round(sum(household_roster$fweight, na.rm = TRUE),0);n_HH_roster

n_per_s<-nrow(KIR_2023HIES_person_c);n_per_s
n_per<- round(sum(KIR_2023HIES_person_c$fweight, na.rm = TRUE),0);n_per
KIR_2023HIES_person_c_unicas_roster<-merge(KIR_2023HIES_person_c, household_roster, by = "interview__key", all.x = TRUE)
KIR_2023HIES_person_c_unicas_roster<-KIR_2023HIES_person_c_unicas_roster[!is.na(KIR_2023HIES_person_c_unicas_roster$fweight.y),];
n_per_roster_s<-nrow(KIR_2023HIES_person_c_unicas_roster);n_per_roster_s
n_per_roster<-round(sum(KIR_2023HIES_person_c_unicas_roster$fweight.x, na.rm = TRUE),0);n_per_roster

n_per_profile = nrow(profile1_3);n_per_profile;sum(profile1_3$fweight)
profile1_3_disaster<-profile1_3[!is.na(profile1_3$tot_disaster),];nrow(profile1_3_disaster);sum(profile1_3_disaster$fweight)
profile1_3_roster<-profile1_3[!is.na(profile1_3$tot_roaster),];nrow(profile1_3_roster);sum(profile1_3_roster$fweight)

n_per_health<-nrow(Health_p);n_per_health;sum(Health_p$fweight)
heath1_3_disaster<-Health_p[!is.na(Health_p$tot_disaster),];nrow(heath1_3_disaster);sum(heath1_3_disaster$fweight)
health1_3_roster<-Health_p[!is.na(Health_p$tot_roaster),];nrow(health1_3_roster);sum(health1_3_roster$fweight)

Events<-data.frame(Id_event = c(1,2,3,4,5,6,7,8,9), 
                   Events = c("Sea_water_rise","Drought","Strong_wind", "Erossions", "Extreme_temperature", "Tsunami", "Heavy_rain", "kind_tide", "Other"))
Residen_type<-data.frame(usual_residence = c(1,2,3,4), Cat_residence = c("Yes, always a resident", 
                                                                   "Yes, usually resident in this household but temporarily absent(for 6 months or less)",
                                                                   "Yes, usual resident in household but away for an extended period of time",
                                                                   "Yes, long term (6 months +)"))
Reason_type<-data.frame(reason_nothome = c(1,2,3,4,5,6), reason_cat = c("Personal reason","Professional","Education","Health and medical", "Seasonal workers", "Other"))

Mainly <- data.frame(p801 = c(1,2,3,4,5,6,7,8,9,10), Mainly_AC = c("Some_else_for_Pay","Working_Own_farming","Any_Other_kind_BA","Household_duties","Studying","Doing_unpaid_apprentice","Unpaid_Voluntary","Looking_for_Work","Retired_Pensioner","With_long_term_Illness"))

Products<-data.frame(p802 = c(1,2,3,4,5,6,7,8,9,10,11,12,13,14,15,13,17,18,19,20),Product =
                       c("OCEANIC_FISH","REEF_FISH","LAGOON_FISH","MILK_FISH","NON_FIN_FISH_SEAFOOD_ITEMS","OTHER_FISH_PRODUCTS",
                         "PIGS","OTHER_LIVESTOCK","ROOT_CROPS","COPRA_COCONUT","Toddy_Penaeka","VEGETABLES","FRUIT","WEAVING","CARVING","JEWELLERY_MAKING","CANOE_BUILDING",
                         "CLOTHES_DESIGN_LAVALAVA_PRINTING","CUSTOM_CLOTHES_TAILORING","OTHER_CROPS_OR_HANDICRAFT_PRODUCTS"))


##################################################################################################
##### table1 Estructura de poblacion _ general y con afectacion 
Estructura_general<-data.frame(profile1_3%>%group_by(sex,age_grp5)%>%
                    summarise(Population = round(sum(fweight, na.rm = TRUE),0)))
Estructura_general_disaster<- data.frame(profile1_3%>%filter(!is.na(tot_disaster))%>%
                group_by(sex,age_grp5)%>%summarise(Pop_disaster = round(sum(fweight, na.rm = TRUE),0)))
Estructura_general_disaster_roster<- data.frame(profile1_3%>%filter(!is.na(tot_roaster))%>%group_by(sex,age_grp5)%>%summarise(Pop_roster = round(sum(fweight, na.rm = TRUE),0)))

Estructura_general<-merge(Estructura_general, Estructura_general_disaster, by = c("sex","age_grp5"), all = TRUE);nrow(Estructura_general)
Estructura_general<-merge(Estructura_general, Estructura_general_disaster_roster, by = c("sex","age_grp5"), all = TRUE);nrow(Estructura_general)

Estructura_general$sex_cat<-rep(0,nrow(Estructura_general))
Estructura_general[Estructura_general$sex == 1,"sex_cat"]<-rep("Male", nrow(Estructura_general[Estructura_general$sex == 1,]))
Estructura_general[Estructura_general$sex == 2,"sex_cat"]<-rep("Female", nrow(Estructura_general[Estructura_general$sex == 2,]))

Tot_sex<-data.frame(Estructura_general%>%group_by(sex_cat)%>%summarise(
  Population = sum(Population, na.rm = TRUE),Pop_disaster = sum(Pop_disaster, na.rm = TRUE),Pop_roster = sum(Pop_roster, na.rm = TRUE))) 
Tot_age<-data.frame(Estructura_general%>%group_by(age_grp5)%>%summarise(
  Population = sum(Population, na.rm = TRUE),Pop_disaster = sum(Pop_disaster, na.rm = TRUE),Pop_roster = sum(Pop_roster, na.rm = TRUE))) 

##### usual_residence
Residence<- data.frame(profile1_3%>%group_by(usual_residence)%>%summarise(Population = sum(fweight, na.rm = TRUE)))
Residence_disas<- data.frame(profile1_3%>%filter(!is.na(tot_disaster))%>%group_by(usual_residence)%>%summarise(Pop_disaster = sum(fweight, na.rm = TRUE)))
Residence_roster<- data.frame(profile1_3%>%filter(!is.na(tot_roaster))%>%group_by(usual_residence)%>%summarise(Pop_roster = sum(fweight, na.rm = TRUE)))

Residence<-merge(Residence,Residence_disas, by = "usual_residence", all = TRUE)
Residence<-merge(Residence,Residence_roster, by = "usual_residence", all = TRUE)

Residence1 <- Residence |>
  mutate(across(Population, stochastic_rounding),
         across(Pop_disaster, stochastic_rounding),
         across(Pop_roster, stochastic_rounding))

Residence1<-merge(Residence1,Residen_type, by = "usual_residence", all.x = TRUE)

##### usual_residence
Reason<- data.frame(profile1_3%>%group_by(reason_nothome)%>%summarise(Population = sum(fweight, na.rm = TRUE)))
Reason_disaster<- data.frame(profile1_3%>%filter(!is.na(tot_disaster))%>%group_by(reason_nothome)%>%summarise(Pop_disaster = sum(fweight, na.rm = TRUE)))
Reason_roster<- data.frame(profile1_3%>%filter(!is.na(tot_roaster))%>%group_by(reason_nothome)%>%summarise(Pop_roster = sum(fweight, na.rm = TRUE)))

Reason<-merge(Reason,Reason_disaster, by = "reason_nothome", all = TRUE)
Reason<-merge(Reason,Reason_roster, by = "reason_nothome", all = TRUE)
Reason<-Reason[!is.na(Reason$reason_nothome),]

Reason1 <- Reason |>
  mutate(across(Population, stochastic_rounding),
         across(Pop_disaster, stochastic_rounding),
         across(Pop_roster, stochastic_rounding))

Reason1<-merge(Reason1,Reason_type, by = "reason_nothome", all.x = TRUE)

####Ohter reason
Reason_other<-profile1_3[!is.na(profile1_3$reason_nothome) & profile1_3$reason_nothome == 6, ]
View(Reason_other)

####Health
nrow(Health_p);sum(Health_p$fweight)
Health_p_na<-Health_p[is.na(Health_p$p304__1) & is.na(Health_p$p304__2) & is.na(Health_p$p304__3) & is.na(Health_p$p304__4) &
                      is.na(Health_p$p304__5) & is.na(Health_p$p304__6) & is.na(Health_p$p304__7) & is.na(Health_p$p304__8) &
                      is.na(Health_p$p304__9) & is.na(Health_p$p304__10) & is.na(Health_p$p304__11) & is.na(Health_p$p304__12) &
                      is.na(Health_p$p304__13),];nrow(Health_p_na);sum(Health_p_na$fweight)
Health_p_no_na<-Health_p[!is.na(Health_p$p304__1) | !is.na(Health_p$p304__2) | !is.na(Health_p$p304__3) | !is.na(Health_p$p304__4) |
                        !is.na(Health_p$p304__5) | !is.na(Health_p$p304__6) | !is.na(Health_p$p304__7) | !is.na(Health_p$p304__8) |
                        !is.na(Health_p$p304__9) | !is.na(Health_p$p304__10) | !is.na(Health_p$p304__11) | !is.na(Health_p$p304__12) |
                        !is.na(Health_p$p304__13),];nrow(Health_p_no_na);sum(Health_p_no_na$fweight)
PER_Health_NO_NA<-sum(Health_p_no_na$fweight,na.rm = TRUE)
ILLNNESSES<-t(data.frame(Health_p_no_na%>%summarise(
  Cancer = sum(p304__1*fweight, na.rm = TRUE),
  Diabetes = sum(p304__2*fweight, na.rm = TRUE),
  Heart_disease = sum(p304__3*fweight, na.rm = TRUE),
  Asthma = sum(p304__4*fweight, na.rm = TRUE),
  Chronic_brinchite = sum(p304__5*fweight, na.rm = TRUE),
  Liver_disease = sum(p304__6*fweight, na.rm = TRUE),
  Kidney = sum(p304__7*fweight, na.rm = TRUE),
  Hypertension = sum(p304__8*fweight, na.rm = TRUE),
  Gout = sum(p304__9*fweight, na.rm = TRUE),
  Obesity = sum(p304__10*fweight, na.rm = TRUE),
  Mental_diseder = sum(p304__11*fweight, na.rm = TRUE),
  Stroke = sum(p304__12*fweight, na.rm = TRUE),
  Other = sum(p304__13*fweight, na.rm = TRUE))))

ILLNNESSES_2<-data.frame(Illnesses = rownames(ILLNNESSES),Professional_ongoing_NCD_illnesses_tot = ILLNNESSES,
                         PPT_illnesess_tot = round(ILLNNESSES/PER_Health_NO_NA*100,2))
ILLNNESSES_2_1 <- ILLNNESSES_2 |>
  mutate(across(Professional_ongoing_NCD_illnesses_tot , stochastic_rounding))
#
Health_p_no_na_disaster<-Health_p_no_na[!is.na(Health_p_no_na$tot_disaster),]
nrow(Health_p_no_na_disaster);
PER_Health_NO_NA_disaster<-sum(Health_p_no_na_disaster$fweight)

ILLNNESSES_disaster<-t(data.frame(Health_p_no_na_disaster%>%summarise(
  Cancer = sum(p304__1*fweight, na.rm = TRUE),
  Diabetes = sum(p304__2*fweight, na.rm = TRUE),
  Heart_disease = sum(p304__3*fweight, na.rm = TRUE),
  Asthma = sum(p304__4*fweight, na.rm = TRUE),
  Chronic_brinchite = sum(p304__5*fweight, na.rm = TRUE),
  Liver_disease = sum(p304__6*fweight, na.rm = TRUE),
  Kidney = sum(p304__7*fweight, na.rm = TRUE),
  Hypertension = sum(p304__8*fweight, na.rm = TRUE),
  Gout = sum(p304__9*fweight, na.rm = TRUE),
  Obesity = sum(p304__10*fweight, na.rm = TRUE),
  Mental_diseder = sum(p304__11*fweight, na.rm = TRUE),
  Stroke = sum(p304__12*fweight, na.rm = TRUE),
  Other = sum(p304__13*fweight, na.rm = TRUE))))

ILLNNESSES_2_disaster<-data.frame(Illnesses = rownames(ILLNNESSES_disaster),Professional_ongoing_NCD_illnesses_disaster = ILLNNESSES_disaster,
                         PPT_illnesess_disaster = round(ILLNNESSES_disaster/PER_Health_NO_NA_disaster*100,2))
ILLNNESSES_2_1_disaster <- ILLNNESSES_2_disaster |>
  mutate(across(Professional_ongoing_NCD_illnesses_disaster , stochastic_rounding))
#
Health_p_no_na_roster<-Health_p_no_na[!is.na(Health_p_no_na$tot_roaster),]
nrow(Health_p_no_na_roster);
PER_Health_NO_NA_roster<-sum(Health_p_no_na_roster$fweight)

ILLNNESSES_roster<-t(data.frame(Health_p_no_na_roster%>%summarise(
  Cancer = sum(p304__1*fweight, na.rm = TRUE),
  Diabetes = sum(p304__2*fweight, na.rm = TRUE),
  Heart_disease = sum(p304__3*fweight, na.rm = TRUE),
  Asthma = sum(p304__4*fweight, na.rm = TRUE),
  Chronic_brinchite = sum(p304__5*fweight, na.rm = TRUE),
  Liver_disease = sum(p304__6*fweight, na.rm = TRUE),
  Kidney = sum(p304__7*fweight, na.rm = TRUE),
  Hypertension = sum(p304__8*fweight, na.rm = TRUE),
  Gout = sum(p304__9*fweight, na.rm = TRUE),
  Obesity = sum(p304__10*fweight, na.rm = TRUE),
  Mental_diseder = sum(p304__11*fweight, na.rm = TRUE),
  Stroke = sum(p304__12*fweight, na.rm = TRUE),
  Other = sum(p304__13*fweight, na.rm = TRUE))))

ILLNNESSES_2_roster<-data.frame(Illnesses = rownames(ILLNNESSES_roster),Professional_ongoing_NCD_illnesses_roster = ILLNNESSES_roster,
                                  PPT_illnesess_roster = round(ILLNNESSES_roster/PER_Health_NO_NA_roster*100,2))
ILLNNESSES_2_1_roster <- ILLNNESSES_2_roster |>
  mutate(across(Professional_ongoing_NCD_illnesses_roster , stochastic_rounding))

ILLNNESES<-merge(ILLNNESSES_2_1, ILLNNESSES_2_disaster, by = "Illnesses", all = TRUE)
ILLNNESES<-merge(ILLNNESES, ILLNNESSES_2_1_roster, by = "Illnesses", all = TRUE)

Other_illnes<-Health_p_no_na[Health_p_no_na$p304__13 == 1,];nrow(Other_illnes)

######Labour Force
#Mainly_LF

nrow(Labour_Force_p[!is.na(Labour_Force_p$p801),])
n_per_LF_tot<-sum(Labour_Force_p$fweight)
Labour_Force_p_tot<-data.frame(Labour_Force_p%>%group_by(p801)%>%summarise(Population_tot = sum(fweight, na.rm = TRUE)))
Labour_Force_p_tot$ppt_tot_pupulation<-round(Labour_Force_p_tot$Population_tot/n_per_LF_tot*100,2)

n_per_LF_tot_disaster<-Labour_Force_p[!is.na(Labour_Force_p$tot_disaster),];
nrow(n_per_LF_tot_disaster)
n_per_LF_disaster<-sum(n_per_LF_tot_disaster$fweight)
Labour_Force_p_disaster<-data.frame(n_per_LF_tot_disaster%>%group_by(p801)%>%summarise(Population_disaster = sum(fweight, na.rm = TRUE)))
Labour_Force_p_disaster$ppt_disaster_pupulation<-round(Labour_Force_p_disaster$Population_disaster/n_per_LF_disaster*100,2)

n_per_LF_tot_roster<-Labour_Force_p[!is.na(Labour_Force_p$tot_roaster),];
nrow(n_per_LF_tot_roster)
n_per_LF_roster<-sum(n_per_LF_tot_roster$fweight)
Labour_Force_p_roster<-data.frame(n_per_LF_tot_roster%>%group_by(p801)%>%summarise(Population_roster = sum(fweight, na.rm = TRUE)))
Labour_Force_p_roster$ppt_roster_pupulation<-round(Labour_Force_p_roster$Population_roster/n_per_LF_roster*100,2)

Labour_force_res<-merge(Labour_Force_p_tot, Labour_Force_p_disaster, by = "p801", all = TRUE)
Labour_force_res<-merge(Labour_force_res, Labour_Force_p_roster, by = "p801", all = TRUE)
Labour_force_res<-merge(Labour_force_res,Mainly, by = "p801")

Labour_force_res1 <- Labour_force_res |>
  mutate(across(Population_tot  , stochastic_rounding),
         across(Population_disaster , stochastic_rounding),
         across(Population_roster  , stochastic_rounding))

#######type of employ

best_describe_work<-Labour_Force_p[Labour_Force_p$p801 == 2,]
n_per_BD_802_tot<-sum(best_describe_work$fweight)
best_describe_work_res_tot<-data.frame(best_describe_work%>%group_by(p802)%>%summarise(Tot_population = sum(fweight, na.rm = TRUE)))
best_describe_work_res_tot$PPT_Tot_population <-round(best_describe_work_res_tot$Tot_population / n_per_BD_802_tot *100 ,2 )
best_describe_work_res_tot<-best_describe_work_res_tot|>
  mutate(across(Tot_population, stochastic_rounding))
n_per_BD_802_desaster<-sum(best_describe_work[!is.na(best_describe_work$tot_disaster),]$fweight)
best_describe_work_res_desaster<-data.frame(best_describe_work%>%filter(!is.na(tot_disaster))%>%group_by(p802)%>%summarise(Tot_pop_desaster = sum(fweight, na.rm = TRUE)))
best_describe_work_res_desaster$PPT_desaster_population <-round(best_describe_work_res_desaster$Tot_pop_desaster / n_per_BD_802_desaster *100 ,2 )
best_describe_work_res_desaster<-best_describe_work_res_desaster|>
  mutate(across(Tot_pop_desaster, stochastic_rounding))
n_per_BD_802_roster<-sum(best_describe_work[!is.na(best_describe_work$tot_roaster),]$fweight)
best_describe_work_res_roster<-data.frame(best_describe_work%>%filter(!is.na(tot_roaster))%>%group_by(p802)%>%summarise(Tot_pop_roster = sum(fweight, na.rm = TRUE)))
best_describe_work_res_roster$PPT_roster_population <-round(best_describe_work_res_roster$Tot_pop_roster / n_per_BD_802_roster *100 ,2 )
best_describe_work_res_roster<-best_describe_work_res_roster|>
  mutate(across(Tot_pop_roster, stochastic_rounding))

MAIN_PRODUCT<-merge(best_describe_work_res_tot,best_describe_work_res_desaster, by = "p802", all = TRUE)
MAIN_PRODUCT<-merge(MAIN_PRODUCT,best_describe_work_res_roster, by = "p802", all = TRUE)

MAIN_PRODUCT<-merge(MAIN_PRODUCT, Products, by = "p802", all= TRUE)

#####commerce
#total
destination_tot<-data.frame(best_describe_work%>%group_by(p802)%>%summarise(Tot_population = sum(fweight, na.rm = TRUE)))
destination_tot<-destination_tot|>
  mutate(across(Tot_population, stochastic_rounding))

for(i in 1:4){
  destination_tot_c<-data.frame(best_describe_work%>%filter(p803 == i)%>%
                 group_by(p802)%>%summarise(Population = sum(fweight, na.rm = TRUE)))
  destination_tot_c<-destination_tot_c|>
    mutate(across(Population,stochastic_rounding))
  colnames(destination_tot_c)<-c("p802", paste0("Destination_",i))
  destination_tot<-merge(destination_tot, destination_tot_c, by = "p802", all = TRUE)
}

destination_tot$Destination_1_ppt<-rep(0,nrow(destination_tot))
destination_tot$Destination_2_ppt<-rep(0,nrow(destination_tot))
destination_tot$Destination_3_ppt<-rep(0,nrow(destination_tot))
destination_tot$Destination_4_ppt<-rep(0,nrow(destination_tot))

for(i in 1:nrow(destination_tot)){
  for(j in 3:6){
    destination_tot[i,(4+j)]<-round(destination_tot[i,j]/sum(destination_tot[i,3:6], na.rm = TRUE)*100, 2)}}

destination_tot<-merge(destination_tot, Products, by = "p802", all= TRUE)

#total desaster
destination_desaster<-data.frame(best_describe_work%>%filter(!is.na(tot_disaster))%>%group_by(p802)%>%summarise(Tot_population = sum(fweight, na.rm = TRUE)))
destination_desaster<-destination_desaster|>
  mutate(across(Tot_population, stochastic_rounding))

for(i in 1:4){
  destination_desaster_c<-data.frame(best_describe_work%>%filter(!is.na(tot_disaster), p803 == i)%>%
                                  group_by(p802)%>%summarise(Population = sum(fweight, na.rm = TRUE)))
  destination_desaster_c<-destination_desaster_c|>
    mutate(across(Population,stochastic_rounding))
  colnames(destination_desaster_c)<-c("p802", paste0("Destination_",i))
  destination_desaster<-merge(destination_desaster, destination_desaster_c, by = "p802", all = TRUE)
}

destination_desaster$Destination_1_ppt<-rep(0,nrow(destination_desaster))
destination_desaster$Destination_2_ppt<-rep(0,nrow(destination_desaster))
destination_desaster$Destination_3_ppt<-rep(0,nrow(destination_desaster))
destination_desaster$Destination_4_ppt<-rep(0,nrow(destination_desaster))

for(i in 1:nrow(destination_desaster)){
  for(j in 3:6){
    destination_desaster[i,(4+j)]<-round(destination_desaster[i,j]/sum(destination_desaster[i,3:6], na.rm = TRUE)*100, 2)}}

destination_desaster<-merge(destination_desaster, Products, by = "p802", all= TRUE)

#total
destination_roster<-data.frame(best_describe_work%>%filter(!is.na(tot_roaster))%>%group_by(p802)%>%summarise(Tot_population = sum(fweight, na.rm = TRUE)))
destination_roster<-destination_roster|>
  mutate(across(Tot_population, stochastic_rounding))

for(i in 1:4){
  destination_roster_c<-data.frame(best_describe_work%>%filter(!is.na(tot_roaster), p803 == i)%>%
                                  group_by(p802)%>%summarise(Population = sum(fweight, na.rm = TRUE)))
  destination_roster_c<-destination_roster_c|>
    mutate(across(Population,stochastic_rounding))
  colnames(destination_roster_c)<-c("p802", paste0("Destination_",i))
  destination_roster<-merge(destination_roster, destination_roster_c, by = "p802", all = TRUE)
}

destination_roster$Destination_1_ppt<-rep(0,nrow(destination_roster))
destination_roster$Destination_2_ppt<-rep(0,nrow(destination_roster))
destination_roster$Destination_3_ppt<-rep(0,nrow(destination_roster))
destination_roster$Destination_4_ppt<-rep(0,nrow(destination_roster))

for(i in 1:nrow(destination_roster)){
  for(j in 3:6){
    destination_roster[i,(4+j)]<-round(destination_roster[i,j]/sum(destination_roster[i,3:6], na.rm = TRUE)*100, 2)}}

destination_roster<-merge(destination_roster, Products, by = "p802", all= TRUE)

#########tabla P872
P872_res_tot<-data.frame(sex = 0,Labour_Force_p_2%>%summarise(Population = sum(fweight, na.rm = TRUE), 
                                                  Doing_any_contruction_work_renovate = sum(p872__1 * fweight), 
                                                  Making_goods_for_use_by_household = sum(p872__2 * fweight), 
                                                  Fetch_water_from_natural_or_public_source = sum(p872__3 * fweight), 
                                                  Collect_a_firewood = sum(p872__4 * fweight), 
                                                  Doing_household_chores_for_the_households = sum(p872__5 * fweight), 
                                                  Providing_care_help_or_assistance_household = sum(p872__6 * fweight), 
                                                  Looking_after_children_aged_17_years = sum(p872__7 * fweight)))
P872_res_tot_sex<-data.frame(Labour_Force_p_2%>%group_by(sex)%>%summarise(Population = sum(fweight, na.rm = TRUE), 
                                                        Doing_any_contruction_work_renovate = sum(p872__1 * fweight), 
                                                        Making_goods_for_use_by_household = sum(p872__2 * fweight), 
                                                        Fetch_water_from_natural_or_public_source = sum(p872__3 * fweight), 
                                                        Collect_a_firewood = sum(p872__4 * fweight), 
                                                        Doing_household_chores_for_the_households = sum(p872__5 * fweight), 
                                                        Providing_care_help_or_assistance_household = sum(p872__6 * fweight), 
                                                        Looking_after_children_aged_17_years = sum(p872__7 * fweight)))
P872_res_tot_sex_1<-rbind(P872_res_tot_sex, P872_res_tot)
P872_res_tot_sex_2<-t(P872_res_tot_sex_1)
colnames(P872_res_tot_sex_2)<-c("Male","Female","Total")
P872_res_tot_sex_2<-data.frame(P872_res_tot_sex_2[-1,])
P872_res_tot_sex_2$Spend_last_week<-c(1:8)
P872_res_tot_sex_2<-P872_res_tot_sex_2%>%select(Spend_last_week ,Male, Female, Total)
P872_res_tot_sex_2$Male_ppt<-rep(0,nrow(P872_res_tot_sex_2))
P872_res_tot_sex_2$Female_ppt<-rep(0,nrow(P872_res_tot_sex_2))
P872_res_tot_sex_2$Total_ppt<-rep(0,nrow(P872_res_tot_sex_2))
for(i in 2:4){P872_res_tot_sex_2[,(i+3)]<-round(P872_res_tot_sex_2[,(i)]/P872_res_tot_sex_2[1,(i)]*100,0)}
P872_res_tot_sex_3<-P872_res_tot_sex_2|>
  mutate(across(Male, stochastic_rounding),
         across(Female, stochastic_rounding),
         across(Total, stochastic_rounding))
#
P872_res_tot_desaster<-data.frame(sex = 0,Labour_Force_p_2%>%filter(!is.na(tot_disaster))%>%summarise(Population = sum(fweight, na.rm = TRUE), 
                                                              Doing_any_contruction_work_renovate = sum(p872__1 * fweight), 
                                                              Making_goods_for_use_by_household = sum(p872__2 * fweight), 
                                                              Fetch_water_from_natural_or_public_source = sum(p872__3 * fweight), 
                                                              Collect_a_firewood = sum(p872__4 * fweight), 
                                                              Doing_household_chores_for_the_households = sum(p872__5 * fweight), 
                                                              Providing_care_help_or_assistance_household = sum(p872__6 * fweight), 
                                                              Looking_after_children_aged_17_years = sum(p872__7 * fweight)))
P872_res_tot_desaster_sex<-data.frame(Labour_Force_p_2%>%filter(!is.na(tot_disaster))%>%group_by(sex)%>%summarise(Population = sum(fweight, na.rm = TRUE), 
                                                                          Doing_any_contruction_work_renovate = sum(p872__1 * fweight), 
                                                                          Making_goods_for_use_by_household = sum(p872__2 * fweight), 
                                                                          Fetch_water_from_natural_or_public_source = sum(p872__3 * fweight), 
                                                                          Collect_a_firewood = sum(p872__4 * fweight), 
                                                                          Doing_household_chores_for_the_households = sum(p872__5 * fweight), 
                                                                          Providing_care_help_or_assistance_household = sum(p872__6 * fweight), 
                                                                          Looking_after_children_aged_17_years = sum(p872__7 * fweight)))
P872_res_tot_desaster_sex_1<-rbind(P872_res_tot_desaster_sex, P872_res_tot_desaster)
P872_res_tot_desaster_sex_2<-t(P872_res_tot_desaster_sex_1)
colnames(P872_res_tot_desaster_sex_2)<-c("Male_desaster","Female_desaster","Total_desaster")
P872_res_tot_desaster_sex_2<-data.frame(P872_res_tot_desaster_sex_2[-1,])
P872_res_tot_desaster_sex_2$Spend_last_week<-c(1:8)
P872_res_tot_desaster_sex_2<-P872_res_tot_desaster_sex_2%>%select(Spend_last_week ,Male_desaster, Female_desaster, Total_desaster)
P872_res_tot_desaster_sex_2$Male_desaster_ppt<-rep(0,nrow(P872_res_tot_desaster_sex_2))
P872_res_tot_desaster_sex_2$Female_desaster_ppt<-rep(0,nrow(P872_res_tot_desaster_sex_2))
P872_res_tot_desaster_sex_2$Total_desaster_ppt<-rep(0,nrow(P872_res_tot_desaster_sex_2))
for(i in 2:4){P872_res_tot_desaster_sex_2[,(i+3)]<-round(P872_res_tot_desaster_sex_2[,(i)]/P872_res_tot_desaster_sex_2[1,(i)]*100,0)}
P872_res_tot_desaster_sex_3<-P872_res_tot_desaster_sex_2|>
  mutate(across(Male_desaster, stochastic_rounding),
         across(Female_desaster, stochastic_rounding),
         across(Total_desaster, stochastic_rounding))
#
P872_res_tot_roster<-data.frame(sex = 0,Labour_Force_p_2%>%filter(!is.na(tot_roaster))%>%summarise(Population = sum(fweight, na.rm = TRUE), 
                                                                                                      Doing_any_contruction_work_renovate = sum(p872__1 * fweight), 
                                                                                                      Making_goods_for_use_by_household = sum(p872__2 * fweight), 
                                                                                                      Fetch_water_from_natural_or_public_source = sum(p872__3 * fweight), 
                                                                                                      Collect_a_firewood = sum(p872__4 * fweight), 
                                                                                                      Doing_household_chores_for_the_households = sum(p872__5 * fweight), 
                                                                                                      Providing_care_help_or_assistance_household = sum(p872__6 * fweight), 
                                                                                                      Looking_after_children_aged_17_years = sum(p872__7 * fweight)))
P872_res_tot_roster_sex<-data.frame(Labour_Force_p_2%>%filter(!is.na(tot_roaster))%>%group_by(sex)%>%summarise(Population = sum(fweight, na.rm = TRUE), 
                                                                                                                  Doing_any_contruction_work_renovate = sum(p872__1 * fweight), 
                                                                                                                  Making_goods_for_use_by_household = sum(p872__2 * fweight), 
                                                                                                                  Fetch_water_from_natural_or_public_source = sum(p872__3 * fweight), 
                                                                                                                  Collect_a_firewood = sum(p872__4 * fweight), 
                                                                                                                  Doing_household_chores_for_the_households = sum(p872__5 * fweight), 
                                                                                                                  Providing_care_help_or_assistance_household = sum(p872__6 * fweight), 
                                                                                                                  Looking_after_children_aged_17_years = sum(p872__7 * fweight)))
P872_res_tot_roster_sex_1<-rbind(P872_res_tot_roster_sex, P872_res_tot_roster)
P872_res_tot_roster_sex_2<-t(P872_res_tot_roster_sex_1)
colnames(P872_res_tot_roster_sex_2)<-c("Male_roster","Female_roster","Total_roster")
P872_res_tot_roster_sex_2<-data.frame(P872_res_tot_roster_sex_2[-1,])
P872_res_tot_roster_sex_2$Spend_last_week<-c(1:8)
P872_res_tot_roster_sex_2<-P872_res_tot_roster_sex_2%>%select(Spend_last_week ,Male_roster, Female_roster, Total_roster)
P872_res_tot_roster_sex_2$Male_roster_ppt<-rep(0,nrow(P872_res_tot_roster_sex_2))
P872_res_tot_roster_sex_2$Female_roster_ppt<-rep(0,nrow(P872_res_tot_roster_sex_2))
P872_res_tot_roster_sex_2$Total_roster_ppt<-rep(0,nrow(P872_res_tot_roster_sex_2))
for(i in 2:4){P872_res_tot_roster_sex_2[,(i+3)]<-round(P872_res_tot_roster_sex_2[,(i)]/P872_res_tot_roster_sex_2[1,(i)]*100,0)}
P872_res_tot_roster_sex_3<-P872_res_tot_roster_sex_2|>
  mutate(across(Male_roster, stochastic_rounding),
         across(Female_roster, stochastic_rounding),
         across(Total_roster, stochastic_rounding))
Spend_last_week_res<-merge(P872_res_tot_sex_3,P872_res_tot_desaster_sex_3, by = "Spend_last_week", all = TRUE)
Spend_last_week_res<-merge(Spend_last_week_res,P872_res_tot_roster_sex_3, by = "Spend_last_week", all = TRUE)

##########dwellings
type = data.frame(h1101 = c(1,2,3,4,5), type_d = c("A_one_family_house","one_household_made_up_multiple_houses","House_atta_ch_to_another_household_house","A_building_with_two_more_apartments","Dwelling_attached_to_shop_other_non_resident_building"))
n_dwelling = round(sum(h11_dwelling_p_1$fweight),0)
Type_living<-data.frame(h11_dwelling_p_1%>%group_by(h1101)%>%summarise(Dwelling = sum(fweight, na.rm = TRUE)))
Type_living$Dwelling_ppt = round(Type_living$Dwelling/n_dwelling*100, 0)
Type_living<-Type_living|>mutate(across(Dwelling , stochastic_rounding))

Type_living_roster<-data.frame(h11_dwelling_p_1%>%filter(!is.na(tot_roaster))%>%group_by(h1101)%>%summarise(Dwelling_roster = sum(fweight, na.rm = TRUE)))
Type_living_roster$Dwelling_roster_ppt = round(Type_living_roster$Dwelling/n_dwelling*100, 0)
Type_living_roster<-Type_living_roster|>mutate(across(Dwelling_roster , stochastic_rounding))

Type_living_1<-merge(Type_living, Type_living_roster, by = "h1101", all = TRUE)
Type_living_1<-merge(Type_living_1, type, by = "h1101", all = TRUE)

#P1102
type_roof = data.frame(h1102 = c(1,2,3,4,5), type_d = c("Wood/Masonite","Metal/iron/aluminium","Concrete/cement/bricks","Traditional materials","Other (specify)"))
n_dwelling = round(sum(h11_dwelling_p_1$fweight),0)
Type_roof<-data.frame(h11_dwelling_p_1%>%group_by(h1102)%>%summarise(Dwelling = sum(fweight, na.rm = TRUE)))
Type_roof$Dwelling_ppt = round(Type_roof$Dwelling/n_dwelling*100, 0)
Type_roof<-Type_roof|>mutate(across(Dwelling , stochastic_rounding))

Type_roof_roster<-data.frame(h11_dwelling_p_1%>%filter(!is.na(tot_roaster))%>%group_by(h1102)%>%summarise(Dwelling_roster = sum(fweight, na.rm = TRUE)))
Type_roof_roster$Dwelling_roster_ppt = round(Type_roof_roster$Dwelling/n_dwelling*100, 0)
Type_roof_roster<-Type_roof_roster|>mutate(across(Dwelling_roster , stochastic_rounding))

Type_roof_1<-merge(Type_roof, Type_roof_roster, by = "h1102", all = TRUE)
Type_roof_1<-merge(Type_roof_1, type_roof, by = "h1102", all.x = TRUE)

#P1103
type_walls = data.frame(h1103 = c(1,2,3,4,6), type_d = c("Wood/Masonite","Metal/iron/aluminium","Concrete/cement/bricks","Traditional materials","Other (specify)"))
n_dwelling = round(sum(h11_dwelling_p_1$fweight),0)
Type_walls<-data.frame(h11_dwelling_p_1%>%group_by(h1103)%>%summarise(Dwelling = sum(fweight, na.rm = TRUE)))
Type_walls$Dwelling_ppt = round(Type_walls$Dwelling/n_dwelling*100, 0)
Type_walls<-Type_walls|>mutate(across(Dwelling , stochastic_rounding))

Type_walls_roster<-data.frame(h11_dwelling_p_1%>%filter(!is.na(tot_roaster))%>%group_by(h1103)%>%summarise(Dwelling_roster = sum(fweight, na.rm = TRUE)))
Type_walls_roster$Dwelling_roster_ppt = round(Type_walls_roster$Dwelling/n_dwelling*100, 0)
Type_walls_roster<-Type_walls_roster|>mutate(across(Dwelling_roster , stochastic_rounding))

Type_walls_1<-merge(Type_walls, Type_walls_roster, by = "h1103", all = TRUE)
Type_walls_1<-merge(Type_walls_1, type_walls, by = "h1103", all.x = TRUE)

other2_walls<-h11_dwelling_p_1[h11_dwelling_p_1$h1103 == 6,]

#P1104
type_floor = data.frame(h1104 = c(1,2,3,4,5), type_d = c("Wood/Masonite","Metal/iron/aluminium","Concrete/cement/bricks","Traditional materials","Other (specify)"))
n_dwelling = round(sum(h11_dwelling_p_1$fweight),0)
Type_floor<-data.frame(h11_dwelling_p_1%>%group_by(h1104)%>%summarise(Dwelling = sum(fweight, na.rm = TRUE)))
Type_floor$Dwelling_ppt = round(Type_floor$Dwelling/n_dwelling*100, 0)
Type_floor<-Type_floor|>mutate(across(Dwelling , stochastic_rounding))

Type_floor_roster<-data.frame(h11_dwelling_p_1%>%filter(!is.na(tot_roaster))%>%group_by(h1104)%>%summarise(Dwelling_roster = sum(fweight, na.rm = TRUE)))
Type_floor_roster$Dwelling_roster_ppt = round(Type_floor_roster$Dwelling/n_dwelling*100, 0)
Type_floor_roster<-Type_floor_roster|>mutate(across(Dwelling_roster , stochastic_rounding))

Type_floor_1<-merge(Type_floor, Type_floor_roster, by = "h1104", all = TRUE)
Type_floor_1<-merge(Type_floor_1, type_floor, by = "h1104", all.x = TRUE)
other2_floor<-h11_dwelling_p_1[h11_dwelling_p_1$h1104 == 6,]

######################################################
####results
setwd("C:/Users/LENOVO/Documents/2024/Documents/2024/SPC/KIRIBATI/Nueva carpeta/CORRELATED ANALISYS")
write.csv2(Tot_sex, "Sex.csv")
write.csv2(Tot_age, "Age_5.csv")
write.csv2(Estructura_general, "Age_sex.csv")
write.csv2(Residence1, "Usual_residence.csv")
write.csv2(Reason1, "Reason_Usual_residence.csv")
write.csv2(Reason_other, "Other_Reason_Usual_residence.csv")
write.csv2(ILLNNESES, "Health_professional_illnesses_2.csv")
write.csv2(Other_illnes, "Health_Other_illnesses.csv")
write.csv2(Labour_force_res1, "Labour_force.csv")
write.csv2(MAIN_PRODUCT, "Product_own_farming.csv")
write.csv2(destination_tot, "Destination_tot_own_farming.csv")
write.csv2(destination_desaster, "Destination_desaster_own_farming.csv")
write.csv2(destination_roster, "Destination_roaster_own_farming.csv")
write.csv2(Spend_last_week_res, "Spens_last_week_P872.csv")
write.csv2(Type_living_1, "Type_livinf_H1101.csv")
write.csv2(Type_roof_1, "Type_roof_H1102.csv")
write.csv2(Type_walls_1, "Type_walls_H1103.csv")
write.csv2(other2_walls, "other2_walls.csv")
write.csv2(Type_floor_1, "Type_walls_H1104.csv")
write.csv2(other2_floor, "other2_floor.csv")
