# ------------------------------------------------------------------------------
# Isinene 702 codes
#  10th October 2022
#
# ------------------------------------------------------------------------------
#install.packages("import")
#install.packages("tidyverse")
install.packages("plotly")
#install.packages("mlr")
#install.packages("car")
#install.packages("randomForest")
#install.packages("rpart")
#install.packages("Metrics")
#install.packages("caTools")
#install.packages("vip")
#install.packages("finalfit")
#install.packages("survminer")
#install.packages("gtsummary")
#install.packages("caret")
#install.packages("emmeans")
#install.packages("kableExtra")
#install.packages("sjPlot")
install.packages("MLeval")
install.packages("data.table")




library(RODBC)
library(tcltk)
library(tidyverse)
library(plotly)
library(ggplot2)
library(lubridate)
library(caret)
library(finalfit)
library(rpart)
library(caTools)
library(corrplot)
library(pROC)
library(Metrics)
library(rpart.plot)
library(vip)
library(DataExplorer)
library(MASS)
library(janitor)
library(randomForest)
library(MLeval)
library(mltools)
library(mlr)
require(dplyr)
require(kableExtra)
library(sjPlot)
library(sjlabelled)
library(sjmisc)
library(import)
library(emmeans)
library(crayon)
library(car)
library(carData)




theme_set(theme_sjplot())




getlogin <- function(userName=''){
  wnd <- tktoplevel()
  user <- tclVar(userName)
  passvar <- tclVar('')
  
  tkgrid(tklabel(wnd,text='Username:'))
  passBox <- tkentry(wnd,textvariable = user)
  tkgrid(passBox)
  
  tkgrid(tklabel(wnd,text='Password:'))
  passBox <- tkentry(wnd,textvariable=passvar,show='*')
  tkgrid(passBox)
  
  # Hitting return will also submit password.
  tkbind(passBox, '<Return>', function() tkdestroy(wnd))
  
  # OK button.
  tkgrid(tkbutton(wnd,text='OK',command=function() tkdestroy(wnd)))
  
  # Wait for user to click OK.
  tkwait.window(wnd)
  
  password <- tclvalue(passvar)
  userName <- tclvalue(user)
  
  return(c(userName, password))
  odbcConnect('PR_SAIL', userName, password)
}

login <- getlogin()



channel <- odbcConnect('PR_SAIL', login[1],login[2])






#-------------------------------------------------------------------------------
cat(red('\f\nISINENE 702 ASSESSMENT CODES\'.\n'))




cohort<-sqlQuery(channel, "SELECT DISTINCT (Z.ALF_PE), Z.START_DATE, Z.END_DATE ,
Z.DIAGNOSIS, G.EVENT_DT, EVENT_CD, C.READ_DESC, G.PRAC_CD_PE,  G.WOB, G.GNDR_CD,
EVENT_VAL FROM 
(SELECT * FROM SAILW1281V.OI_PREECLAMPSIA) AS Z 
INNER JOIN
(SELECT DISTINCT ALF_PE, EVENT_CD, EVENT_DT, EVENT_VAL, WOB, GNDR_CD, PRAC_CD_PE FROM 
SAIL1281V.WLGP_GP_EVENT_CLEANSED_20220201 G
) AS G
ON
Z.ALF_PE = G.ALF_PE 
INNER JOIN 
(SELECT READ_CD, READ_DESC FROM SAILREFRV.READ_CD C
) AS C
ON
C.READ_CD = G.EVENT_CD AND Z.START_DATE = G.EVENT_DT 
WHERE Z.START_DATE >= '2010-01-01'  AND
G.EVENT_DT >= '2010-01-01' AND
G.EVENT_CD IN (
'246..',
'9N31.',
'42A..',
'426..',
'42J..',
'42H..',
'42M..',
'42N..',
'42K..',
'42L..',
'4258',
'9....',
'1371',
'6A...',
'44M4.',
'42Z7.',
'44F..',
'44M3.',
'9N42.',
'44J3.',
'44M5.',
'8CAw.',
'9N36.',
'da91.',
'44I5.',
'44I4.',
'451E.',
'424..',
'9Z...',
'62...',
'442W.',
'da51.',
'c13T.',
'9N33.',
'44E..',
'229..',
'da52.',
'da41.',
'442V.',
'44GB.',
'4....',
'9N19.',
'42R4.',
'a6b1.',
'65I9.',
'4K22.',
'8H...',
'242..',
'8CB..',
'8CAL.',
'61...',
'i11t.',
'68N5.',
'da93.',
'e312.',
'g834.',
'f923.',
'4266',
'61B1.',
'8B3H.',
'8B3x.',
'8B3S.',
'46U..',
'dian.',
'44D6.',
'44CS.',
'137P.',
'ga36.',
'93A..',
'65ED.',
'4I1C.',
'4K55.',
'f922.',
'9N4..',
'9b0g.',
'9c0C.',
'9344',
'6859',
'f921.',
'42T..',
'9D15.',
'i332.',
'442J.',
'42W5.',
'8B314',
'44I..',
'44I8.',
'dic3.',
'9N1J.',
'42U5.',
'd711.',
'413..',
'44I9.',
'137S.',
'41D0.',
'136..',
'ecc2.',
'9N3A.',
'c8n1.',
'9NC3.',
'7E2A2',
'915J.',
'1969',
'e153.',
'c13J.',
'9b30.',
'di21.',
'271..',
'e222.',
'4662',
'4672',
'1J4..',
'42B6.',
'9N3D.',
'1513',
'j282.',
'414..',
'1C9..',
'j2c2.',
'9N1N.',
'171..',
'dji2.',
'2E27.',
'da95.',
'1BT..',
'466..',
'g83G.',
'i312.',
'467..',
'4618',
'429..',
'9N11.',
'dia2.',
'9N4H.',
'c8o1.',
'892..',
'd214.',
'912C.',
'c66d.',
'i334.',
'63...',
'H03..',
'9b0w.',
'bd12.',
'9N21.',
'685..',
'ga8B.',
'4JK2.',
'44P..',
'd213.',
'9b0B.',
'1362',
'g891.',
'7L1g.',
'44Q..',
'44P5.',
'9N4F.',
'daBz.',
'6147',
'9Ndx.',
'1361',
'7L185',
'1B1G.',
'H05z.',
'44P6.',
'3395',
'e758.',
'62N..',
'679..',
'a6c2.',
'44J9.',
'i151.',
'daB1.',
'ga8A.',
'65...',
'9D1..',
'fe62.',
'j2c1.',
'dh4y.',
'44Z2.',
'44PF.',
'e311.',
'dl5A.',
'ae11.',
'eg1w.',
'13A..',
'8B3V.',
'ef12.',
'9G6..',
'62S..',
'8HE..',
'a6c3.',
'614E.',
'611..',
'c6A1.',
'9125',
'f41y.',
'9N4Z.',
'4K2..',
'138..',
'8H58.',
'137R.',
'44G3.',
'8B311',
'66CB.',
'1D14.',
'c8p3.',
'44g..',
'614..',
'465..',
'158..',
'66YJ.',
'ae4c.',
'g8A1.',
'gdew.',
'l812.',
'6144',
'44PL.',
'7F19.',
'2766',
'cA11.',
'1....',
'41C..',
'4131',
'k69y.',
'44YA.',
'daBy.',
'd4s1.',
'dnj2.',
'd1d1.',
'e911.',
'bd11.',
'9N1p.',
'9Na..',
'8B3R.',
'443h.',
'6857',
'44IC.',
'N142.',
'42Z5.',
'9N1S.',
'9i0..',
'44JB.',
'ZV681',
'e76z.',
'L20..',
'9314',
'4145',
'4I19.',
'E2003',
'eh82.',
'6148',
'e927.',
'4427',
'd712.',
'44CC.',
'43ad.',
'g42r.',
'bw34.',
'68NV0',
'H06z0',
'1A7..',
'442..',
'l41b.',
'fg51.',
'2E3..',
'4J...',
'c8p1.',
'2699',
'7L17.',
'N245.',
'1B13.',
'461..',
'M2610',
'58D..',
'22K..',
'9NP2.',
'22A..',
'9N1T.',
'e221.',
'9NL..',
'c672.',
'663Q.',
'0....',
'4JQ..',
'451F.',
'a62w.',
'242..',
'H01..',
'6777',
'43J5.',
'663O.',
'9N58.',
'621..',
'44O..',
'E200.',
'443e.',
'L04..')
")


colnames(cohort)
str(cohort$EVENT_VAL)

cohort_new <- cohort %>% mutate (EVENT_VAL= if_else(is.na(EVENT_VAL), 1, EVENT_VAL))
view(cohort_new)
cohort_new1 <- cohort_new%>%group_by(ALF_PE,READ_DESC)%>%summarise(ALF_PE,START_DATE, END_DATE,
                                                                   READ_DESC,PRAC_CD_PE,
                                                                   WOB,GNDR_CD, DIAGNOSIS,
                                                                   EVENT_VAL=median(EVENT_VAL))%>%filter(row_number()==1)
cohort_new1<-cohort_new1%>%pivot_wider(names_from = READ_DESC, values_from = EVENT_VAL)
view(cohort_new1)

#--------------------------------------------------------------------------------------------------------------------------


cohort_cvd<-sqlQuery(channel,"SELECT DISTINCT P.ALF_PE, P.START_DATE ,
                     P.DIAGNOSIS, G.EVENT_DT, EVENT_CD, C.READ_DESC, G.PRAC_CD_PE,  G.WOB, G.GNDR_CD
                     FROM 
                     (SELECT * FROM SAILW1281V.OI_PREECLAMPSIA) AS P
                     INNER JOIN
                     (SELECT DISTINCT ALF_PE, EVENT_CD, EVENT_DT, EVENT_VAL, WOB, GNDR_CD, PRAC_CD_PE FROM 
                       SAIL1281V.WLGP_GP_EVENT_CLEANSED_20220201 G
                     ) AS G
                     ON 
                     P.ALF_PE = G.ALF_PE
                     INNER JOIN 
                     (SELECT READ_CD, READ_DESC FROM SAILREFRV.READ_CD C) AS C 
ON
C.READ_CD = G.EVENT_CD 
WHERE
P.START_DATE >= '2010-01-01' AND
G.EVENT_DT > P.START_DATE 
AND
EVENT_CD IN ('G33..', 'G33z7', '14A7.', 'G330.', 'G3300', 'G33z6', 'G33z7','G33zz',
'G3114', 'G3113', 'G3...','G33z4', 'G33z3',
'G33z0', 'G340.', 'G66..', 'G575.', 'G55..', 'Gyu3.', 'Gyu32', 'G55y.', 'G5544' ,
'14A2.', '14A7.', 'G3115', '662g.', 'G31y3', 'C10..', 'C10F.', 'C10N.',
'G580.', 'G57y.', '662K.', 'G31y3', 'G33z.', 'G331.', 'G33z3', 'G34z0', 'G343.',
'G33z5', 'G311.', 'G58..', 'G57..', 'G24..','K050.', 'K05..','K02..',
'G34..', 'G342.', 'G340.', 'G61..', 'G611.', 'G612.', 'G613', 'G614.', 'G3112', 
'G201.', 'G240.', 'G20..', 'G2...', 'Gyu20', 'G2z..', '1Z13.', '1Z12.', '1Z14.',
'G2y..','G202.','G203.', 'G20z.', 'G70..', 'G34y0')
")

cohort_all <- cohort_new1 %>% mutate(age=(trunc
                                          (WOB %--% START_DATE /
                                              years(1))))

cohort_all <- cohort_all %>% clean_names()
head(cohort_all)


cohort_all$systolic_bp <- as.numeric(substr(
  cohort_all$o_e_blood_pressure_reading,1,3))

cohort_all$diastolic_bp <- as.numeric(substr(
  cohort_all$o_e_blood_pressure_reading,6,8))


cohort_all[is.na(cohort_all)] <- 0

cohort_cvd <- cohort_cvd %>% clean_names()

cohort_all <- cohort_all%>%left_join(cohort_cvd) 


cohort_all <- cohort_all %>% mutate(cvd = if_else(!is.na(event_cd), "YES" , "NO"))
view(cohort_all)

cohort_all <- cohort_all %>% mutate(year= year(event_dt))

duplicated(cohort_all)
sum(duplicated(cohort_all))
#cohort_unique <- distinct(cohort_all, ALF_PE,.keep_all = TRUE)
#duplicated(cohort_unique$ALF_PE)
#cohort_all <- cohort_unique

cohort_all<-cohort_all[,-1]


#DATA PROCESSING

cohort_analysis <- cohort_all %>% dplyr::select(  
  -start_date, -end_date, -event_dt, -prac_cd_pe,
  -event_cd, -read_desc, -wob, -gndr_cd)


sapply (cohort_analysis, function(cohort_analysis) sum(is.na(cohort_analysis)))


sapply (cohort_analysis, function(cohort_analysis) length(unique(cohort_analysis)))


cohort_analysis <- cohort_analysis %>% clean_names()
head(cohort_analysis)


cohort_analysis1 <- cohort_analysis %>% dplyr::select( -failed_encounter_message_left_on_answer_machine,-consent_given_for_seasonal_influenza_vaccination, -clotrimazole_500mg_2_percent_pessary_cream,
                                                       -discharge_summary_report,-administration, -sample_sent_to_lab_for_test,-clenil_modulite_100micrograms_cfc_free_inhaler,
                                                       -e_med3_2010_new_statement_issued_not_fit_for_work,-alert_received_from_telehealth_monitoring_system,-contraception,-phenoxymethylpenicillin_250mg_tablets,
                                                       -letter_sent_to_patient, -patient_mobile_telephone_number,-ibuprofen_400mg_tablets,-paracetamol_codeine_phosphate_500mg_30mg_tablets,
                                                       -advice_about_long_acting_reversible_contraception, -discharge_summary, -patient_reviewed,
                                                       -letter_encounter_from_patient,- had_a_chat_to_patient, -letter_from_outside_agency, -administration_nos, -flucloxacillin_500mg_capsules,
                                                       -depot_contraceptive_given, - naproxen_250mg_tablets,-cough, -loratadine_10mg_tablets,
                                                       -letter_from_specialist,-result,-letter_received, -trimethoprim_200mg_tablets, -blood_withdrawal,
                                                       -did_not_attend_no_reason, -medication_given, -health_education_subject,-med3_doctors_statement, -medication_review, -naproxen_500mg_tablets,
                                                       -gabapentin_300mg_capsules , -cilest_tablets, -otomize_ear_spray_5m_l, -amitriptyline_25mg_tablets ,-asthma_annual_review, -referral_letter,
                                                       -booster_diphth_tetanus_acellular_pert_inactive_polio_vacc , -erythromycin_250mg_e_c_tablets, -scanned_document, -telephone_encounter, -result,
                                                       -patient_informed_test_result, -normal_delivery_in_a_completely_normal_case,
                                                       -lansoprazole_30mg_capsules,-normal_delivery, - discharged_from_hospital,-ventolin_100micrograms_evohaler,
                                                       -emergency_appointment,-amoxicillin_250mg_capsules,
                                                       -fexofenadine_hydrochloride_120mg_tablets, -quetiapine_25mg_tablets, asthma_not_disturbing_sleep,
                                                       -suspected_uti,-o_e_blood_pressure_reading,
                                                       -seen_in_orthopaedic_clinic,fexofenadine_hydrochloride_180mg_tablets,
                                                       -hydroxocobalamin_1mg_1m_l_injection,
                                                       -sertraline_50mg_tablets, -paracetamol_500mg_tablets,
                                                       -gynaecological_referral,
                                                       -ideal_weight, -dna_hospital_appointment,
                                                       -medication_review_done,
                                                       -seasonal_influenza_vaccination,
                                                       -sore_throat_symptom)


sapply (cohort_analysis1, function(cohort_analysis1) length(unique(cohort_analysis1)))

sapply (cohort_analysis1, function(cohort_analysis1) sum(is.na(cohort_analysis1)))

colnames(cohort_analysis1)[colnames(cohort_analysis1) == "diagnosis"] <- "cohort"


#plot of population to outcome 

library(plotly)
b <- plot_ly (cohort_analysis1, labels= cohort_analysis1$cvd, type = 'pie')
b <- b %>% layout (title= " fig 1: Distribution of Total Population to Response Variable",
                   xaxis = list(showgrid = FALSE, zeroline = FALSE, showticklabels = FALSE),
                   yaxis = list(showgrid = FALSE, zeroline = FALSE, showticklabels = FALSE))
b        

#cohort response to variable

#data frame of both cohort and outcome
cohort_outcome_data <- select(cohort_analysis1, cohort, cvd, age, year)


#frequency of cohort
cohort_counts <- table(cohort_outcome_data$cohort)
cohort_counts 
A <- cohort_counts %>% kbl (align = c(rep("c", 7), rep("r", 5)), caption = "Frequency of Cohorts")
A <- A %>% kable_styling (bootstrap_options = c("stripped", "bordered", "hover", "responsive"))
print(A)


#frequency of outcome
outcome_counts <- table(cohort_outcome_data$cvd)
outcome_counts
B <- outcome_counts %>% kbl (align = c(rep("c", 7), rep("r", 5)), caption = "Frequency of Total Population to CVD  Outcome")
B <- B %>% kable_styling (bootstrap_options = c("stripped", "bordered", "hover", "responsive"))
print(B)

#count frequency of each cohort and outcome
coc <- xtabs(~cohort + cvd, data = cohort_outcome_data)
coc
C <- coc %>% kbl (align = c(rep("c", 7), rep("r", 5)), caption = "Frequency Of Each cohort to CVD Outcome")
C <- C %>% kable_styling (bootstrap_options = c("stripped", "bordered", "hover", "responsive"))
print(C)

#percentage of occurrence

cohort_outcome_percent <- round(prop.table( coc, margin = 1) *100,2 )
cohort_outcome_percent
D <- cohort_outcome_percent %>% kbl (align = c(rep("c", 7), rep("r", 5)), caption = "Percentage Of CVD Occurence Of Each Cohort")
D <- D %>% kable_styling (bootstrap_options = c("stripped", "bordered", "hover", "responsive"))
print(D)

cohort_outcome_percent <- data.frame(
  cohort = c("NORMAL", "NORMAL",
             "PRECLAMPSIA", "PRECLAMPSIA"),
  cvd = c("NO", "YES", "NO","YES"),
  Percent = c(97.58, 2.42, 86.55, 13.45))

ab <- ggplot(data = cohort_outcome_percent, aes(
  x= cohort, y = Percent, fill = cvd))+
  geom_bar(stat= "identity", position = "dodge")+
  labs(x = "cohort", y = "% of CVD outcome", fill = "cvd")

ggplotly(ab)

#PLOT OF PERCENTAGE YEARLY TREND
cohort_outcome_data$year <- as.numeric(cohort_outcome_data$year)
cohort_outcome_data <- na.omit (cohort_outcome_data)


PRECLAMPSIA <- cohort_outcome_data %>% filter (cohort == "PRECLAMPSIA")
NORMAL <- cohort_outcome_data %>% filter (cohort == "NORMAL")


PRECLAMPSIA <- na.omit (PRECLAMPSIA)
NORMAL <- na.omit(NORMAL)

# #convert outcome to numeric
PRECLAMPSIA$cvd <- ifelse(PRECLAMPSIA$cvd == "YES", 1, 0)
NORMAL$cvd <- ifelse(NORMAL$cvd == "YES", 1, 0)

PRECLAMPSIA <- na.omit (PRECLAMPSIA)
NORMAL <- na.omit(NORMAL)

str(PRECLAMPSIA)
str(NORMAL)


nrow(cohort1_percentage)
nrow(PRECLAMPSIA)

cohort1_percentage <- PRECLAMPSIA %>%group_by (year)%>% summarize(percentage = sum(cvd)/nrow(PRECLAMPSIA)*100)
print(cohort1_percentage)
cohort2_percentage <-  NORMAL %>%group_by (year)%>% summarize(percentage = sum(cvd, na.rm = TRUE)/nrow(NORMAL)*100)
print(cohort2_percentage)


str(cohort1_percentage)
str(cohort2_percentage)

combined_cohort <- rbind(cohort1_percentage, cohort2_percentage)
combined_cohort$cohort <- c(rep("PRECLAMPSIA", nrow(cohort1_percentage)),
                            rep("NORMAL", nrow(cohort2_percentage)))


#plot the percentage of yearly trend for both cohorts

ggplot() +
  geom_bar(data = combined_cohort, aes(x = year,y = percentage, fill = cohort), stat = "identity", position = "dodge")+
  geom_col(position = "dodge")+
  ggtitle("Percentage Of Yearly Trend Of Disease Outcome For Two Cohorts") +
  xlab("Year") +
  ylab("Percentage")+
  scale_fill_manual(values = c("PRECLAMPSIA" = "red", "NORMAL" = "blue")) +
  theme_minimal()


#PLOT OF DISTRIBUTION
coc_df <- data.frame(cohort= c("NORMAL", "PRECLAMPSIA"),
                     cvd = c(coc[1,1],
                             coc[1,2]),
                     nocvd = c(coc[1,2],
                               coc[2,1]))
ggplot(coc_df, aes(x= cohort, y= cvd, fill ="nocvd"))+
  geom_bar(stat= "identity", position ="dodge")+
  geom_bar(aes(x = cohort, y = nocvd, fill= "cvd"),
           stat ="identity", position = "dodge")+
  ggtitle("Distribution of Cohorts to Response Varible (Cardiovascular disease)")+
  ylab("Count")+
  xlab("Cohort")+
  scale_fill_manual(values = c("cvd" = "red", "nocvd" = "blue"))+
  theme_classic()

#plot by age-group
cohort_outcome_data$age_group <- cut(cohort_outcome_data$age, c(0, 20, 30, 40, 50, 60, 100),
                                     labels = c("0-19","20-29", "30-39", "40-49", "50-59", "60-100"))

df_grouped <- cohort_outcome_data %>% group_by(age_group, cohort, cvd)%>%
  summarise(count = n())
cohort_outcome_data$cvd
df_grouped <- na.omit(df_grouped)

ag <- ggplot(df_grouped, aes(x = age_group, y = count, fill = cohort))+
  geom_bar(position = "dodge", stat = "identity")+
  facet_grid(. ~ cvd) +
  ggtitle("Count of Age group by Cohort and Disease Outcome")+
  xlab("Age Group")+
  ylab("Count")+
  scale_fill_manual(values = c("#00AFBB", "#FC4E07"))+
  theme(legend.title = element_blank(),
        axis.title.x = element_text(angle= 90, hjust = 1))
ggplotly(ag)

#occurence by year
data_agg <- cohort_analysis1 %>%
  group_by (year, cohort)%>%
  summarise(count = n())
data_agg$year <- as.numeric(data_agg$year)

data_agg <- na.omit(data_agg)

ggplot(data_agg, aes(x= as.character(year), y= count, group = cohort, color = cohort))+
  geom_line()+
  #scale_x_continuous(limits = c(min(data_agg$year), max(data_agg$year),n.breaks =12)) +
  labs( title  ="Yearly Trend of both cohorts to Disease Outcome",
        x ="Year",
        y = "Number of CVD Outcome",
        caption = "Source: SAIL DATA BANK")


a <- plot_ly (data_agg, x= ~year, y = ~count , color = ~cohort,
              type = "bar") %>%
  layout(title = "Yearly Trend Of Cohort to Disease Outcome",
         xaxis = list(title = "Year"),
         yaxis = list(title = "Number of Cases",
         ))
a

gg <- ggplot(data_agg, aes(x= as.character(year), y= count,group = cohort, color = cohort))+
  
  geom_line()+
  labs( title  ="Yearly Trend of both cohorts to Disease Outcome",
        x ="Year",
        y = "Number of CVD Outcome",
        caption = "Source: SAIL DATA BANK")

ggplotly(gg)

library(viridis)
p <- ggplot(data_agg, aes(x= as.character(year), y= count, group = cohort,colour = cohort))+
  
  geom_line()+
  scale_color_viridis_d()+
  theme(legend.position = "right")+
  labs( title  ="Yearly Trend of both cohorts to Disease Outcome",
        x ="Year",
        y = "Number of CVD Outcome",
        caption = "Source: SAIL DATA BANK")

p


#PCA Analysis
#to run a pca anaysis remove the year variabe cos it has nas

cohort_analysis1 <- cohort_analysis1 %>% dplyr::select( -year)


library(factoextra)

cohort_cor <- dplyr :: select_if (cohort_analysis1, is.numeric)
cohort_cor1 <- scale(cohort_cor)

pca_cohort <- prcomp(cohort_cor1, center = TRUE, scale. = TRUE)
summary(pca_cohort)

fviz_pca_var(pca_cohort)
fviz_screeplot(pca_cohort)
evr <- pca_cohort$sdev ^ 2/ sum(pca_cohort$dev^2)
evr_cum <- cumsum(evr)
evr_cum

fviz_pca_ind(pca_cohort, geom = "point")

#correlation
cohort_cor_1 <- dplyr::select_if(cohort_analysis1, is.numeric)

cor_cohort_1 <- cor(cohort_cor_1)

var <- cor_cohort_1

cor <- var %>% kbl (align = c(rep("c", 7), rep("r", 5)), caption = "Table showing correlation")
cor <- cor %>% kable_styling (bootstrap_options = c("stripped", "bordered", "hover", "responsive"))
print(cor)


options(repr.plot.width= 26, repr.plot.height= 28)

g <- ggcorrplot(var, hc.order = TRUE, type ="lower",
                method = "circle", ggtheme =ggplot2::theme_minimal(),
                color = "red")

g
ggplotly(g)


#remove correlated variables

d <-  findCorrelation(var, cutoff = 0.6)
d <- sort(d)
reduced_data = cohort_analysis1[, -c(d)]
print (reduced_data)
cohort_analysis2 = reduced_data

cohort_analysis2$cvd

#-----------from above we not that there's a screwed class imbalance in the dataset


num_rows <-  cohort_analysis2 %>% filter(cohort_analysis2$cvd=="YES")
a <- cohort_analysis2 %>% filter(cohort_analysis2$cvd=="NO")
a <- sample(a[1:nrow(num_rows),]) 
b <- num_rows
cohort_analysis3 <- rbind(a,b)
view(cohort_analysis3)



#check values of new data
sapply (cohort_analysis3, function(cohort_analysis3) sum(is.na(cohort_analysis3)))


sapply (cohort_analysis3, function(cohort_analysis3) length(unique(cohort_analysis3)))


#remove variabes with >2 outcomes
data1 <- cohort_analysis3
data_fil <- data1 %>% 
  select_if(function(x) length(unique(x)) >1)

cohort_analysis3 <- data_fil

#pca analysis

library(factoextra)

cohort_cor2 <- dplyr :: select_if (cohort_analysis3, is.numeric)
cohort_cor_2 <- scale(cohort_cor2)

pca_cohort1 <- prcomp(cohort_cor_2, center = TRUE, scale. = TRUE)
summary(pca_cohort1)

fviz_pca_var(pca_cohort1)
fviz_screeplot(pca_cohort1)
fviz_pca_ind(pca_cohort1, geom = "point")

evr <- pca_cohort$sdev ^ 2/ sum(pca_cohort$dev^2)
evr_cum <- cumsum(evr)
evr_cum

#check for correlation

cohort_cor_1 <- dplyr::select_if(cohort_analysis3, is.numeric)

cor_cohort_1 <- cor(cohort_cor_1)

var2 <- cor_cohort_1

cor1 <- var2 %>% kbl (align = c(rep("c", 7), rep("r", 5)), caption = "Table showing correlation")
cor1 <- cor1 %>% kable_styling (bootstrap_options = c("stripped", "bordered", "hover", "responsive"))
print(cor1)


options(repr.plot.width= 26, repr.plot.height= 28)

a <- ggcorrplot(var2, hc.order = TRUE, type ="lower",
                method = "circle", ggtheme =ggplot2::theme_minimal(),
                color = "red")

a


#remove correlated variables

fo <-  findCorrelation(var2, cutoff = 0.6)
fo <- sort(fo)
reduced_data2 = cohort_analysis3[, -c(fo)]
print (reduced_data2)
cohort_analysis4 = reduced_data2

explanatory <- cohort_analysis4 %>% dplyr::select(-cvd) %>% names()


summary <- cohort_analysis4 %>%
  summary_factorlist("cvd", explanatory, p= TRUE, na_include = TRUE)
print(summary)
table <- summary %>% kbl (align = c(rep("c", 7), rep("r", 5)), caption = "Table showing variables")
table <- table %>% kable_styling (bootstrap_options = c("stripped", "bordered", "hover", "responsive"))
print(table)

#EDA
cohort_analysis4 %>%
  select_if(is.numeric)%>%
  pivot_longer(everything(), names_to= 'key', values_to='value') %>%
  ggplot(aes(value)) +
  facet_wrap(~key, scales = "free") + geom_histogram(bins=10)

cohort_analysis4$cvd
#Analysis

set.seed(123)

#test for statistical significance test to cvd between both cohorts.

cohort_analysis4 <- cohort_analysis4 %>% mutate_if(is.character, as.factor)

mytable <- table(cohort_analysis4$cohort, cohort_analysis4$cvd)
mytable
mytest <- chisq.test(mytable)
mytest

mosaicplot(mytable, col = terrain.colors(length(mytable)))

statistic <-- mytest$statistic
statistic

pvalue <- mytest$p.value


barplot(mytable, main = "Comparison of the Distribution to Both Cohorts to CVD", col = c("yellow","green"))

text(x = 1, max(mytable)+5,
     labels = paste("chi-square stats=", round(mytest$statistic,2)),
     adj = 0, cex = 1.2)

text(x = 2, max(mytable)+5,
     labels = paste("p-value=", round(mytest$p.value,2)),
     adj = 0, cex = 1.2)

#----------------------------------------

#logistic regression

lg_model <- glm(cvd ~ cohort,
                family = binomial(link = 'logit'),
                data = cohort_analysis4)

summary(lg_model)
sjPlot::tab_model(lg_model)


#Model

#Glm

to_take <- floor(0.85 * nrow(cohort_analysis4))

train_idx <- sample(seq_len(nrow(cohort_analysis4)), size = to_take)
df_train <- cohort_analysis4[train_idx, ]
df_test <- cohort_analysis4[-train_idx, ]

nrow(cohort_analysis4)
nrow(df_train)
nrow(df_test)

#GLM

glm_model <- glm(cvd ~., 
                 family =
                   binomial(link = 'logit'),
                 data = df_train
)

summary(glm_model)


vip(glm_model)

step_model <- step(glm_model, trace = FALSE)

summary(step_model)

vip(step_model)

sjPlot::tab_model(glm_model)
sjPlot::tab_model(step_model)


predictions <- predict(glm_model, df_test, type = c("response"))
table(predicted = as.numeric(predictions >0.5), truth = df_test$cvd)

accuracy = (379+335)/ nrow(df_test)*100
accuracy
confusionMatrix(predictions, df_test$cvd)

glm_roc <- roc(cvd~ predictions, data = df_test)
x <- plot.roc(glm_roc, xlim = c(1,0),
              print.auc = TRUE,
              print.thres = TRUE,
              grid = TRUE,
              legacy.axes = TRUE,
              main = 'GLM ROC CURVE FOR PREECLAMPSIA')



#DECISION TREE
getParamSet("classif.rpart")
dt_model <- rpart(cvd~ .,
                  data = df_train,
                  method = "class",
                  control = rpart.control
                  (maxdepth = 30, cp = 0.001, 
                    xval = 10))
printcp(dt_model)

rpart.plot(dt_model, cex = 0.6)

vip(dt_model)
plotcp(dt_model)

fit_pruned <- prune(dt_model, cp= 0.0014)

printcp(fit_pruned)

rpart.plot(fit_pruned, cex = 0.6)

vip(fit_pruned)

#Test model

predict_dt <- predict(dt_model, df_test, type = "class")

accuracy(df_test$cvd, predict_dt)*100
confusionMatrix(predict_dt, df_test$cvd)

#plotting roc curve
dt_roc <- predict(dt_model, df_test, type = 'prob')
dt_curve <- roc(response = as.numeric(df_test$cvd),
                predictor = dt_roc[,1],
                levels = c(1,2))
y <- plot.roc(dt_curve, xlim = c(1,0),
              print.auc = TRUE,
              print.thres = TRUE,
              grid = TRUE,
              legacy.axes = TRUE, 
              main = "DECISION TREES ROC FOR CV PREECLMAPSIA")



#Random forest

train_partition <- createDataPartition(
  cohort_analysis4$cvd,
  p = 0.85,
  list = FALSE,
  times = 1
)

train_data = cohort_analysis4 [train_partition,]

test_data = cohort_analysis4 [-train_partition,]

#check sizes of new subsets

paste(cat(
  "Preeclampsia dataset:", nrow(cohort_analysis4),"samples\n",
  "Training set:", nrow(train_data), "samples\n",
  "Test set:", nrow(test_data), "samples\n"
))

#split predictor(x) from response(y)

x_train = subset(train_data, select = -c(cvd) )
y_train = train_data$cvd

x_test = subset(test_data, select = -c(cvd))
y_test = test_data$cvd




#setting k for cross validation

k = 10

training_controls <- trainControl(
  method = "cv",
  number = k,
  savePredictions = "all",
  classProbs = TRUE
)

bestmtry <- tuneRF(test_data,test_data$cvd,
                   stepFactor =1.2, improve = 0.01,
                   trace = T, plot= T)



#Train in default parameters

rf_default <- randomForest(
  x_train , y_train,
  trControl = training_controls,
  tuneGrid = expand.grid(
    mtry = bestmtry),
  importance = TRUE
)

dev.off()
print(rf_default)

importance(rf_default)

varImpPlot(rf_default)

vip(rf_default)

#confusion matrix
#test model
rf_pred <- predict(rf_default, test_data, type ="class")
confusionMatrix(rf_pred,test_data$cvd)


#ROC CURVE
rf_roc <- predict (rf_default,test_data, type = 'prob')
rf_curve <- roc(response = as.numeric(test_data$cvd),
                predictor = rf_roc[,1],
                levels = c(1,2))
z <- plot.roc(rf_curve, xlim = c(1,0),
              print.auc = TRUE,
              print.thres = TRUE,
              grid = TRUE,
              legacy.axes = TRUE,
              main= 'RANDOM FOREST ROC CURVE FOR CVD')

#PLOT ALL 
plot(x, main = "ROC CURVES", col ="red", lwd =2)
lines(y, col = "blue", lwd = 2)
lines(z, col = "green" , lwd = 2)
legend("bottomright", c("GLM Curve", "DT Curve", " RF Curve "), lty = 1, 
       col = c("red", "blue", "green"), cex = 0.6)



#SURVIVAL ANALYSIS   

pregnancy_cohort <- cohort_all
view(pregnancy_cohort)
pregnancy_cohort<- pregnancy_cohort %>% mutate(time_to_event=(trunc
                                                              (pregnancy_cohort$start_date %--% 
                                                                  pregnancy_cohort$event_dt/
                                                                  days(1))))
pregnancy_cohort<- pregnancy_cohort %>% mutate(event_age=(trunc
                                                          (pregnancy_cohort$wob %--% 
                                                              pregnancy_cohort$event_dt/
                                                              years(1))))


colnames(pregnancy_cohort)[colnames(pregnancy_cohort) == "diagnosis"] <- "cohort"

pregnancy_cohort %>% count(pregnancy_cohort$time_to_event)

pregnancy_cohort<- pregnancy_cohort %>% mutate(event = ifelse
                                               (cvd == "YES", 1, 0))
pregnancy_cohort$event



event_lessthan_five_years <- cut( pregnancy_cohort$time_to_event,
                                  breaks = c(0, 1826, Inf),
                                  labels = c("1", "0"), right = TRUE, include.lowest= TRUE)
event_lessthan_five_years[event_lessthan_five_years == 0] <- NA
pregnancy_cohort <- cbind(pregnancy_cohort, event_lessthan_five_years)



pregnancy_cohort %>% count(pregnancy_cohort$event)


event_lessthan_five_years[event_lessthan_five_years == 0] <- NA

pregnancy_cohort <- na.omit(pregnancy_cohort)

pregnancy_cohort1 <- pregnancy_cohort %>% dplyr::select(event, time_to_event,
                                                        event_age, event_lessthan_five_years,
                                                        diagnosis)

view(pregnancy_cohort1)
#add the variable bloodpressure to the dataframe

sbp <- cohort_analysis1$systolic_blood
bp[bp == 0] <- NA
sbp <- na.omit(bp)
sbp <- sbp[1:nrow(pregnancy_cohort)]
pregnancy_cohort<- cbind(pregnancy_cohort, systolic_bp = sbp)
head(pregnancy_cohort)

dbp <- cohort_analysis1$diastolic_bp
bp[bp == 0] <- NA
dbp <- na.omit(bp)
dbp <- bp[1:nrow(pregnancy_cohort)]
pregnancy_cohort<- cbind(pregnancy_cohort, diastolic_bp = dbp)


#add the variable bmi to the dataframe
bmi <- cohort_analysis1$body_mass_index
bmi[bmi == 0] <- NA
bmi <- na.omit(bmi)
bmi <- bmi[1:nrow(pregnancy_cohort)]
pregnancy_cohort<- cbind(pregnancy_cohort, bmi_index = bmi)
head(pregnancy_cohort)


#add the variable smoker to the dataframe
cs <- cohort_analysis1$cigarette_smoker
cs[cs == 0] <- NA
cs <- na.omit(cs)
cs <- cs[1:nrow(pregnancy_cohort)]
pregnancy_cohort<- cbind(pregnancy_cohort, smoker = cs)

head(pregnancy_cohort)

#add the variable fullblood count to the dataframe
fbc <- cohort_analysis1$full_blood_count_fbc
fbc[fbc == 0] <- NA
fbc <- na.omit(fbc)
fbc <- fbc[1:nrow(pregnancy_cohort)]
pregnancy_cohort<- cbind(pregnancy_cohort, full_blood_count = fbc)

head(pregnancy_cohort)

#add the variable serum cholesterol to the dataframe
serum_protein <- cohort_analysis1$serum_total_protein
serum_protein[serum_protein == 0] <- NA
serum_protein <- na.omit(serum_protein)
serum_protein <- serum_protein[1:nrow(pregnancy_cohort)]
pregnancy_cohort<- cbind(pregnancy_cohort, serum_protein = serum_protein)

head(pregnancy_cohort)

#event analysis, average time to event

surv_cvd <- survfit(Surv(time_to_event, event)~1,
                    data = pregnancy_cohort)
print(surv_cvd)

pregnancy_cohort$event<- ifelse(pregnancy_cohort$time_to_event > 1825, 0, pregnancy_cohort$event)



ggsurvplot(
  fit= surv_fit(Surv(time_to_event, event)~1,
                data= pregnancy_cohort),
  xlab = "Time in days",
  ylab = "Overall survival probability")

#average time to event
print(surv_cvd, print.rmean = TRUE)

#preclampsia and nonpreeclampsia

surv_cvd2 <- survfit(Surv(time_to_event, event)~ cohort,
                     data = pregnancy_cohort)
print(surv_cvd2)

ggsurvplot( surv_cvd2,
            data= pregnancy_cohort,
            legend.labs = c( "Normal", "Preclampsia" ))

print(surv_cvd2, print.rmean = TRUE)

five_year <- summary(surv_cvd2, times=1825)$surv
print(five_year)

#survdifference
sd <- survdiff(Surv(time_to_event, event) ~ 
                 cohort , data = pregnancy_cohort)
1- pchisq(sd$chisq, length(sd$n) - 1)

plot(sd)

observed <- c(1282, 121)
expected <- c(1320.3, 82.7)
names(observed) <- names(expected) <- c("NORMAL", "PRECLAMPSIA")
chisq <- 18.9
df <- 1
pval <- 0.0001

df_counts <- data.frame(cohort = c("NORMAL", "PRECLAMPSIA" ),
                        count= c(observed, expected),
                        type = rep(c("Observed", "Expected"), each =2))

ggplot(df_counts, aes(x = cohort, y=count, fill = type))+
  geom_bar(stat = "identity", position = position_dodge(width = 0.7))+
  scale_fill_manual(values = c("blue", "red"))+
  labs(title = "Survdiff Results", 
       x= "Cohort",
       y = "Count")+
  geom_text(aes(x= 1.5, y = max(observed, expected) +1,
                label = paste("Chi-Square =", round(chisq,2), ", df=", df, ",p =",
                              round(pval, 3))),
            size = 4)+
  theme_bw()+
  theme(plot.title = element_text(hjust = 0.5),
        legend.title = element_blank(),
        axis.text.x = element_text(angle = 45, hjust= 1))
sd

#-----AGE
surv_cvd3 <- survfit(Surv( age, event)~ cohort,
                     data = pregnancy_cohort)
print(surv_cvd3)
print(surv_cvd3, print.rmean = TRUE)


library(knitr)
library(broom)
library(gtsummary)

fit <- coxph(Surv(time_to_event, event)~  cohort + age + systolic_bp + diastolic_bp +
               full_blood_count_fbc + serum_total_protein+ basophill_count+ cigarette_smoker+ birth_details+ red_blood_cell_rbc_count,
             data = pregnancy_cohort) %>%
  gtsummary::tbl_regression(exp = TRUE)

fit

plot(fit)


pregnancy_cohort <- na.omit(pregnancy_cohort)


#add the variable bloodpressure to the dataframe

basophil_countt <- cohort_analysis1$basophil_count
basophil_countt[basophil_countt == 0] <- NA
basophil_countt <- na.omit(basophil_countt)
basophil_countt <- basophil_countt[1:nrow(pregnancy_cohort)]
pregnancy_cohort<- cbind(pregnancy_cohort, basophil_countt = basophil_countt)

head(pregnancy_cohort)

#add the variable bmi to the dataframe
bmi <- cohort_analysis1$body_mass_index
bmi[bmi == 0] <- NA
bmi <- na.omit(bmi)
bmi <- bmi[1:nrow(pregnancy_cohort)]
pregnancy_cohort<- cbind(pregnancy_cohort, bmi_index = bmi)
head(pregnancy_cohort)


#add the variable smoker to the dataframe
cs <- cohort_analysis1$cigarette_smoker
cs[cs == 0] <- NA
cs <- na.omit(cs)
cs <- cs[1:nrow(pregnancy_cohort)]
pregnancy_cohort<- cbind(pregnancy_cohort, cigarette__smoker = cs)

head(pregnancy_cohort)

#add the variable fullblood count to the dataframe
fbc <- cohort_analysis1$full_blood_count_fbc
fbc[fbc == 0] <- NA
fbc <- na.omit(fbc)
fbc <- fbc[1:nrow(pregnancy_cohort)]
pregnancy_cohort<- cbind(pregnancy_cohort, basophill_count = fbc)

head(pregnancy_cohort)

#add the variable serum cholesterol to the dataframe
serum_protein <- cohort_analysis1$serum_total_protein
serum_protein[serum_protein == 0] <- NA
serum_protein <- na.omit(serum_protein)
serum_protein <- serum_protein[1:nrow(pregnancy_cohort)]
pregnancy_cohort<- cbind(pregnancy_cohort, serum_protein = serum_protein)

#add the variable glomerular filtrate rate to the dataframe
gfr <- cohort_analysis1$glomerular_filtration_rate
gfr[gfr == 0] <- NA
gfr <- na.omit(gfr)
gfr <- gfr[1:nrow(pregnancy_cohort)]
pregnancy_cohort<- cbind(pregnancy_cohort, gfr = gfr)

head(pregnancy_cohort)

#event analysis, average time to event

surv_cvd <- survfit(Surv(time_to_event, event)~1,
                    data = pregnancy_cohort)
print(surv_cvd)

ggsurvplot(
  fit= surv_fit(Surv(time_to_event, event)~1,
                data= pregnancy_cohort),
  xlab = "Time in days",
  ylab = "Overall survival probability")

#average time to event
print(surv_cvd, print.rmean = TRUE)

#preclampsia and nonpreeclampsia

surv_cvd2 <- survfit(Surv(time_to_event, event)~ DIAGNOSIS,
                     data = pregnancy_cohort)
print(surv_cvd2)

ggsurvplot( surv_cvd2,
            data= pregnancy_cohort,
            legend.labs = c( "Normal", "Preclampsia" ))

print(surv_cvd2, print.rmean = TRUE)


#survdifference
sd <- survdiff(Surv(time_to_event, event) ~ 
                 DIAGNOSIS, data = pregnancy_cohort)
1- pchisq(sd$chisq, length(sd$n) - 1)


#-----AGE
surv_cvd3 <- survfit(Surv( age, event)~ DIAGNOSIS,
                     data = pregnancy_cohort)
print(surv_cvd3)
print(surv_cvd3, print.rmean = TRUE)


library(knitr)
library(broom)
library(gtsummary)

fit <- coxph(Surv(time_to_event, event)~  cohort + age + blood_pressure + fbc+
               fbc + serum_protein + gfr+ smoker+ bmi_index ,
             data = pregnancy_cohort) %>%
  gtsummary::tbl_regression(exp = TRUE)

fit
plot(fit)

