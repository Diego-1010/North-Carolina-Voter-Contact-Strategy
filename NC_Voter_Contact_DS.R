#Load Data and Libraries and take a look at the data
NC_Audience <- read.table("nc_cd2_vf.csv", sep = ",", header = TRUE, quote = "\"", stringsAsFactors = FALSE)
library(tidyverse)

names(NC_Audience)
summary(NC_Audience)

#Changing some Columns to numeric 
NC_Audience <- NC_Audience %>%
  mutate(VSD_N = case_when(
    voter_status_desc == "ACTIVE" ~ 1,    
    voter_status_desc == "INACTIVE" ~ 2,
    voter_status_desc == "DENIED" ~ 3,    
    voter_status_desc == "TEMPORARY" ~ 4,
    TRUE ~ NA_real_                 
  ))

NC_Audience <- NC_Audience %>%
  mutate(GC_N = case_when(
    gender_code == "M" ~ 1,
    gender_code == "F" ~ 2,
    gender_code == "U" ~ 3,
    gender_code == " " ~ 4,
    TRUE ~ NA_real_ 
  ))

NC_Audience <- NC_Audience %>% 
  mutate(Party_N = case_when(
    party_cd == "DEM" ~ 1,  
    party_cd == "REP" ~ 2,   
    party_cd == "UNA" ~ 3,   
    party_cd == "GRE" ~ 4,  
    party_cd == "LIB" ~ 5,  
    party_cd == "NLB" ~ 6,   
    TRUE ~ NA_real_  
  ))

#Filter for GOTV for Trump/Republicans
mean_turnout <- mean(NC_Audience$turnout, na.rm = TRUE)
sd_turnout <- sd(NC_Audience$turnout, na.rm = TRUE)
upper_bound_turnout <- mean_turnout + sd_turnout

ggplot(NC_Audience, aes(x = turnout)) + 
  geom_histogram(fill = "red", color = "black", bins = 30) +  
  geom_vline(aes(xintercept = mean_turnout), color = "green", linetype = "dashed", size = 1) +
  geom_vline(aes(xintercept = mean_turnout + sd_turnout), color = "skyblue", linetype = "dashed", size = 1) +  
  geom_vline(aes(xintercept = mean_turnout - sd_turnout), color = "skyblue", linetype = "dotted", size = 1) + 
  ggtitle("Turnout for North Carolina Voters") + 
  xlab("Turnout Percantage") + 
  ylab("Count") 
summary(NC_Audience$turnout) 
print(sd_turnout)

#Trim the voters to those who are below the mean but are above one standard deviation 
NC_turnout <- NC_Audience %>% 
  filter(turnout >= 0.65)

NC_turnout <- NC_turnout %>% 
  filter(turnout <= 0.75)

#More trimming

NC_GOP_Rep <- NC_turnout %>% 
  filter(p_gop >= 0.40)

NC_status <- NC_GOP_Rep %>% 
  filter(VSD_N %in% c(1))

NC_party <- NC_status %>% 
  filter(Party_N == 2)


#filter out those that are more persuadable
NC_main_filter <- NC_party %>%
  filter(persuadability >= 0.39)

mean_persuadability <- mean(NC_Audience$persuadability, na.rm = TRUE)
sd_persuadability <- sd(NC_Audience$persuadability, na.rm = TRUE)
upper_bound_persuadability <- mean_persuadability + sd_persuadability

#Permeability  

ggplot(NC_Audience, aes(x = persuadability)) +
  geom_histogram(fill = "red", color = "black", bins = 30) + 
  geom_vline(aes(xintercept = mean_persuadability), color = "green", linetype = "dashed", size = 1) +
  geom_vline(aes(xintercept = mean_persuadability + sd_persuadability), color = "skyblue", linetype = "dashed", size = 1) +  
  geom_vline(aes(xintercept = mean_persuadability - sd_persuadability), color = "skyblue", linetype = "dotted", size = 1) + 
  ggtitle("Persuadability for North Carolina Voters") + 
  xlab("Persuadability Percantage") + 
  ylab("Count") 

summary(NC_Audience$persuadability)
print(sd_persuadability)

#Permeability Filters 

NC_per_filter <- NC_Audience %>%
  filter(persuadability >= 0.39)

NC_status <- NC_per_filter %>% 
  filter(VSD_N %in% c(1))

#GOP probability 

summary(NC_Audience$p_gop)

sd(NC_Audience$p_gop, na.rm = TRUE)

NC_GOP_Rep_2 <- NC_status %>% 
  filter(p_gop <= 0.67)

NC_GOP_Rep_2 <- NC_GOP_Rep_2 %>% 
  filter(p_gop >= 0.13)

#Target and persuade women/females
NC_Gender_filter <- NC_GOP_Rep_2 %>% 
  filter(GC_N == 2)

#rounding out the budget and randomly sampling unaffliated voters 
NC_Gender_MAN_filter <- NC_GOP_Rep_2 %>% 
  filter(GC_N == 1)

NC_Gender_MAN_filter <- NC_Gender_MAN_filter %>% 
  filter(Party_N %in% c(1))

set.seed(123) 
NC_Gender_MAN_sample <- NC_Gender_MAN_filter %>% 
  sample_n(196)
