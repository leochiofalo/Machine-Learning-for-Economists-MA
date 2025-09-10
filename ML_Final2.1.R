#################################################################################
#################################################################################
#################################################################################
#Machine Learning - Self-Censorship in political party support
#Vinzent Bosshard, Isaak Ludi, Leo Chiofalo 
#################################################################################
#################################################################################
#################################################################################



######################################################
######################################################
#Preparation
######################################################

#remove Data
rm(list = ls())

#load Packages
if (!requireNamespace("pacman", quietly = TRUE)) install.packages("pacman")

suppressPackageStartupMessages(
  pacman::p_load(
    haven, foreign, dplyr, randomForest, readxl, writexl, caret, ggplot2, tidyr,
    character.only = FALSE
  )
)


#Working Directory
#setwd("C:/Users/vb21k044/Desktop/Final_Machine_Learning")
setwd("C:/Users/lc20t055/Desktop/OneDrive_1_8-21-2025")


#Download Data
Afro_BM_6 <- read.spss("Afro_BM_6.sav", to.data.frame = TRUE, use.value.labels = FALSE)
ruling_party <- read.csv("African_Ruling_Parties.csv", 
                         header = FALSE,        # no header in your data
                         stringsAsFactors = FALSE, 
                         strip.white = TRUE)
Excel_Question <- read_excel("Important_Questions.xlsx")

################################################################################################################################################################################################



######################################################
######################################################
#1.
#Data Preparation
######################################################


###############################
#Afrobarometer
################################

#Give real names
Afro_BM_6 <- Afro_BM_6 %>%
  mutate(COUNTRY = recode(COUNTRY,
                          `1` = "Algeria",
                          `2` = "Benin",
                          `3` = "Botswana",
                          `4` = "Burkina Faso",
                          `5` = "Burundi",
                          `6` = "Cameroon",
                          `7` = "Cape Verde",
                          `8` = "Cote d'Ivoire",
                          `9` = "Egypt",
                          `10` = "Gabon",
                          `11` = "Ghana",
                          `12` = "Guinea",
                          `13` = "Kenya",
                          `14` = "Lesotho",
                          `15` = "Liberia",
                          `16` = "Madagascar",
                          `17` = "Malawi",
                          `18` = "Mali",
                          `19` = "Mauritius",
                          `20` = "Morocco",
                          `21` = "Mozambique",
                          `22` = "Namibia",
                          `23` = "Niger",
                          `24` = "Nigeria",
                          `25` = "São Tomé and Príncipe",
                          `26` = "Senegal",
                          `27` = "Sierra Leone",
                          `28` = "South Africa",
                          `29` = "Sudan",
                          `30` = "Swaziland",
                          `31` = "Tanzania",
                          `32` = "Togo",
                          `33` = "Tunisia",
                          `34` = "Uganda",
                          `35` = "Zambia",
                          `36` = "Zimbabwe"
  ))



################################
#Ruling Party Dataset
################################

#col names
colnames(ruling_party) <- c("ID", "Party", "Ruling")
ruling_party <- ruling_party[-1,]

#add other answers
new_rows <- data.frame(
  ID = c(9995, 9997, 9998, 9999, -1),
  Party = c("Other", "Would Not Vote", "Refused to Answer", "Do not know", "Missing"),
  Ruling = c(0, 2, 3, 4, 5),
  stringsAsFactors = FALSE
)

#merge
ruling_party <- rbind(ruling_party, new_rows)

#Thus:
#0 Opposition
#1 Ruling
#2 Not Vote
#3 Refusal
#4 Don't Know
#5 Missing


################################
#Add the 5 numbers to the Afrobarometer
################################

#converting to numeric
Afro_BM_6$Q99 <- as.numeric(Afro_BM_6$Q99)
ruling_party$ID <- as.numeric(ruling_party$ID)
ruling_party <- na.omit(ruling_party)

#Adding
Afro_BM_6 <- Afro_BM_6 %>%
  left_join(ruling_party, by = c("Q99" = "ID"))

#Not all numbers in the Afro_BM_6 are actually part of the legend, resulting in NA's. 
unique(Afro_BM_6$Ruling)
sum(is.na(Afro_BM_6$Ruling))

#Further Analysis
na_data <- Afro_BM_6[is.na(Afro_BM_6$Ruling),]
na_data
#"99" is assumed == "Don't Know"
Afro_BM_6$Ruling[Afro_BM_6$Q99 == 99] <- 4
#Some parties are missing from the excel; but since all ruling parties are covered, we can just count these towards opposition
#Convert all NAs to oposition
Afro_BM_6$Ruling[is.na(Afro_BM_6$Ruling)] <- 0
#Since there are some coalition governments, there are actually more ruling parties than countries
length(unique(Afro_BM_6$COUNTRY)) #36 countries
sum(ruling_party$Ruling == 1, na.rm = TRUE) #38 countries


################################
#Delete Unnecessary Variables
################################

rm("new_rows", "na_data", "ruling_party")
################################################################################################################################################################################################



######################################################
######################################################
#2
#Keep Only Important Variables
######################################################


################################
#Drop Egypt and Swaziland (Eswatini)
################################

Afro_BM_6 <- Afro_BM_6[!Afro_BM_6$COUNTRY %in% c("Egypt", "Swaziland"),]


################################
#Keep only Variables marked "important"
################################

#Convert Questions marked as relevant in Excel
Relevant_Questions_ALL <- data.frame(Relevant_Questions_ALL = unique(Excel_Question$`Important Final`))

#Some Variables used for creation of other variables are added (not used in RF)
extras <- c("Ruling","COUNTRY","Q110F","Q99","Q100", "Q116")

#Merge
Relevant_Questions_ALL <- rbind(
  Relevant_Questions_ALL,
  data.frame(Relevant_Questions_ALL = extras, stringsAsFactors = FALSE)
)

#Filter the Afrobarometer for these important questions
AB_subset <- Afro_BM_6[, colnames(Afro_BM_6) %in% Relevant_Questions_ALL$Relevant_Questions_ALL]


################################
#Keep only Questions with Variance >5%
################################

# Function to compute variation
percent_unique <- function(x) {
  max_prop <- max(table(x)) / length(x)
  variation <- 1 - max_prop  
  return(variation)
}

# Apply to all columns
variation_vec <- sapply(AB_subset, percent_unique)

# Keep columns with at least 5% variation
AB_subset <- AB_subset[, variation_vec >= 0.05]

#### 2 Variables are deleted

################################
#Delete Unnecessary Variables
################################

rm("percent_unique", "variation_vec","Excel_Question","Relevant_Questions_ALL", "extras")
################################################################################################################################################################################################
   


######################################################
######################################################
#3
#Creating missing variables deemed important in the paper
######################################################


################################
#Ethnic Group percentage
################################

AB_subset <- AB_subset %>%
  group_by(COUNTRY, Q87) %>%
  mutate(ethnicity_count = n()) %>%       
  group_by(COUNTRY) %>%
  mutate(country_total = n(),            
         ethnicity_share = ethnicity_count / country_total) %>%  
  ungroup() %>%
  select(-ethnicity_count, -country_total)  


################################
#Language Group percentage
################################

AB_subset <- AB_subset %>%
  group_by(COUNTRY, Q2) %>%
  mutate(language_count = n()) %>%      
  group_by(COUNTRY) %>%
  mutate(country_total = n(),         
         language_share = language_count / country_total) %>%  
  ungroup() %>%
  select(-language_count, -country_total)  


################################
#Interview language match
################################

#Add Variable
AB_subset$language_match <- ifelse(AB_subset$Q2 == AB_subset$Q116, 1, 0)


################################
#Ethnic minority (<10%)
################################

AB_subset$minority <- ifelse(AB_subset$ethnicity_share < 0.1, 1, 0)

################################
#Muslim
################################
table(AB_subset$Q98A)

AB_subset$Muslim <- cut(AB_subset$Q98A,
                        breaks = c(-1, 18, 24, 9999),
                        labels = c(0, 1, 0),
                        right = FALSE)

################################
#Christian
################################
table(AB_subset$Q98A)

AB_subset$Christian <- cut(AB_subset$Q98A,
                        breaks = c(-1, 1, 18, 9999),
                        labels = c(0, 1, 0),
                        right = FALSE)

################################################################################################################################################################################################



######################################################
######################################################
#Separating Polluted and Clean Data
#####################################################
#Following Variables are of deemed relevant for Pollution:
#Q110F: Perceived Honesty of respondent
#Q99/Ruling: Refused to Answer Ruling Question
#Either: No Ethnic discrimination (Q88A) or a language match with interviewer (language_match)
#Community dominated by single party (Q87 = Community)
#Q100: Sponsorship



################################
#1. Q100:   Sponsorship
################################

AB_subset$Criteria_Sponsorship <- ifelse(AB_subset$Q100 %in% c(0, 1, 2, 3, 4, 5, 6, 9, 10, 95, 99), 1, 0)
sum(AB_subset$Criteria_Sponsorship)


################################
#2. Q110F: Was respondent honest
################################

AB_subset$Criteria_Honest <- ifelse(AB_subset$Q110F == 1, 1, 0)
sum(AB_subset$Criteria_Honest)


################################
#3. Q99/Ruling: Refused to answer
################################

AB_subset$Criteria_Answer_Ruling_exists <- ifelse(AB_subset$Ruling %in% c(0, 1, 2, 4, 5), 1, 0)
sum(AB_subset$Criteria_Answer_Ruling_exists)
#Missing will be removed in a later step so 5 = Missing can be ignored


################################
#4 Either:  No Ethnic discrimination (Q88A) or a language match with interviewer (language_match)
################################

AB_subset$Criteria_No_dis_or_lang_match <- ifelse(
  AB_subset$language_match == 1 | AB_subset$Q88A %in% c(0, 1),
  1, 0
)


################################
#5 Community dominated by single party (Q87 = Community)
################################

#Add size of community
AB_subset <- AB_subset %>%
  group_by(Q87) %>%
  mutate(
    Community_size = n()
  ) %>%
  ungroup()

#Add share of own party in community.
AB_subset <- AB_subset %>%
  group_by(Q87, Ruling) %>%
  mutate(party_count = n()) %>%       # Count how many of this ethnicity in this country
  group_by(Q87) %>%
  mutate(party_total = n(),             # Count total people in this country
         party_share_in_community = party_count / party_total) %>%  # Proportion
  ungroup() %>%
  select(-party_count, -party_total)  # Clean up temporary columns

#Add share of biggest party
AB_subset <- AB_subset %>%
  group_by(Q87) %>%
  mutate(max_party_share_in_community = max(party_share_in_community, na.rm = TRUE)) %>%
  ungroup()

#Definition: for polluted you have to be in community with more than 20 members that have a max share of more than 80%
AB_subset <- AB_subset %>%
  mutate(Criteria_Party_Domination = if_else(
    max_party_share_in_community < 0.80 | Community_size < 20,
    1,
    0
  ))

table(AB_subset$Criteria_Party_Domination)


################################
#Now create a Variable indicating if clean or polluted
################################

AB_subset <- AB_subset %>%
  mutate(Clean_Data = if_else(Criteria_Honest == 1 & Criteria_Answer_Ruling_exists == 1 & Criteria_No_dis_or_lang_match == 1 & Criteria_Party_Domination == 1 & Criteria_Sponsorship == 1, 1, 0))

sum(AB_subset$Clean_Data == 1)
sum(AB_subset$Clean_Data == 0)

#Deleting Variables
AB_subset <- AB_subset[, !(names(AB_subset) %in% c("Criteria_Answer_Ruling_exists", "Criteria_Honest", "Criteria_No_dis_or_lang_match", 
                                                   "Criteria_Party_Domination", "Criteria_Sponsorship","party_share_in_community","max_party_share_in_community",
                                                   "Community_size", "Q2","Q103","Q110F","Q100", "Q87","Q99", "Q98A", "Q116"))]


################################################################################################################################################################################################



######################################################
######################################################
#Machine Learning 1: with everything as XXX
#####################################################


# ------> Continue with Other File Here
#         Depending on if you want wiht numeric or with as factor




################################
#Data Preparation for Machine Learning
#Convert to factors and replace all -1 with NA, remove NA for dependent variable
################################

# Replace 5 with NA (5 = "Missing")
AB_subset$Ruling[AB_subset$Ruling == 5] <- NA

# Replace -1 with NA (-1 = "Missing")
AB_subset[AB_subset == -1] <- NA

#Remove NAs in dependent variable as impute does not work otherwise
AB_subset <- AB_subset[!is.na(AB_subset$Ruling), ]

# Check number of NAs
sum(is.na(AB_subset))

#make dependent to factor and renaming
AB_subset$Ruling <- as.factor(AB_subset$Ruling)
AB_subset$Ruling <- recode(
  AB_subset$Ruling,
  `0` = "Opposition",
  `1` = "Ruling",
  `2` = "Not Vote",
  `3` = "Refuse to answer",
  `4` = "Don't know",
  `5` = "Missing"
    )

#make COUNTRY to factor
AB_subset$COUNTRY <- as.factor(AB_subset$COUNTRY)



################################
#Impute NAs
################################

#As the Dataset is to big we need to split it into to parts as the command doesn't work otherwise

# #split in half
set.seed(666) 
n <- nrow(AB_subset)
half <- floor(n / 2)

# Randomly choose which rows go into the first half
idx <- sample(n, half)

first_half  <- AB_subset[idx, ]
second_half <- AB_subset[-idx, ]


#set seed for replication
set.seed(42)

#impute NAs
imputed_part1 <- rfImpute(Ruling ~ . - COUNTRY, data = first_half, ntree = 100, iter = 4)

# ntree      OOB      1      2      3      4      5
# 100:  49.64% 42.55% 26.69% 87.60% 78.87% 84.10%
#   ntree      OOB      1      2      3      4      5
# 100:  49.88% 42.99% 27.23% 85.49% 79.83% 83.56%
#   ntree      OOB      1      2      3      4      5
# 100:  49.42% 42.26% 26.51% 85.34% 79.55% 84.23%
#   ntree      OOB      1      2      3      4      5
# 100:  49.28% 42.09% 26.67% 85.65% 78.53% 83.91%


imputed_part2 <- rfImpute(Ruling ~ . - COUNTRY, data = second_half, ntree = 100, iter = 4)

# ntree      OOB      1      2      3      4      5
# 100:  48.79% 41.35% 25.47% 88.08% 79.74% 86.33%
#   ntree      OOB      1      2      3      4      5
# 100:  48.65% 41.15% 24.92% 88.30% 81.09% 85.97%
#   ntree      OOB      1      2      3      4      5
# 100:  49.15% 41.58% 25.83% 88.78% 80.18% 86.76%
#   ntree      OOB      1      2      3      4      5
# 100:  49.02% 41.48% 25.50% 88.13% 80.78% 86.80%

#Put back together
Ab_Subset_imputed <- rbind(imputed_part1, imputed_part2)

#keep secure version
Z_Sicherung_Impute <- Ab_Subset_imputed


################################
#Check NAs
################################

#Check data
sum(Ab_Subset_imputed == -1, na.rm = TRUE)
sum(is.na(AB_subset))
sum(is.na(Ab_Subset_imputed))
#So ALL NAs were replaced

##keep only necessary data
AB_Subset <- Ab_Subset_imputed

#Remove Data
rm(first_half,second_half, imputed_part1, imputed_part2,half, n, idx, Ab_Subset_imputed, AB_subset)

################################################################################################################################################################################################



######################################################
######################################################
#Find most efficient Machine Learning
#####################################################


################################
#For Machine Learning we only use the Clean data, so split the data
################################

#split data
Clean_Data <- AB_Subset[AB_Subset$Clean_Data == 1, ]
Polluted_Data <- AB_Subset[AB_Subset$Clean_Data == 0, ]


################################
#Split Data into a real Training Data and a Test data
################################

#set seed for replication
set.seed(494)

# Split data: 70% train / 30% test
train_index <- createDataPartition(Clean_Data$Ruling, p = 0.7, list = FALSE)
Train_Data <- Clean_Data[train_index, ]
Test_Data  <- Clean_Data[-train_index, ]


################################
#Find efficient amount of mtrys
################################

#No Observations in Class 3, as you do not qualify for "Clean" if there is a 3
table(Train_Data$Ruling)  # See class frequencies
levels(Train_Data$Ruling) # See all levels (including unused)

#Thus we remove the class 3
Train_Data$Ruling <- droplevels(Train_Data$Ruling)


# Set Seed for Replication
set.seed(3434)

#Mtry
system.time({
  best_mtry <- tuneRF(
    x = Train_Data[, -which(names(Train_Data) == "Ruling")],
    y = Train_Data$Ruling,
    stepFactor = 1.5,        # How much to increase/decrease mtry per step
    improve = 0.01,          # Minimum OOB error improvement to continue
    ntreeTry = 400,          # Trees per mtry test
    trace = TRUE,            # Print progress
    plot = TRUE              # Plot OOB error vs. mtry
  )
})

# mtry = 11  OOB error = 43.68% 
# Searching left ...
# mtry = 8 	OOB error = 43.91% 
# -0.005298891 0.01 
# Searching right ...
# mtry = 16 	OOB error = 42.69% 
# 0.02252028 0.01 
# mtry = 24 	OOB error = 42.06% 
# 0.01490767 0.01 
# mtry = 36 	OOB error = 41.91% 



################################
#Find efficient amount of Trees
################################

# Set Seed for Replication
set.seed(454)

#Let the ML run with many many trees
system.time({
  rf_model <- randomForest(
    Ruling ~ . - COUNTRY,
    data = Train_Data,
    ntree = 500,
    mtry = 36,              
    importance = TRUE
  )
})

#Plot of OOB-Error-Rate vs. NTrees
plot(rf_model, main = "OOB-Error vs. NTrees")

#The results don't seem to improve anymore in the vicinity of 400 trees


################################
#Remove unnecessary Data
################################

rm(rf_model, best_mtry, train_index)

################################################################################################################################################################################################



######################################################
######################################################
#Random Forest
#####################################################



################################
#Run Random Forest
################################

#Optimal amount of Trees: 400
#Optimal amount of Splits: 36

################# Optimal Model ##################

#set seed
set.seed(333)

#run random forest
rf_model <- randomForest(Ruling ~ . - COUNTRY, data = Train_Data, ntree = 400, mtry = 36)

# OOB error (automatically computed)
#Confusion Matrix
#Linke spalte zeigt Real, erste reihe zeigt predicted
print(rf_model)


#            OOB estimate of  error rate: 45.2%
# Confusion matrix:
#   Opposition Ruling Not Vote Don't know class.error
# Opposition       3230   1704       84        117   0.3709834
# Ruling           1401   3812       63        140   0.2961595
# Not Vote          542    401      222         98   0.8242280
# Don't know        691    928       81        312   0.8449304

#Not Vote and Dont know perform poorly




################################
# Evaluate test accuracy
################################
# Predict on test set
pred <- predict(rf_model, newdata = Test_Data)

#Run on Test set
confusionMatrix(pred, Test_Data$Ruling)


#                 Reference
# Prediction         Opposition Ruling Not Vote Refuse to answer Don't know
#   Opposition             1412    597      223                0        290
#   Ruling                  705   1653      184                0        398
#   Not Vote                 42     20       99                0         35
#   Refuse to answer          0      0        0                0          0
#   Don't know               41     50       34                0        138
# 
# Overall Statistics
# 
# Accuracy : 0.5577          
# 95% CI : (0.5449, 0.5704)
# No Information Rate : 0.3918          
# P-Value [Acc > NIR] : < 2.2e-16       
# 
# Kappa : 0.3064          
# 
# Mcnemar's Test P-Value : NA              
# 
# Statistics by Class:
# 
#                      Class: Opposition Class: Ruling Class: Not Vote Class: Refuse to answer Class: Don't know
# Sensitivity                     0.6418        0.7125         0.18333                      NA           0.16028
# Specificity                     0.7017        0.6426         0.98197                       1           0.97530
# Pos Pred Value                  0.5599        0.5622         0.50510                      NA           0.52471
# Neg Pred Value                  0.7682        0.7762         0.92297                      NA           0.87222
# Prevalence                      0.3716        0.3918         0.09120                       0           0.14541
# Detection Rate                  0.2385        0.2792         0.01672                       0           0.02331
# Detection Prevalence            0.4259        0.4965         0.03310                       0           0.04442
# Balanced Accuracy               0.6718        0.6775         0.58265                      NA           0.56779




#Importance Matrix
importance_df <- importance(rf_model, type = 2)
importance_ranked <- as.data.frame(importance_df)
importance_ranked$Variable <- rownames(importance_ranked)
importance_ranked <- importance_ranked[order(-importance_ranked$MeanDecreaseGini), ]

# View top variables
head(importance_ranked, 10)  # Top 10

# MeanDecreaseGini        Variable
# ethnicity_share         272.4491 ethnicity_share
# language_share          268.1075  language_share
# Q1                      229.2180              Q1
# Q4A                     203.0433             Q4A
# Q113                    198.9816            Q113
# Q60PT3                  184.0718          Q60PT3
# Q60PT2                  182.4962          Q60PT2
# Q54                     173.5782             Q54
# Q60PT1                  162.3437          Q60PT1
# ADULT_CT                142.4221        ADULT_CT




################################
#Now predict the polluted Data with the random forest created with clean data
################################



#predict
pred_optimal_polluted <- predict(rf_model, newdata = Polluted_Data)
pred_optimal_clean <- predict(rf_model, newdata = Clean_Data)

#Create New Dataset
Polluted_Data_with_Predictions <- Polluted_Data
# Add predictions as a new column
Polluted_Data_with_Predictions$Predicted_Ruling <- pred_optimal_polluted

#Create New Dataset
Clean_Data_with_Predictions <- Clean_Data
# Add predictions as a new column
Clean_Data_with_Predictions$Predicted_Ruling <- pred_optimal_clean


################################
#Remove unnecessary data, and safe as excel
################################

#Save as Excel
#Training Data
write_xlsx(Polluted_Data_with_Predictions, "Polluted_Data_with_Predictions.xlsx")

#Test Data
write_xlsx(Clean_Data_with_Predictions, "Clean_Data_with_Predictions.xlsx")


############################################### Make Results Plot ####################################################################################################################################


#remove Data
rm(list = ls())


#Download Data
v_dem <- read.csv("vdem_filtered.csv")
clean_data_numeric <- read_excel("Clean_Data_with_Predictions.xlsx")
polluted_data_numeric <- read_excel("Polluted_Data_with_Predictions.xlsx")

#
#With Numeric Data
#
################################################################################################################################################################################################


######################################################
######################################################
#1.
#Data Preparation
######################################################


###############################
#Create Combined Data
###############################

#add indicator row
clean_data_numeric$Source <- "Clean"
polluted_data_numeric$Source <- "Polluted"


#make names clear
clean_data_numeric$Ruling <- recode(clean_data_numeric$Ruling,
                                    `0` = "Opposition",
                                    `1` = "Ruling",
                                    `2` = "Not_Vote",
                                    `3` = "Refusal",
                                    `4` = "Dont_Know",
                                    `5` = "Missing")

polluted_data_numeric$Ruling <- recode(polluted_data_numeric$Ruling,
                                       `0` = "Opposition",
                                       `1` = "Ruling",
                                       `2` = "Not_Vote",
                                       `3` = "Refusal",
                                       `4` = "Dont_Know",
                                       `5` = "Missing")

#summary
sort(table(polluted_data_numeric$Ruling), decreasing = TRUE)
sort(table(polluted_data_numeric$Predicted_Ruling), decreasing = TRUE)

sort(table(clean_data_numeric$Ruling), decreasing = TRUE)
sort(table(clean_data_numeric$Predicted_Ruling), decreasing = TRUE)


#combine data
combined_data_numeric <- rbind(clean_data_numeric, polluted_data_numeric)

#remove unnecessary data
rm(test_data_numeric, train_data_numeric, clean_data_numeric, polluted_data_numeric )

###############################
#test

# 1. Count per COUNTRY and Ruling
ruling_counts <- combined_data_numeric %>%
  group_by(COUNTRY, Ruling) %>%
  summarise(Ruling_Count = n(), .groups = "drop")

# 2. Count per COUNTRY and Predicted_Ruling
prediction_counts <- combined_data_numeric %>%
  group_by(COUNTRY, Predicted_Ruling) %>%
  summarise(Prediction_Count = n(), .groups = "drop")

# 3. Pivot both to wide format
ruling_wide <- ruling_counts %>%
  pivot_wider(names_from = Ruling, values_from = Ruling_Count, names_prefix = "Ruling_")

prediction_wide <- prediction_counts %>%
  pivot_wider(names_from = Predicted_Ruling, values_from = Prediction_Count, names_prefix = "Pred_")

# 4. Join both summaries
summary_by_country <- full_join(ruling_wide, prediction_wide, by = "COUNTRY")

#remove unnecessary data
rm(ruling_counts, prediction_counts, ruling_wide, prediction_wide)

#Add variables

## Ruling difference predicted vs raw
summary_by_country$Ruling_Difference <-  summary_by_country$Pred_Ruling - summary_by_country$Ruling_Ruling 

## Opposition difference predicted vs raw
summary_by_country$Opposition_Difference <- summary_by_country$Pred_Opposition- summary_by_country$Ruling_Opposition


###############################
#Add Democracy Index from V-Dem
################################
matching_countries <- summary_by_country$COUNTRY %in% v_dem$country_name
num_matches <- sum(matching_countries)
num_matches

#which do not match
non_matching_countries <- summary_by_country$COUNTRY[!matching_countries]
non_matching_countries

#Change names to match
v_dem$country_name[v_dem$country_name == "Ivory Coast"] <- "Cote d'Ivoire"
v_dem$country_name[v_dem$country_name == "Sao Tome and Principe"] <- "São Tomé and Príncipe"

#Add democracy Index
summary_by_country <- left_join(summary_by_country, v_dem[, c("country_name", "v2x_polyarchy")],
                                by = c("COUNTRY" = "country_name"))  

###############################
###############################


###############################
#Create Aggregate Data
###############################

#Create Template
Aggregate_Data_numeric <- as.data.frame(table(combined_data_numeric$COUNTRY))

#Give Names
colnames(Aggregate_Data_numeric) <- c("COUNTRY", "N")

#Add Answers and Predictions
vote_labels <- c("Opposition", "Ruling", "Not_Vote", "Refusal", "Dont_Know")

# === For REAL votes (Ruling column) ===
# Count each label by COUNTRY
real_votes <- combined_data_numeric %>%
  filter(Ruling %in% vote_labels) %>%
  group_by(COUNTRY, Ruling) %>%
  summarise(Count = n(), .groups = "drop") %>%
  tidyr::pivot_wider(names_from = Ruling, values_from = Count, names_prefix = "Real_", values_fill = 0)

# === For PREDICTED votes (Predicted_Ruling column) ===
pred_votes <- combined_data_numeric %>%
  filter(Predicted_Ruling %in% vote_labels) %>%
  group_by(COUNTRY, Predicted_Ruling) %>%
  summarise(Count = n(), .groups = "drop") %>%
  tidyr::pivot_wider(names_from = Predicted_Ruling, values_from = Count, names_prefix = "Pred_", values_fill = 0)

# === Merge everything into Aggregate_Data ===
Aggregate_Data_numeric <- Aggregate_Data_numeric %>%
  left_join(real_votes, by = "COUNTRY") %>%
  left_join(pred_votes, by = "COUNTRY")

# Optional: Replace NAs with 0 (in case some categories don't exist in some countries)
Aggregate_Data_numeric[is.na(Aggregate_Data_numeric)] <- 0

#check results
total_real_votes <- sum(Aggregate_Data_numeric[ , startsWith(names(Aggregate_Data_numeric), "Real_")])
total_real_votes

total_pred_votes <- sum(Aggregate_Data_numeric[ , startsWith(names(Aggregate_Data_numeric), "Pred_")])
total_pred_votes


#Delete unnecessary variables
rm(total_pred_votes, total_real_votes, vote_labels, pred_votes, real_votes)

#Add democracy Index
Aggregate_Data_numeric <- left_join(Aggregate_Data_numeric, v_dem[, c("country_name", "v2x_polyarchy")],
                                    by = c("COUNTRY" = "country_name"))



################################################################################################################################################################################################
######################################################
######################################################
#2.
#Make some first analysis
######################################################

###############################
#Recreate Figure 8: switch from saying opposition to real opposition
################################

#How many people vote opposition even tough not saying that they vote opposition
#If Minus then they are lying to act as if they like leading party/ruler

# The percentages of “Don’t know” and “No vote” are not included for the country-level analysis. 
# Assumption: those who say they would not vote will actually not vote, and individuals who truthfully state they don’t know should be
# balanced between voting for the ruling party or an opposition party, canceling
#each other out -> these respondents are set aside, though they do likely lean one way or the other depending on the country.

#Create raw and adjusted vote shares
Aggregate_Data_numeric$Real_N <- Aggregate_Data_numeric$Real_Ruling + Aggregate_Data_numeric$Real_Opposition
Aggregate_Data_numeric$Pred_N <- Aggregate_Data_numeric$Pred_Ruling + Aggregate_Data_numeric$Pred_Opposition


Aggregate_Data_numeric$Real_Share_Ruling <- Aggregate_Data_numeric$Real_Ruling / Aggregate_Data_numeric$Real_N
Aggregate_Data_numeric$Pred_Share_Ruling <- Aggregate_Data_numeric$Pred_Ruling / Aggregate_Data_numeric$Pred_N

Aggregate_Data_numeric$Real_Share_Opps <- Aggregate_Data_numeric$Real_Opposition / Aggregate_Data_numeric$Real_N
Aggregate_Data_numeric$Pred_Share_Opps <- Aggregate_Data_numeric$Pred_Opposition / Aggregate_Data_numeric$Pred_N

#Vote Swing
Aggregate_Data_numeric$Vote_Swing_Ruling_Opps<- ((Aggregate_Data_numeric$Pred_Share_Ruling - Aggregate_Data_numeric$Pred_Share_Opps) - (Aggregate_Data_numeric$Real_Share_Ruling - Aggregate_Data_numeric$Real_Share_Opps)) * 100



# Optional: order countries by difference for better visualization
Aggregate_Data_numeric$COUNTRY <- factor(Aggregate_Data_numeric$COUNTRY,
                                         levels = Aggregate_Data_numeric$COUNTRY[order(Aggregate_Data_numeric$Vote_Swing_Ruling_Opps)])

# Reorder COUNTRY factor levels by v2x_polyarchy (descending)
Aggregate_Data_numeric$COUNTRY <- factor(
  Aggregate_Data_numeric$COUNTRY,
  levels = Aggregate_Data_numeric$COUNTRY[order(Aggregate_Data_numeric$v2x_polyarchy)]
)


# Create the plot
ggplot(Aggregate_Data_numeric, aes(x = Vote_Swing_Ruling_Opps, y = COUNTRY, fill = v2x_polyarchy)) +
  geom_col() +
  scale_fill_gradient(
    low = "red", high = "blue", 
    name = "Electoral\nDemocracy"   # line break
  ) +
  scale_x_continuous(
    breaks = seq(-40, 40, 10)       # custom ticks
  ) +
  labs(
    title = "Swing in ruling-opposition support by regime type and country",
    x = "Vote Swing",
    y = "Country"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(face = "bold", size = 14),
    axis.title = element_text(size = 12),
    axis.text.y = element_text(size = 10)
  )