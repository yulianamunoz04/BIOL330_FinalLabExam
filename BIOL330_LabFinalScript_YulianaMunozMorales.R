# BIOL 330 Final Lab Exam : Yuliana Munoz
# Form 12

#I will first load the packages i might need
library(readxl)
library(dplyr)
library(tidyr)
library(ggplot2)
library(MASS)

# I will now import my data
file <- read_excel("Biol330_LabFinal_Form12_Data.xlsx")
View(file)

#======================================================
# DATASET 1 : SQUIRREL DATA 
#======================================================

# I will import the first dataset now and name it squirrels
file <- "Biol330_LabFinal_Form12_Data.xlsx"
squirrels <- read_excel(file, sheet = "DS1_Data")
head(squirrels)
# now i will rename my column names so they are easier to understand 
squirrels<-squirrels%>%rename(sex=grp,hindfoot=x1,mass=y)
head(squirrels)
summary(squirrels)
nrow(squirrels)

# Q1 - We want to find and correct the data-entry error
  # to find the incorrect value i will sort my data from smallest to largest 
squirrels %>%
  arrange(desc(mass)) %>%
  head(3) # output shows that ID 138 has a mass of 3554. correct should be 355.4
  # before correcting my missing value i will make a new dataset as to not overwrite my data 
squirrels_corrected<-squirrels
squirrels_corrected$mass[squirrels_corrected$id == 138] <- 355.4

# Q2 - We want to now calculate the mean body mass 
  mean(squirrels_corrected$mass)
  # checking datatype after error message 
  class(squirrels_corrected$mass)
  squirrels_corrected$mass<-as.numeric(squirrels_corrected$mass)
  #recalculating the mean
  mean(squirrels_corrected$mass) #337.5507
  # rounding to one decimal place 
  round(mean(squirrels_corrected$mass),1) #337.6
  
# Q3 - Calculating standard deviation 
  sd(squirrels_corrected$mass) #12.814
  round(sd(squirrels_corrected$mass),1) #12.8

# Q4 - Identifying the proper error family 
  # to do this i will make a historgram 
  hist(squirrels_corrected$mass) # histrogram looks pretty symmetrical and data is continuous: gamma

# Q5 & 6 - Fitting a linear model predicting body mass from hindfoot lenght and sex
  squirrel_mod<-lm(mass~hindfoot+sex,data=squirrels_corrected)
  summary(squirrel_mod) 
  # making the residuals plot
  plot(squirrel_mod,which = 1) # look pretty evenly distributed
  # making the qqplot
  plot(squirrel_mod,which=2) # the points track the line quite closely
  
# Q7 - fitting a model predicting body mass from hind foot lenght alone. identifying the slope
  squirrel_mod2<-lm(mass~hindfoot,data=squirrels_corrected)
  summary(squirrel_mod2) # slope=3.149
  round(coef(squirrel_mod2)["hindfoot"],3)

# Q8 - Calculating the R squared 
  summary(squirrel_mod2)$r.squared #0.530
  round(summary(squirrel_mod2)$r.squared,2)  
  
# Q9 - Fitting all 5 models and comparing AIC
  # Null model
  m0<-lm(mass~1,data=squirrels_corrected)
  # hindfoot only model
  m1<-lm(mass~hindfoot,data=squirrels_corrected)
  # sex only model
  m2<-lm(mass~sex, data = squirrels_corrected)
  # additive model
  m3<-lm(mass~hindfoot+sex,data=squirrels_corrected)
  #interaction model
  m4<-lm(mass~hindfoot*sex,data=squirrels_corrected)
  # Now comparing all the models AIC 
  AIC(m0,m1,m2,m3,m4) # m3 has lowest
  # calculating the delta AIC 
  aic_table<-AIC(m0,m1,m2,m3,m4)
  aic_table$delta_AIC<-aic_table$AIC-min(aic_table$AIC)
  aic_table<-aic_table[order(aic_table$AIC),]
  aic_table # m3 and m4 have the most support according to delta AIC

# Q11 - predicting body mass using the provided equation 
  # we want to predict the body mass of a female squirrel with a hind foot lenght of 46mm
  hindfoot<-46.0
  male<-0
  predicted_mass<-188.388+3.3883*hindfoot-7.4307*male
  round(predicted_mass,1) #344.2
  
# Q12 - Build a scatterplot with fitted lines and confidence bands
  # We want to build a scatterplot with fitted lines and confidence bands 
  # We decided earlier that the best supported model was m3
  best_model<-m3
  summary(best_model)
  #checking how sex is labelled in our dataset
  unique(squirrels_corrected$sex)
  #creating a new dataset containing 100 evenl spaced hindfoot lenghts for each sex
  sq_newdat<-expand.grid(hindfoot=seq(min(squirrels_corrected$hindfoot),max(squirrels_corrected$hindfoot),length.out=100),sex=unique(squirrels_corrected$sex))
  head(sq_newdat)
  #calculating predictions and 95% CI
  sq_predict<-predict(best_model,newdata=sq_newdat,interval="confidence",level=0.95)
  sq_newdat<-cbind(sq_newdat,sq_predict)
  head(sq_newdat)
  # removing columns we accidentally duplicated
  sq_newdat <- sq_newdat[, !duplicated(names(sq_newdat))]
  # Making the scatter plot with fitted values and 95% Ci
  # Q12 - Scatterplot with fitted lines and 95% CI
  figure1 <- ggplot(squirrels_corrected,
                    aes(x = hindfoot, y = mass, colour = sex)) +
    geom_point(alpha = 0.6) +
    geom_ribbon(
      data = sq_newdat,
      aes(x = hindfoot, ymin = lwr, ymax = upr, fill = sex),
      alpha = 0.2,
      inherit.aes = FALSE
    ) +
    geom_line(
      data = sq_newdat,
      aes(y = fit),
      linewidth = 1
    ) +
    labs(
      title = "Relationship Between Hind-foot Length and Body Mass",
      x = "Hind-foot length (mm)",
      y = "Body mass (g)",
      colour = "Sex",
      fill = "Sex"
    ) +
    theme_classic()
  
  figure1
  # Now we will predict the body mass of a 44mm male squirrel
  predict(best_model,newdata=data.frame(hindfoot=44.0,sex="M")) # value is 330.0422
  # saving figure:
  ggsave(
    filename = "Figure1_SquirrelMass.png",
    plot = figure1,
    width = 8,
    height = 5,
    dpi = 300
  )
# ======================================================
# DATASET 2: POPULATION DENSITY 
# ======================================================
  
# First i will upload my data 
  ds2_table1<-read_excel(file,sheet = "DS2_Table1")
  ds2_table2<-read_excel(file,sheet = "DS2_Table2")
  
  head(ds2_table1)
  head(ds2_table2)
  
  summary(ds2_table1)
  summary(ds2_table2)
  
  nrow(ds2_table1)
  nrow(ds2_table2)  
# renaming the variable names so that they make sense 
  ds2_table1 <- ds2_table1 %>%rename(marked = x1,sample_size = x2,recaptured = x3)
  ds2_table2 <- ds2_table2 %>%rename(volume = x4,food_conc = x5)
  head(ds2_table1)
  head(ds2_table2)
  
# Q17 - Calculate the population estimate for vial 1 
  # we want to estimate the total population of flies using the mark-recapture sampling method 
  vial1<-ds2_table1 %>% filter(id=="001")
  vial1  
  # calculating its population estimate
  vial1<-vial1%>%mutate(pop_est=marked*sample_size/recaptured)
  vial1
  round(vial1$pop_est, 1) #272.1

# Q18 - Calculating the density of vial 1 
  # first we have to retrieve the volume of vial 1 from the second table 
  vial1_volume<-ds2_table2%>%filter(id=="001")
  vial1_volume  
  #now we calculate density 
  vial1_density<-vial1$pop_est/vial1_volume$volume
  round(vial1_density,3)  #21.770

# Q19 - Joining both tables and calculating mean density
  vials<-left_join(ds2_table1,ds2_table2,by="id")
  head(vials)  
  nrow(vials)  
  summary(vials)  
  #checking for missing values and zero recaptures first 
  colSums(is.na(vials))
  sum(vials$recaptured==0)  
  # now we calculate population estimates and densities for every vial
  vials<-vials%>%mutate(pop_est=marked*sample_size/recaptured,density=pop_est/volume)
  head(vials)  
  #calculating the mean density 
  round(mean(vials$density),2) # 13.07

# Q20 - Identifying the appropriate error family
  # to do this i will make a histogram
  hist(vials$density)
  
# Q21 - Fitting a plain gaussian model and examining the results 
  density_gaussian<-lm(density~food_conc,data=vials)
  summary(density_gaussian)  
  # residual plot 
  plot(density_gaussian,which=1)
  
# Q23 - Fitting a log normal model and calculating AIC
  density_log<-lm(log(density)~food_conc,data=vials)
  summary(density_log)  
  round(AIC(density_log),1)  #73.8
  
# Q24 - Comparing the three candidate log normal models
  # Null model
  d0 <- lm(log(density)~ 1,data = vials)
  # Linear model
  d1 <- lm(log(density) ~ food_conc,data = vials)
  # Quadratic model
  d2 <- lm(log(density) ~ food_conc + I(food_conc^2),data = vials)
  # now comparing the AIC values 
  density_aic<-AIC(d0,d1,d2)
  # checking the delta AIC 
  density_aic$delta_AIC <- density_aic$AIC-min(density_aic$AIC)
  density_aic <- density_aic[order(density_aic$AIC),]
  density_aic # best supported is d1 
  
# Q25 - Predicting density using the provided equation 
  food <- 3.0
  log_prediction <- 1.498 + 0.334 * food
  log_prediction
  # our prediction is on the log scale so we backtransform 
  density_prediction <- exp(log_prediction)
  round(density_prediction, 3)
  
# Q26 - Building a scatterplot with a fitted prediction curve 
  # bets supported model from above was decided to be d1
  density_best<-d1
  summary(density_best)  
  # now we create a prediction dataset 
  density_newdat <- data.frame(food_conc = seq(min(vials$food_conc),max(vials$food_conc),length.out = 100))
  head(density_newdat)
  nrow(density_newdat)
  # generating predictions and then backtransforming 
  density_predict <- predict(density_best,newdata = density_newdat)
  density_newdat$fit <- exp(density_predict)
  head(density_newdat)
  # creating a scatterplot 
  figure2 <- ggplot(vials,
                    aes(x = food_conc, y = density)) +
    geom_point(alpha = 0.6) +
    geom_line(
      data = density_newdat,
      aes(y = fit),
      colour = "blue",
      linewidth = 1
    ) +
    labs(
      title = "Relationship Between Food Concentration and Population Density",
      x = "Food concentration (g/L)",
      y = "Population density (flies/mL)"
    ) +
    theme_classic()
  figure2  
  #predicting density at a food concentration of 2.0g/l
  density_at2 <- predict(density_best,newdata = data.frame(food_conc = 2.0))
  exp(density_at2) #9.03
  # saving the figure 2 
  ggsave(
    filename = "Figure2_PopulationDensity.png",
    plot = figure2,
    width = 8,
    height = 5,
    dpi = 300)
#===========================================================
# DATASET 3 : DETECTIONS AND FIRE HISTORY DATA
#===========================================================
  
# importing the dataset
  ds3_table1 <- read_excel(file, sheet = "DS3_Table1")
  
  ds3_table2 <- read_excel(file, sheet = "DS3_Table2")
  
  head(ds3_table1)
  head(ds3_table2)
  
  str(ds3_table1)
  str(ds3_table2)
  
  summary(ds3_table1)
  summary(ds3_table2)
  
  nrow(ds3_table1)
  nrow(ds3_table2)
# renaming to variable names 
  ds3_table2 <- ds3_table2 %>%rename(years = x1)
  head(ds3_table2)
  
  
# Q30 - Calculating the total detections at station 001
  ds3_table1 %>%filter(id == "001") %>%nrow() # 3 detections
  # calculating total detections for every station
  station_counts <- ds3_table1 %>%group_by(id) %>%summarise(count = n())
  head(station_counts)
  
# Q31 - Joining the tables and calculate mean total count 
  # we need to combine the total detections with the years since fire info
  stations <- left_join(ds3_table2,station_counts,by = "id")
  head(stations)
  summary(stations)
  # we are going to replace the missing counts with zero 
  stations <- stations %>%mutate(count = replace_na(count, 0))
  head(stations)
  nrow(stations)
  colSums(is.na(stations))
  # now we calculate the mean total count
  round(mean(stations$count), 2) # 6.8
  
#Q32 - Comparing the mean and the variance 
  mean(stations$count) #6.8
  var(stations$count) #53.82 
  # above we saw that variance is a lot greater than the mean so we should then consider negative binomial
  
# Q33 - fitting the poisson and the negative binomil models
  # poisson model
  fire_poisson <- glm(count ~ years,family = poisson(link = "log"),data = stations)
  summary(fire_poisson)
  #negative binomial model
  fire_nb <- glm.nb(count ~ years,data = stations)
  summary(fire_nb)
  # now comparing the two models AIC values
  AIC(fire_poisson, fire_nb) # fire nb is best supported 

# Q34 - fitting the three candidate negative binomial models
  # Null model
  f0 <- glm.nb(count ~ 1,data = stations)
  # Linear model
  f1 <- glm.nb(count ~ years,data = stations)
  # Quadratic model
  f2 <- glm.nb(count ~ years + I(years^2),data = stations)
  # now comparing AIC values
  fire_aic <- AIC(f0, f1, f2)
  fire_aic$delta_AIC <- fire_aic$AIC -min(fire_aic$AIC)
  fire_aic <- fire_aic[order(fire_aic$AIC), ]
  fire_aic # f2 is the prefferred model
  
  
#Q36 - Predicting count using the provided equation
  years <- 14
  log_count <- -0.1540 +0.30856 * years -0.00902 * years^2
  log_count #2.39792
  # back transforming the prediction 
  predicted_count <- exp(log_count)
  round(predicted_count, 1) # 11
  
#Q38 - Building a scatter plot with the fitted curve 
  # best supported model above was the quadratic negative binomal model (f2)
  fire_best<-f2
  summary(fire_best)
  #creating the prediction dataset
  fire_newdat <- data.frame(years = seq(min(stations$years),max(stations$years),length.out = 100))
  head(fire_newdat)
  # generating the predicted counts 
  fire_newdat$fit <- predict(fire_best,newdata = fire_newdat,type = "response")
  head(fire_newdat)
  #creating the scatterplot
  figure3 <- ggplot(stations,
                    aes(x = years, y = count)) +
    geom_point(alpha = 0.6) +
    geom_line(
      data = fire_newdat,
      aes(y = fit),
      colour = "orange",
      linewidth = 1
    ) +
    labs(
      title = "Relationship Between Years Since Fire and Bird Detections",
      x = "Years since fire",
      y = "Number of detections"
    ) +
    theme_classic()
  
  figure3
  # saving figure3
  ggsave(
    filename = "Figure3_FireHistory.png",
    plot = figure3,
    width = 8,
    height = 5,
    dpi = 300
  )

#===================================================================
# DATASET 4 : ROOT NODULATION
#===================================================================
  
# importing the dataset
  roots <- read_excel(file, sheet = "DS4_Data")
  head(roots)
  str(roots)
  summary(roots)
  nrow(roots)
  colSums(is.na(roots))
# renaming 
  roots <- roots %>%rename(nitrogen = x1,species = grp,nodulation = y)
  head(roots)
  
  unique(roots$species)
  unique(roots$nodulation)
  
  summary(roots)
  
# Q41 Calculating the proportion of root segments with nodules 
  table(roots$nodulation)
  prop.table(table(roots$nodulation)) #0.28 is the prop of nodules present
  
#Q42 - Using the responses data type alone, which error/family link is appropriae
  # the appropriate one is the binomial

# Q43 - fit a logistic regression model using nitrogen alone 
  root_nitrogen <- glm(nodulation ~ nitrogen,family = binomial(link = "logit"),data = roots)
  summary(root_nitrogen)
  round(coef(root_nitrogen)["nitrogen"], 3) # nitrogen coeff=-0.202
  
# Q45- fitting 4 candidate models 
  # Nitrogen alone
  r1 <- glm(nodulation ~ nitrogen,family = binomial,data = roots )
  # Species alone
  r2 <- glm(nodulation ~ species,family = binomial,data = roots)
  # Additive model
  r3 <- glm(nodulation ~ nitrogen + species,family = binomial,data = roots)
  # Interaction model
  r4 <- glm(nodulation ~ nitrogen * species,family = binomial,data = roots)
  # comparig aic values of models 
  root_aic <- AIC(r1, r2, r3, r4)
  root_aic$delta_AIC <- root_aic$AIC -min(root_aic$AIC)
  root_aic <- root_aic[order(root_aic$AIC), ]
  root_aic

# Q46 - removing the outlier value 
  summary(roots$nitrogen)
  roots%>%filter(nitrogen==159.8)
  #correcting the dataset
  roots_corrected <- roots %>%filter(nitrogen != 159.8)
  nrow(roots_corrected)
  summary(roots_corrected$nitrogen)

  #Q47 - corrected nitrogen coefficient 
  root_nitrogen_corrected <- glm(nodulation ~ nitrogen,family = binomial,data = roots_corrected)
  summary(root_nitrogen_corrected)
  round(coef(root_nitrogen_corrected)["nitrogen"],3)
  # comparing the two values
  coef(root_nitrogen)
  coef(root_nitrogen_corrected)
  #refitting all of the candidate models
  
  #corrected nitrogen only model
  r1c <- glm(nodulation ~ nitrogen,family = binomial,data = roots_corrected)
  
  # Corrected species-only model
  r2c <- glm(nodulation ~ species,family = binomial,data = roots_corrected)
  
  # Corrected additive model
  r3c <- glm(nodulation ~ nitrogen + species,family = binomial,data = roots_corrected)
  
  # Corrected interaction model
  r4c <- glm(nodulation ~ nitrogen * species,family = binomial,data = roots_corrected)
  # looking at the corrected AIC values 
  root_aic_corrected <- AIC(r1c, r2c, r3c, r4c)
  root_aic_corrected$delta_AIC <-root_aic_corrected$AIC -min(root_aic_corrected$AIC)
  root_aic_corrected <- root_aic_corrected[order(root_aic_corrected$AIC), ]
  root_aic_corrected
  
# Q48 - Predicting probability using the provided equation 
  nitrogen <- 25.0
  species_B <- 1
  log_odds <- 3.1434 -0.2294 * nitrogen -1.7050 * species_B
  log_odds
  probability <- plogis(log_odds)
  round(probability, 2) #0.01
  
#Q49 - building predicted probability curves for each species 
  root_aic_corrected
  # best supported model was r4c
  root_best <- r4c
  summary(root_best)
  #creating a prediction dataset
  unique(roots_corrected$species)
  root_newdat <- expand.grid(nitrogen = seq(min(roots_corrected$nitrogen),max(roots_corrected$nitrogen),length.out = 100),species = unique(roots_corrected$species))
  head(root_newdat)
  nrow(root_newdat)
  #generating the predicted probabilities 
  root_newdat$fit <- predict(root_best,newdata = root_newdat,type = "response")
  head(root_newdat)
  range(root_newdat$fit)
  # creating figure 4
  figure4 <- ggplot(
    root_newdat,
    aes(x = nitrogen, y = fit, colour = species)
  ) +
    geom_line(linewidth = 1) +
    geom_hline(
      yintercept = 0.5,
      linetype = "dashed",
      colour = "grey50"
    ) +
    labs(
      title = "Effect of Nitrogen Concentration on Root Nodulation",
      x = "Nitrogen concentration",
      y = "Predicted probability of nodulation",
      colour = "Species"
    ) +
    ylim(0, 1) +
    theme_classic()
  
  figure4
  # finding 0.5 nitrogen conc value 
  species_A <- root_newdat %>%filter(species == "A")
  species_A[which.min(abs(species_A$fit - 0.5)),] # 13.7 
  #saving the firgure 
  ggsave(
    filename = "Figure4_RootNodulation.png",
    plot = figure4,
    width = 8,
    height = 5,
    dpi = 300
  )
#===============================================================
# DATASET 5 : ANIMAL MOVEMENT AND AVERAGE SPEED 
#===============================================================
  #uploading data
  animals <- read_excel(file, sheet = "DS5_Data")
  head(animals)
  str(animals)
  summary(animals)
  #calculating distance and elapsed time between observations 
  animals <- animals %>%mutate(timestamp = as.POSIXct(timestamp, tz = "UTC")) %>%group_by(animalid) %>%arrange(fix_number, .by_group = TRUE) %>%mutate(dx = x_m - lag(x_m),dy = y_m - lag(y_m),distance = sqrt(dx^2 + dy^2),time_seconds = as.numeric(difftime(timestamp, lag(timestamp), units = "secs")),speed = distance / time_seconds) %>%ungroup()
  print(animals, n = Inf)
  #calcultating average speeds
  animal_speeds <- animals %>%group_by(animalid) %>%summarise(total_distance = sum(distance, na.rm = TRUE),total_time = sum(time_seconds, na.rm = TRUE),average_speed = total_distance / total_time)
  animal_speeds
  