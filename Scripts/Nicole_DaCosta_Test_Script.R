### Run this to be uniform ###
#Loading libraries
library(dbplyr)
library(ggplot2)
library(tidyverse)
library(lme4)
library(lmerTest)
library(performance)
library(dplyr)
library(plotly)
library(see)

#Loading and formatting data
Benthic = read.csv("Data/Raw/OBBN_Benthic.csv", fileEncoding = "Latin1")
Benthic = data.frame(select(Benthic, c("SITE_CODE","SITE_VISIT_ID", "BACKTRACK", "TAXONOMY_COUNT", "FAMILY")))

sites = read.csv("Data/Raw/OBBN_Sites_with_Sampling_Events.csv", fileEncoding = "Latin1")
sites = data.frame(select(sites, c("SITE_CODE", "WATERBODY_NAME", "SITE_LATITUDE", "SITE_LONGITUDE")))

sampling = read.csv("Data/Raw/OBBN_Sampling_Event.csv", fileEncoding="Latin1")
sampling = data.frame(select(sampling, c("SITE_CODE", "SITE_VISIT_ID", "SAMPLING_EVENT_DATE", "GEAR_TYPE", "COLLECTION_METHOD", "WATER_TEMP", "DISSOLVED_OXYGEN", "PH")))

combine <- merge(sampling, Benthic, by= "SITE_VISIT_ID")

#data frame with ph, dissolved oxygen and family counts
PH_O_FAM <- combine |> 
  group_by(SITE_VISIT_ID) |> 
  summarise(n_families = n_distinct(FAMILY), Dissolved_Oxygen = first(DISSOLVED_OXYGEN), pH =first(PH), SITE_CODE = first(SITE_CODE.x), SAMPLING_EVENT_DATE = first(SAMPLING_EVENT_DATE), temp = first(WATER_TEMP))


##join data with site names
unique(PH_O_FAM$SITE_CODE)
sitebodies <- select(sites, 1:3)
Sites_temp <- left_join(PH_O_FAM, sitebodies, by = "SITE_CODE")

#####

View(Sites_temp)

# Cleaning missing values and compute non-directional fixed deviations
model_data <- Sites_temp |>
  filter(!is.na(pH), !is.na(Dissolved_Oxygen), !is.na(n_families)) |>
  mutate(pH_dev = abs(pH - 7.25),DO_dev = abs(Dissolved_Oxygen - 7.0))

#Checking how many observations and unique sites remain
nrow(model_data)
#2798

#Fit Mixed-Effects Poisson Model (accounts for repeated visits per SITE_CODE,family as whole number and cant be negative, repects 0 floor, prevents negativ predictions, folds the data into a single stressor scale)
# Note: Use glmer() rather than lmer() because n_families is count data

richness_model <- glmer(n_families ~ pH_dev * DO_dev + (1 | SITE_CODE), family = poisson(link = "log"), data = model_data)

summary(richness_model)
#Output
#Generalized linear mixed model fit by maximum likelihood (Laplace Approximation) ['glmerMod']
#Family: poisson  ( log )
#Formula: n_families ~ pH_dev * DO_dev + (1 | SITE_CODE)
#Data: model_data

#AIC       BIC    logLik -2*log(L)  df.resid 
#17447.3   17477.0   -8718.7   17437.3      2793 

#Scaled residuals: 
#  Min      1Q  Median      3Q     Max 
#-3.5389 -0.5411  0.0078  0.4661  7.0842 

#Random effects:
#  Groups    Name        Variance Std.Dev.
#SITE_CODE (Intercept) 0.1723   0.4151  
#Number of obs: 2798, groups:  SITE_CODE, 1082

#Fixed effects:
#                Estimate Std. Error z value Pr(>|z|)    
#  (Intercept)    2.666912   0.032051  83.209  < 2e-16 ***
#  pH_dev        -0.032648   0.033518  -0.974 0.330043    
#  DO_dev        -0.034802   0.007721  -4.508 6.56e-06 ***
#  pH_dev:DO_dev  0.031651   0.008162   3.878 0.000105 ***
#  Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1

#Correlation of Fixed Effects:
#  (Intr) pH_dev DO_dev
#pH_dev      -0.817              
#DO_dev      -0.740  0.699       
#pH_dv:DO_dv  0.684 -0.815 -0.907

#=======Result Analysis===============
#No evidence that changing pH when DO does not change effects family richness, p value = 0.33
#Evidence that changing DO when pH does not change has a negative effect on family richness, p value = 0.000006
#Evidence for an antagonistic relationship when both pH and DO change from basal values. The combined effect of both changes is less than what would be expected of their additive effects, p value = 0.0001
#Interestingly, as both pH and DO move away from basal values, family richness increases?
#R values are not very high, so pH and DO do effect family richness but there are other factors to look at as well
#=====================================

## variation in macro-invertebrate family richness, CIs ##

r2_nakagawa(richness_model)
#Output
# R2 for Mixed Models

#Conditional R2: 0.728
#Marginal R2: 0.006


# Extract 95% Wald confidence intervals
confint(richness_model,
        parm = "beta_",
        method = "Wald")

#Output
#                  2.5 %      97.5 %
#(Intercept)    2.60409399  2.72973037
#pH_dev        -0.09834175  0.03304669
#DO_dev        -0.04993389 -0.01966947
#pH_dev:DO_dev  0.01565443  0.04764740

#Checking model for over dispersion
check_overdispersion(richness_model)
#Over dispersion test (using simulated residuals)
#dispersion ratio =   1.063
#p-value = < 0.001

#Values close to 1 are good, 1.063 is a bit above, ask TA if too far above?


#Likelihood ratio test
#Model without interaction
richness_additive <- glmer(
  n_families ~ pH_dev + DO_dev + (1 | SITE_CODE),
  family = poisson(link = "log"),
  data = model_data
)

# Compare additive and interactive models
anova(richness_additive, richness_model, test = "Chisq")
#Results
#Data: model_data
#Models:
#richness_additive: n_families ~ pH_dev + DO_dev + (1 | SITE_CODE)
#richness_model: n_families ~ pH_dev * DO_dev + (1 | SITE_CODE)

#                    npar   AIC   BIC  logLik -2*log(L)
#richness_additive    4 17460 17484 -8726.2     17452
#richness_model       5 17447 17477 -8718.7     17437
#                  Chisq Df Pr(>Chisq)    
#richness_additive                         
#richness_model    15.023  1  0.0001062 ***
#  ---
#  Signif. codes:  
#  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1

#Interactive model better explains the data then the additive model

#Checking for model fit
check_model(richness_model)
#Add to paper appendix

#Check if pearson correlation coefficient is below 0.7
cor.test(model_data$Dissolved_Oxygen, model_data$pH, use = "complete.obs")
#data:  model_data$Dissolved_Oxygen and model_data$pH
#t = 16.798, df = 2796, p-value < 2.2e-16
#alternative hypothesis: true correlation is not equal to 0
#95 percent confidence interval:
#  0.2687321 0.3360585
#sample estimates:
#  cor 
#0.302773 


#========Plotting Results==========#

#Interaction heatmap plot
prediction_grid <- expand.grid(
  pH_dev = seq(
    min(model_data$pH_dev),
    quantile(model_data$pH_dev, 0.90),
    length.out = 50
  ),
  DO_dev = seq(
    min(model_data$DO_dev),
    quantile(model_data$DO_dev, 0.90),
    length.out = 50
  )
)
prediction_grid$predicted_richness <- predict(
  richness_model,
  newdata = transform(
    prediction_grid,
    SITE_CODE = model_data$SITE_CODE[1]
  ),
  type = "response",
  re.form = NA
)

ggplot(prediction_grid, aes(
  x = pH_dev,
  y = DO_dev,
  fill = predicted_richness
)) +
  geom_tile() +
  scale_fill_virdis_c(option = "inferno",
    name = "Predicted\nfamily richness"
  ) +
  labs(
    title = "Combined Effects of pH and Dissolved Oxygen on Family Richness",
    x = "Deviation from Ideal pH (7.25)",
    y = "Deviation from Ideal DO (7.0)"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(hjust = 0.5)
  )


#Creating Scatterplot
# Divide pH deviation into three groups
model_data_plot <- model_data |> 
  mutate(
    pH_group = case_when(
      pH_dev <= quantile(pH_dev, 0.33) ~ "Low pH deviation",
      pH_dev <= quantile(pH_dev, 0.66) ~ "Medium pH deviation",
      TRUE ~ "High pH deviation"
    )
  )

prediction_grid <- expand.grid(
  DO_dev = seq(0, quantile(model_data$DO_dev, 0.90), length.out = 100),
  pH_dev = c(
    median(model_data$pH_dev[model_data_plot$pH_group == "Low pH deviation"]),
    median(model_data$pH_dev[model_data_plot$pH_group == "Medium pH deviation"]),
    median(model_data$pH_dev[model_data_plot$pH_group == "High pH deviation"])
  )
)
prediction_grid$pH_group <- factor(
  rep(c("Low pH deviation", "Medium pH deviation",
        "High pH deviation"), each = 100),
  levels = c("Low pH deviation", "Medium pH deviation",
             "High pH deviation")
)
prediction_grid$predicted_richness <- predict(
  richness_model,
  newdata = transform(prediction_grid,
                      SITE_CODE = model_data$SITE_CODE[1]),
  type = "response",
  re.form = NA
)
ggplot() +
  geom_point(
    data = model_data_plot,
    aes(x = DO_dev, y = n_families),
    alpha = 0.15,
    colour = "grey40"
  ) +
  geom_line(
    data = prediction_grid,
    aes(x = DO_dev, y = predicted_richness),
    colour = "blue",
    linewidth = 1.2
  ) +
  facet_wrap(~ pH_group) +
  labs(
    title = "Effect of Dissolved Oxygen Deviation on Family Richness",
    subtitle = "Relationships shown at low, medium and high pH deviations",
    x = "Deviation from Baseline Dissolved Oxygen (7.0)",
    y = "Macroinvertebrate Family Richness"
  ) +
  theme_minimal()

#Creating 3D Plot
prediction_grid <- expand.grid(
  pH_dev = seq(0, quantile(model_data$pH_dev, 0.90), length.out = 50),
  DO_dev = seq(0, quantile(model_data$DO_dev, 0.90), length.out = 50)
)
prediction_grid$predicted_richness <- predict(
  richness_model,
  newdata = transform(
    prediction_grid,
    SITE_CODE = model_data$SITE_CODE[1]
  ),
  type = "response",
  re.form = NA
)
z_matrix <- matrix(
  prediction_grid$predicted_richness,
  nrow = 50,
  ncol = 50
)
plot_ly(
  x = sort(unique(prediction_grid$pH_dev)),
  y = sort(unique(prediction_grid$DO_dev)),
  z = z_matrix,
  type = "surface",
  colorscale = "Viridis"
) |> 
  layout(
    title = "Combined Effects of pH and Dissolved Oxygen on Family Richness",
    scene = list(
      xaxis = list(title = "pH Deviation"),
      yaxis = list(title = "DO Deviation"),
      zaxis = list(title = "Predicted Family Richness")
    )
  )


#========Plotting individual effects==========

#Creating prediction data, using the mixed effects Poisson regression model
#Predicts macro invertebrate family richness in response to deviations in pH and DO
pH_predictions <- data.frame(
  pH_dev = seq(0, quantile(model_data$pH_dev, 0.90), length.out = 100),
  DO_dev = 0,
  SITE_CODE = model_data$SITE_CODE[1]
)

DO_predictions <- data.frame(
  DO_dev = seq(0, quantile(model_data$DO_dev, 0.90), length.out = 100),
  pH_dev = 0,
  SITE_CODE = model_data$SITE_CODE[1]
)

#Predict family richness
pH_predictions$predicted <- predict(
  richness_model, pH_predictions,
  type = "response", re.form = NA
)

DO_predictions$predicted <- predict(
  richness_model, DO_predictions,
  type = "response", re.form = NA
)

shared_min <- floor(min(pH_predictions$predicted,
                        DO_predictions$predicted))

shared_max <- ceiling(max(pH_predictions$predicted,
                          DO_predictions$predicted))

#pH deviation graph

ggplot(pH_predictions, aes(x = pH_dev, y = predicted)) +
  geom_line(colour = "blue", linewidth = 1.3) +
  labs(
    title = "Effect of pH Deviation on Macroinvertebrate Family Richness",
    subtitle = "Dissolved oxygen held at baseline (7.0)",
    x = "Deviation from Ideal pH (7.25)",
    y = "Predicted Family Richness"
  ) +
  coord_cartesian(ylim = c(shared_min, shared_max)) +
  theme_minimal() +
  theme(plot.title = element_text(hjust = 0.5))

#Dissolved oxygen graph

ggplot(DO_predictions, aes(x = DO_dev, y = predicted)) +
  geom_line(colour = "darkgreen", linewidth = 1.3) +
  labs(
    title = "Effect of Dissolved Oxygen Deviation on Macroinvertebrate Family Richness",
    subtitle = "pH held at baseline (7.25)",
    x = "Deviation from Ideal Dissolved Oxygen (7.0)",
    y = "Predicted Family Richness"
  ) +
  coord_cartesian(ylim = c(shared_min, shared_max)) +
  theme_minimal() +
  theme(plot.title = element_text(hjust = 0.5))

#====Testing Hypotheses============
#Create deviation scenarios
interaction_check <- data.frame(
  pH_dev = c(0, 1, 0, 1),
  DO_dev = c(0, 0, 1, 1),
  SITE_CODE = model_data$SITE_CODE[1]
)

#Predict family richness
interaction_check$predicted <- predict(
  richness_model,
  newdata = interaction_check,
  type = "response",
  re.form = NA
)

interaction_check
#Results
#                     pH_dev DO_dev SITE_CODE predicted
#1(Neither deviate)      0      0  02HM0299  14.39545
#2(pH deviates)          1      0  02HM0299  13.93306
#3(DO deviates)          0      1  02HM0299  13.90308
#4(Both deviate)         1      1  02HM0299  13.88923

#When neither deviate richness is highest
#When both deviate richness is lowest


#Expected response under the additive log-scale model
expected_additive <- interaction_check$predicted[2] *
  interaction_check$predicted[3] /
  interaction_check$predicted[1]

#Actual predicted response when both variables deviate
actual_combined <- interaction_check$predicted[4]

#Compare the two
actual_combined
#13.88923
expected_additive
#13.45651
actual_combined - expected_additive
#0.4327228
#The actual combined prediction is higher than the expected combination
#The combined effects of pH and DO deviation is weaker than would
#be expected by adding the effects of both of their deviations together
#The effects of one factor becomes less negative when the other factor also deviates
#Therefore there is an antagonistic relationship

