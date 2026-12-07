#----------------------------------------------------------------------
# Random forest analysis of 16S microbial data and metabolism data in Lake Mendota
#----------------------------------------------------------------------

# Load packages
library(tidyverse)
library(devtools)
library(lubridate)
library(limony)
library(randomForest)
library(ranger)
library(pdp)
library(patchwork)
library(vegan)
library(tibble)
library(ggplot2)

# import the microbial OTU relative abundance data and taxonomic classification data
# both are large files and originally generated in the microbial_cleaning_analysis.R script
OTU_relabund <- read.csv(file = "Data/OTU_relabund.csv", row.names = 1)
OTU_relabund$sampledate <- as.Date(OTU_relabund$sampledate) # change the format of the date
OTU_data_long <- read.csv(file = "Data/OTU_data_long.csv", row.names = 1)

# import and modify metabolism data
metabolism <- read.csv("Data/SimResultsMatrix_MetabData_run05oct23.csv") # load metabolism data
outlier_cutoff <- mean(metabolism$EpiNPP_mgC_L) + (sd(metabolism$EpiNPP_mgC_L) * 4) # identify 4SD outliers
metabolism <- subset(metabolism, EpiNPP_mgC_L < outlier_cutoff) # Remove Epilimnetic NPP outliers
metabolism <- metabolism %>% rename("sampledate" = "SimDate") 
metabolism$sampledate <- as.Date(metabolism$sampledate)

# import DOY and season data
doy_season <- read.csv("Data/dates_seasons.csv")
colnames(doy_season)[1] <- "sampledate"


#----------------------------------------------------------------------
# Create subset of the data based off of mean abundance
#----------------------------------------------------------------------

# pivot relative abundance data into a matrix
df <- OTU_relabund %>% 
  select(date, seqID, abund) %>%
  within(df, abund <- as.numeric(abund)) %>% 
  pivot_wider(names_from = date, values_from = abund)
df <- column_to_rownames(df, var = "seqID")

# use decostand function to perform robust center log transformation (rclr)
df <- vegan::decostand(x = df, method = "rclr", na.rm = T)
df <- na.omit(df)

# change transformed data back into long format
df <- rownames_to_column(df, var = "seqID")
df <- df %>% 
  pivot_longer(cols = !seqID, names_to = "date", values_to = "abund")

# subset for the mean abundances of the top 50 OTUs
mean <- df %>%
  group_by(seqID) %>%
  summarise(mean = mean(abund)) %>%
  ungroup() %>% arrange(desc(mean))
mean_subset <- mean %>% slice_max(mean, n = 50)

subset <- OTU_relabund %>%
  filter(seqID %in% mean_subset$seqID)

# pivot to wider format
subset <- subset %>%
  select(-c(date, day, month, year, doy)) %>%
  pivot_wider(names_from = seqID, values_from = abund)
subset[is.na(subset)] <- 0 # set NAs to 0

#----------------------------------------------------------------------
# Random Forest optimization and model
#----------------------------------------------------------------------

# create and modify input data for random forest
rf_input <- merge(x = subset, y = metabolism, by.x = "sampledate")
rf_input <- rf_input %>%
  select(1:51, EpiNPP_mgC_L) %>%
  select(-contains("-")) %>% # remove dashes
  merge(doy_season, by.x = "sampledate")

# create training and test set
rf_training <- sample_frac(tbl=rf_input, size=0.7, replace=FALSE)
rf_test <- rf_input[!(rf_input$sampledate %in% rf_training$sampledate),]
rf_training <- rf_training %>% select(-c(sampledate)) # remove the date from the training set

# optimize parameters for random forest model
# search across hyperparameter combinations and evaluate (using expand.grid from ranger package)
# hyperparameter grid search
hyper_grid <- expand.grid(
  mtry       = seq(5, 50, by = 1), # number of predictors randomly sampled at each split
  node_size  = seq(3, 11, by = 1), # minimum number of observations in a terminal node
  sample_size = c(.55, .632, .70, .80), # proportion of data set aside for training vs testing
  OOB_RMSE   = 0 # out-of-bag root mean squared error (model fit)
)
# total number of combinations
nrow(hyper_grid)

# loop across hyperparameter combinations 
for(i in 1:nrow(hyper_grid)) {
  # train model
  model <- ranger(
    formula         = EpiNPP_mgC_L ~ ., 
    data            = rf_training, 
    num.trees       = 500,
    mtry            = hyper_grid$mtry[i],
    min.node.size   = hyper_grid$node_size[i],
    sample.fraction = hyper_grid$sample_size[i],
    seed            = 123
  )
  # add OOB error to grid
  hyper_grid$OOB_RMSE[i] <- sqrt(model$prediction.error)
}

# arrange hyperparameter search results by root mean squared error (RMSE)
hyper_grid %>% 
  dplyr::arrange(OOB_RMSE) %>%
  head(10) # in descending order, signifies combination of mtry, node_size, and sample_size that minimizes RMSE

# Run and view random forest results with rf_training
# Manually input mtry and node_size values identified by hyperparameter search
rf <- randomForest(data = select(rf_training, -c(doy, season, year)), EpiNPP_mgC_L ~., 
                   localImp=TRUE, err.rate=TRUE, mtry = 49, nodesize = 4) # choose optimal mtry and nodesize
rf
plot(rf)


#----------------------------------------------------------------------
# Plots of random forest results
#----------------------------------------------------------------------

# calculate and plot predicted vs observed values
rf_test$predict <- predict(rf, rf_test)
rf_test %>%
  ggplot(aes(x= EpiNPP_mgC_L, y = predict)) +
  geom_point(size = 4) +
  geom_abline() +
  geom_smooth(method="lm")+
  xlab("Net Primary Production (NPP) (mg C/L/Day)") +
  ylab("Predicted") +
  theme_classic() +
  theme(text = element_text(size=27))

# Variable importance plot of OTUs
varImpPlot(rf)

# Calculate RMSE for test data
sqrt(mean((rf_test$EpiNPP_mgC_L - rf_test$predict)^2))

# extract all OTUs and associated %increased MSE values
NPP_mean_OTUs <- randomForest::importance(rf, type = 1)
NPP_mean_OTUs <- rownames_to_column(as.data.frame(cbind(NPP_mean_OTUs[,0], NPP_mean_OTUs[,1]))) # convert to data frame for easy manipulation
colnames(NPP_mean_OTUs) <- c("seqID", "IncMSE")

# match top OTUs from RF with taxonomic group (phylum)
phylum_rf <- dplyr::left_join(NPP_mean_OTUs, OTU_data_long[,c(1:8)], by = "seqID")
phylum_rf <- distinct(phylum_rf)
phylum_rf <- arrange(phylum_rf, desc(IncMSE))

# plot phylum and %increasing MSE -- aggregates MSE across OTUs
phylum_MSE <- stats::aggregate(IncMSE ~ phylum, data = phylum_rf, base::sum)
phylum_MSE <- phylum_MSE[order(phylum_MSE$IncMSE, decreasing = T),] # sort from largest to smallest
phylum_MSE <- phylum_MSE[-9,]

phylum_MSE %>% 
  ggplot(aes(x=phylum, y = IncMSE)) +
  geom_bar(stat="identity", fill = "forestgreen") +
  coord_flip() +
  scale_x_discrete(limits = c("Verrucomicrobiota", "Myxococcota", "Firmicutes", "Cyanobacteria", "Planctomycetota", 
                              "Actinobacteriota", "Bacteroidota", "Proteobacteria")) +
  xlab("Phylum") +
  ylab("Increase in Mean Squared Error (%)") +
  theme_classic() +
  theme(axis.text = element_text(size=15))

# set up for plots without aggregating MSE across OTUs
# IncMSE value can be set to filter for top 20 OTUs
phylum_rf <- arrange(phylum_rf, IncMSE)
OTU_order <- filter(phylum_rf, IncMSE > 4.1)$seqID
phylum_labels <- filter(phylum_rf, IncMSE > 4.1)$phylum
class_labels <- filter(phylum_rf, IncMSE > 4.1)$class
order_labels <- filter(phylum_rf, IncMSE > 4.1)$order

# add in metabolic classifications
metab_taxa_top20 <- c("Gammaproteobacteria", "Actinobacteria", "Bacteroidia", "Cyanobacteriia", 
                      "Planctomycetes", "Acidimicrobiia", "Alphaproteobacteria", 
                      "Bacilli", "Polyangia", "Kapabacteria", "unclassified.")
metab_traits <- c("Chemoheterotrophy / Chemoautotrophy", "Chemoheterotrophy", "Chemoheterotrophy", 
                  "Photoautotrophy", "Chemoautotrophy", "Chemoheterotrophy", "Chemoheterotrophy", 
                  "Chemoheterotrophy", "Chemoheterotrophy", "Chemoheterotrophy", "Unclassified")
metab_taxa_traits <- data.frame(metab_taxa_top20, metab_traits)
colnames(metab_taxa_traits) <- c("class", "Metabolism")
metab_rf <- merge(filter(phylum_rf, IncMSE > 4.1), metab_taxa_traits, by = "class")

# plot taxonomic groups and %incMSE with metabolic classifications
filter(metab_rf, IncMSE > 4.1) %>% # adjust IncMSE value to subset to just show top OTUs
  ggplot(aes(x=factor(seqID, level = OTU_order), y = IncMSE, fill = Metabolism)) +
  geom_bar(stat="identity", color = "black") +
  scale_fill_manual(values = c(
    "Chemoheterotrophy / Chemoautotrophy" = "purple3",
    "Chemoheterotrophy" = "gold2",
    "Chemoautotrophy" = "darkorange2",
    "Photoautotrophy" = "springgreen4",
    "Unclassified" = "lightgrey"
  )) +
  scale_x_discrete(labels = class_labels) +
  coord_flip() +
  xlab("") +
  ylab("Increase in Mean Squared Error (%)") +
  theme_classic() +
  theme(text = element_text(size = 15))
