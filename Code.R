###############################################
# DATA EXPLORATION & VISUALIZATION PROJECT
# Laptop Price Dataset Analysis
# Complete R Script (EDA → PCA → MCA → Regression)
###############################################

# --- 0. Load Required Libraries ---
install.packages("tidyverse")
library(tidyverse)
install.packages("ggplot2")
library(ggplot2)
install.packages("FactoMineR")
library(FactoMineR)
install.packages("factoextra")
library(factoextra)
install.packages("corrplot")
library(corrplot)
install.packages("car")
library(car)
install.packages("psych")
library(psych)
install.packages("lmtest")
library(lmtest)
install.packages("MASS")
library(MASS)
install.packages("dplyr")
library(dplyr)
library(tidyr)

# --- 1. Load Data ---
df <- read.csv("/Users/amirrifai/Documents/SKEMA/M2/Data Exploration and Visualization/Project/laptop_price - dataset.csv", stringsAsFactors = FALSE)

# --- 2. Data Cleaning ---
# Extract SSD size from Memory column
extract_SSD <- function(x){
  x <- as.character(x)
  match <- regexpr("[0-9]+(?=GB SSD)", x, perl=TRUE)
  if (match[1] != -1) return(as.numeric(regmatches(x, match)))
  return(0)
}

df$SSD_GB <- sapply(df$Memory, extract_SSD)

# Keep useful variables
num_vars <- c("Inches", "CPU_Frequency..GHz.", "RAM..GB.", "Weight..kg.",
              "Price..Euro.", "SSD_GB")
cat_vars <- c("Company", "TypeName", "CPU_Company", "GPU_Company", "OpSys")

df_clean <- df[, c(num_vars, cat_vars)]
df_clean <- df_clean %>% drop_na()

# Rename numeric columns for convenience
names(df_clean)[names(df_clean)=="CPU_Frequency..GHz."] <- "CPU_Frequency"
names(df_clean)[names(df_clean)=="RAM..GB."] <- "RAM"
names(df_clean)[names(df_clean)=="Weight..kg."] <- "Weight"
names(df_clean)[names(df_clean)=="Price..Euro."] <- "Price"

####################################################
# --- 3. Exploratory Data Analysis & Visualization ---
####################################################

# Histogram Examples
ggplot(df_clean, aes(x=CPU_Frequency)) +
  geom_histogram(bins=30, fill="darkgreen") +
  ggtitle("Histogram of CPU Frequency")

ggplot(df_clean, aes(x=Company)) +
  geom_bar(fill="orange") +
  theme(axis.text.x = element_text(angle=90)) +
  ggtitle("Distribution of Companies")

ggplot(df_clean, aes(x=Price)) + geom_histogram(bins=30, fill="darkorange") +
  ggtitle("Histogram of Laptop Prices")

ggplot(df_clean, aes(x=RAM)) + geom_histogram(bins=30, fill="steelblue") +
  ggtitle("Histogram of RAM")

# Boxplots
ggplot(df_clean, aes(x=Company, y=Price)) +
  geom_boxplot(fill="orange") + theme(axis.text.x = element_text(angle=90)) +
  ggtitle("Price by Company")

ggplot(df_clean, aes(x=TypeName, y=Price)) +
  geom_boxplot(fill="skyblue") + theme(axis.text.x = element_text(angle=90)) +
  ggtitle("Price by Product Type")

# Scatterplots
ggplot(df_clean, aes(RAM, Price)) + geom_point(color="darkorange") +
  ggtitle("Price vs RAM")

ggplot(df_clean, aes(CPU_Frequency, Price)) +
  geom_point(color="darkgreen") + ggtitle("Price vs CPU Frequency")

ggplot(df_clean, aes(Weight, Price)) +
  geom_point(color="purple") + ggtitle("Price vs Weight")

ggplot(df_clean, aes(SSD_GB, Price)) +
  geom_point(color="brown") + ggtitle("Price vs SSD Size")

###############################################
# --- 4. PCA (Principal Component Analysis) ---
###############################################

# Select numerical variables for PCA
pca_vars <- df_clean %>% select(Inches, CPU_Frequency, RAM, Weight, SSD_GB, Price)

# Standardize
pca_scaled <- scale(pca_vars)

# Run PCA
pca_res <- PCA(pca_scaled, graph = FALSE)

# Scree Plot
fviz_eig(pca_res, addlabels = TRUE, barfill = "orange", barcolor = "black")

# Variables correlation circle
fviz_pca_var(pca_res, col.var = "steelblue", repel = TRUE)

# Individuals plot
fviz_pca_ind(pca_res, col.ind = "gray40", alpha.ind=0.5)

###############################################
# --- 5. MCA (Multiple Correspondence Analysis) ---
###############################################

mca_vars <- df_clean %>% select(Company, TypeName, CPU_Company, GPU_Company, OpSys)

# Run MCA
mca_res <- MCA(mca_vars, graph = FALSE)

# Eigenvalues
fviz_screeplot(mca_res, addlabels = TRUE) +
  ggtitle("MCA Eigenvalues")

# Variables map
fviz_mca_var(mca_res, repel = TRUE)

# Individuals map
fviz_mca_ind(mca_res, alpha.ind = 0.3)

###############################################
# --- 6. Regression Analysis ---
###############################################

# Dummy encoding categorical variables
df_reg <- df_clean
df_reg <- df_reg %>% mutate(across(all_of(cat_vars), as.factor))

reg_formula <- Price ~ RAM + CPU_Frequency + SSD_GB + Inches + Weight +
  Company + TypeName + CPU_Company + GPU_Company + OpSys

model <- lm(reg_formula, data = df_reg)

summary(model)

# VIF (multicollinearity check)
vif(model)

# Residual diagnostics
par(mfrow=c(2,2))
plot(model)

# Breusch-Pagan Test (heteroscedasticity)
bptest(model)

# Durbin-Watson Test (autocorrelation)
dwtest(model)

###############################################
# --- END OF SCRIPT ---
###############################################
