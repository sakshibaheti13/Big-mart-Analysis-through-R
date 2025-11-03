setwd("C:\\Users\\HP\\Downloads\\r analysis")
print(getwd())
install.packages(c("data.table", "dplyr", "ggplot2", "caret", "corrplot", "xgboost", "cowplot"))
# Load all required libraries
library(data.table)  # for fast data reading and manipulation
library(dplyr)       # for data manipulation and joining
library(ggplot2)     # for plotting and visualization
library(caret)       # for modeling and machine learning
library(corrplot)    # for correlation plots
library(xgboost)     # for XGBoost model building
library(cowplot)     # for combining multiple plots

train = fread("train_data.csv")
test = fread("test_AbJTz2l.csv")
submission = fread("samplesubmission_Tmn039y.csv")
dim(train);dim(test)
str(train)
str(test)
names(train)
names(test)
test[, Item_Outlet_Sales := NA]; combi = rbind(train, test); dim(combi)

#Target Variable
ggplot(train) + geom_histogram (aes (train$Item_Outlet_Sales), binwidth =
100, fill = "darkgreen") + xlab ("Item_Outlet_Sales")

#Independent Variables (numeric variables)
p1 = ggplot(combi) + 
  geom_histogram(aes(Item_Weight), binwidth = 0.5, fill = "blue")

p2 = ggplot(combi) + 
  geom_histogram(aes(Item_Visibility), binwidth = 0.005, fill = "blue")

p3 = ggplot(combi) + 
  geom_histogram(aes(Item_MRP), binwidth = 1, fill = "blue")

plot_grid(p1, p2, p3, nrow = 1)

#Independent Variables (categorical variables)
ggplot(combi %>% group_by(Item_Fat_Content) %>% summarise (Count = n())) +
geom_bar(aes (Item_Fat_Content, Count), stat = "identity", fill = "coral1")
combi$Item_Fat_Content [combi$Item_Fat_Content == "LF"] = "Low Fat"
combi$Item_Fat_Content [combi$Item_Fat_Content == "low fat"] = "Low Fat"
combi$Item_Fat_Content [combi$Item_Fat_Content == "reg"] = "Regular"
ggplot(combi %>% group_by(Item_Fat_Content) %>% summarise (Count = n())) +
geom_bar(aes (Item_Fat_Content, Count), stat = "identity", fill = "coral1")

#other Categories

# Plot for Item_Type
p4 = ggplot(combi %>% group_by(Item_Type) %>% summarise(Count = n())) +
  geom_bar(aes(Item_Type, Count), stat = "identity", fill = "coral1") +
  geom_label(aes(Item_Type, Count, label = Count), vjust = 0.5) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1)) +
  xlab("") +
  ggtitle("Item Type")

# Plot for Outlet_Identifier
p5 = ggplot(combi %>% group_by(Outlet_Identifier) %>% summarise(Count = n())) +
  geom_bar(aes(Outlet_Identifier, Count), stat = "identity", fill = "coral1") +
  geom_label(aes(Outlet_Identifier, Count, label = Count), vjust = 0.5) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1)) +
  ggtitle("Outlet Identifier")

# Plot for Outlet_Size
p6 = ggplot(combi %>% group_by(Outlet_Size) %>% summarise(Count = n())) +
  geom_bar(aes(Outlet_Size, Count), stat = "identity", fill = "coral1") +
  geom_label(aes(Outlet_Size, Count, label = Count), vjust = 0.5) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1)) +
  ggtitle("Outlet Size")

# Combine plots
second_row = plot_grid(p5, p6, nrow = 1)
plot_grid(p4, second_row, ncol = 1)

# Plot for Outlet_Establishment_Year
p7 = ggplot(combi %>% group_by(Outlet_Establishment_Year) %>% summarise(Count = n())) +
  geom_bar(aes(factor(Outlet_Establishment_Year), Count), stat = "identity", fill = "coral1") +
  geom_label(aes(factor(Outlet_Establishment_Year), Count, label = Count), vjust = 0.5) +
  xlab("Outlet Establishment Year") +
  theme(axis.text.x = element_text(size = 8.5)) +
  ggtitle("Outlets by Establishment Year")

# Plot for Outlet_Type
p8 = ggplot(combi %>% group_by(Outlet_Type) %>% summarise(Count = n())) +
  geom_bar(aes(Outlet_Type, Count), stat = "identity", fill = "coral1") +
  geom_label(aes(factor(Outlet_Type), Count, label = Count), vjust = 0.5) +
  theme(axis.text.x = element_text(size = 8.5)) +
  ggtitle("Outlets by Type")

# Combine both plots side by side
plot_grid(p7, p8, ncol = 2)


# Extract train data back from combined dataset
train = combi[1:nrow(train_original), ]  # safer if you still have the original 'train'

# OR if you overwrote 'train' earlier, you can skip this step if 'train' already exists properly

# Item_Weight vs Item_Outlet_Sales
p9 = ggplot(train) +
  geom_point(aes(Item_Weight, Item_Outlet_Sales), colour = "violet", alpha = 0.3) +
  theme(axis.title = element_text(size = 8.5)) +
  ggtitle("Item Weight vs Outlet Sales")

# Item_Visibility vs Item_Outlet_Sales
p10 = ggplot(train) +
  geom_point(aes(Item_Visibility, Item_Outlet_Sales), colour = "violet", alpha = 0.3) +
  theme(axis.title = element_text(size = 8.5)) +
  ggtitle("Item Visibility vs Outlet Sales")

# Item_MRP vs Item_Outlet_Sales
p11 = ggplot(train) +
  geom_point(aes(Item_MRP, Item_Outlet_Sales), colour = "violet", alpha = 0.3) +
  theme(axis.title = element_text(size = 8.5)) +
  ggtitle("Item MRP vs Outlet Sales")

# Combine the plots
second_row_2 = plot_grid(p10, p11, ncol = 2)
plot_grid(p9, second_row_2, nrow = 2)


# Item_Type vs Item_Outlet_Sales
p12 = ggplot(train) +
  geom_violin(aes(Item_Type, Item_Outlet_Sales), fill = "magenta") +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1),
    axis.text = element_text(size = 6),
    axis.title = element_text(size = 8.5)
  ) +
  ggtitle("Item Type vs Outlet Sales")

# Item_Fat_Content vs Item_Outlet_Sales
p13 = ggplot(train) +
  geom_violin(aes(Item_Fat_Content, Item_Outlet_Sales), fill = "magenta") +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1),
    axis.text = element_text(size = 8),
    axis.title = element_text(size = 8.5)
  ) +
  ggtitle("Item Fat Content vs Outlet Sales")

# Outlet_Identifier vs Item_Outlet_Sales
p14 = ggplot(train) +
  geom_violin(aes(Outlet_Identifier, Item_Outlet_Sales), fill = "magenta") +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1),
    axis.text = element_text(size = 8),
    axis.title = element_text(size = 8.5)
  ) +
  ggtitle("Outlet Identifier vs Outlet Sales")

# Combine plots
second_row_3 = plot_grid(p13, p14, ncol = 2)
plot_grid(p12, second_row_3, ncol = 1)

ggplot(train) + 
  geom_violin(aes(Outlet_Size, Item_Outlet_Sales), fill = "magenta")

p15 = ggplot(train) +
  geom_violin(aes(Outlet_Location_Type, Item_Outlet_Sales), fill = "magenta") +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1),
    axis.title = element_text(size = 8.5)
  ) +
  ggtitle("Outlet Location Type vs Outlet Sales")

p16 = ggplot(train) +
  geom_violin(aes(Outlet_Type, Item_Outlet_Sales), fill = "magenta") +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1),
    axis.title = element_text(size = 8.5)
  ) +
  ggtitle("Outlet Type vs Outlet Sales")

plot_grid(p15, p16, ncol = 1)	

#Imputing Missing Value
# Find missing Item_Weight indices
missing_index = which(is.na(combi$Item_Weight))

# Fill missing Item_Weight values with mean of matching Item_Identifier
for(i in missing_index) {
  item = combi$Item_Identifier[i]
  combi$Item_Weight[i] = mean(combi$Item_Weight[combi$Item_Identifier == item], na.rm = TRUE)
}

# Visualizing Item_Visibility distribution
ggplot(combi) +
  geom_histogram(aes(Item_Visibility), bins = 100) +
  ggtitle("Distribution of Item_Visibility") +
  xlab("Item Visibility") +
  ylab("Count")

#Replace Zeros
visibility_zero_index = which(combi$Item_Visibility == 0)

for(i in visibility_zero_index) {
  item = combi$Item_Identifier[i]
  combi$Item_Visibility[i] = mean(combi$Item_Visibility[combi$Item_Identifier == item], na.rm = TRUE)
}
ggplot(combi) +
geom_histogram (aes (
Item_Visibility),
bins = 100)

# Define item categories
perishable = c("Breads", "Breakfast", "Dairy", "Fruits and Vegetables", "Meat", "Seafood")
non_perishable = c("Baking Goods", "Canned", "Frozen Foods", "Hard Drinks",
                   "Health and Hygiene", "Household", "Soft Drinks")

# Create new feature 'Item_Type_new'
combi[, Item_Type_new := ifelse(Item_Type %in% perishable, "perishable",
                         ifelse(Item_Type %in% non_perishable, "non_perishable", "not_sure"))]

# Check distribution of Item_Type_new
table(combi$Item_Type_new , substr(combi$Item_Identifier,1,2)


# Extract the first two letters of Item_Identifier to form Item_category
combi[, Item_category := substr(Item_Identifier, 1, 2)]

# Mark all 'NC' (Non-Consumable) items as Non-Edible in Item_Fat_Content
combi$Item_Fat_Content[combi$Item_category == "NC"] <- "Non-Edible"

# Calculate number of years each outlet has been operating (as of 2013)
combi[, Outlet_Years := 2013 - Outlet_Establishment_Year]

# Convert Outlet_Establishment_Year into a factor for modeling
combi$Outlet_Establishment_Year <- as.factor(combi$Outlet_Establishment_Year)

# Create a new feature: price per unit weight
combi[, price_per_unit_wt := Item_MRP / Item_Weight]

# Create MRP clusters based on Item_MRP values
combi[, Item_MRP_clusters := ifelse(Item_MRP < 69, "1st",
                             ifelse(Item_MRP >= 69 & Item_MRP < 136, "2nd",
                             ifelse(Item_MRP >= 136 & Item_MRP < 203, "3rd", "4th")))]

# Label Encoding for Ordinal Variables
# -----------------------------------
combi[, Outlet_Size_num := ifelse(Outlet_Size == "Small", 0,
                           ifelse(Outlet_Size == "Medium", 1, 2))]

combi[, Outlet_Location_Type_num := ifelse(Outlet_Location_Type == "Tier 3", 0,
                                    ifelse(Outlet_Location_Type == "Tier 2", 1, 2))]

# Remove original categorical columns after encoding
combi[, c("Outlet_Size", "Outlet_Location_Type") := NULL]


# One-Hot Encoding for Nominal Variables
# -------------------------------------
library(caret)  # Required for dummyVars()
library(data.table)

# Create dummy variable transformer (excluding identifiers and ordinal/factor columns)
ohe <- dummyVars("~ .", 
                 data = combi[, -c("Item_Identifier", "Outlet_Establishment_Year", "Item_Type"), with = FALSE],
                 fullRank = TRUE)

# Apply one-hot encoding
ohe_df <- data.table(predict(ohe, newdata = combi[, -c("Item_Identifier", "Outlet_Establishment_Year", "Item_Type"), with = FALSE]))

# Combine back with Item_Identifier column
combi <- cbind(combi[, .(Item_Identifier)], ohe_df)

#Remove Sekweness
# Log transformation (+1 avoids log(0) errors)
combi[, Item_Visibility := log(Item_Visibility + 1)]

# Apply same transformation to price_per_unit_wt
combi[, price_per_unit_wt := log(price_per_unit_wt + 1)]

#scalling numeric predictors
# Get numeric feature columns
num_vars <- which(sapply(combi, is.numeric))
num_vars_names <- names(combi)[num_vars]

# Select only numeric features (excluding target variable)
combi_numeric <- combi[, setdiff(num_vars_names, "Item_Outlet_Sales"), with = FALSE]

# Normalize numeric features (centering and scaling)
library(caret)
prep_num <- preProcess(combi_numeric, method = c("center", "scale"))
combi_numeric_norm <- predict(prep_num, combi_numeric)

# Remove old numeric columns and replace with normalized ones
combi[, setdiff(num_vars_names, "Item_Outlet_Sales") := NULL]
combi <- cbind(combi, combi_numeric_norm)

train_rows <- nrow(train)  # store original training data row count
combi <- rbind(train, test)

# Splitting combined data back into train and test sets
train <- combi[1:nrow(train_data)]
test  <- combi[(nrow(train_data) + 1):nrow(combi)]

# Remove target column from test (it only has NAs)
test[, Item_Outlet_Sales := NULL]

# 1 Load required library
library(corrplot)
library(data.table)

# 2 Make sure 'train' is a data.table (if not already)
train <- as.data.table(train)

# 3 Select numeric columns only
numeric_cols <- names(train)[sapply(train, is.numeric)]

# 4 Subset only those columns
train_numeric <- train[, ..numeric_cols]

# 5 Compute correlation matrix safely
cor_train <- cor(train_numeric, use = "complete.obs")

# 6️Plot the correlation matrix
corrplot(
  cor_train,
  method = "pie",          # same pie-style as your image
  type = "lower",          # show only lower triangle
  tl.cex = 0.9,            # label size
  tl.col = "red",          # label color
  col = colorRampPalette(c("lightblue", "white", "brown"))(200)
)



dim(test)
colnames(test)
summary(test$Item_Outlet_Sales)

setdiff(unique(test$Outlet_Identifier), unique(train$Outlet_Identifier))
test$Outlet_Identifier <- factor(test$Outlet_Identifier, levels = levels(train$Outlet_Identifier))
test$Outlet_Type <- factor(test$Outlet_Type, levels = levels(train$Outlet_Type))
test$Item_Fat_Content <- factor(test$Item_Fat_Content, levels = levels(train$Item_Fat_Content))
test$Item_Outlet_Sales <- predict(linear_reg_mod, newdata = test)
submission <- data.frame(
  Item_Identifier = test$Item_Identifier,
  Outlet_Identifier = test$Outlet_Identifier,
  Item_Outlet_Sales = test$Item_Outlet_Sales
)

write.csv(submission, "Linear_Reg_submit.csv", row.names = FALSE)
cat("Predictions generated successfully and saved as 'Linear_Reg_submit.csv'")


#Random Forest

set.seed(1237)

my_control <- trainControl(method = "cv", number = 5)

tgrid <- expand.grid(
  .mtry = c(3:10),
  .splitrule = "variance",
  .min.node.size = c(10, 15, 20)
)

x_train <- as.data.frame(train[, !(names(train) %in% c("Item_Identifier", "Item_Outlet_Sales"))])
y_train <- train$Item_Outlet_Sales

rf_mod <- train(
  x = x_train,
  y = y_train,
  method = "ranger",
  trControl = my_control,
  tuneGrid = tgrid,
  num.trees = 400,
  importance = "permutation"
)

print(rf_mod)
