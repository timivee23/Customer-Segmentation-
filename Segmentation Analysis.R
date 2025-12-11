install.packages("readxl")

library(tidyverse)
library(readxl)
library(dplyr)
library(tidyr)
library(lubridate)
library(ggplot2)

read_xlsx("C:/Users/timik/OneDrive/Documents/PandF subcription Data.xlsx", 
         sheet = "Table1")
churned_customers <- PandF_subcription_Data %>% filter(!is.na(cancelledAt))
total_customers <- n_distinct(PandF_subcription_Data$storefrontUserShopifyId)
churn_rate <- (nrow(churned_customers) / total_customers) * 100
print(paste("Churn Rate: ", churn_rate, "%"))


retained_customers <- PandF_subcription_Data %>% filter(is.na(cancelledAt))
retention_rate <- (nrow(retained_customers) / total_customers) * 100
print(paste("Retention Rate: ", retention_rate, "%"))

# Subscription duration
PandF_subcription_Data$subscription_duration <- difftime(PandF_subcription_Data$cancelledAt, PandF_subcription_Data$createdAt, units = "days")

summary(PandF_subcription_Data$subscription_duration)
head(PandF_subcription_Data$subscription_duration)

mean_duration <- mean(PandF_subcription_Data$subscription_duration, na.rm = TRUE)
median_duration <- median(PandF_subcription_Data$subscription_duration, na.rm = TRUE)
get_mode <- function(v) {
  v <- v[!is.na(v)]  # Remove NA values
  uniqv <- unique(v)
  uniqv[which.max(tabulate(match(v, uniqv)))]
}

mode_duration <- get_mode(PandF_subcription_Data$subscription_duration)
print(paste("Mode Subscription Duration: ", mode_duration, " days"))

print(paste("Mean Subscription Duration: ", mean_duration, " days"))
print(paste("Median Subscription Duration: ", median_duration, " days"))

# Geographic distribution
geo_distribution <- PandF_subcription_Data %>% 
  group_by(shippingAddressZip) %>% 
  summarise(count = n()) %>% 
  arrange(desc(count))

print(geo_distribution)
View(geo_distribution)

#zipcode with the Highest count 
top_n <- 10
print(geo_distribution %>% head(top_n))

# percentage Total for each Zipcode 
geo_distribution <- geo_distribution %>% 
  mutate(percentage = (count / sum(count)) * 100)

print(geo_distribution)

#Geographic Distribution by Areacode  
geo_distribution1 <- PandF_subcription_Data %>% 
  group_by(`Area code`) %>% 
  summarise(count = n()) %>% 
  arrange(desc(count))
print(geo_distribution1)
View(geo_distribution1)

# percentage Total for each Areacode 
geo_distribution1 <- geo_distribution1 %>% 
  mutate(percentage = (count / sum(count)) * 100)
print(geo_distribution1)

# Churn and retention rates
ggplot(data.frame(rate = c(churn_rate, retention_rate), type = c("Churn", "Retention")), aes(x = type, y = rate)) + 
  geom_col() + 
  labs(x = "", y = "Rate (%)")

product_popularity <- PandF_subcription_Data %>% 
  group_by(subscriptionLineProductVariantTitle) %>% 
  summarise(count = n()) %>% 
  slice_max(count, n = top_n)
ggplot(product_popularity, aes(x = reorder(subscriptionLineProductVariantTitle, count), y = count)) + 
  geom_col() + 
  labs(x = "Product", y = "Count") + 
  theme(axis.text.x = element_text(angle = 90, vjust = 0.5, hjust = 1))

library(RColorBrewer)

colors <- brewer.pal(n = top_n, name = "Set3")

ggplot(product_popularity, aes(x = reorder(subscriptionLineProductVariantTitle, count), y = count, fill = subscriptionLineProductVariantTitle)) + 
  geom_col() + 
  labs(x = "Product", y = "Count") + 
  theme(axis.text.x = element_text(angle = 90, vjust = 0.5, hjust = 1)) +
  theme(legend.position = "none") +
  scale_fill_manual(values = colors)


install.packages("factoextra")
library(cluster)
library(factoextra)
library(ggplot2)

# Select relevant columns and scale the data
customer_data <- PandF_subcription_Data[, c("cyclesCompleted", "subscriptionLineQuantity", "subscriptionLinePrice")]
customer_data_scaled <- scale(customer_data)

# Perform K-Means clustering
set.seed(123)  # For reproducibility
kmeans_model <- kmeans(customer_data_scaled, centers = 3)
kmeans_model <- kmeans(customer_data_scaled, centers = 4)

# Add cluster labels to the data
customer_data$cluster <- kmeans_model$cluster

# Visualize the clusters
ggplot(customer_data, aes(x = cyclesCompleted, y = subscriptionLinePrice, color = factor(cluster))) + 
  geom_point()

colnames(PandF_subscription_Data)
PandF_subscription_Data <- PandF_subcription_Data[, -c(13)]
customer_data <- PandF_subscription_Data[, c(1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12)]



# Select relevant columns
customer_data <- PandF_subscription_Data[, c("cyclesCompleted", "subscriptionLineQuantity", "subscriptionLinePrice", "Area Code")]
# One-hot encode AreaCode
area_code_dummies <- model.matrix(~ AreaCode - 1, data = customer_data)
customer_data <- cbind(customer_data[, c("cyclesCompleted", "subscriptionLineQuantity", "subscriptionLinePrice")], area_code_dummies)

# Scale the data
customer_data_scaled <- scale(customer_data)

# Perform K-Means clustering
set.seed(123)  # For reproducibility
kmeans_model <- kmeans(customer_data_scaled, centers = 3)

# Add cluster labels to the data
customer_data$cluster <- kmeans_model$cluster

# Visualize the clusters
ggplot(customer_data, aes(x = cyclesCompleted, y = subscriptionLinePrice, color = factor(cluster))) + 
  geom_point()

















