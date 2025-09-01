setwd("C:/Users/dell/Desktop/DA Intern")
getwd()

#Data entry

data=read.csv("Retail Sales Analysis_utf.CSV"); data

data.dt=na.omit(data); data.dt
nrow(data.dt)

# Load libraries
library(readxl)
library(dplyr)
library(ggplot2)
library(cluster)
library(factoextra)

# Aggregate data by customer_id

customer.data = data.dt %>%
  group_by(customer_id, gender) %>%
  summarise(
    age = mean(age, na.rm = TRUE),
    total_quantity = sum(quantity, na.rm = TRUE),
    total_sales = sum(total_sale, na.rm = TRUE),
    avg_price = mean(price_per_unit, na.rm = TRUE),
    .groups = 'drop');
customer.data 

# Encode gender

customer.data$gender = ifelse(customer.data$gender == "Male", 1, 0);
customer.data$gender

# Remove customer_id for clustering

clustering.data = customer.data %>%
  select(-customer_id);
clustering.data

# Normalize data
clustering.data.scaled = scale(clustering.data); clustering.data.scaled

fviz_nbclust(clustering.data.scaled, kmeans, method = "wss") +
  labs(title = "Elbow Method for Optimal Clusters")
  theme(plot.title = element_text(hjust = 0.5))

#Apply K-Means CLustering

set.seed(123)
kmeans.result = kmeans(clustering.data.scaled, centers = 3, nstart = 25);
kmeans.result

# Add cluster info
customer.data$cluster = as.factor(kmeans.result$cluster);
customer.data$cluster

fviz_cluster(kmeans.result, data = clustering.data.scaled,
             geom = "point", ellipse.type = "norm", 
             ggtheme = theme_minimal()) +
  labs(title = "Customer Segments based on Behaviour") +
  theme(plot.title = element_text(hjust = 0.5, size = 14, face = "bold"))

# View cluster summaries

customer.data$cluster = as.factor(kmeans.result$cluster);
customer.data$cluster

cluster.summary = customer.data %>%
  group_by(cluster) %>%
  summarise(
    avg_age = mean(age),
    avg_sales = mean(total_sales),
    avg_quantity = mean(total_quantity),
    gender_ratio = mean(gender));
cluster.summary

#Interpretation & Suggestions:

#Cluster-1(RED):Small, tight cluster, far left (low Dim1). Likely high 
#spenders or older customers with distinct behavior. VIP perks, loyalty 
#rewards, premium services

#Cluster-2(GREEN):Middle cluster, somewhat spread. Likely moderate spenders, 
#possibly younger. Occasional discounts, bundle offers

#Cluster-3(BLUE):Large, dense cluster on right. Majority of customers, low purchase 
#activity. Mass email campaigns, flash sales	



