## 1. Load Libraries
if(!require(rpart)) install.packages("rpart")
if(!require(rpart.plot)) install.packages("rpart.plot")
if(!require(readxl)) install.packages("readxl")

library(rpart)
library(rpart.plot)
library(readxl)

## 2. Load Data

setwd("C:\\Users\\User1\\Downloads")
raw_data <- read_excel("real data Brazilian E-Commerce Public Dataset by Olist csv.xlsx")

## --- DATA PREPARATION FOR TREE 1 ---
print

raw_data$product_category_name <- trimws(raw_data$product_category_name)

# 1. Create binary flags for the categories used in 'Negative Filter' strategy
categories_to_check <- c("cama_mesa_banho", "beleza_saude", "esporte_lazer", 
                         "informatica_acessorios", "relogios_presentes", 
                         "utilidades_domesticas", "moveis_decoracao")

for(cat in categories_to_check) {
  raw_data[[cat]] <- ifelse(raw_data$product_category_name == cat, 1, 0)
}

# 2. AGGREGATE BY ORDER (The "Cart" Logic)
# This identifies if an order contains ANY of these categories.
# This is what allows the tree to see if a 'Beauty' buyer also bought 'Bed & Bath'.
cart_data <- aggregate(raw_data[, categories_to_check], 
                       by = list(order_id = raw_data$order_id), 
                       FUN = max)

# 3. Set Target
cart_data$is_bed_bath <- as.factor(cart_data$cama_mesa_banho)

## --- BUILD DECISION TREE 1 (The Product Validator) ---
# ## Balanced Approach: We use a balanced prior (0.5, 0.5) to ensure the model 
# ## can identify signals in the minority class (Bed & Bath) effectively.
print("Building Tree 1...")

tree_model_balanced <- rpart(is_bed_bath ~ beleza_saude + esporte_lazer + 
                               informatica_acessorios + relogios_presentes + 
                               utilidades_domesticas + moveis_decoracao, 
                             data = cart_data, 
                             method = "class", 
                             parms = list(prior = c(0.5, 0.5)))

## --- SAVE TO PDF ---
pdf("Bed_Bath_Buyer_Profile_Formal - 1.pdf", width=14, height=8)

rpart.plot(tree_model_balanced, 
           main = "Customer Profile: Bed & Bath Buyers (Detailed)", 
           type = 1,              
           extra = 106,           
           under = TRUE,          
           fallen.leaves = TRUE,  
           box.palette = "BuGn",  
           shadow.col = "gray",   
           nn = TRUE,             
           cex = 0.8)            

dev.off()

print