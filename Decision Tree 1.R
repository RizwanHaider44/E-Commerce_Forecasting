# 1. Load libraries
if(!require(rpart)) install.packages("rpart")
if(!require(rpart.plot)) install.packages("rpart.plot")
if(!require(readxl)) install.packages("readxl")

library(rpart)
library(rpart.plot)
library(readxl)

# 2. Load Data
setwd("C:\\Users\\User1\\Downloads")
raw_data <- read_excel("real data Brazilian E-Commerce Public Dataset by Olist csv.xlsx")

# 3. Prepare the "Rich" Dataset (Price + Freight)
print("Merging data...")

# Get main category per order
main_category <- aggregate(product_category_name ~ order_id, data=raw_data, head, 1)

# Get financial totals per order
order_details <- aggregate(cbind(price, freight_value, payment_installments) ~ order_id, 
                           data=raw_data, sum)

# Merge them
full_data <- merge(main_category, order_details, by="order_id")

# 4. Set Targets
# 1 if Bed & Bath, 0 if anything else
full_data$Target <- ifelse(full_data$product_category_name == "cama_mesa_banho", 1, 0)
full_data$Target <- as.factor(full_data$Target)

# 5. Build the Complex Tree
# Balanced Approach: We use a balanced prior (0.5, 0.5) to ensure the model can identify signals in the minority class (Bed & Bath) effectively.
print("Building the Financial Tree...")

complex_tree <- rpart(Target ~ price + freight_value + payment_installments, 
                      data = full_data, 
                      method = "class", 
                      parms = list(prior = c(0.5, 0.5)), 
                      control = rpart.control(cp = 0.001, maxdepth = 5))

# 6. Save to PDF
pdf("Complex_Decision_Tree_Formal.pdf", width=18, height=10)

rpart.plot(complex_tree, 
           main = "Behavioral Profile: Financial Factors (Formal)", 
           
           # --- FORMAL STYLE ---
           type = 1,             
           extra = 106,          
           under = TRUE,         
           fallen.leaves = TRUE, 
           
           # --- STYLING ---
           box.palette = "BuGn", 
           shadow.col = "gray", 
           nn = TRUE,            
           cex = 0.7)

dev.off()

print