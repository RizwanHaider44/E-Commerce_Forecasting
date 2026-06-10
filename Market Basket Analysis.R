# ================================
# Market Basket Analysis (MBA)
# Olist Brazilian E-Commerce Data
# ================================

# 1. Set working directory
setwd("C:/Users/RABAB/OneDrive/Desktop/AAMD Project")

# 2. Load required libraries
library(arules)
library(arulesViz)

# 3. Load dataset
df <- read.csv(
  "Brazilian E-Commerce Public Dataset by Olist.csv",
  stringsAsFactors = FALSE
)

# Inspect data
str(df)
head(df)

# 4. Split items column into baskets
item_list <- strsplit(df$items, ",\\s*")

# Remove duplicate items within each order
item_list_unique <- lapply(item_list, unique)

# 5. Convert to transactions object
transactions <- as(item_list_unique, "transactions")

# Summary of transactions
summary(transactions)

# 6. Item frequency analysis
itemFrequencyPlot(transactions,
                  topN = 15,
                  type = "absolute",
                  col = c("orange", rep("lightblue", 14)), 
                  main = "Top 15 Most Frequent Product Categories")

# 7. Initial Apriori attempt (expected to produce no rules due to many single-item transactions)
rules_all <- apriori(
  transactions,
  parameter = list(
    supp = 0.005,   # Minimum support of 0.5% ensures we capture even rare co-purchases
    conf = 0.5,     # Confidence threshold of 50% to focus on moderately strong rules
    minlen = 2      # Only consider rules with at least 2 items
  )
)

length(rules_all)

# 8. Filter transactions with at least 2 items
trans_multi <- transactions[size(transactions) > 1]

summary(trans_multi)

# 9. Apply Apriori on multi-item transactions
rules <- apriori(
  trans_multi,
  parameter = list(
    supp = 0.005,   # Same minimum support to retain rare but meaningful rules
    conf = 0.3,     # Lower confidence to allow identification of more rules in small dataset
    minlen = 2      # Minimum 2 items per rule to find co-purchase patterns
  )
)

#10. Number of rules generated
length(rules)



#11. Remove duplicate rules from rules object.
rules <- unique(rules)
# Total rules generated
length(rules)

# 12. Inspect top 5rules by lift
inspect(
  head(sort(rules, by = "lift"), 5)
)

#13. see all rules briefly
inspect(rules)

write(rules, file="MBA_rules.csv", sep=",", quote=TRUE, row.names=FALSE)
