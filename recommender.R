# =====================================
# RULE-BASED PRODUCT RECOMMENDER SYSTEM
# =====================================

# Load Required Libraries
library(dplyr)
library(tidyr)
library(ggplot2)
library(readr)

# -------------------------------
#  Load the Dataset
# -------------------------------

# Adjust file path if needed
data <- read_csv("istanbul_sales_data.csv")

# Preview the dataset
cat("Initial data preview:\n")
print(head(data))

# -------------------------------
#  Clean and Explore dataset
# -------------------------------

# Remove rows with missing essential values
data_clean <- data %>%
    filter(!is.na(customer_id) & !is.na(category) & !is.na(quantity))

cat("\nRows after cleaning:", nrow(data_clean), "\n")

# Check how many unique users and categories
num_users <- length(unique(data_clean$customer_id))
num_categories <- length(unique(data_clean$category))

cat("Unique Users:", num_users, "\n")
cat("Unique Categories:", num_categories, "\n")

# -------------------------------
# Define Rule-Based Mapping
# -------------------------------

# Map categories to recommended products
category_product_map <- list(
    "Technology" = "iPhone 16",
    "Cosmetics" = "Mac Make-Up Kit",
    "Food & Beverage" = "Organic Pineapple",
    "Books" = "Invisible Man",
    "Clothing" = "Levi's Jeans"
)

# -------------------------------
#  Select a User by user ID
# -------------------------------

test_user <- "C313884" # Replace with any customer_id from the data

# -------------------------------
# Analyze User's History
# -------------------------------

user_history <- data_clean %>%
    filter(customer_id == test_user) %>%
    group_by(category) %>%
    summarise(total_purchased = sum(quantity), .groups = "drop") %>%
    arrange(desc(total_purchased))

# -------------------------------
# Step 6: Recommend Product
# -------------------------------

if (nrow(user_history) == 0) {
    cat("⚠️ No purchase history found for user:", test_user, "\n")
} else {
    # Get the most frequently purchased category
    top_category <- user_history$category[1]
    cat("Top Category for User", test_user, ":", top_category, "\n")

    # Recommend product based on mapping
    if (top_category %in% names(category_product_map)) {
        recommended_product <- category_product_map[[top_category]]
        cat("✅ Recommended Product:", recommended_product, "\n")
    } else {
        cat("⚠️ No specific product mapped for this category:", top_category, "\n")
    }

    # -------------------------------
    #  Visualize User Behavior
    # -------------------------------

    ggplot(user_history, aes(x = reorder(category, -total_purchased), y = total_purchased)) +
        geom_col(fill = "steelblue") +
        labs(
            title = paste("Purchase Breakdown for User", test_user),
            x = "Category", y = "Total Quantity Purchased"
        ) +
        theme_minimal()
}

# -------------------------------
# Show Most Popular Categories Overall
# -------------------------------

category_summary <- data_clean %>%
    group_by(category) %>%
    summarise(total_quantity = sum(quantity), .groups = "drop") %>%
    arrange(desc(total_quantity))

ggplot(category_summary, aes(x = reorder(category, -total_quantity), y = total_quantity)) +
    geom_bar(stat = "identity", fill = "darkgreen") +
    labs(
        title = "Most Purchased Categories (All Users)",
        x = "Category", y = "Total Quantity"
    ) +
    theme_minimal()
