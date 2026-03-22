# Goal: Identify what drives product success on Etsy, focusing on pricing, ratings, and review volume, and evaluate how brand scale (number of listings) relates to overall performance.

library(tidytext)
library(stringr)
library(tidyverse)

setwd("C:/Users/Andrew Allred/Documents/PersonalProjects/Data_Analysis_Projects/etsy/")

etsy_raw <- read_csv('/data/etsy.csv')

# ----------------------------------------
# DATA CLEANING & FEATURE ENGINEERING
# ----------------------------------------

# Notes:
# - All data was scraped on 10/3/2021
# - Dataset does NOT include total quantity bought
# - Relying on Reviews(Post-purchase)
# - Dropping url, scraped_at, currency, availability (4 out of stock)

# Fix data types
etsy <- etsy_raw %>%
  mutate(
    price = as.numeric(price),
    average_rating = as.numeric(average_rating),
    reviews_count = as.numeric(reviews_count)
  )

# Drop irrelevant columns
etsy <- etsy %>% select(-url, -scraped_at, -currency, -availability)

# Rename price to include currency type
etsy <- etsy %>% rename(price_usd = price)

# Reorganize category to subcategories
etsy <- etsy %>% 
  separate(
    category, 
    into = c("main_cat", "sub_cat1", "sub_cat2"), 
    sep = " < "
    )

# How many products by unique brands
etsy %>% 
  count(brand, sort = TRUE)
# 3574 rows of unique brands (Max = 111, Min = 1)

# Retrieve length of description to use for tests later
etsy <- etsy %>%
  mutate(
    name_length = nchar(name),
    description_length = nchar(description)
  )

# Instead of a list of pictures, include how many photos per listing
etsy <- etsy %>%
  mutate(photo_count = str_count(images, "~") + 1) %>% 
  select(-images)

# Breakdown product_details into Handmade and Digital 
etsy <- etsy %>%
  mutate(
    product_handmade = ifelse(
      !is.na(product_details) & str_detect(product_details, "^Handmade"),
      1, 0
    ),
    product_digital = ifelse(
      !is.na(product_details) & str_detect(product_details, "^Digital"),
      1, 0
    ),
    product_other = ifelse(
      is.na(product_details) |
        (!str_detect(product_details, "^Handmade") & 
           !str_detect(product_details, "^Digital")),
      1, 0
    )
  )

# Quick check of NA values
# 8.75% in sub_cat2 which is expected
etsy %>%
  summarise(across(everything(), ~ mean(is.na(.)) * 100))

# Checking distributions
summary(etsy$price_usd)
summary(etsy$average_rating)
summary(etsy$reviews_count)

# Check for extreme outliers
# PRICE_USD
outliers_price_plot <- ggplot(etsy, aes(x = "", y = price_usd)) +
  geom_boxplot(fill = "lightblue", outlier.color = "red") +
  scale_y_continuous(trans = "log1p") +
  labs(
    title = "Review Price Distribution (Log Scale)",
    x = "", 
    y = "Price (USD)") +
  theme_bw()
outliers_price_plot

quantile(etsy$price_usd, c(0.90, 0.95, 0.99, 1.00), na.rm = TRUE)

# Capped any data outside the 99 quantile to the max price
upper_99 <- quantile(etsy$price_usd, 0.99, na.rm = TRUE)
etsy <- etsy %>%
  mutate(price_capped = pmin(price_usd, upper_99))
etsy

# REVIEWS_COUNT
outliers_reviews_plot <- ggplot(etsy, aes(x = "", y = reviews_count)) +
  geom_boxplot(fill = "lightgreen", outlier.color = "red") +
  labs(
    title = "Review Count Distribution (Log Scale)",
    y = "Reviews",
    x = ""
  ) +
  theme_bw()
outliers_reviews_plot

# Log the Reviews to fix skew 
etsy <- etsy %>%
  mutate(log_reviews = log1p(reviews_count))

# New Plot for Log Reviews
outliers_reviews_plot <- ggplot(etsy, aes(x = "", y = log_reviews)) +
  geom_boxplot(fill = "lightgreen", outlier.color = "red") +
  labs(
    title = "Log Review Count Distribution",
    y = "Log(Reviews + 1)",
    x = ""
  ) +
  theme_bw() +
  theme(
    axis.text.x = element_blank(),
    axis.ticks.x = element_blank()
  )
outliers_reviews_plot

# Overview of prepped dataset
etsy

# ----------------------------------------
# DATA CLEANING & FEATURE ENGINEERING
# ----------------------------------------

# Price vs Success
# Goal: Identify what drives product success on Etsy, focusing on pricing, ratings, and review volume, and evaluate how brand scale (number of listings) relates to overall performance.

library(tidytext)
library(stringr)
library(tidyverse)

setwd("C:/Users/Andrew Allred/Documents/PersonalProjects/Data_Analysis_Projects/etsy/")

etsy_raw <- read_csv('etsy.csv')

# ----------------------------------------
# DATA CLEANING & FEATURE ENGINEERING
# ----------------------------------------

# Notes:
# - All data was scraped on 10/3/2021
# - Dataset does NOT include total quantity bought
# - Relying on Reviews(Post-purchase)
# - Dropping url, scraped_at, currency, availability (4 out of stock)

# Fix data types
etsy <- etsy_raw %>%
  mutate(
    price = as.numeric(price),
    average_rating = as.numeric(average_rating),
    reviews_count = as.numeric(reviews_count)
  )

# Drop irrelevant columns
etsy <- etsy %>% select(-url, -scraped_at, -currency, -availability)

# Rename price to include currency type
etsy <- etsy %>% rename(price_usd = price)

# Reorganize category to subcategories
etsy <- etsy %>% 
  separate(
    category, 
    into = c("main_cat", "sub_cat1", "sub_cat2"), 
    sep = " < "
  )

# How many products by unique brands
etsy %>% 
  count(brand, sort = TRUE)
# 3574 rows of unique brands (Max = 111, Min = 1)

# Retrieve length of description to use for tests later
etsy <- etsy %>%
  mutate(
    name_length = nchar(name),
    description_length = nchar(description)
  )

# Instead of a list of pictures, include how many photos per listing
etsy <- etsy %>%
  mutate(photo_count = str_count(images, "~") + 1) %>% 
  select(-images)

# Breakdown product_details into Handmade and Digital 
etsy <- etsy %>%
  mutate(
    product_handmade = ifelse(
      !is.na(product_details) & str_detect(product_details, "^Handmade"),
      1, 0
    ),
    product_digital = ifelse(
      !is.na(product_details) & str_detect(product_details, "^Digital"),
      1, 0
    ),
    product_other = ifelse(
      is.na(product_details) |
        (!str_detect(product_details, "^Handmade") & 
           !str_detect(product_details, "^Digital")),
      1, 0
    )
  )

# Quick check of NA values
# 8.75% in sub_cat2 which is expected
etsy %>%
  summarise(across(everything(), ~ mean(is.na(.)) * 100))

# Checking distributions
summary(etsy$price_usd)
summary(etsy$average_rating)
summary(etsy$reviews_count)

# Check for extreme outliers
# PRICE_USD
outliers_price_plot <- ggplot(etsy, aes(x = "", y = price_usd)) +
  geom_boxplot(fill = "lightblue", outlier.color = "red") +
  scale_y_continuous(trans = "log1p") +
  labs(
    title = "Review Price Distribution (Log Scale)",
    x = "", 
    y = "Price (USD)") +
  theme_bw()
outliers_price_plot

quantile(etsy$price_usd, c(0.90, 0.95, 0.99, 1.00), na.rm = TRUE)

# Capped any data outside the 99 quantile to the max price
upper_99 <- quantile(etsy$price_usd, 0.99, na.rm = TRUE)
etsy <- etsy %>%
  mutate(price_capped = pmin(price_usd, upper_99))
etsy

# REVIEWS_COUNT
outliers_reviews_plot <- ggplot(etsy, aes(x = "", y = reviews_count)) +
  geom_boxplot(fill = "lightgreen", outlier.color = "red") +
  labs(
    title = "Review Count Distribution (Log Scale)",
    y = "Reviews",
    x = ""
  ) +
  theme_bw()
outliers_reviews_plot

# Log the Reviews to fix skew 
etsy <- etsy %>%
  mutate(log_reviews = log1p(reviews_count))

# New Plot for Log Reviews
outliers_reviews_plot <- ggplot(etsy, aes(x = "", y = log_reviews)) +
  geom_boxplot(fill = "lightgreen", outlier.color = "red") +
  labs(
    title = "Log Review Count Distribution",
    y = "Log(Reviews + 1)",
    x = ""
  ) +
  theme_bw() +
  theme(
    axis.text.x = element_blank(),
    axis.ticks.x = element_blank()
  )
outliers_reviews_plot

# Overview of prepped dataset
etsy

# ----------------------------------------
# GENERAL VISUALIZATIONS
# ----------------------------------------

# Price vs Success
plot_price_vs_success <- ggplot(etsy, aes(x = price_capped, y = log_reviews)) +
  geom_point(alpha = 0.2, color = "darkblue") +
  geom_smooth(color = "orange", se = TRUE) +
  labs(
    title = "Price vs Product Success",
    subtitle = "Log-transformed review counts used to reduce skew",
    x = "Price (USD, capped at 99th percentile)",
    y = "Log(Reviews + 1)"
  )
plot_price_vs_success
ggsave("outputs/plots/plot_price_vs_success.png", plot_price_vs_success, width = 9, height = 6)

# Photo Count
plot_photo_vs_success <- ggplot(etsy, aes(x = factor(photo_count), y = log_reviews)) +
  geom_boxplot(fill = "lightgreen") +
  labs(
    title = "Photo Count vs Product Success",
    subtitle = "More photos show limited impact on engagement",
    x = "Number of Photos",
    y = "Log(Reviews + 1)"
  ) 
plot_photo_vs_success
ggsave("outputs/plots/plot_photo_vs_success.png", plot_photo_vs_success, width = 9, height = 6)

# Based off of this trend, more photos do not significantly lead to more success

# Title Length
plot_title_vs_success <- ggplot(etsy, aes(x = name_length, y = log_reviews)) +
  geom_point(alpha = 0.2, color = "darkgreen") +
  geom_smooth(color = "orange") +
  labs(
    title = "Title Length vs Product Success",
    subtitle = "Weak relationship with diminishing returns",
    x = "Title Length (characters)",
    y = "Log(Reviews + 1)"
  )
plot_title_vs_success
ggsave("outputs/plots/plot_title_vs_success.png", plot_title_vs_success, width = 9, height = 6)

# Description Length
plot_description_vs_success <- ggplot(etsy, aes(x = name_length, y = log_reviews)) +
  geom_point(alpha = 0.2, color = "darkgreen") +
  geom_smooth(color = "orange") +
  labs(
    title = "Description Length vs Product Success",
    subtitle = "Weak relationship with diminishing returns",
    x = "Description Length (characters)",
    y = "Log(Reviews + 1)"
  )
plot_description_vs_success
ggsave("outputs/plots/plot_description_vs_success.png", plot_description_vs_success, width = 9, height = 6)

# ----------
# Looking at Individual Brands
# ----------
brand_summary <- etsy %>%
  group_by(brand) %>%
  summarise(
    num_products = n(),
    total_reviews = sum(reviews_count, na.rm = TRUE),
    avg_reviews = mean(reviews_count, na.rm = TRUE),
    avg_rating = mean(average_rating, na.rm = TRUE)
  ) %>%
  ungroup()
brand_summary

top_10_brands <- brand_summary %>%
  arrange(desc(total_reviews)) %>%
  slice_head(n = 10)
top_10_brands

bottom_10_brands <- brand_summary %>%
  filter(num_products > 5) %>%  # avoids random small sellers
  arrange(total_reviews) %>%
  slice_head(n = 10)
bottom_10_brands

brand_compare <- bind_rows(
  top_10_brands %>% mutate(group = "Top 10"),
  bottom_10_brands %>% mutate(group = "Bottom 10")
)

brand_products_compare <- ggplot(brand_compare, aes(x = reorder(brand, num_products), y = num_products, fill = group)) +
  geom_col() +
  coord_flip() +
  labs(
    title = "Top vs Bottom Brands by Number of Products",
    subtitle = "Comparison of listing volume across high and low performing brands",
    x = "Brand",
    y = "Number of Listings"
  ) +
  scale_fill_manual(values = c("Top 10" = "steelblue", "Bottom 10" = "tomato")) +
  theme_minimal()
brand_products_compare
ggsave("outputs/plots/brand_products_compare.png", brand_products_compare, width = 9, height = 6)

brand_reviews_compare <- ggplot(brand_compare, aes(x = reorder(brand, total_reviews), y = total_reviews, fill = group)) +
  geom_col() +
  geom_text(
    aes(label = paste0("Products: ", num_products)),
    hjust = -0.1,
    size = 3
  ) +
  coord_flip() +
  labs(
    title = "Top vs Bottom Brands by Total Reviews",
    subtitle = "Labels indicate number of listings per brand",
    x = "Brand",
    y = "Total Reviews"
  ) +
  scale_fill_manual(values = c("Top 10" = "steelblue", "Bottom 10" = "tomato")) +
  theme_minimal()
ggsave("outputs/plots/brand_reviews_compare.png", brand_reviews_compare, width = 9, height = 6)

brand_summary <- brand_summary %>%
  mutate(reviews_per_product = total_reviews / num_products)

brand_summary_filtered <- brand_summary %>%
  filter(num_products >= 5)

plot_brand_efficiency <- ggplot(brand_summary_filtered %>% 
         filter(brand %in% brand_compare$brand),
       aes(x = reorder(brand, reviews_per_product), y = reviews_per_product, label = paste0("Products: ", num_products))) +
  geom_col(fill = "purple") +
  coord_flip() +
  labs(
    title = "Brand Efficiency: Reviews per Product",
    subtitle = "Measures engagement per listing",
    x = "Brand",
    y = "Reviews per Product"
  ) +
  theme_minimal()
plot_brand_efficiency
ggsave("outputs/plots/plot_brand_efficiency.png", plot_brand_efficiency, width = 9, height = 6)

# ----------
# Top Products
# ----------
top_products <- etsy %>%
  filter(reviews_count >= quantile(reviews_count, 0.95, na.rm = TRUE))
top_products

etsy <- etsy %>%
  mutate(
    product_group = ifelse(
      reviews_count >= quantile(reviews_count, 0.95, na.rm = TRUE),
      "Top Products",
      "Other Products"
    )
  )

price_compare_prod <- ggplot(etsy, aes(x = product_group, y = price_capped, fill = product_group)) +
  geom_boxplot(alpha = 0.8) +
  labs(
    title = "Price Comparison: Top vs Other Products",
    subtitle = "Prices capped at the 99th percentile for readability",
    x = NULL,
    y = "Price (USD)"
  ) +
  theme_minimal() +
  theme(legend.position = "none")
price_compare_prod
ggsave("outputs/plots/price_compare_prod.png", price_compare_prod, width = 9, height = 6)

photo_compare_prod <- ggplot(etsy, aes(x = product_group, y = photo_count, fill = product_group)) +
  geom_boxplot(alpha = 0.8) +
  labs(
    title = "Photo Count Comparison: Top vs Other Products",
    x = NULL,
    y = "Number of Photos"
  ) +
  theme_minimal() +
  theme(legend.position = "none")
photo_compare_prod
ggsave("outputs/plots/photo_compare_prod.png", photo_compare_prod, width = 9, height = 6)

title_compare_prod <- ggplot(etsy, aes(x = product_group, y = name_length, fill = product_group)) +
  geom_boxplot(alpha = 0.8) +
  labs(
    title = "Title Length Comparison: Top vs Other Products",
    x = NULL,
    y = "Title Length (Characters)"
  ) +
  theme_minimal() +
  theme(legend.position = "none")
title_compare_prod
ggsave("outputs/plots/title_compare_prod.png", title_compare_prod, width = 9, height = 6)

description_compare_prod <- ggplot(etsy, aes(x = product_group, y = description_length, fill = product_group)) +
  geom_boxplot(alpha = 0.8) +
  labs(
    title = "Description Length Comparison: Top vs Other Products",
    x = NULL,
    y = "Description Length (Characters)"
  ) +
  theme_minimal() +
  theme(legend.position = "none")
description_compare_prod
ggsave("outputs/plots/description_compare_prod.png", description_compare_prod, width = 9, height = 6)

product_comparison <- etsy %>%
  group_by(product_group) %>%
  summarise(
    median_price = median(price_capped, na.rm = TRUE),
    median_photos = median(photo_count, na.rm = TRUE),
    median_title_length = median(name_length, na.rm = TRUE),
    median_description_length = median(description_length, na.rm = TRUE),
    median_rating = median(average_rating, na.rm = TRUE),
    median_reviews = median(reviews_count, na.rm = TRUE),
    count = n(),
    .groups = "drop"
  )
product_comparison

product_comparison_long <- product_comparison %>%
  select(product_group, median_price, median_photos, median_title_length, median_description_length, median_rating) %>%
  pivot_longer(
    cols = -product_group,
    names_to = "metric",
    values_to = "value"
  )

product_medians <- ggplot(product_comparison_long, aes(x = product_group, y = value, fill = product_group)) +
  geom_col() +
  facet_wrap(~ metric, scales = "free_y") +
  labs(
    title = "Median Listing Characteristics: Top vs Other Products",
    x = NULL,
    y = "Median Value"
  ) +
  theme_minimal() +
  theme(legend.position = "none")
product_medians
ggsave("outputs/plots/product_medians.png", product_medians, width = 9, height = 6)

product_comparison_scaled <- product_comparison %>%
  mutate(across(
    starts_with("median_"),
    scale
  )) %>%
  pivot_longer(
    cols = starts_with("median_"),
    names_to = "metric",
    values_to = "value"
  )

scaled_product_comparison <- ggplot(product_comparison_scaled, aes(x = metric, y = value, fill = product_group)) +
  geom_col(position = "dodge") +
  labs(
    title = "Standardized Comparison of Listing Characteristics",
    y = "Standardized Value"
  ) +
  theme_minimal()
scaled_product_comparison
ggsave("outputs/plots/scaled_product_comparison.png", scaled_product_comparison, width = 9, height = 6)

# ----------
# Keyword/Text Analysis 
# ----------
# Title
top_words <- top_products %>%
  select(name) %>%
  unnest_tokens(word, name) %>%
  count(word, sort = TRUE) %>%
  filter(n > 20)
top_words

all_words <- etsy %>%
  select(name) %>%
  unnest_tokens(word, name) %>%
  count(word, sort = TRUE)
all_words
all_words

top_words_prop <- top_products %>%
  select(name) %>%
  unnest_tokens(word, name) %>%
  count(word) %>%
  mutate(freq_top = n / sum(n))

all_words_prop <- etsy %>%
  select(name) %>%
  unnest_tokens(word, name) %>%
  count(word) %>%
  mutate(freq_all = n / sum(n))

word_comparison <- top_words_prop %>%
  inner_join(all_words_prop, by = "word") %>%
  mutate(lift = freq_top / freq_all)

top_keywords <- word_comparison %>%
  filter(n.x >= 50) %>%  # stronger threshold
  filter(str_detect(word, "^[a-z]+$")) %>%  # remove numbers/symbols
  filter(!word %in% c("ebooba", "krabbelschuhe")) %>%  # remove obvious noise
  arrange(desc(lift)) %>%
  slice_head(n = 15)

plot_brand_efficiency <- ggplot(top_keywords, aes(x = reorder(word, lift), y = lift, fill = lift)) +
  geom_col() +
  geom_text(
    aes(label = paste0("n=", n.x)),
    hjust = -0.2,
    size = 3
  ) +
  coord_flip() +
  scale_fill_gradient(low = "lightblue", high = "darkblue") +
  labs(
    title = "Keywords Overrepresented in Top Etsy Products",
    subtitle = "Lift > 1 indicates higher usage in top-performing listings\nLabels show frequency in top products",
    x = "Keyword",
    y = "Lift (Top vs All Products)"
  ) +
  theme_minimal() +
  theme(legend.position = "none")
plot_brand_efficiency
ggsave("outputs/plots/plot_brand_efficiency.png", plot_brand_efficiency, width = 9, height = 6)

# Description
brand_words <- etsy %>%
  distinct(brand) %>%
  pull(brand) %>%
  str_to_lower() 

# Words that are not meaningful to the product and create strong noise
junk_words <- c(
  "etsy", "shop", "item", "items", "listing", "listings",
  "shipping", "returns", "order", "orders",
  "please", "contact", "message",
  "retail", "redirected", "notification", "auto",
  "debit", "force", "nearest", "allowance", "credit", "paypal", "locations", "delivering", "charged", "estimates", "destination", "company", "resulting", "pay", "tension"
)

top_desc_words_prop <- top_products %>%
  select(description) %>%
  unnest_tokens(word, description) %>%
  anti_join(stop_words, by = "word") %>%
  count(word) %>%
  mutate(freq_top = n / sum(n))

all_desc_words_prop <- etsy %>%
  select(description) %>%
  unnest_tokens(word, description) %>%
  anti_join(stop_words, by = "word") %>%
  count(word) %>%
  mutate(freq_all = n / sum(n))

desc_word_comparison <- top_desc_words_prop %>%
  inner_join(all_desc_words_prop, by = "word") %>%
  mutate(lift = freq_top / freq_all)

top_desc_keywords <- desc_word_comparison %>%
  filter(n.x >= 100) %>%
  filter(str_detect(word, "^[a-z]+$")) %>%
  filter(!word %in% brand_words) %>%
  filter(!word %in% junk_words) %>%
  arrange(desc(lift)) %>%
  slice_head(n = 15)
top_desc_keywords

plot_description_keywords <- ggplot(top_desc_keywords, aes(x = reorder(word, lift), y = lift, fill = lift)) +
  geom_col() +
  geom_text(
    aes(label = paste0("n=", n.x)),
    hjust = -0.2,
    size = 3
  ) +
  coord_flip() +
  scale_fill_gradient(low = "lightblue", high = "darkblue") +
  labs(
    title = "Keywords Overrepresented in Top Product Descriptions",
    subtitle = "Lift > 1 indicates higher usage in top-performing listings\nLabels show frequency in top product descriptions",
    x = "Keyword",
    y = "Lift (Top vs All Products)"
  ) +
  theme_minimal() +
  theme(legend.position = "none")
plot_description_keywords
ggsave("outputs/plots/plot_description_keywords.png", plot_description_keywords, width = 9, height = 6)

# ----------
# Key Findings
# ----------

# T-testing
t.test(price_capped ~ product_group, data = etsy)
t.test(photo_count ~ product_group, data = etsy)
t.test(name_length ~ product_group, data = etsy)
t.test(description_length ~ product_group, data = etsy)
# Findings from t-testing of Top products 
# - Cheaper prices
# - 1.5 more photos
# - Longer titles (120 vs 107 chars)

# Regressional model
model <- lm(
  log_reviews ~ price_capped + average_rating + photo_count + name_length,
  data = etsy
)
summary(model)
# Regression highlights:
# - Higher prices are associated with fewer reviews
# - Longer titles are associated with more reviews
# - Ratings have a small positive effect
# - Photo count is not significant after controlling for other listing features
