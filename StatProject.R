# Research Question: Which varialbe has more impact on the price?
# Location, Price of house, or Square Footage?


# Metric: Price of Houses;

# Read Data In
data = read.csv("~/Desktop/School_Folder/College/Fall_2025/SLS/SLS_Project/USA_Housing_Dataset.csv")

####Cleaning Data

# Checking for Empty Data Points
colSums(is.na(data))

# Selecting Desired Data, and ensuring all the data has positive values.
library(dplyr)
analysis_df = data %>% 
  select(price, sqft_living, waterfront) %>%
  filter(
    price > 0,           # Taking Negative Prices Out
    sqft_living >= 0,
    waterfront >= 0 
  )

## Trying Again

breaks <- c(0, 250000, 500000, 750000, 1000000, max(data$price, na.rm = TRUE) + 1) 

# label for each bin
labels <- c("0-250K", "250K-500K", "500K-750K", "750K-1M", "1M+")

house_tier <- analysis_df %>%
  mutate(
    price_tier = cut(price, 
                     breaks = breaks,
                     labels = labels,
                     right = FALSE, # Makes intervals
                     include.lowest = TRUE # Includes starting point
    )
  )

print(table(house_tier$price_tier))
tiers <- levels(house_tier$price_tier)


for(tier in tiers){
  current_tier_data = house_tier %>%
    filter(price_tier == tier)
  
  if (nrow(current_tier_data) < 20 | length(unique(current_tier_data$waterfront)) < 2) {
    (paste("Skipping tier:", tier, "- Insufficient data or variance."))       # AI helped me here
    next
  } # making sure there are enough rows, and making sure that the house range has a house with
  # a waterfront and no waterfront.
  
  
# Standardize the variables
# The scale function centers (mean=0) and scales (SD=1) the data; aka Normalization
# Without the scale function, a unit increase in sqft_living would be weighed as equally as
# a unit increase in waterfront (which is yes/no)
  tier_data_standardized = current_tier_data %>%
    mutate(
      log_price = log(price),
      sqft_living_z = scale(sqft_living),
      waterfront_z= scale(waterfront)
    )
  
  tier_model = lm(log_price ~ sqft_living_z + waterfront_z, data = tier_data_standardized)
  
  # standardized coefficients 
  coefficients <- summary(tier_model)$coefficients
  
  all_tier_coefficients[[tier]] <- data.frame(
    Price_Tier = tier,
    Waterfront_Beta = coefficients["waterfront_z", "Estimate"], # extracting variables
    Sqft_Living_Beta = coefficients["sqft_living_z", "Estimate"],  # extracting variables
    "R-squared" =  summary(tier_model)$adj.r.squared
  )
}

final_comparison_table <- do.call(rbind, all_tier_coefficients)

# Pivot to a longer table so that variables are easy to compare
library(tidyr)
plot_data <- final_comparison_table %>%
  select(Price_Tier, Waterfront_Beta, Sqft_Living_Beta) %>%
  pivot_longer(
    cols = c(Waterfront_Beta, Sqft_Living_Beta),
    names_to = "Predictor",
    values_to = "Standardized_Beta"
  )


library(ggplot2)

# position = dodge: pleases bars side by side and works with spacing
# stat identity is needed as heights are being provided
ggplot(plot_data, aes(x = Price_Tier, y = Standardized_Beta, fill = Predictor)) +
  geom_bar(stat = "identity", position = position_dodge(width = 0.8)) +
  labs(
    title = "Relative Influence (Beta) of Factors Across Price Tiers",
    x = "House Price Tier",
    y = "Standardized Beta Coefficient",
    fill = "Predictor Variable"
  ) +
  scale_fill_manual(
    values = c("Sqft_Living_Beta" = "orange", "Waterfront_Beta" = "turquoise"),
    labels = c("Sqft Living", "Waterfront")
  )






