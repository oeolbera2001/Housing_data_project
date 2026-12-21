housing = read.csv("C:/Users/valer/Desktop/housingnozip.csv")

#we still have null values
colSums(is.na(housing))

#which rows have nulls?
housing[housing$unformattedPrice == 0, ]

#there are only 21 houses without price we shold remove
nrow(housing[housing$unformattedPrice == 0, ])
housing <- housing[!(housing$unformattedPrice == 0), ]

#for houses missing tax assesed value we will be replacing it by 60% of the price of the house as this value is always significantly lower than the price of the house
housing[is.na(housing$tax_assessed_value), ]

# Load ggplot2 package
library(ggplot2)

# Assuming your data frame is called 'housing'
# Create a scatter plot of price vs. tax_assessed_value

# Filter the data to remove rows with NA or 0 in tax_assessed_value
housing_filtered <- housing[!is.na(housing$tax_assessed_value) & housing$tax_assessed_value != 0, ]

# Create a scatter plot of unformattedPrice vs. tax_assessed_value with a trend line
ggplot(housing_filtered, aes(x = unformattedPrice, y = tax_assessed_value)) +
  geom_point(color = 'blue') +  # Scatter plot with blue points
  geom_smooth(method = "lm", color = "red", linetype = "dashed") +  # Trend line (linear model)
  labs(title = "Price vs Tax Assessed Value of Homes",
       x = "Price",
       y = "Tax Assessed Value") +
  theme_minimal()

# Fit a linear regression model (price -> tax_assessed_value)
model <- lm(tax_assessed_value ~ unformattedPrice, data = housing_filtered)

# Predict tax_assessed_value for houses with missing values
housing$tax_assessed_value <- ifelse(is.na(housing$tax_assessed_value),
                                     predict(model, newdata = housing),  # Using the model to predict missing values
                                     housing$tax_assessed_value)

# Check if the missing tax_assessed_value values have been replaced
summary(housing$tax_assessed_value)



#for NA baths and beds we want to set them to 0
housing$beds[is.na(housing$beds)] <- 0
housing$baths[is.na(housing$baths)] <- 0

#any house or lot that has null area and lot area can be removed
nrow(housing[is.na(housing$lot_area_value) & is.na(housing$area), ])
# there are only 69 of these
housing = housing[!(is.na(housing$lot_area_value) & is.na(housing$area)), ]

#set houses with if one is missing replace it with the other
# Replace NA values in lot_area_value with values from area, and vice versa
housing$lot_area_value <- ifelse(is.na(housing$lot_area_value), housing$area, housing$lot_area_value)
housing$area <- ifelse(is.na(housing$area), housing$lot_area_value, housing$area)

colSums(is.na(housing))
# we have no more NA or missing values YAY!!!

write.csv(housing, "C:/Users/valer/Desktop/housing_nonulls.csv", row.names = FALSE)


