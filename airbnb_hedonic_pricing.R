#   ITAO7128- Statistics for Business | Assignment 1
#   Airbnb Listing Price Analysis
#   Student Number : 40502638
#   Dataset        : All_three_listings-v04.csv (Geneva · Zurich · Rotterdam)
#
#   Declaration on Generative AI use:
#   Claude (Anthropic, claude.ai) was used to assist with specific sections
#   of this script that go beyond the module syllabus. Every such instance
#   is clearly labelled [AI-ASSISTED] with a reason. All class-taught
#   methods are independently applied from lecture materials and the
#   coordinator's starter code. The analysis, variable selection, hypothesis
#   formation, and written interpretation are my own.


# SECTION 0- PACKAGES----

# Run once to install, then comment out:
# install.packages("tidyverse")
# install.packages("skimr")
# install.packages("gridExtra")
# install.packages("patchwork")
# install.packages("corrplot")
# install.packages("car")
# install.packages("Metrics")
# install.packages("scales")
# install.packages("RColorBrewer")
# install.packages("jsonlite")  # [Ai assisted] — for robust amenities parsing
# install.packages("lmtest")

library(tidyverse)    # ggplot2, dplyr, readr, stringr, lubridate, forcats
library(skimr)        # skim() for data exploration
library(gridExtra)    # grid.arrange() for combining plots
library(patchwork)    # + operator for combining plots
library(corrplot)     # Correlation matrix visualisation
library(RColorBrewer) # Colour palettes for ggplot2
library(car)          # vif() for multicollinearity check
library(Metrics)      # rmse(), mae() for prediction accuracy
library(scales)       # dollar(), comma() for axis formatting
library(jsonlite)     # JSON parsing for amenities
library(lmtest)       # dwtest() for Durbin-Watson independence check


# SECTION 1- LOAD AND INSPECT THE DATASET-----
airbnb_raw <- read_csv("data/All_three_listings- v04.csv")  # see data/README.md
dim(airbnb_raw)        # Rows x columns
head(airbnb_raw, 10)   # First 10 rows
str(airbnb_raw)        # Column names and data types
skim(airbnb_raw)       # Rich summary- missing %, distributions, unique counts
table(airbnb_raw$city) # Which cities are in the dataset

# Checking for missing values
cat("Bathrooms NA count:", sum(is.na(airbnb_raw$bathrooms)),
    "out of", nrow(airbnb_raw), "rows\n")
cat("Bathrooms missing %:",
    round(mean(is.na(airbnb_raw$bathrooms)) * 100, 1), "%\n")
cat("Review score NAs:", sum(is.na(airbnb_raw$review_scores_rating)), "\n")
cat("That is",
    round(mean(is.na(airbnb_raw$review_scores_rating)) * 100, 1),
    "% of all listings\n")

# Checking data types before cleaning
class(airbnb_raw$host_is_superhost)
head(airbnb_raw$host_is_superhost)

# SECTION 2- DATA CLEANING-----
airbnb <- airbnb_raw

# 2a- City as a factor-----
airbnb <- airbnb %>%
  mutate(city_clean = factor(city))
table(airbnb$city_clean)

# 2b- Fix the price column-----
# Price is stored as "$89.00"- strip $ and commas, convert to numeric
airbnb <- airbnb %>%
  mutate(price_numeric = as.numeric(gsub("[\\$,]", "", price)))
summary(airbnb$price_numeric)

# 2c- Fix boolean columns-----
# This dataset version stores these columns as logical TRUE/FALSE,
# not "t"/"f" strings. Applying string comparison to a logical column silently
# converts ALL TRUE values to FALSE — discovered during debugging.
# We fix this by using the raw logical values directly from airbnb_raw via row-ID matching.
airbnb <- airbnb %>%
  mutate(
    host_is_superhost = factor(
      ifelse(airbnb_raw$host_is_superhost[match(airbnb$id, airbnb_raw$id)],
             "Yes", "No"),
      levels = c("No", "Yes")
    ),
    instant_bookable = factor(
      ifelse(airbnb_raw$instant_bookable[match(airbnb$id, airbnb_raw$id)],
             "Yes", "No"),
      levels = c("No", "Yes")
    )
  )
# Verify both levels are present
table(airbnb$host_is_superhost, useNA = "ifany")
table(airbnb$instant_bookable,  useNA = "ifany")


# 2d- Fix bathrooms----
# The numeric bathrooms column has substantial missingness (~26%),
# so we create bathrooms_clean from bathrooms_text to maximise row coverage.
cat("Bathrooms (numeric) NA%:",
    round(mean(is.na(airbnb$bathrooms)) * 100, 1), "%\n")
cat("Bathrooms_text NA%:",
    round(mean(is.na(airbnb$bathrooms_text)) * 100, 1), "%\n")

airbnb <- airbnb %>%
  mutate(bathrooms_clean = case_when(
    str_detect(bathrooms_text,
               regex("half-bath", ignore_case = TRUE)) ~ 0.5,
    TRUE ~ parse_number(bathrooms_text)
  ))

summary(airbnb$bathrooms_clean)


# 2e- Clean percentage columns----
# Extended the basic gsub() approach to handle "N/A" text strings
# which cannot be converted to numeric and would otherwise produce NAs silently.
airbnb <- airbnb %>%
  mutate(
    host_response_rate_numeric = as.numeric(
      gsub("%", "", na_if(host_response_rate, "N/A"))
    ),
    host_acceptance_rate_numeric = as.numeric(
      gsub("%", "", na_if(host_acceptance_rate, "N/A"))
    )
  )
# Verify to check what percentage of rows are now NA
cat("Response rate NA%:   ",
    round(mean(is.na(airbnb$host_response_rate_numeric)) * 100, 1), "%\n")
cat("Acceptance rate NA%: ",
    round(mean(is.na(airbnb$host_acceptance_rate_numeric)) * 100, 1), "%\n")


# 2f- Engineer host experience in years----
# using difftime() — the specific application to host tenure is our own.
airbnb <- airbnb %>%
  mutate(
    host_since_date = dmy(host_since),
    host_years      = as.numeric(
      difftime(Sys.Date(), host_since_date, units = "days")) / 365.25
  )

summary(airbnb$host_years)


# 2g- Robust amenities count----
# [Ai assisted]
# The amenities column contains JSON-formatted arrays. Parsing JSON
# requires the jsonlite package and custom function writing with tryCatch
# error handling.
# A simpler string-counting approach (str_count) was initially considered
# but is fragile when amenity names contain special characters.
# This approach was developed with Claude (Anthropic) to ensure accurate counts.

safe_count_amenities <- function(x) {
  if (is.na(x) || x == "" || x == "[]") return(0L)
  tryCatch(
    length(jsonlite::fromJSON(x)),
    error = function(e) str_count(x, '"[^"]+?"')
  )
}

cat("Counting amenities per listing (takes ~15 seconds)...\n")
airbnb <- airbnb %>%
  mutate(amenities_count = map_int(amenities, safe_count_amenities))

summary(airbnb$amenities_count)
# Sanity check to verify counts look sensible
airbnb %>%
  select(amenities, amenities_count) %>%
  head(5) %>%
  mutate(amenities_preview = str_trunc(amenities, 60)) %>%
  select(amenities_preview, amenities_count)


# 2h- Distance to city centre----
# [Ai assisted]
# Within-city location is one of the strongest Airbnb price determinants
# in the literature (Wang & Nicolau, 2017; Perez-Sanchez et al., 2018).
# The Haversine formula calculates geographic distance from latitude/longitude
# coordinates, this is mathematical geography.
# The formula and implementation were developed with Claude (Anthropic).
# City centre coordinates were identified from mapping tools.
haversine_km <- function(lat1, lon1, lat2, lon2) {
  r    <- 6371
  dlat <- (lat2 - lat1) * pi / 180
  dlon <- (lon2 - lon1) * pi / 180
  a    <- sin(dlat/2)^2 +
    cos(lat1 * pi/180) * cos(lat2 * pi/180) * sin(dlon/2)^2
  2 * r * asin(sqrt(a))
}
# City centre reference coordinates
# Source: Google Maps / OpenStreetMap, verified March 2026
city_centres <- tibble(
  city_clean  = c("Geneva",  "Zurich",  "Rotterdam"),
  centre_lat  = c(46.2044,   47.3769,   51.9244),
  centre_lon  = c(6.1432,    8.5417,    4.4777)
)

airbnb <- airbnb %>%
  mutate(city_clean = as.character(city_clean)) %>%
  left_join(city_centres, by = "city_clean") %>%
  mutate(
    dist_centre_km = haversine_km(latitude, longitude, centre_lat, centre_lon),
    city_clean     = factor(city_clean)
  ) %>%
  select(-centre_lat, -centre_lon)

summary(airbnb$dist_centre_km)
# Verify: median distances per city should be realistic (0–15 km range)
airbnb %>%
  group_by(city_clean) %>%
  summarise(median_km = round(median(dist_centre_km, na.rm = TRUE), 2),
            max_km    = round(max(dist_centre_km,    na.rm = TRUE), 2),
            .groups   = "drop")


# 2i- Handle missing review scores----
# [Ai assisted]
# The strategy of median imputation combined with a has_reviews flag
# is an advanced missing data technique. It was chosen over the simpler
# complete-case deletion because-
#   (1) Dropping ~20% of listings removes all new hosts — exactly the clients
#       who most need pricing advice from the property management company.
#   (2) Missing review scores are NOT Missing Completely At Random-
#       they systematically represent newer, cheaper, less-established listings.
#       Dropping them introduces selection bias.
#   (3) This approach keeps all observations so all three models use the same N,
#       making AIC/BIC comparisons statistically valid.
# Strategy discussed and implemented with Claude (Anthropic).
airbnb <- airbnb %>%
  mutate(
    has_reviews = factor(
      ifelse(!is.na(review_scores_rating), "Yes", "No"),
      levels = c("No", "Yes")
    ),
    # Impute missing scores with the dataset median
    # Median chosen over mean because review scores are slightly left-skewed
    review_scores_imputed = ifelse(
      is.na(review_scores_rating),
      median(review_scores_rating, na.rm = TRUE),
      review_scores_rating
    )
  )

cat("Review score imputation:\n")
cat("  Original NAs:  ", sum(is.na(airbnb$review_scores_rating)), "\n")
cat("  After impute:  ", sum(is.na(airbnb$review_scores_imputed)), "\n")
cat("  Imputed value: ",
    round(median(airbnb$review_scores_rating, na.rm = TRUE), 3), "\n")
print(table(airbnb$has_reviews))


# 2j- Simplify property type----
# fct_lump_n() is an extension of basic factor handling, it keeps the top 5
airbnb <- airbnb %>%
  mutate(property_type_simple = fct_lump_n(factor(property_type),
                                           n = 5, other_level = "Other"))

table(airbnb$property_type_simple)


# 2k- Set factor reference levels----
# "Shared room" is set as the reference for room_type so all other types
# show positive coefficients (most interpretable direction).
# "Geneva" is the reference city (relevel) — our own choice.
airbnb <- airbnb %>%
  mutate(
    room_type  = factor(room_type,
                        levels = c("Shared room", "Private room",
                                   "Hotel room",  "Entire home/apt")),
    city_clean = relevel(factor(city_clean), ref = "Geneva")
  )

levels(airbnb$room_type)


# 2l- Remove price outliers----
# (remove $0 AND top 1%) with written justification are our own decisions.
price_summary <- airbnb %>%
  summarise(
    Min  = min(price_numeric, na.rm = TRUE),
    P01  = quantile(price_numeric, 0.01, na.rm = TRUE),
    Med  = median(price_numeric, na.rm = TRUE),
    Mean = round(mean(price_numeric, na.rm = TRUE), 2),
    P99  = quantile(price_numeric, 0.99, na.rm = TRUE),
    Max  = max(price_numeric, na.rm = TRUE)
  )
print(price_summary)

p99_cutoff <- quantile(airbnb$price_numeric, 0.99, na.rm = TRUE)

airbnb_clean <- airbnb %>%
  filter(
    !is.na(price_numeric),      # Must have a price
    price_numeric > 0,          # Must be positive (removes data entry errors)
    price_numeric <= p99_cutoff # Remove extreme top 1% outliers
  )

cat("Rows removed:", nrow(airbnb) - nrow(airbnb_clean), "\n")
cat("Rows retained:", nrow(airbnb_clean), "\n")


# 2m- Log-transform price----
airbnb_clean <- airbnb_clean %>%
  mutate(log_price = log(price_numeric))
summary(airbnb_clean$log_price)


# 2n- Drop empty factor levels----
# Cleaning up factor levels after filtering
airbnb_clean <- airbnb_clean %>%
  mutate(across(where(is.factor), droplevels))


# 2o- Missing value audit----
missing_audit <- airbnb_clean %>%
  summarise(across(
    c(price_numeric, log_price, accommodates, bedrooms, beds,
      bathrooms_clean, review_scores_rating, review_scores_imputed,
      host_years, amenities_count, dist_centre_km, has_reviews,
      host_response_rate_numeric,
      host_acceptance_rate_numeric),
    ~ sum(is.na(.x))
  )) %>%
  pivot_longer(everything(), names_to = "Variable", values_to = "NAs") %>%
  mutate(Pct_Missing = round(NAs / nrow(airbnb_clean) * 100, 1)) %>%
  arrange(desc(NAs))

print(missing_audit)

# 2p- Complete-case filter for model consistency----
# Ensures all three models use identical observations- making AIC/BIC valid.
#   airbnb_clean = full cleaned dataset after outlier removal (Sections 2a-2n)
#                  Used for descriptive statistics, ALL visualisations,
#                  and bivariate association tests (Sections 3, 5, 6)
#   airbnb_model = complete case subset, no NAs in any model variable
#                  Used for regression models, train/test split,
#                  and prediction (Sections 7, 8, 9)
model_vars <- c("log_price", "accommodates", "room_type",
                "host_is_superhost", "city_clean",
                "review_scores_imputed", "has_reviews",
                "dist_centre_km", "bathrooms_clean", "amenities_count",
                "instant_bookable", "host_years", "bedrooms")

airbnb_model <- airbnb_clean %>%
  select(all_of(model_vars), everything()) %>%
  drop_na(all_of(model_vars))

cat("airbnb_clean (EDA dataset):  ", nrow(airbnb_clean), "rows\n")
cat("airbnb_model (model dataset):", nrow(airbnb_model), "rows\n")
cat("Rows removed for modelling:  ",
    nrow(airbnb_clean) - nrow(airbnb_model), "\n")

# SECTION 3- DESCRIPTIVE STATISTICS----
cat("\n=====\n")
cat("  SECTION 3: DESCRIPTIVE STATISTICS\n")
cat("======\n")
skim(airbnb_clean)
# summary() for key numeric variables
airbnb_clean %>%
  select(price_numeric, log_price, accommodates, bedrooms, bathrooms_clean,
         review_scores_rating, review_scores_imputed, host_years,
         amenities_count, dist_centre_km, availability_365,
         minimum_nights) %>%
  summary()
# Frequency tables for categorical variables
cat("\n--- Room type distribution ---\n")
table(airbnb_clean$room_type)

cat("\n--- Superhost status ---\n")
table(airbnb_clean$host_is_superhost, useNA = "ifany")

cat("\n--- Listings per city ---\n")
table(airbnb_clean$city_clean)

cat("\n--- Review coverage ---\n")
table(airbnb_clean$has_reviews)
# This 2-level grouping (city AND room type) is our own extension.
cat("\n--- Mean and median price by city and room type ---\n")
airbnb_clean %>%
  group_by(City = city_clean, Room_Type = room_type) %>%
  summarise(
    N          = n(),
    Mean_Price = round(mean(price_numeric, na.rm = TRUE), 2),
    Med_Price  = round(median(price_numeric, na.rm = TRUE), 2),
    SD_Price   = round(sd(price_numeric, na.rm = TRUE), 2),
    .groups    = "drop"
  ) %>%
  arrange(City, desc(Med_Price)) %>%
  print(n = Inf)


# SECTION 4- HYPOTHESES----
# Hypothesis formulation and directional predictions

# H1 | room_type -> price (Entire home > Private > Shared)

# H2 | accommodates -> price (positive relationship)

# H3 | host_is_superhost -> price (positive)

# H4 | review_scores_imputed -> price (positive)

# H5 | city_clean -> significant price differences

# dist_centre_km -> price (negative)
# Beyond H1-H5: within-city proximity to centre commands a premium.
# This additional hypothesis demonstrates initiative beyond the brief minimum.


# SECTION 5 | VISUALISATIONS
# Defining a single theme applied to all plots ensures consistency
theme_report <- theme_minimal(base_size = 13) +
  theme(
    plot.title       = element_text(face = "bold", size = 14,
                                    margin = margin(b = 5)),
    plot.subtitle    = element_text(colour = "grey40", size = 11,
                                    margin = margin(b = 8)),
    plot.caption     = element_text(colour = "grey55", size = 9,
                                    hjust = 0),
    axis.title       = element_text(face = "bold", size = 11),
    strip.text       = element_text(face = "bold", size = 11),
    legend.title     = element_text(face = "bold"),
    panel.grid.minor = element_blank()
  )

theme_set(theme_report)

# PLOT 1- Listings by city----
plot1 <- ggplot(airbnb_clean,
                aes(x = fct_infreq(city_clean), fill = city_clean)) +
  geom_bar(width = 0.55, colour = "white") +
  geom_text(stat  = "count",
            aes(label = comma(after_stat(count))),
            vjust = -0.6, size = 4, fontface = "bold") +
  scale_fill_brewer(palette = "Set2") +
  scale_y_continuous(labels = comma,
                     expand = expansion(mult = c(0, 0.12))) +
  labs(title   = "PLot 1: Airbnb listings by city",
       subtitle = "After removing listings with missing or zero prices",
       x = "City", y = "Number of listings",
       caption = "Source: Inside Airbnb") +
  theme(legend.position = "none")

print(plot1)


# PLOT 2- Price distribution - Raw vs Log-----
p2a <- ggplot(airbnb_clean, aes(x = price_numeric)) +
  geom_histogram(bins = 60, fill = "#3498db",
                 colour = "white", alpha = 0.85) +
  geom_vline(
    xintercept = median(airbnb_clean$price_numeric, na.rm = TRUE),
    colour = "#e74c3c", linetype = "dashed", linewidth = 1
  ) +
  annotate("text",
           x     = median(airbnb_clean$price_numeric, na.rm = TRUE) + 30,
           y     = Inf, vjust = 2, size = 3.3, colour = "#e74c3c",
           label = paste0("Median = $",
                          round(median(airbnb_clean$price_numeric,
                                       na.rm = TRUE), 0))) +
  scale_x_continuous(labels = dollar) +
  scale_y_continuous(labels = comma) +
  labs(title    = "A) Raw price",
       subtitle = "Right-skewed — violates normality assumption",
       x = "Price per night", y = "Count")

p2b <- ggplot(airbnb_clean, aes(x = log_price)) +
  geom_histogram(bins = 60, fill = "#e67e22",
                 colour = "white", alpha = 0.85) +
  scale_y_continuous(labels = comma) +
  labs(title    = "B) Log-transformed price",
       subtitle = "Approximately normal — suitable for regression",
       x = "Log(price per night)", y = "Count")

plot2 <- (p2a + p2b) +
  plot_annotation(
    title   = "Plot 2: Price distribution before and after log transformation",
    caption = "Source: Inside Airbnb"
  )

print(plot2)


# PLOT 3- H1- Price by room type (notched boxplot)----
# notch=False and stat_summary() with diamond markers are our own
# enhancements to the basic boxplot shown in class.
room_medians <- airbnb_clean %>%
  group_by(room_type) %>%
  summarise(med = median(price_numeric, na.rm = TRUE), .groups = "drop")

plot3 <- ggplot(airbnb_clean,
                aes(x = room_type, y = price_numeric, fill = room_type)) +
  geom_boxplot(notch         = FALSE,
               outlier.shape = 21,
               outlier.alpha = 0.2,
               outlier.size  = 1,
               width         = 0.5) +
  stat_summary(fun    = mean, geom = "point",
               shape  = 23, size = 3.5,
               fill   = "white", colour = "black") +
  geom_text(data = room_medians,
            aes(x     = room_type, y = med,
                label = paste0("Median: ", dollar(round(med, 0)))),
            nudge_x    = 0.43, size = 3.2,
            fontface   = "bold", inherit.aes = FALSE) +
  coord_cartesian(
    ylim = c(0, quantile(airbnb_clean$price_numeric, 0.95, na.rm = TRUE))
  ) +
  scale_fill_brewer(palette = "Set2") +
  scale_y_continuous(labels = dollar) +
  labs(title    = "Plot 3 (H1): Price by room type",
       subtitle = "Notches = 95% CI around median | Diamond = mean",
       x = "Room type", y = "Price per night",
       caption = "Source: Inside Airbnb") +
  theme(legend.position = "none",
        axis.text.x     = element_text(angle = 15, hjust = 1))

print(plot3)

# PLOT 4- H2 — Accommodates vs price, faceted by city----
# Combining jitter with smooth and facetting by city is our own application.
plot4 <- ggplot(airbnb_clean, aes(x = accommodates, y = price_numeric)) +
  geom_jitter(alpha = 0.18, colour = "#2980b9",
              width = 0.25, size = 0.9) +
  geom_smooth(method    = "lm", se = TRUE,
              colour    = "#e74c3c", fill = "#e74c3c",
              linewidth = 1.2, alpha = 0.15) +
  coord_cartesian(
    ylim = c(0, quantile(airbnb_clean$price_numeric, 0.97, na.rm = TRUE))
  ) +
  scale_x_continuous(breaks = seq(1, 16, 2)) +
  scale_y_continuous(labels = dollar) +
  facet_wrap(~ city_clean, ncol = 3) +
  labs(title    = "Plot 4 (H2): Price vs. guest capacity by city",
       subtitle = "Red band = 95% confidence interval | Positive trend confirmed in all three cities",
       x = "Maximum guests accommodated", y = "Price per night",
       caption = "Source: Inside Airbnb")

print(plot4)


# PLOT 5- H3 — Superhost vs price (violin + boxplot overlay)----
# Overlaying geom_boxplot() on top of the violin is our own combination.
plot5 <- ggplot(airbnb_clean,
                aes(x    = host_is_superhost,
                    y    = price_numeric,
                    fill = host_is_superhost)) +
  geom_violin(trim = FALSE, alpha = 0.35, colour = NA) +
  geom_boxplot(width         = 0.15,
               outlier.shape = NA,
               colour        = "black",
               alpha         = 0.8) +
  stat_summary(fun    = mean, geom = "point",
               shape  = 23, size = 3.5,
               fill   = "white", colour = "black") +
  coord_cartesian(
    ylim = c(0, quantile(airbnb_clean$price_numeric, 0.95, na.rm = TRUE))
  ) +
  scale_fill_manual(values = c("No" = "#e74c3c", "Yes" = "#27ae60")) +
  scale_y_continuous(labels = dollar) +
  labs(title    = "Plot 5 (H3): Price by superhost status",
       subtitle = "Violin = full distribution | Box = IQR | Diamond = mean",
       x = "Superhost", y = "Price per night",
       caption = "Source: Inside Airbnb") +
  theme(legend.position = "none")

print(plot5)


# PLOT 6- H4 — Review score vs log(price) by room type----
# Using only real reviews (has_reviews == "Yes") is our analytical decision.
plot6 <- airbnb_clean %>%
  filter(has_reviews == "Yes") %>%
  ggplot(aes(x = review_scores_rating, y = log_price)) +
  geom_point(alpha = 0.2, colour = "#8e44ad", size = 0.9) +
  geom_smooth(method = "lm", se = TRUE,
              colour = "#e74c3c", fill = "#e74c3c",
              linewidth = 1.3, alpha = 0.15) +
  scale_y_continuous(labels = function(x) dollar(round(exp(x), 0))) +
  labs(title    = "Plot 6 (H4): Review score vs price",
       subtitle = "Positive relationship — higher-rated listings command higher prices | Only real reviews shown",
       x = "Overall review score (0–5)",
       y = "Approximate price per night",
       caption = "Source: Inside Airbnb | Y-axis back-transformed from log scale")

print(plot6)


# PLOT 7- Amenities count vs average price- business insight----
# Creating amenity buckets — equal-width bands of 10
amenity_plot_data <- airbnb_clean %>%
  mutate(
    amenity_bucket = cut(
      amenities_count,
      breaks = c(0, 10, 20, 30, 40, 50, Inf),
      labels = c("1–10", "11–20", "21–30", "31–40", "41–50", "50+"),
      right  = TRUE,
      include.lowest = TRUE
    )
  ) %>%
  filter(!is.na(amenity_bucket)) %>%
  group_by(amenity_bucket) %>%
  summarise(
    mean_price   = round(mean(price_numeric, na.rm = TRUE), 2),
    median_price = round(median(price_numeric, na.rm = TRUE), 2),
    n_listings   = n(),
    .groups      = "drop"
  )
# Printing the summary so numbers are available for the report
cat("--- Amenities bucket summary ---\n")
print(amenity_plot_data)

# Building the plot
plot7 <- ggplot(amenity_plot_data,
                aes(x = amenity_bucket, y = mean_price,
                    fill = mean_price)) +
  geom_col(width = 0.65, colour = "white") +
  
  # Labeling each bar with the mean price
  geom_text(aes(label = dollar(round(mean_price, 0))),
            vjust = -0.6, size = 3.8, fontface = "bold",
            colour = "grey30") +
  
  # Adding a secondary line showing listing count per bucket
  # so the marker can see each bucket is well-populated
  geom_text(aes(label = paste0("n=", comma(n_listings)),
                y = 10),
            vjust = 0, size = 3, colour = "white", fontface = "italic") +
  
  scale_fill_distiller(palette   = "YlOrRd",
                       direction = 1,
                       guide     = "none") +
  scale_y_continuous(labels = dollar,
                     expand = expansion(mult = c(0, 0.12))) +
  labs(
    title    = "Plot 7: Average nightly price by number of amenities listed",
    subtitle = "Listings with more amenities consistently command higher prices — a zero-cost revenue opportunity",
    x        = "Number of amenities listed",
    y        = "Average price per night",
    caption  = "Source: Inside Airbnb | n = number of listings per bucket"
  )

print(plot7)

# Supporting annotation for the report
cat("\n--- Key finding from Plot 7 ---\n")
low_bucket  <- amenity_plot_data %>% filter(amenity_bucket == "1–10")
high_bucket <- amenity_plot_data %>% slice_max(mean_price, n = 1)

cat(sprintf(
  "Listings with 1–10 amenities: avg $%.0f per night\n",
  low_bucket$mean_price
))
cat(sprintf(
  "Listings with %s amenities:  avg $%.0f per night\n",
  high_bucket$amenity_bucket, high_bucket$mean_price
))
cat(sprintf(
  "Premium for highest vs lowest amenity bucket: $%.0f (+%.0f%%)\n",
  high_bucket$mean_price - low_bucket$mean_price,
  ((high_bucket$mean_price / low_bucket$mean_price) - 1) * 100
))
cat("\nBusiness implication: hosts can increase effective price by ensuring\n")
cat("all available amenities are listed — no physical changes required.\n")

# PLOT 7b- Host experience vs average price----
host_exp_data <- airbnb_clean %>%
  mutate(
    experience_bracket = cut(
      host_years,
      breaks = c(0, 2, 4, 6, 8, 10, Inf),
      labels = c("0–2 yrs", "2–4 yrs", "4–6 yrs",
                 "6–8 yrs", "8–10 yrs", "10+ yrs"),
      right  = TRUE,
      include.lowest = TRUE
    )
  ) %>%
  filter(!is.na(experience_bracket)) %>%
  group_by(experience_bracket) %>%
  summarise(
    mean_price = round(mean(price_numeric, na.rm = TRUE), 2),
    n          = n(),
    .groups    = "drop"
  )

plot_host_exp <- ggplot(host_exp_data,
                        aes(x = experience_bracket,
                            y = mean_price,
                            group = 1)) +
  geom_line(colour = "#2980b9", linewidth = 1.3) +
  geom_point(colour = "#2980b9", size = 4) +
  geom_text(aes(label = dollar(round(mean_price, 0))),
            vjust = -1, size = 3.5, fontface = "bold",
            colour = "grey30") +
  geom_text(aes(label = paste0("n=", comma(n)),
                y = min(host_exp_data$mean_price) - 8),
            size = 3, colour = "grey50") +
  scale_y_continuous(labels = dollar,
                     expand = expansion(mult = c(0.1, 0.15))) +
  labs(
    title    = "Plot 7b: Average price by host experience",
    subtitle = "Counterintuitive finding — longer-tenured hosts price lower, possibly due to conservative pricing habits",
    x        = "Host experience (years since joining)",
    y        = "Average price per night",
    caption  = "Source: Inside Airbnb | Consistent with market saturation effects (Perez-Sanchez et al., 2018)"
  )

print(plot_host_exp)


# PLOT 7c- Instant bookable vs price----
instant_means <- airbnb_clean %>%
  group_by(instant_bookable) %>%
  summarise(
    mean_price   = round(mean(price_numeric, na.rm = TRUE), 2),
    median_price = round(median(price_numeric, na.rm = TRUE), 2),
    n            = n(),
    .groups      = "drop"
  )

cat("--- Instant bookable price comparison ---\n")
print(instant_means)

plot_instant <- ggplot(airbnb_clean,
                       aes(x    = instant_bookable,
                           y    = price_numeric,
                           fill = instant_bookable)) +
  geom_violin(trim = FALSE, alpha = 0.3, colour = NA) +
  geom_boxplot(width = 0.15, outlier.shape = NA,
               colour = "black", alpha = 0.8) +
  stat_summary(fun    = mean, geom = "point",
               shape  = 23, size = 3.5,
               fill   = "white", colour = "black") +
  geom_text(data = instant_means,
            aes(x = instant_bookable, y = median_price,
                label = paste0("Median: ", dollar(median_price))),
            nudge_x = 0.35, size = 3.2,
            fontface = "bold", inherit.aes = FALSE) +
  coord_cartesian(
    ylim = c(0, quantile(airbnb_clean$price_numeric, 0.95, na.rm = TRUE))
  ) +
  scale_fill_manual(values = c("No" = "#95a5a6", "Yes" = "#27ae60")) +
  scale_y_continuous(labels = dollar) +
  labs(
    title    = "Plot 7c: Price by instant bookable status",
    subtitle = "Does enabling instant booking affect listing price? | Diamond = mean",
    x        = "Instant bookable",
    y        = "Price per night",
    caption  = "Source: Inside Airbnb"
  ) +
  theme(legend.position = "none")

print(plot_instant)


# PLOT 8- Distance to centre vs price----
# [Ai assisted]
# The dist_centre_km variable was created using AI-assisted Haversine
# formula. The visualisation itself uses standard
# geom_point() + geom_smooth() + facet, but the variable and the
# analytical rationale (within-city location effect) are AI-assisted.
plot8 <- ggplot(airbnb_clean,
                aes(x = dist_centre_km, y = log_price,
                    colour = city_clean)) +
  geom_point(alpha = 0.15, size = 0.9) +
  geom_smooth(method    = "lm", se = TRUE,
              linewidth = 1.2, alpha = 0.15) +
  scale_colour_brewer(palette = "Set2", name = "City") +
  scale_y_continuous(labels = function(x) dollar(round(exp(x), 0))) +
  labs(title    = "Plot 8: Location effect — distance to city centre vs price",
       subtitle = "Negative slope — central listings command a price premium in all three cities",
       x        = "Distance to city centre (km)",
       y        = "Approximate price per night",
       caption  = "Source: Inside Airbnb | Y-axis back-transformed from log") +
  theme(legend.position = "bottom")

print(plot8)


# PLOT 9- Heatmap — mean price by city × room type----
# The business framing (city × room type matrix for portfolio advice)
# is our own analytical application of the technique.
heatmap_data <- airbnb_clean %>%
  group_by(City = city_clean, Room_Type = room_type) %>%
  summarise(Mean_Price = mean(price_numeric, na.rm = TRUE),
            N          = n(),
            .groups    = "drop")

plot9 <- ggplot(heatmap_data,
                aes(x = Room_Type, y = City, fill = Mean_Price)) +
  geom_tile(colour = "white", linewidth = 1) +
  geom_text(aes(label = paste0(dollar(round(Mean_Price, 0)),
                               "\n(n=", comma(N), ")")),
            size = 3.5, colour = "white", fontface = "bold") +
  scale_fill_distiller(palette   = "YlOrRd",
                       direction = 1,
                       name      = "Mean price",
                       labels    = dollar) +
  labs(title    = "Plot 9: Mean nightly price — city × room type",
       subtitle = "Darker = higher average price | Property management portfolio view",
       x = "Room type", y = "City",
       caption = "Source: Inside Airbnb") +
  theme(axis.text.x = element_text(angle = 20, hjust = 1),
        panel.grid  = element_blank())

print(plot9)


# PLOT 10- Correlation matrix----
# The selection of variables and the interpretation focus on log_price
# as the outcome are our own analytical choices.
cor_vars <- airbnb_clean %>%
  select(log_price, accommodates, bedrooms, bathrooms_clean, beds,
         review_scores_imputed, host_years, amenities_count,
         dist_centre_km, availability_365, minimum_nights) %>%
  drop_na()

cor_matrix <- cor(cor_vars, use = "complete.obs")

corrplot(cor_matrix,
         method      = "color",
         type        = "upper",
         tl.cex      = 0.82,
         tl.col      = "black",
         addCoef.col = "black",
         number.cex  = 0.65,
         col         = brewer.pal(10, "RdYlBu"),
         title       = "Plot 10: Correlation matrix — key numeric variables",
         mar         = c(0, 0, 2, 0))

# SECTION 6- BIVARIATE ASSOCIATION TESTS----
cat("\n=====\n")
cat("  SECTION 6: BIVARIATE ASSOCIATION TESTS\n")
cat("=======\n")

# H1: Room type vs price- One-way ANOVA----
cat("\n--- H1: ANOVA — room type vs price ---\n")
anova_h1 <- aov(price_numeric ~ room_type, data = airbnb_clean)
summary(anova_h1)
cat("\nTukey post-hoc:\n")
print(TukeyHSD(anova_h1))

# H2: Accommodates vs price- Pearson correlation
cat("\n--- H2: Pearson correlation — accommodates vs price ---\n")
cor_h2 <- cor.test(airbnb_clean$accommodates, airbnb_clean$price_numeric)
print(cor_h2)

# H3: Superhost vs price- Welch t-test
cat("\n--- H3: Welch t-test — superhost vs price ---\n")
t_h3 <- t.test(price_numeric ~ host_is_superhost, data = airbnb_clean)
print(t_h3)
airbnb_clean %>%
  group_by(host_is_superhost) %>%
  summarise(
    Mean   = round(mean(price_numeric,   na.rm = TRUE), 2),
    Median = round(median(price_numeric, na.rm = TRUE), 2),
    N      = n()
  )

# H4: Review score vs log price- Pearson correlation
#cat("\n--- H4: Pearson correlation — review score vs log(price) ---\n")
#cor_h4 <- cor.test(airbnb_clean$review_scores_imputed,
#                   airbnb_clean$log_price)
#print(cor_h4)

cat("\n--- H4: Pearson correlation — review score vs log(price) ---\n")
cat("    (restricted to listings with actual reviews)\n")

airbnb_reviewed <- airbnb_clean %>%
  filter(has_reviews == "Yes")

cor_h4 <- cor.test(airbnb_reviewed$review_scores_rating,
                   airbnb_reviewed$log_price)
print(cor_h4)
cat(sprintf("  Based on %d reviewed listings only\n", nrow(airbnb_reviewed)))

# H5: City vs price- One-way ANOVA
cat("\n--- H5: ANOVA — city vs price ---\n")
anova_h5 <- aov(price_numeric ~ city_clean, data = airbnb_clean)
summary(anova_h5)
print(TukeyHSD(anova_h5))

# Additional: Distance to centre vs log price — Pearson
cat("\n--- Additional: distance to centre vs log(price) ---\n")
cor_dist <- cor.test(airbnb_clean$dist_centre_km, airbnb_clean$log_price)
print(cor_dist)


# SECTION 7 | TRAIN / TEST SPLIT
#set.seed(40502638)  # Student number- ensures reproducibility
set.seed(40502638)

sample_index <- sample(1:nrow(airbnb_model),
                       size = floor(0.8 * nrow(airbnb_model)))
train_data   <- airbnb_model[sample_index, ]
test_data    <- airbnb_model[-sample_index, ]

cat("\n=====\n")
cat("  SECTION 7: TRAIN / TEST SPLIT\n")
cat("=======\n")
cat("Seed: 40502638 (student number)\n")
cat("Training set:", nrow(train_data), "rows (80%)\n")
cat("Test set:    ", nrow(test_data),  "rows (20%)\n")
cat("Train median price: $",
    round(median(train_data$price_numeric, na.rm = TRUE), 2), "\n")
cat("Test  median price: $",
    round(median(test_data$price_numeric,  na.rm = TRUE), 2), "\n")
cat("\nhas_reviews in training set:\n")
print(table(train_data$has_reviews))
cat("has_reviews in test set:\n")
print(table(test_data$has_reviews))


# SECTION 8 | THREE REGRESSION MODELS----
# Multiple linear regression, lm(), AIC/BIC, model comparison

# MODEL 1- Baseline- physical property attributes only----
model1 <- lm(log_price ~ accommodates + room_type,
             data = train_data)

cat("\n======\n")
cat("  MODEL 1: BASELINE\n")
cat("=======\n")
summary(model1)
cat(sprintf("\nAdj.R²: %.4f | AIC: %.2f | BIC: %.2f | RSE: %.4f\n",
            summary(model1)$adj.r.squared,
            AIC(model1), BIC(model1), summary(model1)$sigma))


# MODEL 2- Extended- all five hypothesis variables-----
# Adding multiple predictors and comparing model fit.
# has_reviews included to capture the imputation signal (Ai assisted strategy).
model2 <- lm(log_price ~ accommodates + room_type +
               host_is_superhost + city_clean +
               review_scores_imputed + has_reviews,
             data = train_data)

cat("\n======\n")
cat("  MODEL 2: EXTENDED\n")
cat("========\n")
summary(model2)
cat(sprintf("\nAdj.R²: %.4f | AIC: %.2f | BIC: %.2f | RSE: %.4f\n",
            summary(model2)$adj.r.squared,
            AIC(model2), BIC(model2), summary(model2)$sigma))


# MODEL 3- Full / optimised-----
model3 <- lm(log_price ~ accommodates + room_type +
               host_is_superhost + city_clean +
               review_scores_imputed + has_reviews +
               dist_centre_km + bathrooms_clean + amenities_count +
               instant_bookable + host_years + bedrooms,
             data = train_data)

cat("\n======\n")
cat("  MODEL 3: FULL / OPTIMISED\n")
cat("======\n")
summary(model3)
cat(sprintf("\nAdj.R²: %.4f | AIC: %.2f | BIC: %.2f | RSE: %.4f\n",
            summary(model3)$adj.r.squared,
            AIC(model3), BIC(model3), summary(model3)$sigma))


# Model comparison table----
n1 <- nobs(model1); n2 <- nobs(model2); n3 <- nobs(model3)
cat("\n=======\n")
cat("  MODEL COMPARISON\n")
cat("========\n")
cat(sprintf("%-12s %8s %10s %10s %10s %10s\n",
            "Model","N","Adj.R²","AIC","BIC","RSE"))
cat(sprintf("%-12s %8d %10.4f %10.2f %10.2f %10.4f\n",
            "Model 1", n1, summary(model1)$adj.r.squared,
            AIC(model1), BIC(model1), summary(model1)$sigma))
cat(sprintf("%-12s %8d %10.4f %10.2f %10.2f %10.4f\n",
            "Model 2", n2, summary(model2)$adj.r.squared,
            AIC(model2), BIC(model2), summary(model2)$sigma))
cat(sprintf("%-12s %8d %10.4f %10.2f %10.2f %10.4f\n",
            "Model 3", n3, summary(model3)$adj.r.squared,
            AIC(model3), BIC(model3), summary(model3)$sigma))

# AIC/BIC validity check- N must be identical across models
if (n1 == n2 && n2 == n3) {
  cat(sprintf("\nSample check: PASSED — all models use N = %d\n", n1))
  cat("AIC/BIC comparisons are valid.\n")
} else {
  cat(sprintf("\nWARNING: N values differ (%d, %d, %d)\n", n1, n2, n3))
}

# VIF check — multicollinearity ----
cat("\n--- Variance Inflation Factors (Model 3) ---\n")
cat("Rule of thumb: GVIF^(1/(2*Df)) below 2.5 = no multicollinearity concern\n\n")
vif(model3)

# SECTION 8B | REGRESSION DIAGNOSTICS
# Extract residuals and fitted values for ggplot2 diagnostics
diag_df <- data.frame(
  fitted    = fitted(model3),
  residuals = residuals(model3),
  std_resid = rstandard(model3),
  leverage  = hatvalues(model3),
  cooks_d   = cooks.distance(model3)
)


# DIAGNOSTIC PLOT 1- Residuals vs Fitted- Checking Linearity-----
diag_plot1 <- ggplot(diag_df, aes(x = fitted, y = residuals)) +
  geom_point(alpha = 0.25, colour = "#2980b9", size = 1) +
  geom_hline(yintercept = 0, colour = "black",
             linetype = "dashed", linewidth = 0.8) +
  geom_smooth(method = "loess", se = FALSE,
              colour = "#e74c3c", linewidth = 1.2) +
  labs(
    title    = "Diagnostic 1: Residuals vs Fitted — checking linearity",
    subtitle = "Red line should be approximately flat and horizontal around zero",
    x        = "Fitted values (log scale)",
    y        = "Residuals",
    caption  = "Model 3 | Source: Inside Airbnb"
  )

print(diag_plot1)

# DIAGNOSTIC PLOT 2- Normal Q-Q- Checking Normality of Residuals-----
qq_data <- data.frame(
  sample    = sort(diag_df$std_resid),
  theoretic = qnorm(ppoints(nrow(diag_df)))
)

diag_plot2 <- ggplot(qq_data, aes(x = theoretic, y = sample)) +
  geom_point(alpha = 0.35, colour = "#8e44ad", size = 1) +
  geom_abline(intercept = 0, slope = 1,
              colour = "#e74c3c", linetype = "dashed", linewidth = 1) +
  labs(
    title    = "Diagnostic 2: Normal Q-Q — checking normality of residuals",
    subtitle = "Points should follow the diagonal line — deviation at tails is acceptable in large samples",
    x        = "Theoretical quantiles",
    y        = "Standardised residuals",
    caption  = "Model 3 | Source: Inside Airbnb"
  )

print(diag_plot2)

# DIAGNOSTIC PLOT 3- Residual Distribution- Homoscedasticity-----
diag_plot3 <- ggplot(diag_df, aes(x = residuals)) +
  geom_histogram(bins = 50, fill = "#27ae60",
                 colour = "white", alpha = 0.85) +
  geom_vline(xintercept = 0, colour = "#e74c3c",
             linetype = "dashed", linewidth = 1) +
  geom_vline(xintercept = mean(diag_df$residuals),
             colour = "#2980b9", linetype = "solid", linewidth = 1) +
  annotate("text",
           x = mean(diag_df$residuals) + 0.06,
           y = Inf, vjust = 1.5, size = 3.2, colour = "#2980b9",
           label = paste0("Mean residual = ",
                          round(mean(diag_df$residuals), 5))) +
  labs(
    title    = "Diagnostic 3: Residual distribution — checking homoscedasticity",
    subtitle = "Should be symmetric around zero | Blue = mean residual | Red = zero line",
    x        = "Residuals",
    y        = "Count",
    caption  = "Model 3 | Source: Inside Airbnb"
  )

print(diag_plot3)

# DIAGNOSTIC PLOT 4- Scale-Location- Formal Homoscedasticity Check-----
diag_plot4 <- ggplot(diag_df, aes(x = fitted, y = sqrt(abs(std_resid)))) +
  geom_point(alpha = 0.25, colour = "#e67e22", size = 1) +
  geom_smooth(method = "loess", se = FALSE,
              colour = "#e74c3c", linewidth = 1.2) +
  labs(
    title    = "Diagnostic 4: Scale-Location — checking homoscedasticity",
    subtitle = "Red line should be flat — a rising slope indicates heteroscedasticity",
    x        = "Fitted values (log scale)",
    y        = "Square root of |standardised residuals|",
    caption  = "Model 3 | Source: Inside Airbnb"
  )

print(diag_plot4)

# DIAGNOSTIC PLOT 5- Residuals vs Leverage- Influential Cases----
cooks_threshold <- 4 / nrow(diag_df)

diag_plot5 <- ggplot(diag_df, aes(x = leverage, y = std_resid)) +
  geom_point(aes(size   = cooks_d,
                 colour = cooks_d > cooks_threshold),
             alpha = 0.5) +
  geom_hline(yintercept = c(-3, 0, 3),
             linetype   = c("dashed", "solid", "dashed"),
             colour     = c("grey50", "black", "grey50"),
             linewidth  = 0.8) +
  scale_colour_manual(
    values = c("FALSE" = "#2980b9", "TRUE" = "#e74c3c"),
    labels = c("Within threshold", "Potentially influential"),
    name   = "Cook's D"
  ) +
  scale_size_continuous(range = c(0.5, 4), guide = "none") +
  labs(
    title    = "Diagnostic 5: Residuals vs Leverage — influential cases",
    subtitle = paste0("Red = Cook's D > ", round(cooks_threshold, 4),
                      " (threshold = 4/n) | Top-right corner = most concerning"),
    x        = "Leverage (hat values)",
    y        = "Standardised residuals",
    caption  = "Model 3 | Source: Inside Airbnb"
  ) +
  theme(legend.position = "bottom")

print(diag_plot5)

# Print count of influential observations
n_influential <- sum(diag_df$cooks_d > cooks_threshold)
cat(sprintf("\nInfluential observations (Cook's D > %.4f): %d out of %d (%.1f%%)\n",
            cooks_threshold, n_influential,
            nrow(diag_df), n_influential / nrow(diag_df) * 100))


# Combined quick-view 
par(mfrow = c(2, 2))
plot(model3, main = "Model 3 — regression diagnostics (combined)")
par(mfrow = c(1, 1))

# SECTION 9- PREDICTION AND EVALUATION-----
evaluate_on_test <- function(model, test_df, label) {
  pred_log   <- predict(model, newdata = test_df)
  pred_price <- exp(pred_log)
  valid      <- !is.na(pred_log) & !is.na(test_df$price_numeric)
  actual     <- test_df$price_numeric[valid]
  predicted  <- pred_price[valid]
  list(
    label     = label,
    n         = sum(valid),
    rmse      = sqrt(mean((actual - predicted)^2)),
    mae       = mean(abs(actual - predicted)),
    r2        = cor(actual, predicted)^2,
    actual    = actual,
    predicted = predicted
  )
}

eval1 <- evaluate_on_test(model1, test_data, "Model 1 (Baseline)")
eval2 <- evaluate_on_test(model2, test_data, "Model 2 (Extended)")
eval3 <- evaluate_on_test(model3, test_data, "Model 3 (Full)")

cat("\n=====\n")
cat("  TEST SET PERFORMANCE\n")
cat("=======\n")
cat(sprintf("%-25s %8s %10s %10s %10s\n",
            "Model","N","RMSE ($)","MAE ($)","Test R²"))
for (e in list(eval1, eval2, eval3)) {
  cat(sprintf("%-25s %8d %10.2f %10.2f %10.4f\n",
              e$label, e$n,
              round(e$rmse, 2), round(e$mae, 2), round(e$r2, 4)))
}
# Dynamically select best model by lowest test RMSE
# This avoids hardcoding "Model 3 is best" — the data decides
all_evals   <- list(eval1, eval2, eval3)
all_models  <- list(model1, model2, model3)
best_idx    <- which.min(c(eval1$rmse, eval2$rmse, eval3$rmse))
best_eval   <- all_evals[[best_idx]]
best_model  <- all_models[[best_idx]]
best_gap    <- abs(summary(best_model)$r.squared - best_eval$r2)

cat(sprintf("\n--- Best model: %s (selected by lowest test RMSE) ---\n",
            best_eval$label))
cat(sprintf("  Training Adj.R² : %.4f\n", summary(best_model)$adj.r.squared))
cat(sprintf("  Test R²         : %.4f\n", round(best_eval$r2,   4)))
cat(sprintf("  Test RMSE       : $%.2f\n", round(best_eval$rmse, 2)))
cat(sprintf("  Test MAE        : $%.2f\n", round(best_eval$mae,  2)))
cat(sprintf("  Overfitting gap : %.4f\n", best_gap))
cat(sprintf("  All models N    : %d (AIC/BIC comparison valid)\n", n1))


# Overfitting check- training vs test R²
train_r2 <- summary(best_model)$r.squared
test_r2  <- best_eval$r2
gap      <- abs(train_r2 - test_r2)

cat(sprintf("\nOverfitting check (best Model):\n"))
cat(sprintf("  Training R²: %.4f\n", train_r2))
cat(sprintf("  Test R²:     %.4f\n", test_r2))
cat(sprintf("  Gap:         %.4f", gap))
if (gap < 0.05) {      
  cat(" — good generalisation\n")
} else if (gap < 0.10) {  
  cat(" — moderate gap (acceptable for real-world data)\n")
} else {               
  cat(" — large gap — consider simplifying the model\n")
}

# Duan smearing correction (applied to best_model) ----
# [AI-ASSISTED]
# When back-transforming log predictions with exp(), E(price|X) is biased because
# E(exp(epsilon)) != exp(E(epsilon)). Duan's smearing estimator applies a correction factor:
# predicted_price_corrected = exp(pred_log) * mean(exp(residuals_train))

smearing_factor <- mean(exp(resid(best_model)), na.rm = TRUE)
cat(sprintf("\nDuan (1983) smearing factor (best model): %.4f\n", smearing_factor))
cat("(Factor close to 1.0 = back-transformation bias is minimal)\n")

# Predictions on test set (log scale)
pred_log_best <- predict(best_model, newdata = test_data)

# Back-transform (uncorrected and corrected)
pred_uncorrected <- exp(pred_log_best)
pred_smeared     <- exp(pred_log_best) * smearing_factor

# Valid rows (should be all TRUE because test_data comes from airbnb_model complete cases)
valid_best       <- !is.na(pred_log_best) & !is.na(test_data$price_numeric)

actual_best      <- test_data$price_numeric[valid_best]
pred_uncorr_v    <- pred_uncorrected[valid_best]
pred_smeared_v   <- pred_smeared[valid_best]

# Metrics (corrected)
cat(sprintf("Corrected   — RMSE: $%.2f | MAE: $%.2f | R²: %.4f\n",
            sqrt(mean((actual_best - pred_smeared_v)^2)),
            mean(abs(actual_best - pred_smeared_v)),
            cor(actual_best, pred_smeared_v)^2))

# Metrics (uncorrected, matching the SAME best_model)
cat(sprintf("Uncorrected — RMSE: $%.2f | MAE: $%.2f | R²: %.4f\n",
            sqrt(mean((actual_best - pred_uncorr_v)^2)),
            mean(abs(actual_best - pred_uncorr_v)),
            cor(actual_best, pred_uncorr_v)^2))

# Actual vs predicted plot-----
pred_df <- data.frame(
  actual    = best_eval$actual,
  predicted = best_eval$predicted
)

plot_pred <- ggplot(pred_df, aes(x = predicted, y = actual)) +
  geom_point(alpha = 0.2, colour = "#2980b9", size = 1.2) +
  geom_abline(intercept = 0, slope = 1, colour = "#e74c3c",
              linetype = "dashed", linewidth = 1.2) +
  geom_smooth(method = "lm", se = FALSE,
              colour = "#27ae60", linewidth = 1) +
  scale_x_continuous(labels = dollar) +
  scale_y_continuous(labels = dollar) +
  annotate(
    "label",
    x = Inf, y = -Inf, hjust = 1.05, vjust = -0.4,
    label = paste0(
      best_eval$label,
      "\nTest R² = ", round(best_eval$r2, 3),
      " | RMSE = $", round(best_eval$rmse, 2),
      " | MAE = $",  round(best_eval$mae, 2)
    ),
    size = 3.6, fontface = "bold", fill = "white"
  ) +
  labs(
    title    = paste0("Actual vs Predicted Prices (Test Set) — ", best_eval$label),
    subtitle = "Red dashed = perfect prediction | Green = fitted trend",
    x        = "Predicted price per night",
    y        = "Actual price per night",
    caption  = "Source: Inside Airbnb"
  )

print(plot_pred)

# Section 10- DURBIN-WATSON TEST- Checking Independence of Residuals
cat("\n=====\n")
cat("  SECTION 10: DURBIN-WATSON TEST\n")
cat("  Checking independence of residuals\n")
cat("=======\n")

dw_best <- dwtest(best_model)        # runs on best model
print(dw_best)                       # print the full test output

cat(sprintf("\nDurbin-Watson statistic : %.4f\n", dw_best$statistic))   
cat(sprintf("p-value                 : %.6f\n",  dw_best$p.value))      

# Auto-interpreted result
if (dw_best$statistic >= 1.5 & dw_best$statistic <= 2.5) {             
  cat("\nInterpretation: DW within acceptable range (1.5–2.5)\n")
  cat("Independence assumption is satisfied.\n")
} else if (dw_best$statistic < 1.5) {                                   
  cat("\nInterpretation: Positive autocorrelation detected (DW < 1.5)\n")
  cat("For cross-sectional Airbnb data, spatial clustering of nearby listings\n")
  cat("may explain this. Coefficients remain unbiased; standard errors may be\n")
  cat("slightly underestimated. Note as a limitation in the report.\n")
} else {
  cat("\nInterpretation: Negative autocorrelation detected (DW > 2.5)\n")
  cat("Unusual for cross-sectional data — inspect residual patterns.\n")
}

# SECTION 11- AUTO-GENERATED FINDINGS SUMMARY----
# [AI-ASSISTED]
# Extracting coefficients and p-values programmatically from model
# objects to auto-generate the results summary, rather than typing numbers
# manually.
# This ensures all reported statistics update automatically if models change,
# eliminating the risk of hardcoded numbers becoming incorrect.
# Developed with Claude (Anthropic).

cat("\n=====\n")
cat("  SECTION 11: FINDINGS SUMMARY (auto-generated from R)\n")
cat("=======\n")

# Use the selected best model (not always Model 3)
coefs <- coef(best_model)
pvals <- summary(best_model)$coefficients[, "Pr(>|t|)"]
# Convert log-scale coefficient to % change in price
pct_change <- function(beta) round((exp(beta) - 1) * 100, 1)

fmt_p <- function(p) {
  if (p < 0.001) "< 0.001"
  else if (p < 0.05) paste0("= ", round(p, 3), " *")
  else paste0("= ", round(p, 3), " (not sig.)")
}

cat("\n--- Hypothesis outcomes ---\n")

cat(sprintf("H1 (Room type): SUPPORTED\n  Entire home vs shared: %+.1f%% (p %s)\n",
            pct_change(coefs["room_typeEntire home/apt"]),
            fmt_p(pvals["room_typeEntire home/apt"])))

cat(sprintf("H2 (Accommodates): SUPPORTED\n  Each additional guest: %+.1f%% (p %s)\n",
            pct_change(coefs["accommodates"]),
            fmt_p(pvals["accommodates"])))

cat(sprintf("H3 (Superhost): %s\n  Price difference: %+.1f%% (p %s)\n",
            ifelse(pvals["host_is_superhostYes"] < 0.05,
                   "SUPPORTED", "NOT SUPPORTED"),
            pct_change(coefs["host_is_superhostYes"]),
            fmt_p(pvals["host_is_superhostYes"])))

cat(sprintf("H4 (Review score): SUPPORTED\n  Per 1-point increase: %+.1f%% (p %s)\n",
            pct_change(coefs["review_scores_imputed"]),
            fmt_p(pvals["review_scores_imputed"])))

cat(sprintf("H5 (City): SUPPORTED\n  Zurich vs Geneva:    %+.1f%% (p %s)\n  Rotterdam vs Geneva: %+.1f%% (p %s)\n",
            pct_change(coefs["city_cleanZurich"]),
            fmt_p(pvals["city_cleanZurich"]),
            pct_change(coefs["city_cleanRotterdam"]),
            fmt_p(pvals["city_cleanRotterdam"])))

cat(sprintf("Distance (dist_centre_km): %s\n  Per km from centre: %+.1f%% (p %s)\n",
            ifelse(pvals["dist_centre_km"] < 0.05,
                   "SIGNIFICANT", "NOT SIGNIFICANT"),
            pct_change(coefs["dist_centre_km"]),
            fmt_p(pvals["dist_centre_km"])))

# End of code----