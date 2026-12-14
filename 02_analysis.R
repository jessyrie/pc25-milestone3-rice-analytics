# =====================================================
#              02_analysis.R
#        Agricultural Data — Full Analysis
# =====================================================

load("agricultural_data_all.RData")
library(ggplot2)

# =====================================================
#               PART 1 — DATA EXPLORATION
# =====================================================
str(master_data)
unique(master_data$CropType)
range(master_data$Year, na.rm = TRUE)
table(master_data$Level)

avg_yield_crop <- aggregate(Yield ~ CropType, data = master_data, FUN = mean, na.rm = TRUE)
print(avg_yield_crop, row.names = FALSE)

# =====================================================
#            PART 2 — SUMMARY TABLES
# =====================================================

prod_by_year <- aggregate(Production ~ Year,
                          data = master_data[master_data$Level == "Province", ],
                          FUN = sum, na.rm = TRUE)
print(prod_by_year, row.names = FALSE)

yield_province <- aggregate(Yield ~ Region,
                            data = master_data[master_data$Level == "Province", ],
                            FUN = mean, na.rm = TRUE)
yield_province <- yield_province[order(-yield_province$Yield), ]
top10_prov <- head(yield_province, 10)
print(top10_prov, row.names = FALSE)

d4_long$Sem1_Calculated <- d4_long$Q1 + d4_long$Q2
d4_long$Difference <- d4_long$Sem1 - d4_long$Sem1_Calculated
mean(d4_long$Difference, na.rm = TRUE)

# =====================================================
#            PART 3 — GRAPHS & CHARTS
# =====================================================

ggplot(master_data[master_data$Level == "Province", ],
       aes(x = Year, y = Production)) +
  stat_summary(fun = sum, geom = "line", linewidth = 1, color = "darkgreen") +
  stat_summary(fun = sum, geom = "point", size = 2, color = "darkgreen") +
  labs(title = "Total Agricultural Production Over Time",
       x = "Year", y = "Total Production") +
  theme_minimal()

ggplot(top10_prov, aes(x = reorder(Region, Yield), y = Yield)) +
  geom_bar(stat = "identity", fill = "steelblue") +
  coord_flip() +
  labs(title = "Top 10 Regions — Average Yield",
       x = "Region", y = "Average Yield") +
  theme_minimal()

ggplot(d3_long, aes(x = factor(Month_Num), y = Stock, fill = factor(Year %% 100))) +
  geom_col(position = "dodge") +
  labs(title = "Monthly Rice Stocks by Year",
       x = "Month", fill = "Year") +
  scale_x_discrete(labels = month.abb) +
  theme_minimal()

# =====================================================
#            PART 4 — TIME SERIES DECOMPOSITION
# =====================================================

monthly_totals <- aggregate(Stock ~ Year + Month_Num, data = d3_long, FUN = sum, na.rm = TRUE)
start_yr <- min(monthly_totals$Year)
ts_stocks <- ts(monthly_totals$Stock, start = c(start_yr, 1), frequency = 12)
plot(decompose(ts_stocks))
