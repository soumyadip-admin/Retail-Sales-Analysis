required_packages <- c("tidyverse", "lubridate", "scales", "gridExtra", "data.table")
new_packages <- required_packages[!(required_packages %in% installed.packages()[,"Package"])]
if(length(new_packages)) install.packages(new_packages)

library(tidyverse)
library(lubridate)
library(scales)
library(gridExtra)
df1 <- read.csv("retail_2009_2010.csv", stringsAsFactors = FALSE)
df2 <- read.csv("retail_2010_2011.csv", stringsAsFactors = FALSE)

raw_data <- bind_rows(df1, df2)
print(paste("Successfully loaded", nrow(raw_data), "rows."))
}, error = function(e) {
  stop("ERROR: CSV files not found. Please ensure 'retail_2009_2010.csv' and 'retail_2010_2011.csv' are in your R working directory.")
})
view(raw_data)

clean_data <- raw_data %>%
  filter(!grepl("^C", Invoice)) %>%
  filter(!is.na(Customer.ID)) %>%
  mutate(
    Price = as.numeric(gsub("[^0-9.]", "", Price)), 
    Quantity = as.numeric(Quantity),
    Total_Sales = Quantity * Price,
    InvoiceDate = parse_date_time(InvoiceDate, orders = c("d-m-Y H:M", "Y-m-d H:M:S", "m/d/Y H:M"))
  ) %>%
  filter(Quantity > 0, Price > 0)

print(paste("Cleaned data has", nrow(clean_data), "valid transactions."))

analysis_date <- max(clean_data$InvoiceDate) + days(1)

rfm_data <- clean_data %>%
  group_by(Customer.ID) %>%
  summarise(
    Recency = as.numeric(difftime(analysis_date, max(InvoiceDate), units = "days")),
    Frequency = n_distinct(Invoice),
    Monetary = sum(Total_Sales)
  )

rfm_data <- rfm_data %>%
  mutate(
    R_Score = ntile(-Recency, 4), 
    F_Score = ntile(Frequency, 4),
    M_Score = ntile(Monetary, 4), 
    RFM_Score = paste0(R_Score, F_Score, M_Score)
  ) %>%
  mutate(Segment = case_when(
    RFM_Score == "444" ~ "Champions",
    grepl("^4", RFM_Score) ~ "Loyal Customers",
    grepl("^1", RFM_Score) ~ "At Risk",
    TRUE ~ "Others"
  ))

p1 <- ggplot(rfm_data, aes(x = Segment, fill = Segment)) +
  geom_bar() +
  scale_fill_brewer(palette = "Set2") +
  theme_minimal() +
  labs(title = "Customer Segmentation (RFM Analysis)", 
       subtitle = "Champions = High Spend, Frequent, Recent",
       y = "Count of Customers", x = "") +
  theme(legend.position = "none")

clean_data$Day <- wday(clean_data$InvoiceDate, label = TRUE)
clean_data$Hour <- hour(clean_data$InvoiceDate)

heatmap_data <- clean_data %>%
  group_by(Day, Hour) %>%
  summarise(Sales = sum(Total_Sales), .groups = 'drop')

p2 <- ggplot(heatmap_data, aes(x = Hour, y = Day, fill = Sales)) +
  geom_tile(color = "white") +
  scale_fill_gradient(low = "#e5f5f9", high = "#2ca25f", labels = comma) +
  theme_minimal() +
  labs(title = "Heatmap: Peak Sales Times",
       subtitle = "Darker Green = Higher Revenue",
       x = "Hour of Day (24h)", y = "") +
  scale_x_continuous(breaks = seq(6, 20, 2))
print(p1)
print(p2)
grid.arrange(p1, p2)

df1 <- read.csv("retail_2009_2010.csv", stringsAsFactors = FALSE)
df2 <- read.csv("retail_2010_2011.csv", stringsAsFactors = FALSE)
raw_data <- bind_rows(df1, df2)

view(raw_data)

colnames(raw_data) <- gsub(" ", ".", colnames(raw_data))

clean_data <- raw_data %>%
  filter(!grepl("^C", Invoice)) %>%
  filter(!is.na(Customer.ID)) %>%
  filter(!is.na(InvoiceDate)) %>%
  mutate(
    Price = as.numeric(gsub("[^0-9.\\-]", "", Price)),
    Quantity = as.numeric(Quantity),
    Total_Sales = Quantity * Price
  ) %>%
  filter(Quantity > 0 & Price > 0 & !is.na(Total_Sales))

clean_data$InvoiceDate <- as.POSIXct(
  clean_data$InvoiceDate, 
  format = "%d-%m-%Y %H:%M"
)

clean_data$InvoiceDate <- as.POSIXct(
  clean_data$InvoiceDate,
  format = "%Y-%m-%d %H:%M"
)

clean_data <- clean_data %>% filter(!is.na(InvoiceDate))

print(paste("Total clean records:", nrow(clean_data)))

head(raw_data$InvoiceDate, 10)

library(lubridate)

clean_data <- raw_data %>%
  filter(!grepl("^C", Invoice)) %>%
  filter(!is.na(Customer.ID)) %>%
  filter(!is.na(InvoiceDate)) %>%
  mutate(
    Price = as.numeric(gsub("[^0-9.\\-]", "", Price)),
    Quantity = as.numeric(Quantity),
    Total_Sales = Quantity * Price,
    InvoiceDate = parse_date_time(
      InvoiceDate,
      orders = c("d-m-Y H:M", "Y-m-d H:M", "d/m/Y H:M", "m/d/Y H:M")
    )
  ) %>%
  filter(Quantity > 0 & Price > 0 & !is.na(Total_Sales)) %>%
  filter(!is.na(InvoiceDate))

print(paste("Total clean records:", nrow(clean_data)))

library(lubridate)

clean_data <- raw_data %>%
  filter(!grepl("^C", Invoice)) %>%          # remove cancelled invoices
  filter(!is.na(Customer.ID)) %>%           # keep customers with ID
  filter(!is.na(InvoiceDate)) %>%           # keep non-missing dates
  mutate(
    Price = as.numeric(gsub("[^0-9.\\-]", "", Price)),
    Quantity = as.numeric(Quantity),
    Total_Sales = Quantity * Price,
    # parse "04-12-2009" = day-month-year, NO time part
    InvoiceDate = as.Date(InvoiceDate, format = "%d-%m-%Y")
  ) %>%
  filter(Quantity > 0 & Price > 0 & !is.na(Total_Sales)) %>%
  filter(!is.na(InvoiceDate))

print(paste("Total clean records:", nrow(clean_data)))

sales_by_country <- clean_data %>%
  group_by(Country) %>%
  summarise(Revenue = sum(Total_Sales, na.rm = TRUE)) %>%
  arrange(desc(Revenue)) %>%
  slice(1:10)
print(sales_by_country)

chart1 <- ggplot(sales_by_country, aes(x = reorder(Country, Revenue), y = Revenue, fill = Country)) +
  geom_bar(stat = "identity") +
  coord_flip() +
  theme_minimal() +
  labs(
    title = "Top 10 Countries by Revenue",
    x = "Country",
    y = "Revenue (£)"
  ) +
  theme(legend.position = "none") +
  scale_y_continuous(labels = scales::comma)

print(chart1)

clean_data$YearMonth <- floor_date(clean_data$InvoiceDate, "month")

sales_by_month <- clean_data %>%
  group_by(YearMonth) %>%
  summarise(Revenue = sum(Total_Sales, na.rm = TRUE)) %>%
  filter(!is.na(YearMonth))

chart2 <- ggplot(sales_by_month, aes(x = YearMonth, y = Revenue)) +
  geom_line(color = "steelblue", size = 1) +
  geom_point(color = "darkblue", size = 2) +
  theme_minimal() +
  labs(
    title = "Monthly Revenue Trend (2009-2011)",
    x = "Month",
    y = "Revenue (£)"
  ) +
  scale_y_continuous(labels = scales::comma) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

print(chart2)

clean_data$Hour <- hour(clean_data$InvoiceDate)

sales_by_hour <- clean_data %>%
  group_by(Hour) %>%
  summarise(Revenue = sum(Total_Sales, na.rm = TRUE)) %>%
  filter(!is.na(Hour))

chart3 <- ggplot(sales_by_hour, aes(x = Hour, y = Revenue)) +
  geom_bar(stat = "identity", fill = "forestgreen") +
  theme_minimal() +
  labs(
    title = "Peak Sales Hours (24 Hour Period)",
    x = "Hour of Day",
    y = "Revenue (£)"
  ) +
  scale_x_continuous(breaks = seq(0, 23, 1)) +
  scale_y_continuous(labels = scales::comma) +
  theme(axis.text.x = element_text(angle = 45))
print(chart3)

clean_data$DayOfWeek <- wday(clean_data$InvoiceDate, label = TRUE, week_start = 1)

sales_by_day <- clean_data %>%
  group_by(DayOfWeek) %>%
  summarise(Revenue = sum(Total_Sales, na.rm = TRUE)) %>%
  arrange(DayOfWeek)

chart3 <- ggplot(sales_by_day, aes(x = DayOfWeek, y = Revenue)) +
  geom_bar(stat = "identity", fill = "forestgreen") +
  theme_minimal() +
  labs(
    title = "Revenue by Day of Week",
    x = "Day of Week",
    y = "Revenue (£)"
  ) +
  scale_y_continuous(labels = scales::comma)

print(chart3)

top_products <- clean_data %>%
  group_by(Description) %>%
  summarise(Revenue = sum(Total_Sales, na.rm = TRUE), Qty = sum(Quantity, na.rm = TRUE)) %>%
  arrange(desc(Revenue)) %>%
  slice(1:10)

chart4 <- ggplot(top_products, aes(x = reorder(Description, Revenue), y = Revenue, fill = Revenue)) +
  geom_bar(stat = "identity") +
  coord_flip() +
  theme_minimal() +
  labs(
    title = "Top 10 Products by Revenue",
    x = "Product",
    y = "Revenue (£)"
  ) +
  theme(legend.position = "none") +
  scale_y_continuous(labels = scales::comma)
print(chart4)

grid.arrange(chart1, chart2, chart3, chart4, ncol = 2)

ggsave(
  "Retail_Analysis_Portfolio.png",
  grid.arrange(chart1, chart2, chart3, chart4, ncol = 2),
  width = 16,
  height = 12,
  dpi = 300
)

print("SUCCESS: All charts generated and saved as 'Retail_Analysis_Portfolio.png'")
print(paste("Data Summary - Total Transactions:", nrow(clean_data)))
print(paste("Total Revenue:", scales::comma(sum(clean_data$Total_Sales))))
print(paste("Unique Customers:", n_distinct(clean_data$Customer.ID)))