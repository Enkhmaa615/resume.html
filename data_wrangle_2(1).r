library(tidyverse)

library(readxl)
library(writexl)

# 2. Data import
# ./, ../, 
bikes_tbl <- read_excel("./bikes.xlsx") # fast key: alt+-
bikeshops_tbl <- read_excel("./bikeshops.xlsx")
orderlines_tbl <- read_excel("./orderlines.xlsx")

# Examine data:
bikes_tbl
head(bikes_tbl)

# Import csv file:
bike_orderlines_tbl <- read_csv("./bike_orderlines.csv")

# Joining data: 
orderlines_bikes_tbl <- left_join(orderlines_tbl, bikes_tbl, by = c("product.id" = "bike.id"))

bike_orderlines_bikeshops_joined <- left_join(orderlines_bikes_tbl, bikeshops_tbl, 
                                               by = c('customer.id' = 'bikeshop.id'))


# %>% is called pipe: fast key: ctl + shift + m 
bike_orderlines_bikeshops_joined <- left_join(orderlines_tbl, bikes_tbl, by = c("product.id" = "bike.id")) %>% 
                                    left_join(bikeshops_tbl, by = c("customer.id" = "bikeshop.id"))

# Wrangling data: decompose description into three columns: category.1, category.2 and frame.material
bike_orderlines_wrangled_tbl <- bike_orderlines_bikeshops_joined %>% 
                                  separate(description, 
                                           into = c('category.1', 'category.2', 'frame.material'), 
                                           sep  = ' - ') %>% 
                                  separate(location, 
                                           into = c('city', 'state'), 
                                           sep  = ', ',
                                           remove = FALSE) %>% 
# create calculated columns 
                                  mutate(total.price = price * quantity) %>% 
# Reorganize columns                                  
                                  select(-...1, -location) %>% 
# Reorder columns                                  
                                  select(contains('date'), contains('id'), 
                                         contains('order'), 
                                         quantity, price, total.price, 
                                         everything()) %>% 
# Rename columns
                                  rename(order_date = order.date) %>%
                                  set_names(names(.) %>% str_replace_all("\\.", "_"))
# save the file as RDS
saveRDS(bike_orderlines_wrangled_tbl, './bike_orderlines.rds')

# dplyr and tidyr
# pull() vs. select()
bike_orderlines_wrangled_tbl %>% 
            # select(total_price)
              pull(total_price) %>% 
              mean()
# select_if
bike_orderlines_wrangled_tbl %>% 
          # select_if(is.character)
            select_if(is.numeric)

# arrange() and desc()
bikes_tbl %>% 
  select(model, price) %>% 
  arrange(desc(price))
  
# filter()  
bikes_tbl %>% 
  select(model, price) %>% 
  filter(price > mean(price))

bikes_tbl %>% 
  select(model, price) %>% 
  filter((price > 5000) & (price < 10000)) %>%    
  arrange(desc(price))

bikes_tbl %>% 
  select(model, price) %>% 
  filter(price > 6000, 
         model %>% str_detect("Supersix"))

# Filtering one or more conditions using == and %in%
bike_orderlines_wrangled_tbl %>% 
  filter(category_2 %in% c("Over Mountain", "Trail", "Endurance Road")) %>% 
  View()

# slice()
bikes_tbl %>% 
  arrange(desc(price)) %>% 
  # slice(1:5)
  slice((nrow(.)-4):nrow(.))

# distinct(): extract unique values from data
bike_orderlines_wrangled_tbl %>% 
     distinct(category_1, category_2) %>% 
     View()
  
# mutate(): add new columns in our data
bike_orderlines_wrangled_tbl %>% 
  mutate(total_price_log = log(total_price)) %>% 
  mutate(total_price_sqrt = total_price^0.5) %>% 
  View()

# Binning with ntile()
bike_orderlines_wrangled_tbl %>% 
  mutate(total_price_binned = ntile(total_price, 3)) %>% 
  View()
  
# case_when(): provide flexible conditions for grouping (binning)
bike_orderlines_wrangled_tbl %>% 
  mutate(total_price_binned = ntile(total_price, 3)) %>% 
  mutate(total_price_binned2 = case_when(
                                         total_price > quantile(total_price, 0.75) ~ "High",
                                         total_price > quantile(total_price, 0.25) ~ "Medium", 
                                         TRUE ~ "Low"
  )) %>% 
  View()

# Grouping and summarizing with group_by() and summarize()
bike_orderlines_wrangled_tbl %>% 
  summarise(revenue = sum(total_price))

bike_orderlines_wrangled_tbl %>% 
  group_by(category_1) %>% 
  summarise(revenue = sum(total_price)) %>% 
  ungroup() %>% 
  arrange(desc(revenue))

# 
bike_orderlines_wrangled_tbl %>%  
  group_by(category_1, category_2, frame_material) %>% 
  summarise(revenue = sum(total_price)) %>% 
  ungroup() %>% 
  arrange(desc(revenue))

# summarize_all()


# Q1: What are the unique categories of products? 
bike_orderlines_wrangled_tbl %>% distinct(category_1)
bike_orderlines_wrangled_tbl %>% distinct(category_2)
bike_orderlines_wrangled_tbl %>% distinct(frame_material)

# Q2: Which product categories have the largest sales? 
# category_1
bike_orderlines_wrangled_tbl %>% 
                             select(category_1, total_price) %>% 
                             group_by(category_1) %>% 
                             summarise(sales = sum(total_price)) %>%
                             ungroup() %>% 
                             rename(`Primary Category` = category_1, 
                                     Sales = sales) %>% 
                             # format dollars
                             mutate(Sales1 = Sales %>% scales::dollar())
  

# lubridate package
library(lubridate)
# Generate total sales by year
# check the data structure
str(bike_orderlines_wrangled_tbl)

bike_sales_y <- bike_orderlines_wrangled_tbl %>%
                select(order_date, total_price) %>% 
                # change order_date into ymd format
                mutate(order_date = ymd(order_date)) %>% 
                mutate(year = year(order_date)) %>% 
                # group by year
                group_by(year) %>% 
                summarise(sales = sum(total_price)) %>% 
                ungroup()

# Compute total sales by month and year
bike_orderlines_wrangled_tbl %>% 
     select(order_date, total_price) %>% 
     mutate(order_date = ymd(order_date)) %>% 
     mutate(year  = year(order_date),
            month = month(order_date, label = TRUE)) %>% 
     group_by(year, month) %>% 
     summarise(sales = sum(total_price)) %>% 
     ungroup()
  
# Time series aggregation: floor_date
# floor_date() is to reduce a date to the nearest unit. 
# similar to ceiling_date()
bike_sales_m <- bike_orderlines_wrangled_tbl %>% 
                select(order_date, total_price) %>% 
                mutate(order_date = ymd(order_date)) %>% 
                mutate(year_month = floor_date(order_date, unit = "month")) %>%
                group_by(year_month) %>% 
                summarise(sales = sum(total_price))

# Measure the change such as annual change in numbers or percentage
# dplyr::lag()
# lag is to align past observations with future observations
bike_sales_y %>% 
    mutate(sales_lag_1 = lag(sales_year, n = 1)) %>% 
# How to handle the NA values? 
# Replace NA with sales in year 2011
    mutate(sales_lag_1 = case_when(
              is.na(sales_lag_1) ~ sales_year,
              TRUE ~ sales_lag_1
    )) %>% 
    # calculate difference and percentage change by year
    mutate(diff_1 = sales - sales_lag_1) %>% 
    mutate(pct_diff_1 = diff_1 / sales_lag_1) %>% 
    mutate(pct_diff_1_chr = scales::percent(pct_diff_1))

# Calculate monthly change
# Try to write a function to do the same job again!
calculate_pct_diff <- function(data){
  
  data %>% 
    mutate(sales_lag_1 = lag(sales, n = 1)) %>% 
    # How to handle the NA values? 
    # Replace NA with sales in year 2011
    mutate(sales_lag_1 = case_when(
      is.na(sales_lag_1) ~ sales,
      TRUE ~ sales_lag_1
    )) %>% 
    # calculate difference and percentage change by year
    mutate(diff_1 = sales - sales_lag_1) %>% 
    mutate(pct_diff_1 = diff_1 / sales_lag_1) %>% 
    mutate(pct_diff_1_chr = scales::percent(pct_diff_1))

}
  
calculate_pct_diff(bike_sales_m)

# dplyr::first()
bike_sales_y %>% 
   mutate(sales_2011 = first(sales))
# dplyr::cumsum()
bike_sales_y %>% 
   mutate(cumulative_sales = cumsum(sales))

# library(ggplot2)  
# Try to generate a plot of total sales by year
bike_sales_y %>% 
         # prepare a clean canvas
         ggplot(aes(x = year, y = sales, color = sales)) +
         geom_point(size = 5) + 
         geom_line(linewidth = 2) + 
         geom_smooth(method =  "lm", formula = 'y ~ x', se = FALSE) +
         # formatting y axis to numbers
         # change y axis starting from zero
         expand_limits(y = c(0, 20e6)) + 
         scale_colour_continuous(low = "red", high = "black", 
                                 labels = scales::dollar_format(scale = 1/1e6, suffix = "M")) +
         scale_y_continuous(labels = scales::dollar_format(scale = 1/1e6, suffix = "M")) + 
         labs(
           title    = "Revenue",
           subtitle = "Sales are trending up and to the right!",
           x        = "year", 
           y        = "Sales (Millions)",
           color    = "Rev ($M)",
           caption  = "Total sales from 2011 to 2015"
         )
           
# Bar plot
# Generate total sales by category 2
revenue_by_category2_tbl <- bike_orderlines_wrangled_tbl %>% 
                           select(category_2, total_price) %>% 
                           group_by(category_2) %>% 
                           summarise(revenue = sum(total_price)) %>% 
                           ungroup()
# bar plot
revenue_by_category2_tbl %>% 
         mutate(category_2 = category_2 %>% as_factor() %>% fct_reorder(desc(revenue))) %>% 
         ggplot(aes(category_2, revenue)) +
         geom_col(fill = "blue")+
         coord_flip()
         
           
           
         
         
  
  
  
  
  
  
  
  
       






