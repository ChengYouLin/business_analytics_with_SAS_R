#1131_商業分析_HW1

# 1.

## 讀取資料
setwd("/Users/Cheng_You/Desktop/1131/商業分析/Homework/HW1")
stock <- read.csv("stock.csv", sep = ",", header = TRUE)

## 載入套件
library(tidyr)
library(dplyr)
library(ggplot2)

stock_new <- stock %>% 
  gather(date, price, 'X2024.3.7':'X2023.12.1') %>% 
  spread(type, price) %>% 
  separate(id_name,
           into = c("id", "name"),
           sep = " ",
           convert = TRUE) %>% 
  mutate(date = gsub("X", "", date)) %>% 
  separate(date,
           into = c ("year", "month", "date"),
           sep = "\\.",
           convert = TRUE) 
(stock_new)

# 2.

sales.df <- read.csv("salesdata.csv", sep = ",", header = TRUE)
client.df <- read.csv("client_list.csv", sep = ",", header = TRUE)
prod.df <- read.csv("product_list.csv", sep = ",", header = TRUE)

## 2.1 
prod.df <- prod.df %>% 
  separate(Item,
           into = c("Product", "Item"),
           sep = "_",
           convert = TRUE)

## 2.2

### 刪除第一行Ｘ編號
sales.df <- sales.df %>% 
  select(-1)
client.df <- client.df %>% 
  select(-1)

full.table <- sales.df %>% 
  inner_join(client.df, by = "Client") %>%
  inner_join(prod.df, by = "Product")

## 2.3
full.table <- full.table %>% 
  mutate(spend = UnitPrice * Quantity) 

## 2.4
membership <- full.table %>%
  mutate(membership_group = ifelse(Membership %in% c("gold", "diamond"), "gold_diamond", "other"))

head(membership)

summary_table <- membership %>%
  group_by(membership_group) %>%
  summarize(
    avg_age = mean(Age, na.rm = TRUE),
    avg_spend = mean(spend, na.rm = TRUE),
    gender_ratio = sum(Gender == "female") / n(),
    country_count = n_distinct(Region),
  )

(summary_table)

# 繪製年齡的盒鬍圖並標示平均數
ggplot(membership, aes(x = membership_group, y = Age)) +
  geom_boxplot() +
  stat_summary(fun = mean, geom = "point", color = "red", size = 3, shape = 18) +  # 標示平均數
  labs(title = "Boxplot of Age by Membership Group", x = "Membership Group", y = "Age") +
  theme_minimal()


# 繪製消費的盒鬍圖並標示平均數
ggplot(membership, aes(x = membership_group, y = spend)) +
  geom_boxplot() +
  stat_summary(fun = mean, geom = "point", color = "red", size = 3, shape = 18) +  # 標示平均數
  labs(title = "Boxplot of Spend by Membership Group", x = "Membership Group", y = "Spend") +
  theme_minimal()

# 繪製性別比例的堆疊長條圖
ggplot(membership, aes(x = membership_group, fill = Gender)) +
  geom_bar(position = "fill") +
  labs(title = "Gender Ratio by Membership Group (100% Stacked Bar)", x = "Membership Group", y = "Proportion") +
  scale_y_continuous(labels = scales::percent) +
  theme_minimal()

# 創國家的列聯表，該組有出現就Ｖ
country_table <- membership %>%
  group_by(membership_group, Region) %>%
  summarize(count = n()) %>%
  mutate(present = ifelse(count > 0, "V", "")) %>%
  select(-count) %>%
  pivot_wider(names_from = Region, values_from = present, values_fill = list(present = ""))
(country_table)

## 2.5

#篩選出女性的資料，並做簡單的分析
female <- full.table %>%
  filter(Gender == "female") %>%
  summarize(
    avg_age = mean(Age, na.rm = TRUE),
    country_count = n_distinct(Region),
    avg_spend = mean(spend, na.rm = TRUE)
  )
print(female)


product_spend <- full.table %>%
  filter(Gender == "female") %>% 
  group_by(Item) %>%
  summarize(total_spend = sum(spend))
(product_spend)

ggplot(product_spend, aes(x = reorder(Item, -total_spend), y = total_spend)) +
  geom_bar(stat = "identity", fill = "skyblue") +
  labs(title = "Female Customers' Total Spend by Product",
       x = "Product_Item",
       y = "Total Spend") +
  theme_minimal() +
  coord_flip()  # 使條形圖水平顯示


