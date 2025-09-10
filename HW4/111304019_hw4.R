# Business Analytics_HW4
# 111304019 統計三 林承佑

# 設定環境
library(dplyr)
library(tidyr)
library(reshape2)
library(ggplot2)
library(corrplot)
library(stats)
library(ggfortify)
library(nsprcomp)

# 讀取資料
data <- read.csv("financialdata_20231113.csv", header = TRUE, sep = ",")
head(data)

# 看資料有沒有缺失值
colSums(is.na(data))

# 選取關心的變數（刪掉不關心的欄位）
newData <- data %>% select(c(-Code,-Name))

# 處理Inf值（用平均取代）
newData <- as.data.frame(lapply(newData, function(col) {
  is_inf <- is.infinite(col)
  mean_value <- mean(col[!is_inf], na.rm = TRUE)
  col[is_inf] <- mean_value
  return(col)
}))


#################################

# 1. PCA

pca<- prcomp(newData, center = TRUE, scale = TRUE)
# names(pca) 
summary(pca)


screeplot(pca) 
plot(pca, type="line")
abline(h=1, col="blue") 


pca$rotation

ggplot(melt(pca$rotation[,1:3]), aes(Var2, Var1)) +
  geom_tile(aes(fill = value), colour = "white") +
  scale_fill_gradient2(low = "firebrick4", high = "steelblue",
                       mid = "white", midpoint = 0) +
  guides(fill=guide_legend(title="Coefficient")) +
  theme_bw() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1, vjust = 1),
        axis.title = element_blank())

head(pca$x)
pca$sdev

pve=(pca$sdev)^2 / (sum(pca$sdev^2))
plot(pve, xlab="Principal Component", ylab="Proportion of Variance Explained ", ylim=c(0,1),type='b')
plot(cumsum(pve), xlab="Principal Component", ylab="Cumulative Proportion of Variance Explained ", ylim=c(0,1),type='b')
abline(h=0.8)

summary(pca)


## SPCA

spca <- nscumcomp(newData, k=80, nneg=T, scale=T)
summary(spca)
#k：非 0 係數個數，通常是「每個主成份期待非 0 係數個數」x 變數個數
#nneg：是否希望所有係數都非負，TRUE 代表有非負限制
screeplot(spca)

ggplot(melt(spca$rotation), aes(Var2, Var1)) +
  geom_tile(aes(fill = value), colour = "white") +
  scale_fill_gradient2(low = "white", high = "steelblue") +
  guides(fill=guide_legend(title="Coefficient")) +
  theme_bw() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1, vjust = 1),
        axis.title = element_blank())


#################################

# 3.

## 3.1 看PCA1

# 計算每家公司在PCA1和PCA2上的得分
pca_scores <- as.data.frame(pca$x)
pca_scores$Name <- data$Name  # 添加公司名稱

# 綜合得分
pca_scores <- pca_scores %>%
  mutate(CompositeScore = 1 * PC1 + 0 * PC2)  # 權重1:0

# 選取前五家公司
top_5_companies <- pca_scores %>%
  arrange(desc(CompositeScore)) %>%
  slice(1:5)

final_table <- top_5_companies %>%
  select(Name, PC1, PC2, CompositeScore) %>%
  rename(
    名稱 = Name,
    PCA1分數 = PC1,
    PCA2分數 = PC2,
    綜合分數 = CompositeScore,
  )

# 印出表格到console
print("PCA1:PCA2 , 1:0")
print(final_table)


## 3.2 看PCA2

# 綜合得分
pca_scores <- pca_scores %>%
  mutate(CompositeScore = 0 * PC1 + 1 * PC2)  # 權重0:1

# 選取前五家公司
top_5_companies <- pca_scores %>%
  arrange(desc(CompositeScore)) %>%
  slice(1:5)

final_table <- top_5_companies %>%
  select(Name, PC1, PC2, CompositeScore) %>%
  rename(
    名稱 = Name,
    PCA1分數 = PC1,
    PCA2分數 = PC2,
    綜合分數 = CompositeScore,
  )

# 印出表格到console
print("PCA1:PCA2 , 0:1")
print(final_table)


## 3.3 看PCA1 + PCA2

# 綜合得分
pca_scores <- pca_scores %>%
  mutate(CompositeScore = 5 * PC1 + 5 * PC2)  # 權重5:5

# 選取前五家公司
top_5_companies <- pca_scores %>%
  arrange(desc(CompositeScore)) %>%
  slice(1:5)

final_table <- top_5_companies %>%
  select(Name, PC1, PC2, CompositeScore) %>%
  rename(
    名稱 = Name,
    PCA1分數 = PC1,
    PCA2分數 = PC2,
    綜合分數 = CompositeScore,
  )

# 印出表格到console
print("PCA1:PCA2 , 5:5")
print(final_table)


## 3.4 (7:3 or 3:7)

# 綜合得分
pca_scores <- pca_scores %>%
  mutate(CompositeScore = 7 * PC1 + 3 * PC2)  # 權重7:3

# 選取前五家公司
top_5_companies <- pca_scores %>%
  arrange(desc(CompositeScore)) %>%
  slice(1:5)

final_table <- top_5_companies %>%
  select(Name, PC1, PC2, CompositeScore) %>%
  rename(
    名稱 = Name,
    PCA1分數 = PC1,
    PCA2分數 = PC2,
    綜合分數 = CompositeScore,
  )

# 印出表格到console
print("PCA1:PCA2 , 7:3")
print(final_table)

# 綜合得分
pca_scores <- pca_scores %>%
  mutate(CompositeScore = 3 * PC1 + 7 * PC2)  # 權重3:7

# 選取前五家公司
top_5_companies <- pca_scores %>%
  arrange(desc(CompositeScore)) %>%
  slice(1:5)

final_table <- top_5_companies %>%
  select(Name, PC1, PC2, CompositeScore) %>%
  rename(
    名稱 = Name,
    PCA1分數 = PC1,
    PCA2分數 = PC2,
    綜合分數 = CompositeScore,
  )

# 印出表格到console
print("PCA1:PCA2 , 3:7")
print(final_table)

