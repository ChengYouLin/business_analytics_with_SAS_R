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

colnames(data)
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


# newData <- newData %>% select_if(is.numeric)

M = cor(newData)
melted_cormat <- melt(M)

head(melted_cormat)

# melted_cormat 看全部的狀況

# 用圖觀看結果
## 第一種
ggplot(data = melted_cormat, aes(x=Var1, y=Var2, fill=value)) + 
  geom_tile()

## 第二種
ggplot(data = melted_cormat,
       aes(Var1, Var2)) +
  geom_tile(aes(fill = value), colour = "white") +
  scale_fill_gradient2(low = "firebrick4", high = "steelblue",
                       mid = "white", midpoint = 0) +
  guides(fill=guide_legend(title="Correlation")) +
  theme_bw() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1, vjust = 1),
        axis.title = element_blank())

## 第三種
heatmap(M)

## 第四種
corrplot(M, method="pie", type="upper", order="hclust", tl.col="black", tl.srt=45)


############################

# 1. PCA


#center data with mean =0. scale=T means standard deviation is set 1.
pca<- prcomp(newData, center = TRUE, scale = TRUE)

#sdev=std. deviation, rotation=coefficient
names(pca) 
summary(pca)

pca

#Variation	explained
plot(pca) 

## scree plot: variance
screeplot(pca) 
plot(pca, type="line")
abline(h=1, col="blue") 


## Rotation matrix: Loadings are the percent of variance explained by the variable
## 選7個
pca$rotation

ggplot(melt(pca$rotation[,1:7]), aes(Var2, Var1)) +
  geom_tile(aes(fill = value), colour = "white") +
  scale_fill_gradient2(low = "firebrick4", high = "steelblue",
                       mid = "white", midpoint = 0) +
  guides(fill=guide_legend(title="Coefficient")) +
  theme_bw() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1, vjust = 1),
        axis.title = element_blank())



## The actual principal components
head(pca$x)

## Standard deviation of components is represents the percent of variation each component explains
pca$sdev

## Compute variance explained
pve=(pca$sdev)^2 / (sum(pca$sdev^2))
plot(pve, xlab="Principal Component", ylab="Proportion of Variance Explained ", ylim=c(0,1),type='b')#scree plot
plot(cumsum(pve), xlab="Principal Component", ylab="Cumulative Proportion of Variance Explained ", ylim=c(0,1),type='b')
abline(h=0.8)



# 計算每家公司在PCA1和PCA2上的得分
pca_scores <- as.data.frame(pca$x)
pca_scores$Name <- data$Name  # 添加公司名稱

# 解釋PCA1和PCA2的成分：
# PCA1 強調 ROE、OperatingProfitMargin、NetProfitMargin（代表盈利能力強）
# PCA2 強調 R&D Expense Ratio、短期回報表現（代表創新和市場適應性）

# 定義適合投資的標準：
# - PCA1 高得分：盈利能力強
# - PCA2 高得分：創新能力與市場適應性高
# 取綜合PCA1和PCA2得分排名前五的公司

# 添加綜合得分 (加權平均，權重可調整)
pca_scores <- pca_scores %>%
  mutate(CompositeScore = 0 * PC1 + 1 * PC2)  # 假設盈利能力更重要，權重6:4

# 選取前五家公司
top_5_companies <- pca_scores %>%
  arrange(desc(CompositeScore)) %>%
  slice(1:5)

# 查看前五家最適合投資的公司
print(top_5_companies$CompositeScore)
print(top_5_companies$Name)

final_table <- top_5_companies %>%
  select(Name, PC1, PC2, CompositeScore) %>%
  rename(
    名稱 = Name,
    PCA1分數 = PC1,
    PCA2分數 = PC2,
    綜合分數 = CompositeScore,
  )

# 印出表格到console
print(final_table)



############################


# 2.

# pc1 vs pc2 plot
biplot(pca,scale=T) #first two components
biplot(pca,scale=T,choices=1:2)

autoplot(prcomp(newData, center = TRUE, scale = TRUE), 
         loadings = TRUE, loadings.colour = 'black',
         loadings.label = TRUE, loadings.label.size = 5)

# by cluster 
group = as.factor(cutree(hclust(dist(newData)),k=4))
data2 = cbind(data, group)
autoplot(prcomp(newData, center = TRUE, scale = TRUE), data2, colour = 'group', 
         loadings = TRUE, loadings.colour = 'black',
         loadings.label = TRUE, loadings.label.size = 3)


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


