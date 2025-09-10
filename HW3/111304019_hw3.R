# 1131 BusinessAnalythics_Homework 3
# 111304019 統計三 林承佑


# 設定環境
library(rpart)
library(rpart.plot)
library(randomForest)
library(e1071)
library(dplyr)
library(caret)
library(randomForest)
library(cowplot)
library(ggplot2)
library(factoextra)
library(reshape2)
library(showtext)
showtext_auto() # 啟用 showtext

# 1.

# 讀取資料
data <- read.csv("/Users/Cheng_You /Desktop/1131/商業分析/Homework/HW3/airline_survey.csv")

# 瀏覽數據
head(data)
str(data)
summary(data)

# 篩選比較可能有用的變數 
selected_data <- data %>% 
  select(Age, Gender, Flight.Distance, Inflight.wifi.service,
         Ease.of.Online.booking, Seat.comfort, Food.and.drink,
         On.board.service, Leg.room.service, Checkin.service,
         Inflight.entertainment, Baggage.handling, satisfaction)


# 將滿意度轉為因子類別（滿意：1，不滿意：0）
selected_data$satisfaction <- as.factor(ifelse(selected_data$satisfaction == "satisfied", 1,0))
str(selected_data$satisfaction)


set.seed(123)
n <- nrow(selected_data)
trainI <- sample(1:n,  size = round(0.7*n))
traind <- selected_data[trainI,]
testd <- selected_data[-trainI,]


# Decision tree 
dtree <- rpart(formula = satisfaction~., data = traind, method="class")
pred <- predict(dtree, newdata=testd, type="class")
table(Real = testd$satisfaction, Predict = pred)
rpart.plot(dtree)


printcp(dtree)
# 修剪樹(Post-Pruning)
tree_prune <- prune(dtree, cp = dtree$cptable[which.min(dtree$cptable[,"xerror"]),"CP"])
rpart.plot(tree_prune)
table(Real = testd$satisfaction, Predict = pred)


# Random Forest
rf <- randomForest( satisfaction ~., data = traind, importance=TRUE, ntree=40) 
rf

plot(rf)
legend("topright", colnames(rf$err.rate),col=1:4,cex=0.8,fill=1:4)

importance(rf)
varImpPlot(rf)

table(Real = testd$satisfaction, Predict = pred)

# 預測
pred=predict(rf, newdata = testd)
table(Real = testd$satisfaction, Predict = pred)

# mtry=?(要選幾個變數來做這顆樹)
tuneRF(x = selected_data[,-13], y = selected_data[,13])




################
##換成三個變數##
################

selected_data <- data %>%
  select(Inflight.wifi.service, Flight.Distance, Leg.room.service, satisfaction)

selected_data$satisfaction <- as.factor(ifelse(selected_data$satisfaction == "satisfied", 1,0))
str(selected_data$satisfaction)

set.seed(123)
n <- nrow(selected_data)
trainI <- sample(1:n,  size = round(0.7*n))
traind <- selected_data[trainI,]
testd <- selected_data[-trainI,]


# Decision tree 
dtree <- rpart(formula = satisfaction~., data = traind, method="class")
pred <- predict(dtree, newdata=testd, type="class")
table(Real = testd$satisfaction, Predict = pred)
rpart.plot(dtree)


printcp(dtree)
# 修剪樹(Post-Pruning)
tree_prune <- prune(dtree, cp = dtree$cptable[which.min(dtree$cptable[,"xerror"]),"CP"])
rpart.plot(tree_prune)
table(Real = testd$satisfaction, Predict = pred)


# Random Forest
rf <- randomForest( satisfaction ~., data = traind, importance=TRUE, ntree=40) 
rf

plot(rf)
legend("topright", colnames(rf$err.rate),col=1:4,cex=0.8,fill=1:4)

importance(rf)
varImpPlot(rf)

table(Real = testd$satisfaction, Predict = pred)

# 預測
pred=predict(rf, newdata = testd)
table(Real = testd$satisfaction, Predict = pred)

###############
###############

# 2.

data <- read.csv("airline_survey.csv")
newdata <- data[,c(7,10,21)] # 取得感興趣的變數
head(newdata)

# 繪圖呈現，因為結果重疊太多，所以使用 jitter 來呈現
ggplot(newdata, aes(x=Departure.Arrival.time.convenient, y=Inflight.service)) +
  geom_jitter(width = 0.2, height = 0.2, alpha = 0.7)

# r 記憶體受限，所以取樣 5000 行數據
set.seed(123) 
newdata_sampled <- newdata[sample(1:nrow(newdata), size = 5000), ] # 取樣 5000 行數據

# 重新進行分析
fviz_nbclust(newdata_sampled[,c(2,3)],
             FUNcluster = kmeans,
             method = "wss",
             k.max = 20)
fviz_nbclust(newdata_sampled[,c(2,3)], FUN = kmeans, method = "silhouette")
km <- kmeans(newdata_sampled[,c(2,3)], centers=9,nstart=20)

# 繪圖，根據分群結果著色
plot(newdata_sampled$Departure.Arrival.time.convenient, newdata_sampled$Inflight.service, 
     col = km$cluster, pch = 19, 
     xlab = "Departure.Arrival.time.convenient", ylab = "Inflight.service",
     main = "Cluster Scatterplot")

fviz_cluster(km,  
             data = newdata_sampled[,c(2,3)],     
             geom = c("point","text"),
             ellipse.type = "norm")      


# 根據分群結果和 Class 欄位（艙等）進行分類視覺化
newdata_sampled$Cluster <- as.factor(km$cluster)
ggplot(newdata_sampled, aes(x=Departure.Arrival.time.convenient, y=Inflight.service, color=Cluster, shape=Class)) +
  geom_jitter(width = 0.2, height = 0.2, alpha = 0.7) +
  labs(title = "Clustered Data with Class Coloring")

# 依照每一群分別進行視覺化
ggplot(newdata_sampled, aes(x=Departure.Arrival.time.convenient, y=Inflight.service, color=Class)) +
  geom_jitter(width = 0.2, height = 0.2, alpha = 0.7) +
  facet_wrap(~ Cluster) +
  labs(title = "Clustered Data with Class Coloring")

# 計算每個群的數量
cluster_counts <- table(newdata_sampled$Cluster)

# 繪製柱狀圖
ggplot(as.data.frame(cluster_counts), aes(x = Var1, y = Freq, fill = Var1)) +
  geom_bar(stat = "identity") +
  labs(title = "群組人數分佈", x = "群組", y = "人數") +
  theme_minimal()

ggplot(newdata_sampled, aes(x = Cluster, fill = Class)) +
  geom_bar(position = "fill") +
  labs(title = "各群組的艙等分佈", x = "群組", y = "艙等比例") +
  scale_fill_brewer(palette = "Set2") +
  theme_minimal()


# 將數據轉換為長格式
long_data <- melt(newdata_sampled[, c("Cluster", "Departure.Arrival.time.convenient", "Inflight.service")], id.vars = "Cluster")

# 繪製箱型圖
ggplot(long_data, aes(x = Cluster, y = value, fill = variable)) +
  geom_boxplot() +
  labs(title = "群組特徵差異的箱型圖", x = "群組", y = "評分", fill = "特徵") +
  theme_minimal()


# 計算每個群組的平均評分
cluster_means <- newdata_sampled %>%
  group_by(Cluster) %>%
  summarise(
    Avg_Departure_Arrival = mean(Departure.Arrival.time.convenient),
    Avg_Inflight_Service = mean(Inflight.service)
  )

# 將數據轉換為長格式
heatmap_data <- melt(cluster_means, id.vars = "Cluster")

# 繪製熱力圖
ggplot(heatmap_data, aes(x = Cluster, y = variable, fill = value)) +
  geom_tile() +
  scale_fill_gradient(low = "white", high = "blue") +
  labs(title = "群組特徵平均值熱力圖", x = "群組K", y = "特徵", fill = "平均值") +
  theme_minimal()

