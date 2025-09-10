# 1131_商業分析_HW5
# 111304019_統計三_林承佑

# 載入必要套件
library(tm)
library(wordcloud2)
library(jiebaR)

library(showtext)

# 讀取資料並篩選  Alan Channel / 阿倫頻道   這位YTR
data <- read.csv("ytvideo.csv", stringsAsFactors = FALSE)
cai_data <- subset(data, yt == "Alan Channel / 阿倫頻道")$title


# 文字清理(轉小寫、移除標點符號、數字、空格)
clean_text <- tolower(cai_data)
clean_text <- gsub("[[:punct:]]", "", clean_text)  
clean_text <- gsub("[[:digit:]]", "", clean_text)  
clean_text <- gsub("\\s+", " ", clean_text)  

head(clean_text)


# 自訂不拆分的詞彙和無意義詞彙
#（藉由反覆測試，把一些不能拆分的詞列出來）
#（因為已知阿倫頻道，所以把阿倫列為無意義）
custom_phrases <- c("去旅行","飯店", "必逛店","富士山上","最")
meaningless_words <- c("阿倫去旅行", "阿倫來介紹", "阿倫")

# 初始化 jiebaR 斷詞工具，並新增自訂詞彙
tokenizer <- worker() 
for (phrase in custom_phrases) {
  new_user_word(tokenizer, phrase)
}

# 斷詞處理
tokens <- unlist(segment(clean_text, tokenizer))

head(tokens)

# 移除停用詞與無意義詞彙
# 藉由不斷地測試，把這位YTR標題常用的停用詞放入
stop_words <- c("的", "是", "在", "與", "和", "啦", "超", "有", "你","我","什麼","可以" ,"就","用","大") 
tokens <- tokens[!tokens %in% c(stop_words, meaningless_words)] 

# 詞頻分析（保留頻率大於 2 的詞彙）
word_freq <- table(tokens)
filtered_freq <- word_freq[word_freq > 2]
sorted_freq <- sort(filtered_freq, decreasing = TRUE)
print(head(sorted_freq))

# 繪製長條圖
barplot(head(sorted_freq, 8), las = 2, col = "skyblue",
        main = "影片簡介詞頻分析",
        ylab = "出現頻率")

# 繪製文字雲

############
#詞頻大於二#
############


word_freq_df <- data.frame(word = names(filtered_freq), freq = as.numeric(filtered_freq))
wordcloud2(word_freq_df, size = 0.5, color = "random-light", backgroundColor = "black")

######
#全部#
######

word_freq_df <- data.frame(word = names(word_freq), freq = as.numeric(word_freq))

wordcloud2(word_freq_df, size = 0.5, color = "random-light", backgroundColor = "black",shape='pentagon')

#########
#前100名#
#########
word_freq_df <- data.frame(word = names(word_freq), freq = as.numeric(word_freq))
word_freq_df <- word_freq_df[order(-word_freq_df$freq), ] 
top_100_word_freq <- head(word_freq_df, 100)

wordcloud2(top_100_word_freq, size = 0.5, color = "random-light", backgroundColor = "black",shape='pentagon')

