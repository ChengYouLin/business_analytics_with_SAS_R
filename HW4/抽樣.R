
# 初始化
generated_numbers <- c()

# 正常科系
xxx_sequence <- c(101,
                  103,
                  104,
                  202,
                  204,
                  205,
                  206,
                  
                  208,
                  209,
                  301,
                  302,
                  303,
                  304,
                  305,
                  306,
                  307,
                  308,
                  405,
                  501,
                  502,
                  504,
                  506,
                  507,
                  
                  509,
                  510,
                  601,
                  701,
                  702,
                  203,
                  102,
                  703,
                  "ZU1")

# 數量
generate_counts <- c(79,48,53,49,49,86,49,78,41,80,55,94,51,99,85,47,53,188,63,43,53,32,33,32,60,163,43,41,54,53,22,60)

# 生成
for (i in seq_along(xxx_sequence)) {
  xxx <- xxx_sequence[i]
  count <- generate_counts[i]
  yyy <- sprintf("%03d", 1:count) 
  numbers <- paste0("110", xxx, yyy) 
  generated_numbers <- c(generated_numbers, numbers)
}


# 分班科系
special_xxx <- c(2072,
                 2073,
                 2074,
                 5102,
                 5103,
                 5104)

special_counts <- c(50,
                    50,
                    43,
                    14,
                    14,
                    14)

for (i in seq_along(special_xxx)) {
  xxx <- special_xxx[i]
  count <- special_counts[i]
  yyy <- sprintf("%02d", 1:count) 
  numbers <- paste0("110", xxx, yyy) 
  generated_numbers <- c(generated_numbers, numbers)
}


# 存檔
writeLines(generated_numbers, "110.txt")

# 檢視部分結果
generated_numbers
