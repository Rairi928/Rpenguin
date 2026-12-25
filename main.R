raw <- read.csv("SSDSE.csv", header = FALSE)
colnames(raw) <- raw[2, ]
df <- raw[-(1:2), ]
df <- df[!grepl("全国", df[[2]]), ]

show_pair <- function(w1, w2) {
  x_col <- grep(w1, names(df), value = TRUE)[1]
  y_col <- grep(w2, names(df), value = TRUE)[1]
  x <- as.numeric(df[[x_col]])
  y <- as.numeric(df[[y_col]])
  
  plot(x, y, xlab = x_col, ylab = y_col, pch = 16)
  abline(lm(y ~ x), col = "red")
  cor(x, y)
}

show_pair("米", "パン")
show_pair("清酒", "焼酎")
show_pair("牛肉", "外食")

