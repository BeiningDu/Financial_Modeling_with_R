library(tseries)
library(dplyr)
library(tidyr)

setwd("/Users/dbn12349/Library/Mobile Documents/com~apple~CloudDocs/Documents/大二/通识/金融建模及其R软件实例分析/期末大作业/finance")
df <- read.csv("金属+原油_副本.csv",header=TRUE,stringsAsFactors=FALSE)
log_ret <- data.frame(
  Gold=diff(log(df$Gold)),
  WTI=diff(log(df$WTI)),
  Brent=diff(log(df$Brent)),
  Copper=diff(log(df$Copper)),
  Aluminum=diff(log(df$Aluminum))
)
log_ret <- na.omit(log_ret)
commodities <- c("Gold","WTI","Brent","Copper","Aluminum")

# 设定LB检验滞后阶数，初始化结果列表
lags <- c(6,12,18,24,30)
lb_results <- list()

# 对各大宗商品进行不同滞后阶数的LB检验
for (com in commodities) {
  x <- log_ret[[com]]
  res <- data.frame(
    Lag=lags,
    Statistic=numeric(length(lags)),
    p_value=numeric(length(lags))
  )
  
  for (i in seq_along(lags)) {
    m<-lags[i]
    test <- Box.test(x,lag=m,type="Ljung-Box",fitdf=0)
    res$Statistic[i] <- test$statistic
    res$p_value[i] <- test$p.value
  }
  
  lb_results[[com]] <- res
}

# 输出结果
for (com in commodities) {
  cat("\n=== Ljung-Box Test for",com,"===\n")
  print(round(lb_results[[com]],4))
}