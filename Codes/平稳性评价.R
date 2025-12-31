library(tseries)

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

# 初始化结果，并循环进行ADF和KPSS检验
commodities <- c("Gold","WTI","Brent","Copper","Aluminum")
adf_stats <- numeric(5)
adf_pvals <- numeric(5)
kpss_stats <- numeric(5)
kpss_pvals <- numeric(5)

for (i in seq_along(commodities)) {
  x <- log_ret[[commodities[i]]]
  # ADF检验（原假设：存在单位根->非平稳）
  adf_test <- adf.test(x,alternative="stationary")
  adf_stats[i] <- adf_test$statistic
  adf_pvals[i] <- adf_test$p.value
  # KPSS检验（原假设：趋势平稳/水平平稳）
  kpss_test<-kpss.test(x,null="Level")
  kpss_stats[i] <- kpss_test$statistic
  kpss_pvals[i] <- kpss_test$p.value
}

# 整理并输出平稳性检验的评价
results <- data.frame(
  Commodity=commodities,
  ADF_stat=round(adf_stats,4),
  ADF_p=round(adf_pvals,4),
  KPSS_stat=round(kpss_stats,4),
  KPSS_p=round(kpss_pvals,4)
)

print(results)