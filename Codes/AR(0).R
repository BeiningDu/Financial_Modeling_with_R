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

# 初始化结果数据表
mean_estimates <- data.frame(
  Commodity=commodities,
  Mu=numeric(5),
  StdErr=numeric(5),
  t_value=numeric(5),
  p_value=numeric(5)
)

# 拟合AR(0)并提取统计量
for (i in seq_along(commodities)) {
  r <- log_ret[[commodities[i]]]
  fit <- lm(r~1)
  fit_summary <- summary(fit)$coefficients
  
  mean_estimates$Mu[i] <- fit_summary[1,1]
  mean_estimates$StdErr[i] <- fit_summary[1,2]
  mean_estimates$t_value[i] <- fit_summary[1,3]
  mean_estimates$p_value[i] <- fit_summary[1,4]
}

numeric_cols <- c("Mu","StdErr","t_value","p_value")
mean_estimates[numeric_cols] <- round(mean_estimates[numeric_cols],6)
mean_estimates