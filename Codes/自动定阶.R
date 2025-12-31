library(forecast)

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

# 初始化ARMA自动定阶结果数据框
auto_order <- data.frame(
  Commodity=character(5),
  AR=integer(5),
  MA=integer(5),
  include_mean=logical(5),
  AIC=numeric(5),
  BIC=numeric(5),
  stringsAsFactors=FALSE
)

# 对各商品进行ARMA自动定阶
for (i in seq_along(commodities)) {
  r <- log_ret[[commodities[i]]]
  
  # 自动选择平稳ARMA(p,q)模型
  fit_auto <- auto.arima(
    r,
    d=0,
    max.p=3,
    max.q=3,
    stationary=TRUE,
    seasonal=FALSE,
    ic="bic"
  )
  
  ar_order <- fit_auto$arma[1]
  ma_order <- fit_auto$arma[2]
  has_mean <- !is.null(fit_auto$coef["intercept"])||fit_auto$include.mean
  auto_order$Commodity[i] <- commodities[i]
  auto_order$AR[i] <- ar_order
  auto_order$MA[i] <- ma_order
  auto_order$include_mean[i] <- has_mean
  auto_order$AIC[i] <- AIC(fit_auto)
  auto_order$BIC[i] <- BIC(fit_auto)
}

auto_order