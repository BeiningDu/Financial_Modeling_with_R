library(rugarch)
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
commodities <- c("Gold","WTI","Brent","Copper","Aluminum")

# 初始化GARCH模型结果与诊断数据
garch_results <- list()
diagnostics <- data.frame(
  Commodity=character(),
  LB_resid_p6=numeric(),
  LB_sq_resid_p6=numeric(),
  stringsAsFactors=FALSE
)

# 拟合GARCH(1,1)-sstd模型并诊断
for (com in commodities) {
  cat("\n=== Fitting GARCH(1,1)-sstd for", com, "===\n")
  r <- log_ret[[com]]
  
  # 定义GARCH(1,1)-sstd模型规格
  spec <- ugarchspec(
    variance.model=list(model="sGARCH",garchOrder=c(1,1)),
    mean.model=list(armaOrder=c(0,0),include.mean=TRUE),
    distribution.model="sstd"
  )
  
  # 拟合模型
  fit <- ugarchfit(spec=spec,data=r)
  
  # 保存模型与提取标准化残差
  garch_results[[com]] <- fit
  z <- residuals(fit,standardize=TRUE)
  
  # 执行Ljung-Box检验并更新诊断结果
  lb1 <- Box.test(z,lag=6,type="Ljung-Box")$p.value
  lb2 <- Box.test(z^2,lag=6,type="Ljung-Box")$p.value
  diagnostics <- rbind(diagnostics,data.frame(
    Commodity=com,
    LB_resid_p6=lb1,
    LB_sq_resid_p6=lb2
  ))
  
  # 参数估计
  cat("\n--- Parameter Estimates ---\n")
  print(round(coef(fit),6))
}

# 模型诊断结果
numeric_diag_cols <- c("LB_resid_p6","LB_sq_resid_p6")
diagnostics[numeric_diag_cols] <- round(diagnostics[numeric_diag_cols],4)
cat("\n\n=== Model Diagnostic Results ===\n")
print(diagnostics)