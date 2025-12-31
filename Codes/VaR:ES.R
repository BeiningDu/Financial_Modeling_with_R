library(rugarch)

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

# 初始化VaR/ES回测结果数据框
backtest_summary <- data.frame(
  Commodity=character(),
  N_obs=integer(),
  Expected_violations=numeric(),
  Actual_violations_VaR99=integer(),
  Actual_violations_ES99=integer(),
  stringsAsFactors=FALSE
)


# 计算各商品VaR/ES并完成回测
for (com in commodities) {
  cat("\n--- Computing VaR/ES for", com, "---\n")
  
  r <- log_ret[[com]]
  fit <- garch_results[[com]]
  
  # 提取模型拟合结果与分布参数
  mu_t <- fitted(fit)
  sigma_t <- sigma(fit)
  skew_est <- coef(fit)["skew"]
  shape_est <- coef(fit)["shape"]
  
  # 计算99% VaR
  q_01 <- qdist("sstd",p=0.01,skew=skew_est,shape=shape_est)
  VaR_99 <- -(mu_t + sigma_t * q_01)
  
  # 计算99% ES（数值积分近似）
  u_grid <- seq(0.0001,0.01,length.out=1000)
  q_grid <- qdist("sstd",p=u_grid,skew=skew_est,shape=shape_est)
  ES_integral <- mean(q_grid)
  ES_99 <- -(mu_t + sigma_t * ES_integral)
  
  # 统计违背次数与样本信息
  violations_VaR <- r < -VaR_99
  n_viol_VaR <- sum(violations_VaR,na.rm=TRUE)
  violations_ES <- r < -ES_99
  n_viol_ES <- sum(violations_ES,na.rm=TRUE)
  n_obs <- length(r)
  expected_viol <- round(n_obs * 0.01,2)
  
  # 更新回测汇总表
  backtest_summary <- rbind(backtest_summary,data.frame(
    Commodity=com,
    N_obs=n_obs,
    Expected_violations=expected_viol,
    Actual_violations_VaR99=n_viol_VaR,
    Actual_violations_ES99=n_viol_ES
  ))
  
  # 构建风险数据框
  risk_df <- data.frame(
    Return=as.numeric(r),
    VaR_99=VaR_99,
    ES_99=ES_99,
    Violation=as.numeric(violations_VaR)
  )
  
  cat("  Obs:", n_obs, "| Expected viol:", expected_viol, "| Actual VaR viol:", n_viol_VaR, "\n")
}

# 输出VaR回测汇总结果
cat("\n\n=== VaR Backtesting Summary (99% Level) ===\n")
print(backtest_summary)

# 第二步：初始化VaR回测检验结果数据框
backtest_tests <- data.frame(
  Commodity=character(),
  N_obs=integer(),
  Actual_viol=integer(),
  Expected_viol=numeric(),
  Kupiec_LRstat=numeric(),
  Kupiec_pvalue=numeric(),
  Christoffersen_LRstat=numeric(),
  Christoffersen_pvalue=numeric(),
  stringsAsFactors=FALSE
)

# 定义Kupiec检验函数
kupiec_test <- function(violations,alpha=0.01) {
  n <- length(violations)
  x <- sum(violations)
  
  pi_hat <- ifelse(x==0||x==n,(x+0.5)/(n+1),x/n)
  LR_uc <- -2*(x*log(alpha/pi_hat)+(n-x)*log((1-alpha)/(1-pi_hat)))
  p_val <- 1-pchisq(LR_uc,df=1)
  
  return(c(LR_uc=LR_uc,p_value=p_val))
}

# 定义Christoffersen检验函数
christoffersen_test <- function(violations,alpha=0.01) {
  n <- length(violations)
  v <- violations
  
  n00 <- sum(v[-n]==0&v[-1]==0)
  n01 <- sum(v[-n]==0&v[-1]==1)
  n10 <- sum(v[-n]==1&v[-1]==0)
  n11 <- sum(v[-n]==1&v[-1]==1)
  
  n0 <- n00+n01
  n1 <- n10+n11
  
  if (n0==0||n1==0) {
    return(c(LR_cc=NA,p_value=NA))
  }
  
  pi <- (n01+n11)/(n0+n1)
  pi_0 <- ifelse(n0>0,n01/n0,0)
  pi_1 <- ifelse(n1>0,n11/n1,0)
  
  eps <- 1e-10
  pi <- max(min(pi,1-eps),eps)
  pi_0 <- max(min(pi_0,1-eps),eps)
  pi_1 <- max(min(pi_1,1-eps),eps)
  
  LR_ind <- -2*(n01*log(pi/pi_0)+n00*log((1-pi)/(1-pi_0))+n11*log(pi/pi_1)+n10*log((1-pi)/(1-pi_1)))
  kupiec_res <- kupiec_test(violations,alpha)
  LR_uc <- kupiec_res["LR_uc"]
  LR_cc <- LR_uc+LR_ind
  
  p_val <- 1-pchisq(LR_cc,df=2)
  return(c(LR_cc=LR_cc,p_value=p_val))
}

# 执行VaR回溯检验
for (com in commodities) {
  cat("\n--- Backtesting for", com, "---\n")
  
  r <- log_ret[[com]]
  fit <- garch_results[[com]]
  
  # 重新计算VaR确保一致性
  mu_t <- fitted(fit)
  sigma_t <- sigma(fit)
  skew_est <- coef(fit)["skew"]
  shape_est <- coef(fit)["shape"]
  q_01 <- qdist("sstd",p=0.01,skew=skew_est,shape=shape_est)
  VaR_99 <- -(mu_t + sigma_t * q_01)
  
  # 生成违背序列
  violations <- as.numeric(r < -VaR_99)
  
  # 执行双检验
  kupiec_res <- kupiec_test(violations,alpha=0.01)
  christo_res <- christoffersen_test(violations,alpha=0.01)
  
  # 整理样本与检验结果
  n_obs <- length(r)
  expected_viol <- n_obs * 0.01
  actual_viol <- sum(violations)
  
  # 更新回测结果表
  backtest_tests <- rbind(backtest_tests,data.frame(
    Commodity=com,
    N_obs=n_obs,
    Actual_viol=actual_viol,
    Expected_viol=round(expected_viol,2),
    Kupiec_LRstat=round(kupiec_res["LR_uc"],4),
    Kupiec_pvalue=round(kupiec_res["p_value"],4),
    Christoffersen_LRstat=round(christo_res["LR_cc"],4),
    Christoffersen_pvalue=round(christo_res["p_value"],4)
  ))
  
  cat("  Violations:", actual_viol, "/", n_obs, "\n")
}

# 打印最终回测结果
cat("\n\n=== Backtesting Results (99% VaR) ===\n")
print(backtest_tests)