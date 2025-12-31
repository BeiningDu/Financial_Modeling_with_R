library(moments) 

# 读取数据
setwd("/Users/dbn12349/Library/Mobile Documents/com~apple~CloudDocs/Documents/大二/通识/金融建模及其R软件实例分析/期末大作业/finance")
df <- read.csv("金属+原油_副本.csv",header=TRUE,stringsAsFactors=FALSE)

# 计算大宗商品对数收益率
log_ret<-data.frame(
  Date=df$Date[-1],
  Gold=diff(log(df$Gold)),
  WTI=diff(log(df$WTI)),
  Brent=diff(log(df$Brent)),
  Copper=diff(log(df$Copper)),
  Aluminum=diff(log(df$Aluminum))
)

# 移除缺失值
log_ret<-na.omit(log_ret)

# 描述性统计函数（均值、标准差、偏度、峰度、最值）
desc_stats<-function(x) {
  c(
    Mean=mean(x),
    SD=sd(x),
    Skewness=skewness(x),
    Kurtosis=kurtosis(x),
    Min=min(x),
    Max=max(x)
  )
}

# 计算并整理描述性统计结果
commodities<-c("Gold","WTI","Brent","Copper","Aluminum")
stats_list<-lapply(log_ret[commodities],desc_stats)
desc_table<-as.data.frame(stats_list)
desc_table<-t(desc_table)
desc_table<-round(desc_table,4)
print(desc_table)