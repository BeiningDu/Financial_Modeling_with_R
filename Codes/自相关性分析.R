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

# 绘制并保存大宗商品的ACF/PACF图
for (com in commodities) {
  x <- log_ret[[com]]
  save_path <- "/Users/dbn12349/Library/Mobile Documents/com~apple~CloudDocs/Documents/大二/通识/金融建模及其R软件实例分析/期末大作业/Visualization/自相关性"
  png(file.path(save_path,paste0(com,"_ACF.png")),width=8,height=4,res=300,units="in")
  acf(x, lag.max=30,main=paste(com," - ACF"))
  dev.off()
  png(file.path(save_path,paste0(com,"_PACF.png")),width=8,height=4,res=300,units="in")
  pacf(x,lag.max=30,main =paste(com," - PACF"))
  dev.off()
  png(filename=file.path(save_path,paste0(com,"_squared_ACF.png")),width=8,height=4,res=300,units ="in")
  acf(x^2,lag.max=30,main=paste(com,"- Squared Return ACF"))
  dev.off()
}