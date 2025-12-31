library(ggplot2)
library(dplyr)
library(tidyr)

# 读取数据
setwd("/Users/dbn12349/Library/Mobile Documents/com~apple~CloudDocs/Documents/大二/通识/金融建模及其R软件实例分析/期末大作业/finance")
df <- read.csv("金属+原油_副本.csv",header=TRUE,stringsAsFactors=FALSE)
df$Date <- as.Date(df$Date)

# 观察数据结构
head(df)
str(df)

# 1. 原始价格趋势图：转换为长格式并移除缺失值
price_long <- na.omit(pivot_longer(df,cols=-Date,names_to="Commodity",values_to="Price"))

# 2. 计算对数收益率并转长格式
log_ret <- select(mutate(df,across(-Date,~c(NA,diff(log(.))))),Date,Gold,WTI,Brent,Copper,Aluminum)
ret_long <- na.omit(pivot_longer(log_ret,cols=-Date,names_to="Commodity",values_to="Return"))

# 用for循环生成并保存商品收盘价与收益率趋势图
commodities < -c("Gold","WTI","Brent","Copper","Aluminum")
for (commodity in commodities) {
  p_price <- ggplot(price_long%>%filter(Commodity==commodity),aes(x=Date,y=Price))+
    geom_line(color="blue")+
    labs(title=paste(commodity,"Daily Closing Prices (2003–2025)"),x="Date",y="Price")+
    theme_minimal(base_size=10)
  
  p_return <- ggplot(ret_long%>%filter(Commodity==commodity),aes(x=Date,y=Return))+
    geom_line(color="red")+
    labs(title=paste(commodity,"Daily Log Returns (2003–2025)"),x="Date",y="Log Return")+
    theme_minimal(base_size=10)
  
  save_path <- "/Users/dbn12349/Library/Mobile Documents/com~apple~CloudDocs/Documents/大二/通识/金融建模及其R软件实例分析/期末大作业/数据预处理/可视化"
  ggsave(filename=file.path(save_path,paste0("price_",commodity,".png")),plot=p_price,width=10,height=6,dpi=300)
  ggsave(filename=file.path(save_path,paste0("return_",commodity,".png")),plot=p_return,width=10,height=6,dpi=300)
}