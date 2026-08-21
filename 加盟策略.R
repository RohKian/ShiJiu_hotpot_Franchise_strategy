# 清除工作环境
cat("\014");rm(list=ls())
options(warn = -1)      #不显示警告

# 加载所需工具包
library(conflicted)
conflicts_prefer(dplyr::filter)
library(readxl)         #加载readxl包以读取数据
library(plyr)           #加载plyr包以加载dplyr包
library(dplyr)          #加载dplyr以处理dataframe对象
library(tidyverse)      #加载tidyverse包以进行数据类型转换
library(jiebaRD)
library(ggplot2)        #加载ggplot包以绘图
library(showtext)
library(treemapify)     #加载treemapify包以绘制树形图
library(wordcloud2)     #加载wordcloud2包以绘制词云
library(RColorBrewer)   #加载RColorBrewer包以设置画图颜色

options(warn = -1)      #不显示警告

# 设置工作路径，读入数据
data_path <- "D:/vscode_project/Rproject/食玖火锅西安加盟策略/new_data_huoguo.xlsx"
comment_path <- "D:/vscode_project/Rproject/食玖火锅西安加盟策略/评论数据.xlsx"

data <- read_excel(data_path, sheet = 1)    #读取团购数据存为data
comment <- read_excel(comment_path, sheet = 1)        #读取评论数据存为comment

# 查看数据类型
str(data)               #查看data的数据类型
str(comment)            #查看comment的数据类型

# 转换分类变量数据类型
data <- data %>%
  mutate_at(.vars = vars(停车场, 是否为代金券, 是否周末节假日通用, 是否需要预约, 是否限制使用人数, 可否叠加使用, 是否限制使用张数, 是否仅限大厅使用, 可否外带, 是否提供免费WiFi, 行政区), .fun = as.factor)  #转换数据类型，将分类变量存为factor类型

# 查看数据基本统计信息
summary(data)           #输出团购数据基本统计信息
summary(comment)        #输出评论数据基本统计信息

data$年均销量 <- 365 * data$购买人数/data$上线时长     #构造年均销量变量
data$折扣 <- data$团购价/data$市场价                   #构造折扣变量
data$菜品丰富度 <- lengths(strsplit(data$菜品, ','))   #提取菜品丰富度

data$log_年均销量 <- log(data$年均销量 + 1)         #将年均销量进行对数处理
data$log_团购评价数 <- log(data$团购评价数 + 1)     #将团购评价数进行对数处理
data$log_图片数量 <- log(data$图片数量 + 1)         #将图片数量进行对数处理
data$log_店铺评论数 <- log(data$店铺评论数 + 1)     #将店铺评论数进行对数处理

# 将团购评分以4.5为界分段
团购评价 <- data$团购评分                   #提取团购评分这一列
团购评价[data$团购评分 < 4.5] <- '较差'     #设置4.5分以下为“较差”
团购评价[data$团购评分 >= 4.5 ] <- '良好'   #设置4.5分以上为“良好”
data <- cbind(data, 团购评价)               #将分类变量合并入原数据（以下各变量处理方式类似因此省略注释）
# 将店铺评分以4.5为界分段
店铺评价 <- data$店铺评分
店铺评价[data$店铺评分 < 4.5] <- '较差'
店铺评价[data$店铺评分 >= 4.5 ] <- '良好'
data <- cbind(data, 店铺评价)
# 将连锁店数量转化为是否为连锁店变量
是否为连锁店 <- data$连锁店数量
是否为连锁店[data$连锁店数量 == 1] <- "否"
是否为连锁店[data$连锁店数量 > 1 ] <- "是"
data <- cbind(data, 是否为连锁店)
# 将人均按0-30、30-50、50-70、70-90、90以上分段
人均分段 <- data$人均
人均分段[data$人均 <= 30] <- '0~30'
人均分段[data$人均 > 30 & data$人均 <= 50] <- '30~50'
人均分段[data$人均 > 50 & data$人均 <= 70] <- '50~70'
人均分段[data$人均 > 70 & data$人均 <= 90] <- '70~90'
人均分段[data$人均 > 90 ] <- '90以上'
data <- cbind(data, 人均分段)
# 将折扣按0-5、5-7、7-9、9以上分段
折扣分段 <- data$折扣
折扣分段[data$折扣 <= 0.5] <- '0~5折'
折扣分段[data$折扣 > 0.5 & data$折扣 <= 0.7] <- '5~7折'
折扣分段[data$折扣 > 0.7 & data$折扣 <= 0.9] <- '7~9折'
折扣分段[data$折扣 > 0.9 ] <- '9折以上'
data <- cbind(data, 折扣分段)
# 将色相按99为界分段
色相分段 <- data$色相
色相分段[data$色相 <= 99] <- '低色相'
色相分段[data$色相 > 99 ] <- '高色相'
data <- cbind(data, 色相分段)
# 将饱和度按43为界分段
饱和度分段 <- data$饱和度
饱和度分段[data$饱和度 <= 43] <- '低饱和度'
饱和度分段[data$饱和度 > 43 ] <- '高饱和度'
data <- cbind(data, 饱和度分段)
# 将亮度按46为界分段
亮度分段 <- data$亮度
亮度分段[data$亮度 <= 46] <- '低亮度'
亮度分段[data$亮度 > 46 ] <- '高亮度'
data <- cbind(data, 亮度分段)
# 将信息熵按7.1为界分段
信息熵分段 <- data$信息熵
信息熵分段[data$信息熵 <= 7.1] <- '低信息熵'
信息熵分段[data$信息熵 > 7.1 ] <- '高信息熵'
data <- cbind(data, 信息熵分段)

# 划分团购数据集为西安和郑州两个部分
西安 <- data %>% filter(城市 == 'xa')        #筛选出西安的数据
郑州 <- data %>% filter(城市 == 'zz')        #筛选出郑州的数据
西安评论 <- match_df(comment, 西安, on = '团购活动ID')     #提取西安评论数据
郑州评论 <- match_df(comment, 郑州, on = '团购活动ID')     #提取郑州评论数据

# 查看数据量
nrow(西安)             #查看西安的团购数
nrow(郑州)             #查看郑州的团购数
nrow(西安评论)         #查看西安的评论数
nrow(郑州评论)         #查看郑州的评论数


# 自动加载系统字体
showtext_auto()
# 设置字体为中文字体
par(family = "SimHei")  # 你可以选择其他中文字体，如 SimSun
hist(data$log_年均销量,           #画对数年均销量直方图
     xlab = 'log_年均销量',       #设置横轴标签
     ylab = '频数',               #设置纵轴标签
     main = 'log_年均销量分布',   #设置标题
     col = colorRampPalette(RColorBrewer::brewer.pal(9,"Reds"))(11))    #设置填充颜色

