setwd("F:\\广医合作文章\\数据")
library(openxlsx)
library(plyr)
library(data.table)

# 1. 读取死亡率数据 (2016-2019)
mortality0 = NULL
for(i in 2016:2019){
  datamed = read.xlsx(paste0("F:\\广医合作文章\\数据\\CVD\\总CVD\\", i, "cvd.xlsx"))
  mortality0 = rbind(mortality0, datamed)  # 合并年度数据
}

# 2. 生成唯一识别码WYcode
mortality0$WYcode = paste0(mortality0$County.Code, "_", mortality0$Year)  # 创建唯一标识

#保留需要的列
mortality <- mortality0[, !(names(mortality0) %in% c("ICD.Chapter", "ICD.Chapter.Code","Year.Code"))]

# 3. 读取暴露因素数据 (2016-2019)
exposure0 = NULL
for(i in 2016:2019){
  datamed = read.xlsx(paste0("F:\\广医合作文章\\数据\\暴露\\expose", i, ".xlsx"))
  exposure0 = rbind.fill(exposure0, datamed)  # 兼容不同列数的合并
}
exposure0$WYcode = paste0(exposure0$County.Code, "_", exposure0$Year)  # 创建唯一标识

saved_col <- c("County.Code","Year","WYcode","County.Ranked.(Yes=1/No=0)","Poor.mental.health.days.raw.value",
               "Food.environment.index.raw.value","Mental.health.providers.raw.value",
               "Air.pollution.-.particulate.matter.raw.value","Severe.housing.problems.raw.value",
               "Frequent.mental.distress.raw.value","Food.insecurity.raw.value",
               "Social.associations.raw.value","Limited.access.to.healthy.foods.raw.value",
               "Adult.smoking.raw.value","Adult.obesity.raw.value","Uninsured.raw.value","Primary.care.physicians.raw.value",
               "High.school.graduation.raw.value","Some.college.raw.value","Unemployment.raw.value",
               "Income.inequality.raw.value","%.below.18.years.of.age.raw.value",
               "%.65.and.older.raw.value","%.Non-Hispanic.African.American.raw.value",
               "%.American.Indian.and.Alaskan.Native.raw.value","%.Asian.raw.value",
               "%.Native.Hawaiian/Other.Pacific.Islander.raw.value","%.Hispanic.raw.value",
               "%.Non-Hispanic.white.raw.value","%.Females.raw.value","%.Rural.raw.value",
               "Median.household.income.raw.value"
)
exposure <- exposure0[, saved_col]


# 4. 按唯一标识合并数据（11918行）
data = cbind(mortality, exposure[match(mortality$WYcode, exposure$WYcode), ])
fwrite(data, "combined.csv")  # 保存合并数据

data$Age.Adjusted.Rate <- as.numeric(data$Age.Adjusted.Rate)
valid_rows <- complete.cases(data$Age.Adjusted.Rate)
data1 <- data[valid_rows, ]


#-------------------------------------------------------------------------------

###################### mapping(mental)
library(ggplot2)
devtools::install_version("GISTools", version = "0.7-4", repos = "https://cloud.r-project.org")
library(GISTools)
library(maptools)
library(ggnewscale)
county_map=read.csv("F:\\广医合作文章\\参考代码\\county_vertex_coord.csv")
county_map$cen_long=sprintf("%.5f",county_map$cen_long)
county_map$cen_lat=sprintf("%.5f",county_map$cen_lat)
county_map$code=paste(county_map$cen_long,county_map$cen_lat)
USMAP=readShapePoly("F:\\广医合作文章\\参考代码\\cb_2016_us_county_20m\\cb_2016_us_county_20m.shp", proj4string=CRS("+proj=longlat +ellps=clrk66"))
cents=coordinates(USMAP)
cents=SpatialPointsDataFrame(coords=cents, data=USMAP@data, proj4string=CRS("+proj=longlat +ellps=clrk66"))
cents=as.data.frame(cents)
cents$STCOFIPS=paste(cents$STATEFP,cents$COUNTYFP,sep="")
cents$nchar=nchar(cents$STCOFIPS)
cents$STCOFIPS=ifelse(cents$nchar==4,paste("0",cents$STCOFIPS,sep=""),cents$STCOFIPS)
cents$coords.x1=sprintf("%.5f",cents$coords.x1)
cents$coords.x2=sprintf("%.5f",cents$coords.x2)
cents$code=paste(cents$coords.x1,cents$coords.x2)
data1$FIPS=substr(data1$County.Code,1,5)
data1$code=cents$code[match(data1$FIPS,cents$STCOFIPS)]

CVD <- read.csv("F:\\广医合作文章\\数据\\map_CVD.csv")
diabetes <- read.csv("F:\\广医合作文章\\数据\\map_diabetes.csv")
renal <- read.csv("F:\\广医合作文章\\数据\\map_renal.csv")

#将数据集按暴露是否缺失进行处理（缺失删除）
# 创建逻辑向量标记有效行（无NA）
valid_rows <- complete.cases(data1$Frequent.mental.distress.raw.value)
# 筛选有效行
mental2 <- data1[valid_rows, ]    #11067
valid_rows <- complete.cases(data1$Poor.mental.health.days.raw.value)
mental3 <- data1[valid_rows, ]    #11067
valid_rows <- complete.cases(data1$Mental.health.providers.raw.value)
mental1 <- data1[valid_rows, ]    #10610

# 比较food四分位组间心血管疾病死亡率
#将数据集按暴露是否缺失进行处理（缺失删除）
valid_rows <- complete.cases(data1$Food.environment.index.raw.value)
food1 <- data1[valid_rows, ]    #11032
data1$Limited.access.to.healthy.foods.raw.value <- as.numeric(data1$Limited.access.to.healthy.foods.raw.value)
valid_rows <- complete.cases(data1$Limited.access.to.healthy.foods.raw.value)
food2 <- data1[valid_rows, ]    #11032
valid_rows <- complete.cases(data1$Food.insecurity.raw.value)
food3 <- data1[valid_rows, ]    #11067


library(ggplot2)
library(cowplot)
library(ggpubr)
map=function(ivar, imap, test,iname){
  # 分组
  test[,ivar] = cut(test[,ivar],
                    breaks=quantile(test[,ivar], seq(0, 1, by=1/4), na.rm=TRUE),
                    include.lowest=TRUE, labels=1:4)
  test[,ivar] = factor(test[,ivar], levels=1:4, labels=paste0("Q", 1:4))
  # 匹配地图数据
  imap$var = test[,ivar][match(imap$code, test$code)]
  imap$var[imap$var %in% c("NULL", "", "NA")] <- NA
  # 颜色
  cc <- c("#FFF7BC", "#FEC44F", "#D95F0E", "#993404")
  # 基础地图（不带图例）
  base_map <- ggplot(imap, aes(long, lat, group=id, fill=var)) +
    geom_polygon(color = "gray50", size = 0.1) +
    xlim(-125,-65) + ylim(24,51) +
    coord_fixed(ratio=1.4) +
    theme_void() +
    scale_fill_manual(
      values=c("Q1"=cc[1], "Q2"=cc[2], "Q3"=cc[3], "Q4"=cc[4]),
      na.value = "grey",
      drop = FALSE
    ) +
    guides(fill = "none")  # 禁用所有图例
  # 用于生成图例的假数据
  legend_data <- data.frame(
    var = factor(paste0("Q", 1:4), levels=paste0("Q", 1:4)),
    x = 1:4, y = 1
  )
  legend_plot <- ggplot(legend_data, aes(x, y, fill=var)) +
    geom_tile() +
    scale_fill_manual(
      values=c("Q1"=cc[1], "Q2"=cc[2], "Q3"=cc[3], "Q4"=cc[4]),
      drop = FALSE
    ) +
    guides(fill = guide_legend(title="")) +
    theme_void() +
    theme(legend.position = "right",legend.key.size = unit(1, "cm"),legend.text = element_text(size = 12))
  # 提取图例
  legend_only <- get_legend(legend_plot)
  # 合成地图和图例
  final_plot <- ggdraw() +
    draw_plot(base_map, x = 0, y = 0, width = 1, height = 1) +
    draw_plot(
      plot = as_ggplot(legend_only),  # 将图例转换为ggplot对象
      x = 0.85,    # 水平位置（右对齐）
      y = 0.3,    # 垂直位置（底部对齐）
      width = 0.05,  # 图例宽度
      height = 0.08, # 图例高度
      hjust = 0, 
      vjust = 0
    )+
    # 在左上方添加标题
    draw_label(
      label = iname,  # 标题内容
      x = 0.05, y = 0.95,                     # 左上角位置 (5%, 95%)
      hjust = 0, vjust = 1,                   # 左对齐，顶部对齐
      size = 20,                              # 字体大小
      fontface = "bold",                      # 粗体
      color = "black"                         # 字体颜色
    )
  return(final_plot)
}
var_names <- c("Mental.health.providers.raw.value","Frequent.mental.distress.raw.value",
               "Poor.mental.health.days.raw.value","Age.Adjusted.Rate",
               "Age.Adjusted.Rate","Age.Adjusted.Rate")
title_names <- c("A. Mental health providers index","B. Frequent mental distress index",
                 "C. Poor mental health days index","D. Mortality from cardiovascular disease",
                 "E. Mortality from diabetes","F. Mortality from renal failure")
data_names <- c("mental3","mental1","mental2","CVD","diabetes","renal")
# 创建空列表存储图形
plot_list <- list()

# 生成所有地图
for (i in seq_along(var_names)) {
  test <- get(data_names[i])
  plot_list[[i]] <- map(var_names[i], county_map, test,title_names[i])
}

# 使用cowplot拼接图形
combined_plot <- plot_grid(
  plotlist = plot_list,
  nrow = 2,
  ncol = 3
)
# 保存拼接后的图形
tiff(
  "F:\\广医合作文章\\结果图表\\map\\mental_maps.tif",
  type = "cairo",
  units = "in",
  width = 20,  # 增大宽度以适应3列
  height = 14, # 增大高度以适应2行
  pointsize = 12,
  res = 200
)
print(combined_plot)
dev.off()



###################### mapping(food)
map=function(ivar, imap, test,iname){
  # 分组
  test[,ivar] = cut(test[,ivar],
                    breaks=quantile(test[,ivar], seq(0, 1, by=1/4), na.rm=TRUE),
                    include.lowest=TRUE, labels=1:4)
  test[,ivar] = factor(test[,ivar], levels=1:4, labels=paste0("Q", 1:4))
  # 匹配地图数据
  imap$var = test[,ivar][match(imap$code, test$code)]
  imap$var[imap$var %in% c("NULL", "", "NA")] <- NA
  # 颜色
  cc <- c("#2171B5", "#6BAED6", "#E64B35B2", "#BD6263")
  # 基础地图（不带图例）
  base_map <- ggplot(imap, aes(long, lat, group=id, fill=var)) +
    geom_polygon(color = "gray50", size = 0.1) +
    xlim(-125,-65) + ylim(24,51) +
    coord_fixed(ratio=1.4) +
    theme_void() +
    scale_fill_manual(
      values=c("Q1"=cc[1], "Q2"=cc[2], "Q3"=cc[3], "Q4"=cc[4]),
      na.value = "grey",
      drop = FALSE
    ) +
    guides(fill = "none")  # 禁用所有图例
  # 用于生成图例的假数据
  legend_data <- data.frame(
    var = factor(paste0("Q", 1:4), levels=paste0("Q", 1:4)),
    x = 1:4, y = 1
  )
  legend_plot <- ggplot(legend_data, aes(x, y, fill=var)) +
    geom_tile() +
    scale_fill_manual(
      values=c("Q1"=cc[1], "Q2"=cc[2], "Q3"=cc[3], "Q4"=cc[4]),
      drop = FALSE
    ) +
    guides(fill = guide_legend(title="")) +
    theme_void() +
    theme(legend.position = "right",legend.key.size = unit(1, "cm"),legend.text = element_text(size = 12))
  # 提取图例
  legend_only <- get_legend(legend_plot)
  # 合成地图和图例
  final_plot <- ggdraw() +
    draw_plot(base_map, x = 0, y = 0, width = 1, height = 1) +
    draw_plot(
      plot = as_ggplot(legend_only),  # 将图例转换为ggplot对象
      x = 0.85,    # 水平位置（右对齐）
      y = 0.3,    # 垂直位置（底部对齐）
      width = 0.05,  # 图例宽度
      height = 0.08, # 图例高度
      hjust = 0, 
      vjust = 0
    )+
    # 在左上方添加标题
    draw_label(
      label = iname,  # 标题内容
      x = 0.05, y = 0.95,                     # 左上角位置 (5%, 95%)
      hjust = 0, vjust = 1,                   # 左对齐，顶部对齐
      size = 20,                              # 字体大小
      fontface = "bold",                      # 粗体
      color = "black"                         # 字体颜色
    )
  return(final_plot)
}
var_names <- c("Food.environment.index.raw.value","Limited.access.to.healthy.foods.raw.value",
               "Food.insecurity.raw.value","Age.Adjusted.Rate",
               "Age.Adjusted.Rate","Age.Adjusted.Rate")
title_names <- c("A. Food environment index","B. Limited access to healthy foods index",
                 "C. Food insecurity index","D. Mortality from cardiovascular disease",
                 "E. Mortality from diabetes","F. Mortality from renal failure")
data_names <- c("food1","food2","food3","CVD","diabetes","renal")
# 创建空列表存储图形
plot_list <- list()

# 生成所有地图
for (i in seq_along(var_names)) {
  test <- get(data_names[i])
  plot_list[[i]] <- map(var_names[i], county_map, test,title_names[i])
}

# 使用cowplot拼接图形
combined_plot <- plot_grid(
  plotlist = plot_list,
  nrow = 2,
  ncol = 3
)
# 保存拼接后的图形
tiff(
  "F:\\广医合作文章\\结果图表\\map\\food_maps.tif",
  type = "cairo",
  units = "in",
  width = 20,  # 增大宽度以适应3列
  height = 14, # 增大高度以适应2行
  pointsize = 12,
  res = 200
)
print(combined_plot)
dev.off()



###################### mapping(CVD死亡率mental)
map=function(ivar, imap, test){
  # 分组
  test[,ivar] = cut(test[,ivar],
                    breaks=quantile(test[,ivar], seq(0, 1, by=1/4), na.rm=TRUE),
                    include.lowest=TRUE, labels=1:4)
  test[,ivar] = factor(test[,ivar], levels=1:4, labels=paste0("Q", 1:4))
  # 匹配地图数据
  imap$var = test[,ivar][match(imap$code, test$code)]
  imap$var[imap$var %in% c("NULL", "", "NA")] <- NA
  # 颜色
  cc <- c("#2171B5", "#6BAED6", "#E64B35B2", "#BD6263")
  # 基础地图（不带图例）
  base_map <- ggplot(imap, aes(long, lat, group=id, fill=var)) +
    geom_polygon(color = "gray50", size = 0.1) +
    xlim(-125,-65) + ylim(24,51) +
    coord_fixed(ratio=1.4) +
    theme_void() +
    scale_fill_manual(
      values=c("Q1"=cc[1], "Q2"=cc[2], "Q3"=cc[3], "Q4"=cc[4]),
      na.value = "grey",
      drop = FALSE
    ) +
    guides(fill = "none")  # 禁用所有图例
  # 用于生成图例的假数据
  legend_data <- data.frame(
    var = factor(paste0("Q", 1:4), levels=paste0("Q", 1:4)),
    x = 1:4, y = 1
  )
  legend_plot <- ggplot(legend_data, aes(x, y, fill=var)) +
    geom_tile() +
    scale_fill_manual(
      values=c("Q1"=cc[1], "Q2"=cc[2], "Q3"=cc[3], "Q4"=cc[4]),
      drop = FALSE
    ) +
    guides(fill = guide_legend(title="")) +
    theme_void() +
    theme(legend.position = "right",legend.key.size = unit(1, "cm"),legend.text = element_text(size = 12))
  # 提取图例
  legend_only <- get_legend(legend_plot)
  # 合成地图和图例
  final_plot <- ggdraw() +
    draw_plot(base_map, x = 0, y = 0, width = 1, height = 1) +
    draw_plot(
      plot = as_ggplot(legend_only),  # 将图例转换为ggplot对象
      x = 0.8,    # 水平位置（右对齐）
      y = 0.15,    # 垂直位置（底部对齐）
      width = 0.2,  # 图例宽度
      height = 0.2, # 图例高度
      hjust = 0, 
      vjust = 0
    )+
    draw_label(
      label = paste("D. Mortality from cardiovascular disease"),  # 标题内容
      x = 0.05, y = 0.95,                     # 左上角位置 (5%, 95%)
      hjust = 0, vjust = 1,                   # 左对齐，顶部对齐
      size = 20,                              # 字体大小
      fontface = "bold",                      # 粗体
      color = "black"                         # 字体颜色
    )
  tiff(paste0("F:\\广医合作文章\\结果图表\\map\\",ivar,"-CVD1.tif",sep=""),type="cairo",units="in",width=12,height=8,pointsize=12,res=200)
  print(final_plot)
  dev.off()
}
# Mortality from cardiovascular disease
map(ivar = "Age.Adjusted.Rate",county_map,data1)

###################### mapping(CVD死亡率food)
map=function(ivar, imap, test){
  # 分组
  test[,ivar] = cut(test[,ivar],
                    breaks=quantile(test[,ivar], seq(0, 1, by=1/4), na.rm=TRUE),
                    include.lowest=TRUE, labels=1:4)
  test[,ivar] = factor(test[,ivar], levels=1:4, labels=paste0("Q", 1:4))
  # 匹配地图数据
  imap$var = test[,ivar][match(imap$code, test$code)]
  imap$var[imap$var %in% c("NULL", "", "NA")] <- NA
  # 颜色
  cc <- c("#FFF7BC", "#FEC44F", "#D95F0E", "#993404")
  # 基础地图（不带图例）
  base_map <- ggplot(imap, aes(long, lat, group=id, fill=var)) +
    geom_polygon(color = "gray50", size = 0.1) +
    xlim(-125,-65) + ylim(24,51) +
    coord_fixed(ratio=1.4) +
    theme_void() +
    scale_fill_manual(
      values=c("Q1"=cc[1], "Q2"=cc[2], "Q3"=cc[3], "Q4"=cc[4]),
      na.value = "grey",
      drop = FALSE
    ) +
    guides(fill = "none")  # 禁用所有图例
  # 用于生成图例的假数据
  legend_data <- data.frame(
    var = factor(paste0("Q", 1:4), levels=paste0("Q", 1:4)),
    x = 1:4, y = 1
  )
  legend_plot <- ggplot(legend_data, aes(x, y, fill=var)) +
    geom_tile() +
    scale_fill_manual(
      values=c("Q1"=cc[1], "Q2"=cc[2], "Q3"=cc[3], "Q4"=cc[4]),
      drop = FALSE
    ) +
    guides(fill = guide_legend(title="")) +
    theme_void() +
    theme(legend.position = "right",legend.key.size = unit(1, "cm"),legend.text = element_text(size = 12))
  # 提取图例
  legend_only <- get_legend(legend_plot)
  # 合成地图和图例
  final_plot <- ggdraw() +
    draw_plot(base_map, x = 0, y = 0, width = 1, height = 1) +
    draw_plot(
      plot = as_ggplot(legend_only),  # 将图例转换为ggplot对象
      x = 0.8,    # 水平位置（右对齐）
      y = 0.15,    # 垂直位置（底部对齐）
      width = 0.2,  # 图例宽度
      height = 0.2, # 图例高度
      hjust = 0, 
      vjust = 0
    )+
    draw_label(
      label = paste("D. Mortality from cardiovascular disease"),  # 标题内容
      x = 0.05, y = 0.95,                     # 左上角位置 (5%, 95%)
      hjust = 0, vjust = 1,                   # 左对齐，顶部对齐
      size = 20,                              # 字体大小
      fontface = "bold",                      # 粗体
      color = "black"                         # 字体颜色
    )
  tiff(paste0("F:\\广医合作文章\\结果图表\\map\\",ivar,"-CVD2.tif",sep=""),type="cairo",units="in",width=12,height=8,pointsize=12,res=200)
  print(final_plot)
  dev.off()
}

map(ivar = "Age.Adjusted.Rate",county_map,data1)



#对暴露进行分组比较分析
intergroup = function(ivar, test) {
  # 1. 按暴露因素分4组（四分位数）
  test$grouping = cut(test[, ivar], 
                      breaks = quantile(test[, ivar], seq(0, 1, by = 1/4), na.rm = T),
                      include.lowest = T, labels = paste0("Q", 1:4))
  
  # 2. 计算各组死亡率中位数(Q2)及四分位距(Q1,Q3)
  test1 = as.data.table(test)[, .(
    Q1 = quantile(Age.Adjusted.Rate, 0.25, na.rm = T),
    Q2 = quantile(Age.Adjusted.Rate, 0.5, na.rm = T),
    Q3 = quantile(Age.Adjusted.Rate, 0.75, na.rm = T)
  ), by = grouping]
  
  # 4. 格式化输出："中位数 (Q1, Q3)"
  test1$output = sprintf("%.2f (%.2f, %.2f)", test1$Q2, test1$Q1, test1$Q3)
  
  # 5. Kruskal-Wallis检验（非参数组间比较）
  p_value = kruskal.test(test$Age.Adjusted.Rate ~ test$grouping)$p.value
  p_value = ifelse(p_value < 0.001, "<0.001", sprintf("%.3f", p_value))
  
  # 6. 返回结果表格
  output = data.frame(t(c(test1$output, p_value)))
  names(output) = c(as.character(test1$grouping), "P value")
  return(output)
}

# 比较Mental四分位组间心血管疾病死亡率
m1 <- intergroup("Frequent.mental.distress.raw.value",mental1)
m2 <- intergroup("Poor.mental.health.days.raw.value",mental2)
m3 <- intergroup("Mental.health.providers.raw.value",mental3)


# 比较food四分位组间心血管疾病死亡率
f1 <- intergroup("Food.environment.index.raw.value",food1)
f2 <- intergroup("Limited.access.to.healthy.foods.raw.value",food2)
f3 <- intergroup("Food.insecurity.raw.value",food3)


#将暴露组间比较结果组合
exposure_name <- c("Mental.health.providers.raw.value","Frequent.mental.distress.raw.value",
                   "Poor.mental.health.days.raw.value","Food.environment.index.raw.value",
                   "Limited.access.to.healthy.foods.raw.value","Food.insecurity.raw.value",
                   "Severe.housing.problems.raw.value","Social.associations.raw.value")
try <- rbind(m3,m1,m2,f1,f2,f3,h1,s1)
name <- data.frame("Exposure"=exposure_name)
groupcomp <- cbind(name,try)
fwrite(groupcomp, "E:\\zhangting\\广医文章\\结果图表\\比较各暴露四分位组间心血管疾病死亡率.csv")  # 保存合并数据


#-------------------------------------------------------------------------------

#GLM回归建模(未调整模型)
regress = function(ivar, test) {
  # 1. 暴露分组
  test$grouping = cut(test[, ivar], 
                      breaks = quantile(test[, ivar], seq(0, 1, by = 1/4), na.rm = T),
                      include.lowest = T, labels = paste0("Q", 1:4))
  model=NULL
  # 2. 准泊松回归（控制年份）
  model = glm(
    Deaths ~ grouping + Year, 
    offset = log(Population),  # 补偿人口规模差异
    family = quasipoisson(),   # 处理过离散计数数据
    data = test
  )
  
  model=as.data.frame(summary(model)$coefficients)
  model$RR=exp(model$Estimate)
  model$RR_L=exp(model$Estimate-1.96*model$`Std. Error`)
  model$RR_H=exp(model$Estimate+1.96*model$`Std. Error`)
  model$"Pr(>|t|)"=ifelse(model$"Pr(>|t|)"<0.001,"<0.001",sprintf("%.3f",model$"Pr(>|t|)"))
  model$"RR(95%CI)"=paste0(sprintf("%.2f",model$RR)," (",sprintf("%.2f",model$RR_L),", ",sprintf("%.2f",model$RR_H),")")
  model=model[grep("grouping",rownames(model)),]
  return(model[,c(8,4)])
}

#分析各暴露对心血管疾病死亡率的影响
regress("Frequent.mental.distress.raw.value",mental1)
data_name <- c("mental1","mental2","mental3","food1","food2","food3","housing","social")
exposure_name <- c("Mental.health.providers.raw.value","Frequent.mental.distress.raw.value",
                   "Poor.mental.health.days.raw.value","Food.environment.index.raw.value",
                   "Limited.access.to.healthy.foods.raw.value","Food.insecurity.raw.value",
                   "Severe.housing.problems.raw.value","Social.associations.raw.value")
result <- NULL
for (i in 1:8){
  data <- get(data_name[i])
  model <- regress(exposure_name[i],data)
  result <- rbind(result,model)
}
name <- data.frame("Exposure"=c("Mental.health.providers",NA,NA,"Frequent.mental.distress",NA,NA,
                                "Poor.mental.health.days",NA,NA,"Food.environment.index",NA,NA,
                                "Limited.access.to.healthy.foods",NA,NA,"Food.insecurity",NA,NA,
                                "Severe.housing.problems",NA,NA,"Social.associations",NA,NA))
modelresult <- cbind(name,result)
fwrite(modelresult, "E:\\zhangting\\广医文章\\结果图表\\各暴露对CVD死亡率的影响.csv")


#调整模型
#GLM回归建模(人口统计学因素调整模型)
regress_pop = function(ivar, test) {
  # 1. 暴露分组
  test$grouping = cut(test[, ivar], 
                      breaks = quantile(test[, ivar], seq(0, 1, by = 1/4), na.rm = T),
                      include.lowest = T, labels = paste0("Q", 1:4))
  
  # 2. 准泊松回归（控制年份+协变量）
  model=NULL
  model = glm(
    Deaths ~ grouping + Year + `%.65.and.older.raw.value` +
      `%.Non-Hispanic.white.raw.value` + `%.Females.raw.value` + `%.Rural.raw.value`
    ,offset = log(Population),  # 补偿人口规模差异
    family = quasipoisson(),   # 处理过离散计数数据
    data = test
  )
  
  model=as.data.frame(summary(model)$coefficients)
  model$RR=exp(model$Estimate)
  model$RR_L=exp(model$Estimate-1.96*model$`Std. Error`)
  model$RR_H=exp(model$Estimate+1.96*model$`Std. Error`)
  model$"Pr(>|t|)"=ifelse(model$"Pr(>|t|)"<0.001,"<0.001",sprintf("%.3f",model$"Pr(>|t|)"))
  model$"RR(95%CI)"=paste0(sprintf("%.2f",model$RR)," (",sprintf("%.2f",model$RR_L),", ",sprintf("%.2f",model$RR_H),")")
  model=model[grep("grouping",rownames(model)),]
  return(model[,c(8,4)])
}
#分析各暴露对心血管疾病死亡率的影响
data_name <- c("mental1","mental2","mental3","food1","food2","food3","housing","social")
exposure_name <- c("Mental.health.providers.raw.value","Frequent.mental.distress.raw.value",
                   "Poor.mental.health.days.raw.value","Food.environment.index.raw.value",
                   "Limited.access.to.healthy.foods.raw.value","Food.insecurity.raw.value",
                   "Severe.housing.problems.raw.value","Social.associations.raw.value")
result_pop <- NULL
for (i in 1:8){
  data <- get(data_name[i])
  model <- regress_pop(exposure_name[i],data)
  result_pop <- rbind(result_pop,model)
}
name <- data.frame("Exposure"=c("Mental.health.providers",NA,NA,"Frequent.mental.distress",NA,NA,
                                "Poor.mental.health.days",NA,NA,"Food.environment.index",NA,NA,
                                "Limited.access.to.healthy.foods",NA,NA,"Food.insecurity",NA,NA,
                                "Severe.housing.problems",NA,NA,"Social.associations",NA,NA))
modelresult_pop <- cbind(name,result_pop)
fwrite(modelresult_pop, "E:\\zhangting\\广医文章\\结果图表\\各暴露对CVD死亡率的影响(调整人口因素).csv")

#去掉`%.Rural.raw.value`(结果更好)
regress_pop1 = function(ivar, test) {
  # 1. 暴露分组
  test$grouping = cut(test[, ivar], 
                      breaks = quantile(test[, ivar], seq(0, 1, by = 1/4), na.rm = T),
                      include.lowest = T, labels = paste0("Q", 1:4))
  
  # 2. 准泊松回归（控制年份+协变量）
  model=NULL
  model = glm(
    Deaths ~ grouping + Year + `%.65.and.older.raw.value` +
      `%.Non-Hispanic.white.raw.value` + `%.Females.raw.value`
    ,offset = log(Population),  # 补偿人口规模差异
    family = quasipoisson(),   # 处理过离散计数数据
    data = test
  )
  
  model=as.data.frame(summary(model)$coefficients)
  model$RR=exp(model$Estimate)
  model$RR_L=exp(model$Estimate-1.96*model$`Std. Error`)
  model$RR_H=exp(model$Estimate+1.96*model$`Std. Error`)
  model$"Pr(>|t|)"=ifelse(model$"Pr(>|t|)"<0.001,"<0.001",sprintf("%.3f",model$"Pr(>|t|)"))
  model$"RR(95%CI)"=paste0(sprintf("%.2f",model$RR)," (",sprintf("%.2f",model$RR_L),", ",sprintf("%.2f",model$RR_H),")")
  model=model[grep("grouping",rownames(model)),]
  return(model[,c(8,4)])
}
#分析各暴露对心血管疾病死亡率的影响
data_name <- c("mental1","mental2","mental3","food1","food2","food3","housing","social")
exposure_name <- c("Mental.health.providers.raw.value","Frequent.mental.distress.raw.value",
                   "Poor.mental.health.days.raw.value","Food.environment.index.raw.value",
                   "Limited.access.to.healthy.foods.raw.value","Food.insecurity.raw.value",
                   "Severe.housing.problems.raw.value","Social.associations.raw.value")
result_pop1 <- NULL
for (i in 1:8){
  data <- get(data_name[i])
  model <- regress_pop1(exposure_name[i],data)
  result_pop1 <- rbind(result_pop1,model)
}
name <- data.frame("Exposure"=c("Mental.health.providers",NA,NA,"Frequent.mental.distress",NA,NA,
                                "Poor.mental.health.days",NA,NA,"Food.environment.index",NA,NA,
                                "Limited.access.to.healthy.foods",NA,NA,"Food.insecurity",NA,NA,
                                "Severe.housing.problems",NA,NA,"Social.associations",NA,NA))
modelresult_pop1 <- cbind(name,result_pop1)
fwrite(modelresult_pop1, "E:\\zhangting\\广医文章\\结果图表\\各暴露对CVD死亡率的影响(调整人口因素1).csv")



#GLM回归建模(社会经济因素调整模型)
regress_scoial = function(ivar, test) {
  # 1. 暴露分组
  test$grouping = cut(test[, ivar], 
                      breaks = quantile(test[, ivar], seq(0, 1, by = 1/4), na.rm = T),
                      include.lowest = T, labels = paste0("Q", 1:4))
  
  # 2. 准泊松回归（控制年份+协变量）
  model=NULL
  model = glm(
    Deaths ~ grouping + Year + 
      Uninsured.raw.value + High.school.graduation.raw.value +
      Unemployment.raw.value + Income.inequality.raw.value
    ,offset = log(Population),  # 补偿人口规模差异
    family = quasipoisson(),   # 处理过离散计数数据
    data = test
  )
  
  model=as.data.frame(summary(model)$coefficients)
  model$RR=exp(model$Estimate)
  model$RR_L=exp(model$Estimate-1.96*model$`Std. Error`)
  model$RR_H=exp(model$Estimate+1.96*model$`Std. Error`)
  model$"Pr(>|t|)"=ifelse(model$"Pr(>|t|)"<0.001,"<0.001",sprintf("%.3f",model$"Pr(>|t|)"))
  model$"RR(95%CI)"=paste0(sprintf("%.2f",model$RR)," (",sprintf("%.2f",model$RR_L),", ",sprintf("%.2f",model$RR_H),")")
  model=model[grep("grouping",rownames(model)),]
  return(model[,c(8,4)])
}
#分析各暴露对心血管疾病死亡率的影响
data_name <- c("mental1","mental2","mental3","food1","food2","food3","housing","social")
exposure_name <- c("Mental.health.providers.raw.value","Frequent.mental.distress.raw.value",
                   "Poor.mental.health.days.raw.value","Food.environment.index.raw.value",
                   "Limited.access.to.healthy.foods.raw.value","Food.insecurity.raw.value",
                   "Severe.housing.problems.raw.value","Social.associations.raw.value")
result_social <- NULL
for (i in 1:8){
  data <- get(data_name[i])
  model <- regress_scoial(exposure_name[i],data)
  result_social <- rbind(result_social,model)
}
name <- data.frame("Exposure"=c("Mental.health.providers",NA,NA,"Frequent.mental.distress",NA,NA,
                                "Poor.mental.health.days",NA,NA,"Food.environment.index",NA,NA,
                                "Limited.access.to.healthy.foods",NA,NA,"Food.insecurity",NA,NA,
                                "Severe.housing.problems",NA,NA,"Social.associations",NA,NA))
modelresult_social <- cbind(name,result_social)
fwrite(modelresult_social, "E:\\zhangting\\广医文章\\结果图表\\各暴露对CVD死亡率的影响(调整社会经济因素).csv")



#GLM回归建模(健康因素调整模型)
regress_health = function(ivar, test) {
  # 1. 暴露分组
  test$grouping = cut(test[, ivar], 
                      breaks = quantile(test[, ivar], seq(0, 1, by = 1/4), na.rm = T),
                      include.lowest = T, labels = paste0("Q", 1:4))
  
  # 2. 准泊松回归（控制年份+协变量）
  model=NULL
  model = glm(
    Deaths ~ grouping + Year + Adult.smoking.raw.value + Adult.obesity.raw.value 
    +Primary.care.physicians.raw.value 
    ,offset = log(Population),  # 补偿人口规模差异
    family = quasipoisson(),   # 处理过离散计数数据
    data = test
  )
  
  model=as.data.frame(summary(model)$coefficients)
  model$RR=exp(model$Estimate)
  model$RR_L=exp(model$Estimate-1.96*model$`Std. Error`)
  model$RR_H=exp(model$Estimate+1.96*model$`Std. Error`)
  model$"Pr(>|t|)"=ifelse(model$"Pr(>|t|)"<0.001,"<0.001",sprintf("%.3f",model$"Pr(>|t|)"))
  model$"RR(95%CI)"=paste0(sprintf("%.2f",model$RR)," (",sprintf("%.2f",model$RR_L),", ",sprintf("%.2f",model$RR_H),")")
  model=model[grep("grouping",rownames(model)),]
  return(model[,c(8,4)])
}
#分析各暴露对心血管疾病死亡率的影响
data_name <- c("mental1","mental2","mental3","food1","food2","food3","housing","social")
exposure_name <- c("Mental.health.providers.raw.value","Frequent.mental.distress.raw.value",
                   "Poor.mental.health.days.raw.value","Food.environment.index.raw.value",
                   "Limited.access.to.healthy.foods.raw.value","Food.insecurity.raw.value",
                   "Severe.housing.problems.raw.value","Social.associations.raw.value")
result_health <- NULL
for (i in 1:8){
  data <- get(data_name[i])
  model <- regress_health(exposure_name[i],data)
  result_health <- rbind(result_health,model)
}
name <- data.frame("Exposure"=c("Mental.health.providers",NA,NA,"Frequent.mental.distress",NA,NA,
                                "Poor.mental.health.days",NA,NA,"Food.environment.index",NA,NA,
                                "Limited.access.to.healthy.foods",NA,NA,"Food.insecurity",NA,NA,
                                "Severe.housing.problems",NA,NA,"Social.associations",NA,NA))
modelresult_health <- cbind(name,result_health)
fwrite(modelresult_health, "E:\\zhangting\\广医文章\\结果图表\\各暴露对CVD死亡率的影响（调整健康因素）.csv")


#GLM回归建模(全调整模型)
regressall = function(ivar, test) {
  # 1. 暴露分组
  test$grouping = cut(test[, ivar], 
                      breaks = quantile(test[, ivar], seq(0, 1, by = 1/4), na.rm = T),
                      include.lowest = T, labels = paste0("Q", 1:4))
  
  # 2. 准泊松回归（控制年份+协变量）
  model=NULL
  model = glm(
    Deaths ~ grouping + Year + Adult.smoking.raw.value + Adult.obesity.raw.value 
    + Primary.care.physicians.raw.value 
    + Uninsured.raw.value + High.school.graduation.raw.value +
      Unemployment.raw.value + Income.inequality.raw.value + `%.65.and.older.raw.value` +
      `%.Non-Hispanic.white.raw.value` + `%.Females.raw.value`
    ,offset = log(Population),  # 补偿人口规模差异
    family = quasipoisson(),   # 处理过离散计数数据
    data = test
  )
  
  model=as.data.frame(summary(model)$coefficients)
  model$RR=exp(model$Estimate)
  model$RR_L=exp(model$Estimate-1.96*model$`Std. Error`)
  model$RR_H=exp(model$Estimate+1.96*model$`Std. Error`)
  model$"Pr(>|t|)"=ifelse(model$"Pr(>|t|)"<0.001,"<0.001",sprintf("%.3f",model$"Pr(>|t|)"))
  model$"RR(95%CI)"=paste0(sprintf("%.2f",model$RR)," (",sprintf("%.2f",model$RR_L),", ",sprintf("%.2f",model$RR_H),")")
  model=model[grep("grouping",rownames(model)),]
  return(model[,c(8,4)])
}
#分析各暴露对心血管疾病死亡率的影响
data_name <- c("mental1","mental2","mental3","food1","food2","food3","housing","social")
exposure_name <- c("Mental.health.providers.raw.value","Frequent.mental.distress.raw.value",
                   "Poor.mental.health.days.raw.value","Food.environment.index.raw.value",
                   "Limited.access.to.healthy.foods.raw.value","Food.insecurity.raw.value",
                   "Severe.housing.problems.raw.value","Social.associations.raw.value")
result_all <- NULL
for (i in 1:8){
  data <- get(data_name[i])
  model <- regressall(exposure_name[i],data)
  result_all <- rbind(result_all,model)
}
name <- data.frame("Exposure"=c("Mental.health.providers",NA,NA,"Frequent.mental.distress",NA,NA,
                                "Poor.mental.health.days",NA,NA,"Food.environment.index",NA,NA,
                                "Limited.access.to.healthy.foods",NA,NA,"Food.insecurity",NA,NA,
                                "Severe.housing.problems",NA,NA,"Social.associations",NA,NA))
modelresult_all <- cbind(name,result_all)
fwrite(modelresult_all, "E:\\zhangting\\广医文章\\结果图表\\各暴露对CVD死亡率的影响（全调整）.csv")


#-------------------------------------------------------------------------------

#按照肥胖率中位数分层分析结果
#GLM回归建模(分层后的全调整模型)
regress_level = function(ivar, test) {
  # 1. 分层
  # 计算中位数
  median_val <- median(test$Adult.obesity.raw.value, na.rm = TRUE)
  
  # 创建子集
  low <- test[test$Adult.obesity.raw.value < median_val, ]   # 低于中位数组
  high <- test[test$Adult.obesity.raw.value >= median_val, ] # 高于/等于中位数组
  
  # 2. 暴露分组
  low$grouping = cut(low[, ivar], 
                     breaks = quantile(low[, ivar], seq(0, 1, by = 1/4), na.rm = T),
                     include.lowest = T, labels = paste0("Q", 1:4))
  high$grouping = cut(high[, ivar], 
                      breaks = quantile(high[, ivar], seq(0, 1, by = 1/4), na.rm = T),
                      include.lowest = T, labels = paste0("Q", 1:4))
  
  # 3. 准泊松回归（控制年份+协变量）
  model1=NULL
  model2=NULL
  model1 = glm(
    Deaths ~ grouping + Year 
    + Primary.care.physicians.raw.value 
    + Uninsured.raw.value + High.school.graduation.raw.value +
      Unemployment.raw.value + Income.inequality.raw.value + `%.65.and.older.raw.value` +
      `%.Non-Hispanic.white.raw.value` + `%.Females.raw.value`
    ,offset = log(Population),  # 补偿人口规模差异
    family = quasipoisson(),   # 处理过离散计数数据
    data = low
  )
  model2 = glm(
    Deaths ~ grouping + Year 
    + Primary.care.physicians.raw.value 
    + Uninsured.raw.value + High.school.graduation.raw.value +
      Unemployment.raw.value + Income.inequality.raw.value + `%.65.and.older.raw.value` +
      `%.Non-Hispanic.white.raw.value` + `%.Females.raw.value`
    ,offset = log(Population),  # 补偿人口规模差异
    family = quasipoisson(),   # 处理过离散计数数据
    data = high
  )
  
  model1=as.data.frame(summary(model1)$coefficients)
  model1$RR=exp(model1$Estimate)
  model1$RR_L=exp(model1$Estimate-1.96*model1$`Std. Error`)
  model1$RR_H=exp(model1$Estimate+1.96*model1$`Std. Error`)
  model1$"Pr(>|t|)"=ifelse(model1$"Pr(>|t|)"<0.001,"<0.001",sprintf("%.3f",model1$"Pr(>|t|)"))
  model1$"RR(95%CI)"=paste0(sprintf("%.2f",model1$RR)," (",sprintf("%.2f",model1$RR_L),", ",sprintf("%.2f",model1$RR_H),")")
  model1=model1[grep("grouping",rownames(model1)),]
  
  model2=as.data.frame(summary(model2)$coefficients)
  model2$RR=exp(model2$Estimate)
  model2$RR_L=exp(model2$Estimate-1.96*model2$`Std. Error`)
  model2$RR_H=exp(model2$Estimate+1.96*model2$`Std. Error`)
  model2$"Pr(>|t|)"=ifelse(model2$"Pr(>|t|)"<0.001,"<0.001",sprintf("%.3f",model2$"Pr(>|t|)"))
  model2$"RR(95%CI)"=paste0(sprintf("%.2f",model2$RR)," (",sprintf("%.2f",model2$RR_L),", ",sprintf("%.2f",model2$RR_H),")")
  model2=model2[grep("grouping",rownames(model2)),]
  
  model <- cbind(model1[,c(8,4)],model2[,c(8,4)])
  return(model)
}
#分析各暴露对CVD死亡率的影响
data_name <- c("mental1","mental2","mental3","food1","food2","food3")
exposure_name <- c("Mental.health.providers.raw.value","Frequent.mental.distress.raw.value",
                   "Poor.mental.health.days.raw.value","Food.environment.index.raw.value",
                   "Limited.access.to.healthy.foods.raw.value","Food.insecurity.raw.value"
)
result_level <- NULL
for (i in 1:6){
  data <- get(data_name[i])
  model <- regress_level(exposure_name[i],data)
  result_level <- rbind(result_level,model)
}
name <- data.frame("Exposure"=c("Mental.health.providers",NA,NA,"Frequent.mental.distress",NA,NA,
                                "Poor.mental.health.days",NA,NA,"Food.environment.index",NA,NA,
                                "Limited.access.to.healthy.foods",NA,NA,"Food.insecurity",NA,NA
))
modelresult_level <- cbind(name,result_level)
fwrite(modelresult_level, "E:\\zhangting\\广医文章\\结果图表\\肥胖率分层结果\\各暴露对CVD死亡率的影响（肥胖率分层全调整）.csv")



#-------------------------------------------------------------------------------

#按照家庭收入中位数分层分析结果
#GLM回归建模(分层后的全调整模型)
regress_income = function(ivar, test) {
  # 1. 分层
  # 计算中位数
  median_val <- median(test$Median.household.income.raw.value, na.rm = TRUE)
  
  # 创建子集
  low <- test[test$Median.household.income.raw.value < median_val, ]   # 低于中位数组
  high <- test[test$Median.household.income.raw.value >= median_val, ] # 高于/等于中位数组
  
  # 2. 暴露分组
  low$grouping = cut(low[, ivar], 
                     breaks = quantile(low[, ivar], seq(0, 1, by = 1/4), na.rm = T),
                     include.lowest = T, labels = paste0("Q", 1:4))
  high$grouping = cut(high[, ivar], 
                      breaks = quantile(high[, ivar], seq(0, 1, by = 1/4), na.rm = T),
                      include.lowest = T, labels = paste0("Q", 1:4))
  
  # 3. 准泊松回归（控制年份+协变量）
  model1=NULL
  model2=NULL
  model1 = glm(
    Deaths ~ grouping + Year 
    + Primary.care.physicians.raw.value 
    + Uninsured.raw.value + High.school.graduation.raw.value +
      Unemployment.raw.value + Income.inequality.raw.value + `%.65.and.older.raw.value` +
      `%.Non-Hispanic.white.raw.value` + `%.Females.raw.value`
    ,offset = log(Population),  # 补偿人口规模差异
    family = quasipoisson(),   # 处理过离散计数数据
    data = low
  )
  model2 = glm(
    Deaths ~ grouping + Year 
    + Primary.care.physicians.raw.value 
    + Uninsured.raw.value + High.school.graduation.raw.value +
      Unemployment.raw.value + Income.inequality.raw.value + `%.65.and.older.raw.value` +
      `%.Non-Hispanic.white.raw.value` + `%.Females.raw.value`
    ,offset = log(Population),  # 补偿人口规模差异
    family = quasipoisson(),   # 处理过离散计数数据
    data = high
  )
  
  model1=as.data.frame(summary(model1)$coefficients)
  model1$RR=exp(model1$Estimate)
  model1$RR_L=exp(model1$Estimate-1.96*model1$`Std. Error`)
  model1$RR_H=exp(model1$Estimate+1.96*model1$`Std. Error`)
  model1$"Pr(>|t|)"=ifelse(model1$"Pr(>|t|)"<0.001,"<0.001",sprintf("%.3f",model1$"Pr(>|t|)"))
  model1$"RR(95%CI)"=paste0(sprintf("%.2f",model1$RR)," (",sprintf("%.2f",model1$RR_L),", ",sprintf("%.2f",model1$RR_H),")")
  model1=model1[grep("grouping",rownames(model1)),]
  
  model2=as.data.frame(summary(model2)$coefficients)
  model2$RR=exp(model2$Estimate)
  model2$RR_L=exp(model2$Estimate-1.96*model2$`Std. Error`)
  model2$RR_H=exp(model2$Estimate+1.96*model2$`Std. Error`)
  model2$"Pr(>|t|)"=ifelse(model2$"Pr(>|t|)"<0.001,"<0.001",sprintf("%.3f",model2$"Pr(>|t|)"))
  model2$"RR(95%CI)"=paste0(sprintf("%.2f",model2$RR)," (",sprintf("%.2f",model2$RR_L),", ",sprintf("%.2f",model2$RR_H),")")
  model2=model2[grep("grouping",rownames(model2)),]
  
  model <- cbind(model1[,c(8,4)],model2[,c(8,4)])
  return(model)
}
#分析各暴露对糖尿病死亡率的影响
data_name <- c("mental1","mental2","mental3","food1","food2","food3")
exposure_name <- c("Mental.health.providers.raw.value","Frequent.mental.distress.raw.value",
                   "Poor.mental.health.days.raw.value","Food.environment.index.raw.value",
                   "Limited.access.to.healthy.foods.raw.value","Food.insecurity.raw.value"
)
result_income <- NULL
for (i in 1:6){
  data <- get(data_name[i])
  model <- regress_income(exposure_name[i],data)
  result_income <- rbind(result_income,model)
}
name <- data.frame("Exposure"=c("Mental.health.providers",NA,NA,"Frequent.mental.distress",NA,NA,
                                "Poor.mental.health.days",NA,NA,"Food.environment.index",NA,NA,
                                "Limited.access.to.healthy.foods",NA,NA,"Food.insecurity",NA,NA
))
modelresult_income <- cbind(name,result_income)
fwrite(modelresult_income, "E:\\zhangting\\广医文章\\结果图表\\家庭收入分层结果\\各暴露对CVD死亡率的影响（家庭收入分层全调整）.csv")


#-------------------------------------------------------------------------------

#按照城乡分布中位数分层分析结果
#GLM回归建模(分层后的全调整模型)
valid_rows <- complete.cases(data1$`%.Rural.raw.value`)
data1 <- data1[valid_rows, ]
data1$`%.Rural.raw.value` <- as.numeric(data1$`%.Rural.raw.value`)
regress_rural = function(ivar, test) {
  # 1. 分层
  # 计算中位数
  median_val <- median(test$`%.Rural.raw.value`, na.rm = TRUE)
  
  # 创建子集
  low <- test[test$`%.Rural.raw.value` < median_val, ]   # 低于中位数组
  high <- test[test$`%.Rural.raw.value` >= median_val, ] # 高于/等于中位数组
  
  # 2. 暴露分组
  low$grouping = cut(low[, ivar], 
                     breaks = quantile(low[, ivar], seq(0, 1, by = 1/4), na.rm = T),
                     include.lowest = T, labels = paste0("Q", 1:4))
  high$grouping = cut(high[, ivar], 
                      breaks = quantile(high[, ivar], seq(0, 1, by = 1/4), na.rm = T),
                      include.lowest = T, labels = paste0("Q", 1:4))
  
  # 3. 准泊松回归（控制年份+协变量）
  model1=NULL
  model2=NULL
  model1 = glm(
    Deaths ~ grouping + Year 
    + Primary.care.physicians.raw.value 
    + Uninsured.raw.value + High.school.graduation.raw.value +
      Unemployment.raw.value + Income.inequality.raw.value + `%.65.and.older.raw.value` +
      `%.Non-Hispanic.white.raw.value` + `%.Females.raw.value`
    ,offset = log(Population),  # 补偿人口规模差异
    family = quasipoisson(),   # 处理过离散计数数据
    data = low
  )
  model2 = glm(
    Deaths ~ grouping + Year 
    + Primary.care.physicians.raw.value 
    + Uninsured.raw.value + High.school.graduation.raw.value +
      Unemployment.raw.value + Income.inequality.raw.value + `%.65.and.older.raw.value` +
      `%.Non-Hispanic.white.raw.value` + `%.Females.raw.value`
    ,offset = log(Population),  # 补偿人口规模差异
    family = quasipoisson(),   # 处理过离散计数数据
    data = high
  )
  
  model1=as.data.frame(summary(model1)$coefficients)
  model1$RR=exp(model1$Estimate)
  model1$RR_L=exp(model1$Estimate-1.96*model1$`Std. Error`)
  model1$RR_H=exp(model1$Estimate+1.96*model1$`Std. Error`)
  model1$"Pr(>|t|)"=ifelse(model1$"Pr(>|t|)"<0.001,"<0.001",sprintf("%.3f",model1$"Pr(>|t|)"))
  model1$"RR(95%CI)"=paste0(sprintf("%.2f",model1$RR)," (",sprintf("%.2f",model1$RR_L),", ",sprintf("%.2f",model1$RR_H),")")
  model1=model1[grep("grouping",rownames(model1)),]
  
  model2=as.data.frame(summary(model2)$coefficients)
  model2$RR=exp(model2$Estimate)
  model2$RR_L=exp(model2$Estimate-1.96*model2$`Std. Error`)
  model2$RR_H=exp(model2$Estimate+1.96*model2$`Std. Error`)
  model2$"Pr(>|t|)"=ifelse(model2$"Pr(>|t|)"<0.001,"<0.001",sprintf("%.3f",model2$"Pr(>|t|)"))
  model2$"RR(95%CI)"=paste0(sprintf("%.2f",model2$RR)," (",sprintf("%.2f",model2$RR_L),", ",sprintf("%.2f",model2$RR_H),")")
  model2=model2[grep("grouping",rownames(model2)),]
  
  model <- cbind(model1[,c(8,4)],model2[,c(8,4)])
  return(model)
}
#分析各暴露对CVD死亡率的影响
data_name <- c("food1","food2","food3")
exposure_name <- c("Food.environment.index.raw.value","Limited.access.to.healthy.foods.raw.value",
                   "Food.insecurity.raw.value")
result_rural <- NULL
for (i in 1:3){
  data <- get(data_name[i])
  model <- regress_rural(exposure_name[i],data)
  result_rural <- rbind(result_rural,model)
}
name <- data.frame("Exposure"=c("Food.environment.index",NA,NA,
                                "Limited.access.to.healthy.foods",NA,NA,"Food.insecurity",NA,NA
))
modelresult_rural <- cbind(name,result_rural)
fwrite(modelresult_rural, "F:\\广医合作文章\\结果图表\\城乡分布分层结果\\各暴露对CVD死亡率的影响（城乡分布分层全调整）.csv")



###########相关矩阵图(food)
# 生成数据
saved_col <- c("Food.environment.index.raw.value","Limited.access.to.healthy.foods.raw.value",
               "Food.insecurity.raw.value")
exposure <- exposure0[, saved_col]
exposure$Limited.access.to.healthy.foods.raw.value <- as.numeric(exposure$Limited.access.to.healthy.foods.raw.value)
valid_rows <- complete.cases(exposure$Food.environment.index.raw.value)
exposure1 <- exposure[valid_rows, ]
valid_rows <- complete.cases(exposure1$Limited.access.to.healthy.foods.raw.value)
exposure2 <- exposure1[valid_rows,]
valid_rows <- complete.cases(exposure2$Food.insecurity.raw.value)
data <- exposure2[valid_rows,]
#修改列名
library(dplyr)
data <- data %>% 
  rename("Food environment index" = "Food.environment.index.raw.value", 
         "Limited access to healthy foods index" = "Limited.access.to.healthy.foods.raw.value",
         "Food insecurity index" = "Food.insecurity.raw.value")
# 计算Pearson相关系数矩阵
cor_matrix <- cor(data, method = "pearson")

library(ggcorrplot)
p <- ggcorrplot(
  cor_matrix,
  method = "square",
  type = "full",  # 显示完整矩阵
  lab = TRUE,     # 显示系数值
  colors = c("#6D9EC1", "white", "#E46726"),
  ggtheme = theme_minimal()
) +
  #labs(title = "三个变量的相关系数矩阵") +
  theme(
    plot.title = element_text(hjust = 0.5, size = 16),
    axis.text = element_text(size = 12)
  )
tiff(paste0("F:\\广医合作文章\\结果图表\\相关系数图\\correlation of food.tif"),type="cairo",units="in",width=12,height=8,pointsize=12,res=200)
print(p)
dev.off()


###########相关矩阵图(mental)
# 生成数据
saved_col <- c("Mental.health.providers.raw.value","Frequent.mental.distress.raw.value",
               "Poor.mental.health.days.raw.value")
exposure <- exposure0[, saved_col]
valid_rows <- complete.cases(exposure$Mental.health.providers.raw.value)
exposure1 <- exposure[valid_rows, ]
valid_rows <- complete.cases(exposure1$Frequent.mental.distress.raw.value)
exposure2 <- exposure1[valid_rows,]
valid_rows <- complete.cases(exposure2$Poor.mental.health.days.raw.value)
data <- exposure2[valid_rows,]
#修改列名
library(dplyr)
data <- data %>% 
  rename("Mental health providers index" = "Mental.health.providers.raw.value", 
         "Frequent mental distress" = "Frequent.mental.distress.raw.value",
         "Poor mental health days" = "Poor.mental.health.days.raw.value")
# 计算Pearson相关系数矩阵
cor_matrix <- cor(data, method = "pearson")

library(ggcorrplot)
p <- ggcorrplot(
  cor_matrix,
  method = "square",
  type = "full",  # 显示完整矩阵
  lab = TRUE,     # 显示系数值
  colors = c("blue3","#f6e8c3","#993404"),
  ggtheme = theme_minimal()
) +
  #labs(title = "三个变量的相关系数矩阵") +
  theme(
    plot.title = element_text(hjust = 0.5, size = 16),
    axis.text = element_text(size = 12)
  )
tiff(paste0("F:\\广医合作文章\\结果图表\\相关系数图\\correlation of mental.tif"),type="cairo",units="in",width=12,height=8,pointsize=12,res=200)
print(p)
dev.off()



######DID分析(mental)-----------------------------------------------------------
library(fixest)
library(plm)
######只调整population
regress_did = function(ivar, test) {
  # 设置面板数据格式
  test$County.Code <- as.factor(test$County.Code)
  test$Year <- as.factor(test$Year)  
  formula_str <-as.formula(paste("Deaths ~", ivar, "+ offset(log(Population))"))  
  # 使用 fixest 进行固定效应模型
  model=NULL
  model <- feglm(
    formula_str,
    data = test,
    family = quasipoisson()
    ,fixef = c("County.Code","Year")
  )
  # 获取模型摘要
  model_summary <- summary(model)
  df <- as.data.frame(model_summary$coeftable) 
  # 提取暴露的系数、标准误和p值
  coef <- coef(model)[ivar]
  se <- model_summary$se[ivar]
  pvalue <- df[ivar, "Pr(>|t|)"]
  
  # 计算IRR (Incidence Rate Ratio) = exp(系数)
  irr <- exp(coef)
  
  # 计算IR% (Percent Increase Risk) = (IRR - 1) * 100
  ir_percent <- (irr - 1) * 100
  
  # 计算IRR的95%置信区间
  irr_ci_lower <- exp(coef - 1.96 * se)
  irr_ci_upper <- exp(coef + 1.96 * se)
  
  # 计算IR%的95%置信区间
  ir_percent_ci_lower <- (irr_ci_lower - 1) * 100
  ir_percent_ci_upper <- (irr_ci_upper - 1) * 100
  df[["IR_percent_95CI"]]=paste0(sprintf("%.2f",ir_percent)," (",sprintf("%.2f",ir_percent_ci_lower),", ",sprintf("%.2f",ir_percent_ci_upper),")")
  df[["P"]]=ifelse(pvalue<0.001,"<0.001",sprintf("%.3f",pvalue))
  
  return(df[ivar,c(5,6)])
}
data_name <- c("mental2","mental1","mental3","food1","food2","food3")
exposure_name <- c("Mental.health.providers.raw.value","Frequent.mental.distress.raw.value",
                   "Poor.mental.health.days.raw.value","Food.environment.index.raw.value",
                   "Limited.access.to.healthy.foods.raw.value","Food.insecurity.raw.value"
                   )
result <- NULL
for (i in 1:6){
  data <- get(data_name[i])
  model <- regress_did(exposure_name[i],data)
  result <- rbind(result,model)
}
name <- data.frame("Exposure"=c("Mental.health.providers","Frequent.mental.distress",
                                "Poor.mental.health.days","Food.environment.index",
                                "Limited.access.to.healthy.foods","Food.insecurity"
                                ))
modelresult_did1 <- cbind(name,result)
fwrite(modelresult_did1, "E:\\zhangting\\广医文章\\结果图表\\DID分析各暴露对CVD死亡率的影响(population).csv")



######调整全部因素--------------------------------------------------------------
regress_didall = function(ivar, test) {
  # 设置面板数据格式
  test$County.Code <- as.factor(test$County.Code)
  test$Year <- as.factor(test$Year)  
  formula_str <-as.formula(paste0("Deaths ~", ivar, "+ Primary.care.physicians.raw.value + Uninsured.raw.value + High.school.graduation.raw.value +Unemployment.raw.value + Income.inequality.raw.value + `%.65.and.older.raw.value` +`%.Non-Hispanic.white.raw.value` + `%.Females.raw.value`+ offset(log(Population))"))  
  # 使用 fixest 进行固定效应模型
  model=NULL
  model <- feglm(
    formula_str,
    data = test,
    family = quasipoisson()
    ,fixef = c("County.Code","Year")
  )
  # 获取模型摘要
  model_summary <- summary(model)
  df <- as.data.frame(model_summary$coeftable) 
  # 提取暴露的系数、标准误和p值
  coef <- coef(model)[ivar]
  se <- model_summary$se[ivar]
  pvalue <- df[ivar, "Pr(>|t|)"]
  
  # 计算IRR (Incidence Rate Ratio) = exp(系数)
  irr <- exp(coef)
  
  # 计算IR% (Percent Increase Risk) = (IRR - 1) * 100
  ir_percent <- (irr - 1) * 100
  
  # 计算IRR的95%置信区间
  irr_ci_lower <- exp(coef - 1.96 * se)
  irr_ci_upper <- exp(coef + 1.96 * se)
  
  # 计算IR%的95%置信区间
  ir_percent_ci_lower <- (irr_ci_lower - 1) * 100
  ir_percent_ci_upper <- (irr_ci_upper - 1) * 100
  df[["IR_percent_95CI"]]=paste0(sprintf("%.2f",ir_percent)," (",sprintf("%.2f",ir_percent_ci_lower),", ",sprintf("%.2f",ir_percent_ci_upper),")")
  df[["P"]]=ifelse(pvalue<0.001,"<0.001",sprintf("%.3f",pvalue))
  
  return(df[ivar,c(5,6)])
}
data_name <- c("mental2","mental1","mental3","food1","food2","food3")
exposure_name <- c("Mental.health.providers.raw.value","Frequent.mental.distress.raw.value",
                   "Poor.mental.health.days.raw.value","Food.environment.index.raw.value",
                   "Limited.access.to.healthy.foods.raw.value","Food.insecurity.raw.value"
)
result_all <- NULL
for (i in 1:6){
  data <- get(data_name[i])
  model <- regress_didall(exposure_name[i],data)
  result_all <- rbind(result_all,model)
}
name <- data.frame("Exposure"=c("Mental.health.providers","Frequent.mental.distress",
                                "Poor.mental.health.days","Food.environment.index",
                                "Limited.access.to.healthy.foods","Food.insecurity"
))
modelresult_didall <- cbind(name,result_all)
fwrite(modelresult_didall, "E:\\zhangting\\广医文章\\结果图表\\DID分析各暴露对CVD死亡率的影响(全调整).csv")


######DID算法2------------------------------------------------------------------
library(tidyverse)
library(gnm)
library(CBCgrps)
library(splines)
model <- gnm(Deaths~Mental.health.providers.raw.value+Year+County.Code + 
            Primary.care.physicians.raw.value + Uninsured.raw.value + 
            High.school.graduation.raw.value +Unemployment.raw.value + 
            Income.inequality.raw.value + `%.65.and.older.raw.value` +
            `%.Non-Hispanic.white.raw.value` + `%.Females.raw.value`,
            family = quasipoisson,data = mental1,offset = log(mental1$Population))



######IPW-----------------------------------------------------------------------
library(WeightIt)
library(cobalt)
library(survey)
library(dplyr)

# 1. 计算权重
weights <- weightit(
  Mental.health.providers.raw.value ~ Primary.care.physicians.raw.value + Uninsured.raw.value + High.school.graduation.raw.value +Unemployment.raw.value + Income.inequality.raw.value + `%.65.and.older.raw.value` +`%.Non-Hispanic.white.raw.value` + `%.Females.raw.value` + factor(County.Code) + factor(Year),
  data = mental3,
  method = "energy",
  stabilize = TRUE
)
mental2$ipw_weights <- weights$weights

# 2. 评估平衡性
love.plot(weights, stat = "mean.diffs", threshold = 0.1, abs = TRUE)
print(bal.tab(weights))

# 3. 拟合加权模型
design <- svydesign(ids = ~1, weights = ~ipw_weights, data = pm_data)
ipw_model <- svyglm(death_count ~ pm25 + offset(log(population)),
                    design = design,
                    family = quasipoisson(link = "log"))
summary(ipw_model)

# 4. 计算IR%和95%CI
beta <- coef(ipw_model)["pm25"]
se <- SE(ipw_model)["pm25"]
irr <- exp(beta)
irr_ci_lower <- exp(beta - 1.96 * se)
irr_ci_upper <- exp(beta + 1.96 * se)

ir_percent <- (irr - 1) * 100
ir_percent_ci_lower <- (irr_ci_lower - 1) * 100
ir_percent_ci_upper <- (irr_ci_upper - 1) * 100

cat(sprintf("IR%%: %.2f (95%% CI: %.2f, %.2f)", 
            ir_percent, ir_percent_ci_lower, ir_percent_ci_upper))



######四分位数均值描述----------------------------------------------------------
Q_function <- function(ivar,test){
  # 提取列数据
  col_data <- test[[ivar]]
  
  if(ivar=="Food.environment.index.raw.value"){
    # 定义区间断点
    breaks <- c(0, 2.5, 5, 7.5, 10)
    labels <- c("0-2.5", "2.5-5", "5-7.5", "7.5-10")
    # 创建区间
    intervals <- cut(col_data, breaks = breaks, include.lowest = TRUE, labels = labels)
  }
  else{
    # 计算分位数
    q <- quantile(col_data, probs = c(0, 0.25, 0.5, 0.75, 1), na.rm = TRUE)
    intervals <- cut(col_data, breaks = q, include.lowest = TRUE, 
                   labels = c("0-Q1", "Q1-Q2", "Q2-Q3", "Q3-Q4"))
    }
  
  # 计算每个区间的均值
  mean_values <- tapply(col_data, intervals, function(x) round(mean(x, na.rm = TRUE),4))
  
  # 创建结果数据框
  result <- as.data.frame(t(mean_values))
  names(result) <- c("Q1", "Q2", "Q3", "Q4")
  
  return(result)
}
data_name <- c("mental1","mental2","mental3","food1","food2","food3")
exposure_name <- c("Mental.health.providers.raw.value","Frequent.mental.distress.raw.value",
                   "Poor.mental.health.days.raw.value","Food.environment.index.raw.value",
                   "Limited.access.to.healthy.foods.raw.value","Food.insecurity.raw.value"
)
df_mean <- NULL
for (i in 1:6){
  data <- get(data_name[i])
  model <- Q_function(exposure_name[i],data)
  df_mean <- rbind(df_mean,model)
}

name <- data.frame("Exposure"=c("Mental.health.providers","Frequent.mental.distress",
                                "Poor.mental.health.days","Food.environment.index",
                                "Limited.access.to.healthy.foods","Food.insecurity"
))
modeldf_mean <- cbind(name,df_mean)
fwrite(modeldf_mean, "F:\\广医合作文章\\结果图表\\四分位数均值\\CVD四分位数均值.csv")

