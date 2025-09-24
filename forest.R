###########肥胖率分层森林图
# 安装并加载必要的包
library(forestploter)
library(grid)
library(openxlsx)
# 构建数据
m1 <- read.xlsx("F:\\广医合作文章\\数据\\森林图数据\\肥胖Mental health providers.xlsx")
m2 <- read.xlsx("F:\\广医合作文章\\数据\\森林图数据\\肥胖Frequent mental distress.xlsx")
m3 <- read.xlsx("F:\\广医合作文章\\数据\\森林图数据\\肥胖Poor mental health days.xlsx")
f1 <- read.xlsx("F:\\广医合作文章\\数据\\森林图数据\\肥胖Food environment index.xlsx")
f2 <- read.xlsx("F:\\广医合作文章\\数据\\森林图数据\\肥胖Limited access to healthy foods.xlsx")
f3 <- read.xlsx("F:\\广医合作文章\\数据\\森林图数据\\肥胖Food insecurity.xlsx")
myforest <- function(dt,iname){
  
  dt$"RR (95% CI)" <- paste(sprintf("%.2f (%.2f to %.2f)",dt$est1,dt$low1,dt$high1),
                            sprintf("%.2f (%.2f to %.2f)",dt$est2,dt$low2,dt$high2),
                            sep = "\n")
  dt$' ' <- paste(rep(" ",20),collapse = " ")
  
  
  #设置主题
  tm <- forest_theme(base_size = 10,
                     refline_gp = gpar(lty="dashed",lwd=2,col="grey10"),
                     ci_pch = c(15,18),
                     ci_col = c("#d6604d","#377eb8"), #mental
                     #ci_col = c("#7fb961","#6a51a3"), #food
                     ci_lwd = c(2,2),
                     legend_name = "Group",
                     legend_value = c("<Median of obesity","≥Median of obesity"),
                     legend_gp = gpar(cex = 0.8),
                     core = list(padding = unit(c(4,3),"mm")),
                     title_gp = gpar(fontsize = 12, fontface = "bold"))
  
  # 创建forestploter对象
  p <- forest(
    dt[, c(1,9,8)],  # 显示的列
    est = list(dt$est1,dt$est2),  # 点估计值
    lower = list(dt$low1,dt$low2),  # 置信区间下限
    upper = list(dt$high1,dt$high2),  # 置信区间上限
    ci_column = 2,  # 图形在第二列
    ref_line = 1.0,  # 参考线
    arrow_lab = c("Lower Risk", "Higher Risk"),
    xlim = c(0.9, 1.5),  # X轴范围
    ticks_at = c(0.9,1.0,1.1,1.3,1.5),  # 刻度位置
    title = iname,
    theme = tm)
  # 保存图形
  tiff(paste0("F:\\广医合作文章\\结果图表\\森林图\\",iname,".tif",sep=""),type="cairo",units="in",width=7,height=2.5,pointsize=12,res=200)
  plot(p)
  dev.off()
}
myforest(m1,"A. Mental health providers index")   #0.8-1.2   
myforest(m2,"B. Frequent mental distress index")  #0.9-1.5
myforest(m3,"C. Poor mental health days index")   #0.9-1.5

myforest(f1,"A. Food environment index")          #0.7-1.0
myforest(f2,"B. Limited access to healthy foods index")  #0.9-1.4
myforest(f3,"C. Food insecurity index")           #0.9-1.4

#拼接森林图
library(magick)
#mental
mimg1 <- image_read("F:\\广医合作文章\\结果图表\\森林图\\A. Mental health providers index.tif")
mimg2 <- image_read("F:\\广医合作文章\\结果图表\\森林图\\B. Frequent mental distress index.tif")
mimg3 <- image_read("F:\\广医合作文章\\结果图表\\森林图\\C. Poor mental health days index.tif")
# 纵向拼接三张图
combined_mental <- image_append(c(mimg1, mimg2, mimg3), stack = TRUE)
# 保存为新的 TIFF 文件
image_write(combined_mental, 
            path = "F:\\广医合作文章\\结果图表\\组合森林图\\obesity_mental.tiff", 
            format = "tiff",
            compression = "lzw",  # 使用无损压缩
            quality = 100)        # 最高质量
#food
fimg1 <- image_read("F:\\广医合作文章\\结果图表\\森林图\\A. Food environment index.tif")
fimg2 <- image_read("F:\\广医合作文章\\结果图表\\森林图\\B. Limited access to healthy foods index.tif")
fimg3 <- image_read("F:\\广医合作文章\\结果图表\\森林图\\C. Food insecurity index.tif")
# 纵向拼接三张图
combined_food <- image_append(c(fimg1, fimg2, fimg3), stack = TRUE)
# 保存为新的 TIFF 文件
image_write(combined_food, 
            path = "F:\\广医合作文章\\结果图表\\组合森林图\\obesity_food.tiff", 
            format = "tiff",
            compression = "lzw",  # 使用无损压缩
            quality = 100)        # 最高质量



###########家庭收入分层森林图
# 安装并加载必要的包
library(forestploter)
library(grid)
library(openxlsx)
# 构建数据
m1 <- read.xlsx("F:\\广医合作文章\\数据\\森林图数据\\家庭收入Mental health providers.xlsx")
m2 <- read.xlsx("F:\\广医合作文章\\数据\\森林图数据\\家庭收入Frequent mental distress.xlsx")
m3 <- read.xlsx("F:\\广医合作文章\\数据\\森林图数据\\家庭收入Poor mental health days.xlsx")
f1 <- read.xlsx("F:\\广医合作文章\\数据\\森林图数据\\家庭收入Food environment index.xlsx")
f2 <- read.xlsx("F:\\广医合作文章\\数据\\森林图数据\\家庭收入Limited access to healthy foods.xlsx")
f3 <- read.xlsx("F:\\广医合作文章\\数据\\森林图数据\\家庭收入Food insecurity.xlsx")
myforest <- function(dt,iname){
  
  dt$"RR (95% CI)" <- paste(sprintf("%.2f (%.2f to %.2f)",dt$est1,dt$low1,dt$high1),
                            sprintf("%.2f (%.2f to %.2f)",dt$est2,dt$low2,dt$high2),
                            sep = "\n")
  dt$' ' <- paste(rep(" ",20),collapse = " ")
  
  
  #设置主题
  tm <- forest_theme(base_size = 10,
                     refline_gp = gpar(lty="dashed",lwd=2,col="grey10"),
                     ci_pch = c(15,18),
                     #ci_col = c("#d6604d","#377eb8"), #mental
                     ci_col = c("#7fb961","#6a51a3"), #food
                     ci_lwd = c(2,2),
                     legend_name = "Group",
                     legend_value = c("<Median of household income","≥Median of household income"),
                     legend_gp = gpar(cex = 0.8),
                     core = list(padding = unit(c(4,3),"mm")),
                     title_gp = gpar(fontsize = 12, fontface = "bold"))
  
  # 创建forestploter对象
  p <- forest(
    dt[, c(1,9,8)],  # 显示的列
    est = list(dt$est1,dt$est2),  # 点估计值
    lower = list(dt$low1,dt$low2),  # 置信区间下限
    upper = list(dt$high1,dt$high2),  # 置信区间上限
    ci_column = 2,  # 图形在第二列
    ref_line = 1.0,  # 参考线
    arrow_lab = c("Lower Risk", "Higher Risk"),
    xlim = c(0.9, 1.3),  # X轴范围
    ticks_at = c(0.9,1.0,1.1,1.2,1.3),  # 刻度位置
    title = iname,
    theme = tm)
  # 保存图形
  tiff(paste0("F:\\广医合作文章\\结果图表\\森林图\\",iname,"(income).tif",sep=""),type="cairo",units="in",width=7,height=2.5,pointsize=12,res=200)
  plot(p)
  dev.off()
}
myforest(m1,"A. Mental health providers index")   #0.7-1.2   
myforest(m2,"B. Frequent mental distress index")  #1.0-1.4
myforest(m3,"C. Poor mental health days index")   #1.0-1.4

myforest(f1,"A. Food environment index")          #0.7-1.0
myforest(f2,"B. Limited access to healthy foods index")  #0.9-1.4
myforest(f3,"C. Food insecurity index")           #0.9-1.3

#拼接森林图
library(magick)
#mental
mimg1 <- image_read("F:\\广医合作文章\\结果图表\\森林图\\A. Mental health providers index(income).tif")
mimg2 <- image_read("F:\\广医合作文章\\结果图表\\森林图\\B. Frequent mental distress index(income).tif")
mimg3 <- image_read("F:\\广医合作文章\\结果图表\\森林图\\C. Poor mental health days index(income).tif")
# 纵向拼接三张图
combined_mental <- image_append(c(mimg1, mimg2, mimg3), stack = TRUE)
# 保存为新的 TIFF 文件
image_write(combined_mental, 
            path = "F:\\广医合作文章\\结果图表\\组合森林图\\income_mental.tiff", 
            format = "tiff",
            compression = "lzw",  # 使用无损压缩
            quality = 100)        # 最高质量
#food
fimg1 <- image_read("F:\\广医合作文章\\结果图表\\森林图\\A. Food environment index(income).tif")
fimg2 <- image_read("F:\\广医合作文章\\结果图表\\森林图\\B. Limited access to healthy foods index(income).tif")
fimg3 <- image_read("F:\\广医合作文章\\结果图表\\森林图\\C. Food insecurity index(income).tif")
# 纵向拼接三张图
combined_food <- image_append(c(fimg1, fimg2, fimg3), stack = TRUE)
# 保存为新的 TIFF 文件
image_write(combined_food, 
            path = "F:\\广医合作文章\\结果图表\\组合森林图\\income_food.tiff", 
            format = "tiff",
            compression = "lzw",  # 使用无损压缩
            quality = 100)        # 最高质量


#-------------------------------------------------------------------------------
###########城乡分布分层森林图
# 安装并加载必要的包
library(forestploter)
library(grid)
library(openxlsx)
# 构建数据
f1 <- read.xlsx("F:\\广医合作文章\\数据\\森林图数据\\城乡分布Food environment index.xlsx")
f2 <- read.xlsx("F:\\广医合作文章\\数据\\森林图数据\\城乡分布Limited access to healthy foods.xlsx")
f3 <- read.xlsx("F:\\广医合作文章\\数据\\森林图数据\\城乡分布Food insecurity.xlsx")
myforest <- function(dt,iname){
  
  dt$"RR (95% CI)" <- paste(sprintf("%.2f (%.2f to %.2f)",dt$est1,dt$low1,dt$high1),
                            sprintf("%.2f (%.2f to %.2f)",dt$est2,dt$low2,dt$high2),
                            sep = "\n")
  dt$' ' <- paste(rep(" ",20),collapse = " ")
  
  
  #设置主题
  tm <- forest_theme(base_size = 10,
                     refline_gp = gpar(lty="dashed",lwd=2,col="grey10"),
                     ci_pch = c(15,18),
                     ci_col = c("#7fb961","#6a51a3"), #mental
                     #ci_col = c("#7fb961","#6a51a3"), #food
                     ci_lwd = c(2,2),
                     legend_name = "Group",
                     legend_value = c("<Median of the percent of rural","≥Median of the percent of rural"),
                     legend_gp = gpar(cex = 0.8),
                     core = list(padding = unit(c(4,3),"mm")),
                     title_gp = gpar(fontsize = 12, fontface = "bold"))
  
  # 创建forestploter对象
  p <- forest(
    dt[, c(1,9,8)],  # 显示的列
    est = list(dt$est1,dt$est2),  # 点估计值
    lower = list(dt$low1,dt$low2),  # 置信区间下限
    upper = list(dt$high1,dt$high2),  # 置信区间上限
    ci_column = 2,  # 图形在第二列
    ref_line = 1.0,  # 参考线
    arrow_lab = c("Lower Risk", "Higher Risk"),
    xlim = c(0.9, 1.6),  # X轴范围
    ticks_at = c(0.9,1.0,1.2,1.4,1.6),  # 刻度位置
    title = iname,
    theme = tm)
  # 保存图形
  tiff(paste0("F:\\广医合作文章\\结果图表\\森林图\\",iname,"(rural).tif",sep=""),type="cairo",units="in",width=7,height=2.5,pointsize=12,res=200)
  plot(p)
  dev.off()
}
myforest(f1,"A. Food environment index")          #0.6-1.0
myforest(f2,"B. Limited access to healthy foods index")  #0.9-1.6
myforest(f3,"C. Food insecurity index")           #1.0-1.5

#拼接森林图
library(magick)
#food
fimg1 <- image_read("F:\\广医合作文章\\结果图表\\森林图\\A. Food environment index(rural).tif")
fimg2 <- image_read("F:\\广医合作文章\\结果图表\\森林图\\B. Limited access to healthy foods index(rural).tif")
fimg3 <- image_read("F:\\广医合作文章\\结果图表\\森林图\\C. Food insecurity index(rural).tif")
# 纵向拼接三张图
combined_food <- image_append(c(fimg1, fimg2, fimg3), stack = TRUE)
# 保存为新的 TIFF 文件
image_write(combined_food, 
            path = "F:\\广医合作文章\\结果图表\\组合森林图\\rural_food.tiff", 
            format = "tiff",
            compression = "lzw",  # 使用无损压缩
            quality = 100)        # 最高质量
