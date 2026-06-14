setwd("D:/HENAN/10月/AD/")
library(TwoSampleMR)
library(VariantAnnotation)
library(dplyr)
library(tidyr)
Sys.setenv(OPENGWAS_JWT="eyJhbGciOiJSUzI1NiIsImtpZCI6ImFwaS1qd3QiLCJ0eXAiOiJKV1QifQ.eyJpc3MiOiJhcGkub3Blbmd3YXMuaW8iLCJhdWQiOiJhcGkub3Blbmd3YXMuaW8iLCJzdWIiOiIyMzY2Njc5NTkzQHFxLmNvbSIsImlhdCI6MTc2MTcyMTU0MSwiZXhwIjoxNzYyOTMxMTQxfQ.iFmNWeQPGDffLqWmGsG1TqDHp3vgtJd7ameP8yNOlOBzwcYE6n3Vx3SA-sq2-t-SfLQvB42x9fmAPfaaJ0VhezwmxlZgad2iOSO1mxhzzo_YfY5kishl96qoAPreH-dwWZujnQPhZ5mKF14LjfaurXvcE1PwQPeTzq_4LWDyeRVJfp8NYF9cmwktVzE7o1aZzHk7X8He0Jfx8XNwr91ZjbPU5wiFKnihi_ec515enXaY44NtWZXsqMnEyyAY9v8-HaBZjM4Fhdtg3Qjy2-DfqhMxU0ItKTmcIhPRjmoTLPYrxQavG5vIEXtz3s2mlNdavzvs3ZqQ2Nf3Wpa4dlTUNA") 
ieugwasr::get_opengwas_jwt()
####教育年限
x <- c("ieu-a-1239")


####智力
x <- c("ebi-a-GCST006250")


###25-羟基维生素D
x <- c("ieu-b-4808")


####类风湿关节炎
x <- c("ieu-a-832")


###饮茶量
x <- c("ukb-b-6066")

for(i in x){
  exposure_data <- extract_instruments(
    outcomes = i,  # 使用变量 i
    p1 = 5e-08,    # 提取SNP的p值阈值
    clump = TRUE,  # 进行SNPclumping
    r2 = 0.001,    # clumping的r^2阈值
    kb = 10000,    # clumping的窗口大小
    opengwas_jwt = ieugwasr::get_opengwas_jwt()  # token认证
  )

  outcome_data <- extract_outcome_data(
    snps = exposure_data$SNP,  # 指定要提取结局数据的SNP列表
    outcomes = 'ieu-a-297',  # 指定GWAS数据集
    proxies = FALSE,            # 不使用代理SNP
    maf_threshold = 0.01,       # 最小等位基因频率阈值
    opengwas_jwt = ieugwasr::get_opengwas_jwt()  # token
  )

  # 效应位点和效应等位基因统一的harmonise过程，重要
  data <- harmonise_data(
    exposure_dat = exposure_data,  
    outcome_dat = outcome_data
  )

  save(data, file = paste0(i,"_MR_Data.Rdata"))  # 修改为 paste0

  # 孟德尔随机化分析
  mr_result <- mr(data)

  # 计算OR值
  result_or <- generate_odds_ratios(mr_result)
  write.csv(result_or, paste0(i,"_result_or.csv"), row.names = F)  # 修改为 paste0

  # Leave-one-out analysis留一法分析
  pdf(file = paste0(i,"_leaveoneout.pdf"), width = 7, height = 6)
  p1 = mr_leaveoneout_plot(leaveoneout_results = mr_leaveoneout(data))
  print(p1)
  dev.off()


  # 异质性分析
  mr_heterogeneity <- mr_heterogeneity(data)
  write.csv(mr_heterogeneity, paste0(i,"_mr_heterogeneity.csv"), row.names = F)  # 修改为 paste0

  # 多效性可视化漏斗图
  res_single <- mr_singlesnp(data)
  pdf(file = paste0(i,"_漏斗图.pdf"), width = 7, height = 6)
  p2 = mr_funnel_plot(singlesnp_results = res_single)
  print(p2)
  dev.off()

  # 多效性检验
  mr_pleiotropy <- mr_pleiotropy_test(data)
  write.csv(mr_pleiotropy, paste0(i,"_mr_pleiotropy.csv"), row.names = F)  # 修改为 paste0

  # 散点图
  pdf(file = paste0(i,"_散点图.pdf"), width = 7, height = 6)
  p3 = mr_scatter_plot(mr_result, data)
  print(p3)
  dev.off()

  # 森林图
  pdf(file = paste0(i, "_森林图.pdf"), width = 7, height = 6)
  p4 = mr_forest_plot(res_single)
  print(p4)
  dev.off()

  # 使用forestplot绘制更详细的森林图
  library(forestplot)

  result_or[, c(9, 12:14)] <- round(result_or[, c(9, 12:14)], digits = 3)
  result_or$pval[which(result_or$pval < 0.001)] = "<0.001"
  result_or$`OR (95%CI)` = paste0(result_or$or, " (", result_or$or_lci95, "-", result_or$or_uci95, ")", sep = "")

  forestplot_table <- result_or[, c(5, 12:15, 9)]
  colnames(forestplot_table) <- c("Method", "OR", "lower", "upper", "OR (95%CI)", "P Value")
  forestplot_table <- rbind(colnames(forestplot_table), forestplot_table)
  forestplot_table[1, 2:4] = ""
  forestplot_table[, 2:4] <- lapply(forestplot_table[, 2:4], as.numeric)

  pdf(file = paste0(i, "_森林图2.pdf"), width = 15, height = 6)
  p5 = forestplot(
    forestplot_table[, c(1, 5, 6)],  # 需要显示的数据，方法、OR（95%CI）、P值等
    mean = forestplot_table[, 2],     # OR值作为森林图的方向
    lower = forestplot_table[, 3],    # 置信区间起点
    upper = forestplot_table[, 4],    # 置信区间终点
    zero = 1,                         # 设置参考线
    boxsize = 0.15,                   # 盒子尺寸
    graph.pos = 4,                    # 森林图在表格中的第几列
    graphwidth = unit(.30, "npc"),    # 森林图的宽度
    xlab = "This is a label",         # x轴标签
    title = "Mendelian Randomization", # 森林图的标题
    xticks = c(0, 1, 2, 3, 4, 5, 6),  # x轴刻度
    fn.ci_norm = "fpDrawDiamondCI",   # 置信区间绘制形状
    lty.ci = 1.5,                     # 置信区间线的样式
    is.summary = c(T, F, F, F, F, F), # 汇总表头
    hrzl_lines = list(               # 水平线样式设置
      "1" = gpar(lty = 1, lwd = 2),  # 标题行
      "2" = gpar(lty = 2),           # 标题与内容之间的虚线
      "7" = gpar(lwd = 2, lty = 1, columns = c(1:4)) # 标题与内容
    ),
    col = fpColors(
      box = "orange1",  # 盒子颜色
      lines = "orange1" # 线条颜色
    ),
    txt_gp = fpTxtGp(
      label = gpar(cex = 1),    # 标签大小
      ticks = gpar(cex = 0.8),   # 刻度标签大小
      xlab = gpar(cex = 1.1),    # x轴标签大小
      title = gpar(cex = 1.5)    # 标题大小
    )
  )
  print(p5)
  dev.off()
}
