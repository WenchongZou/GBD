# ------------------- 拆分整理数据 --------------------
path <- "E:/lunwen/阿尔兹海默症/数据"
files <- "E:/lunwen/阿尔兹海默症/结果"
setwd(path)

# 设置新文件夹的路径 -- 整理好数据存放地址
folder_path <- path
# 设置要解压的文件夹路径  -- 下载的压缩包所在位置
zip_folder <- paste0(path) 
# 设置解压后的目标文件夹  -- 文件解压到哪里
output_folder <- path 
# 获取所有 ZIP 文件的路径
zip_files <- list.files(zip_folder, pattern = "\\.zip$", full.names = TRUE)
# 批量解压
for (zip_file in zip_files) {
  unzip(zip_file, exdir = output_folder)
}
# 加载必要的库
library(data.table)
# 获取所有 CSV 文件的路径
file_list <- list.files(path = folder_path, pattern = "*.csv", full.names = TRUE)
# 读取并拼接所有 CSV 文件
all_data <- rbindlist(
  lapply(file_list, function(f) fread(f, fill = TRUE)),
  fill = TRUE
)

# FIX: 使用标准 data.table 语法替换逗号
all_data <- all_data[, lapply(.SD, function(x) {
  if (is.character(x)) {
    gsub(",", "_", x)
  } else {
    x
  }
})]

fwrite(all_data, "alldata.csv")

sex <- all_data[location_name == 'G20' &
                  age_name %in% c('All ages', 'Age-standardized')]
fwrite(sex, "sex.csv")
age <- all_data[location_name == 'G20' &
                  sex_name == 'Both' &
                  !age_name %in% c('All ages', 'Age-standardized')]
fwrite(age, "age.csv")
global <- all_data[location_name == 'G20' &
                     sex_name == 'Both' &
                     age_name %in% c('All ages', 'Age-standardized')]
fwrite(global, "global.csv")

places <- data.table::fread(file="places_G20.csv",encoding="UTF-8")
country <- unique(places$location_name)
country <- all_data[location_name %in% country &
                      sex_name == 'Both' &
                      age_name %in% c('All ages', 'Age-standardized')]
fwrite(country, "country.csv")

places_1 <- data.table::fread(file="places_21.csv",encoding="UTF-8")
region <- unique(places_1$location_name)
region <- all_data[location_name %in% region &
                     sex_name == 'Both' &
                     age_name %in% c('All ages', 'Age-standardized')]
fwrite(region, "region.csv")

Global <- all_data[location_name == 'G20']
fwrite(Global, "Globals.csv")

# 加载包
library(ggplot2)
library(ggsci)
library(cowplot)
library(dplyr)
library(ggpubr)
library(RColorBrewer)
options(scipen = 999)



####################################################################################################################################################
# ----------------------- 描述性分析 --------------------------
setwd(path)
# sex 亚组分析
# 读取数据
Sex<-data.table::fread(file="sex.csv",encoding="UTF-8")
Sex$measure_name <- factor(Sex$measure_name, levels=sort(unique(Sex$measure_name)))
Sex$sex_name <- factor(Sex$sex_name, levels=sort(unique(Sex$sex_name)))

# 按照条件筛选后获取指定列
A1 <- Sex[age_name == 'Age-standardized' &
            metric_name == 'Rate' &
            year=='2023' ,
          .(sex_name,measure_name,val,upper,lower)]
A1_plot <- ggplot(A1, aes(x = sex_name, y = val, fill = sex_name)) +
  geom_bar(stat = "identity", position = position_dodge(0.9), width = 0.5) +
  geom_errorbar(aes(ymax = upper, ymin = lower), position = position_dodge(0.9), width = 0.5) +
  ylab("Age-standardized rate") + xlab("Sex") +
  theme_classic() +
  theme(legend.position = "none",
        panel.grid.major = element_line(colour = "grey", linewidth = 0.5)) +
  facet_wrap(vars(measure_name), nrow = 2, scales = "free_y", strip.position = "top") +
  theme(strip.text = element_text(size = 10)) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))+
  scale_fill_brewer(palette = "Set2")
A1_plot
file_path <- file.path(files, "21sex-ASR.pdf")
ggsave(file_path, plot = A1_plot, height = 10, width = 15)

B1 <- Sex[age_name == 'All ages' &
            metric_name == 'Number' &
            year=='2023' ,
          .(sex_name,measure_name,val,upper,lower)]
B1_plot <- ggplot(B1, aes(x = sex_name, y = val, fill = sex_name)) +
  geom_bar(stat = "identity", position = position_dodge(0.9), width = 0.5) +
  geom_errorbar(aes(ymax = upper, ymin = lower), position = position_dodge(0.9), width = 0.5) +
  ylab("Number of cases") + xlab("Sex") +
  theme_classic() +
  theme(legend.position = "none",
        panel.grid.major = element_line(colour = "grey", linewidth = 0.5)) +
  facet_wrap(vars(measure_name), nrow = 2, scales = "free_y", strip.position = "top") +
  theme(strip.text = element_text(size = 10)) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))+
  scale_fill_brewer(palette = "Set2")
B1_plot
file_path <- file.path(files, "21sex-number.pdf")
ggsave(file_path, plot = B1_plot, height = 10, width = 15)

combined_plot <- ggarrange(A1_plot, B1_plot, nrow = 2, common.legend = FALSE)
combined_plot
# 保存组合后的图形到文件
file_path <- file.path(files, "21combined_sex_plots.pdf")
ggsave(file_path, plot = combined_plot, height = 18, width = 15)


# age 亚组分析
AGE<-data.table::fread(file="age.csv",encoding="UTF-8")
AGE$measure_name <- factor(AGE$measure_name, levels=sort(unique(AGE$measure_name)))
AGE$age_name <- factor(AGE$age_name, levels=c('<5 years', '5-9 years','10-14 years','15-19 years','20-24 years','25-29 years',
                                              '30-34 years','35-39 years','40-44 years','45-49 years','50-54 years','55-59 years','60-64 years',
                                              '65-69 years','70-74 years','75-79 years','80-84 years','85-89 years','90-94 years','95+ years'))

A2 <- AGE[sex_name == 'Both' &
            metric_name == 'Rate' &
            year=='2023' ,
          .(age_name,measure_name, val,upper,lower)]
A2_plot <- ggplot(A2,aes(x=age_name, y=val,fill=age_name)) +
  geom_bar(stat = "identity",position = position_dodge(0.9),width = 0.5) +
  geom_errorbar(aes(ymax = upper, ymin=lower),position=position_dodge(.9),width = 0.5)+
  ylab(label="Age-standardized rate") + xlab(label="Age")+
  theme_classic()+
  theme( legend.position =" none ",
         panel.grid.major = element_line(colour = "grey", linewidth = 0.5))+
  theme(axis.text.x = element_text(size = 7.5, angle = 45, hjust = 1))+
  facet_wrap(vars(measure_name ),nrow = 2,
             scales = "free_y",
             strip.position = "top")+
  theme(strip.text = element_text(size = 10))+ theme(axis.text.x = element_text(angle = 45, hjust = 1))
A2_plot
file_path <- file.path(files, "21age-ASR.pdf")
ggsave(file_path, plot = A2_plot, height = 10, width = 15)

B2 <- AGE[sex_name == 'Both' &
            metric_name == 'Number' &
            year=='2023' ,
          .(age_name,measure_name, val,upper,lower)]
B2_plot <- ggplot(B2,aes(x=age_name, y=val,fill=age_name)) +
  geom_bar(stat = "identity",position = position_dodge(0.9),width = 0.5) +
  geom_errorbar(aes(ymax = upper, ymin=lower),position=position_dodge(.9),width = 0.5)+
  ylab(label="Number of cases") + xlab(label="Age")+
  theme_classic()+
  theme( legend.position =" none ",
         panel.grid.major = element_line(colour = "grey", linewidth = 0.5))+
  theme(axis.text.x = element_text(size = 7.5, angle = 45, hjust = 1))+
  facet_wrap(vars(measure_name ),nrow = 2,
             scales = "free_y",
             strip.position = "top")+
  theme(strip.text = element_text(size = 10))+ theme(axis.text.x = element_text(angle = 45, hjust = 1))
B2_plot
file_path <- file.path(files, "21age-number.pdf")
ggsave(file_path, plot = B2_plot, height = 10, width = 15)

combined_plot <- ggarrange(A2_plot, B2_plot, nrow = 2, common.legend = FALSE)
combined_plot

# ----------------------------------------------------------------------------
# Helper function: standardize country names for world map matching
# ----------------------------------------------------------------------------
standardize_country_names <- function(df, loc_col = "location") {
  df[[loc_col]][df[[loc_col]] %in% c("United States of America", "United States")] <- "USA"
  df[[loc_col]][df[[loc_col]] == "Russian Federation"] <- "Russia"
  df[[loc_col]][df[[loc_col]] == "United Kingdom"] <- "UK"
  df[[loc_col]][df[[loc_col]] == "Congo"] <- "Republic of Congo"
  df[[loc_col]][df[[loc_col]] %in% c("Iran (Islamic Republic of)", "Islamic Republic of Iran")] <- "Iran"
  df[[loc_col]][df[[loc_col]] == "Democratic People's Republic of Korea"] <- "North Korea"
  df[[loc_col]][df[[loc_col]] == "Taiwan (Province of China)"] <- "Taiwan"
  df[[loc_col]][df[[loc_col]] == "Republic of Korea"] <- "South Korea"
  df[[loc_col]][df[[loc_col]] == "United Republic of Tanzania"] <- "Tanzania"
  df[[loc_col]][df[[loc_col]] %in% c("Côte d'Ivoire", "Cote d'Ivoire", "C?te d'Ivoire", "Republic of Côte d'Ivoire")] <- "Ivory Coast"
  df[[loc_col]][df[[loc_col]] %in% c("Bolivia (Plurinational State of)", "Plurinational State of Bolivia")] <- "Bolivia"
  df[[loc_col]][df[[loc_col]] %in% c("Venezuela (Bolivarian Republic of)", "Bolivarian Republic of Venezuela")] <- "Venezuela"
  df[[loc_col]][df[[loc_col]] == "Czechia"] <- "Czech Republic"
  df[[loc_col]][df[[loc_col]] == "Republic of Moldova"] <- "Moldova"
  df[[loc_col]][df[[loc_col]] == "Viet Nam"] <- "Vietnam"
  df[[loc_col]][df[[loc_col]] == "Lao People's Democratic Republic"] <- "Laos"
  df[[loc_col]][df[[loc_col]] == "Syrian Arab Republic"] <- "Syria"
  df[[loc_col]][df[[loc_col]] == "Micronesia (Federated States of)"] <- "Micronesia"
  df[[loc_col]][df[[loc_col]] == "Trinidad and Tobago"] <- "Trinidad"
  df[[loc_col]][df[[loc_col]] == "Cabo Verde"] <- "Cape Verde"
  df[[loc_col]][df[[loc_col]] == "United States Virgin Islands"] <- "Virgin Islands"
  df[[loc_col]][df[[loc_col]] == "Antigua and Barbuda"] <- "Antigu"
  df[[loc_col]][df[[loc_col]] == "Saint Kitts and Nevis"] <- "Saint Kitts"
  df[[loc_col]][df[[loc_col]] == "C么te d'Ivoire"] <- "Ivory Coast"
  df[[loc_col]][df[[loc_col]] == "Saint Vincent and the Grenadines"] <- "Saint Vincent"
  df[[loc_col]][df[[loc_col]] == "Eswatini"] <- "Swaziland"
  df[[loc_col]][df[[loc_col]] == "Brunei Darussalam"] <- "Brunei"
  df
}

# Helper function: split composite countries for world map
# FIX: add na.rm = TRUE to avoid NA error in if()
split_composite_countries <- function(df, loc_col = "location") {
  # Trinidad and Tobago -> Trinidad + Tobago
  if (any(df[[loc_col]] == "Trinidad", na.rm = TRUE)) {
    trinidad_row <- df[df[[loc_col]] == "Trinidad", ]
    if (nrow(trinidad_row) > 0) {
      tobago_row <- trinidad_row
      tobago_row[[loc_col]] <- "Tobago"
      df <- rbind(df, tobago_row)
    }
  }
  # Antigua and Barbuda -> Antigu + Barbuda
  if (any(df[[loc_col]] == "Antigu", na.rm = TRUE)) {
    antigu_row <- df[df[[loc_col]] == "Antigu", ]
    if (nrow(antigu_row) > 0) {
      barbuda_row <- antigu_row
      barbuda_row[[loc_col]] <- "Barbuda"
      df <- rbind(df, barbuda_row)
    }
  }
  # Saint Kitts and Nevis -> Saint Kitts + Nevis
  if (any(df[[loc_col]] == "Saint Kitts", na.rm = TRUE)) {
    kitts_row <- df[df[[loc_col]] == "Saint Kitts", ]
    if (nrow(kitts_row) > 0) {
      nevis_row <- kitts_row
      nevis_row[[loc_col]] <- "Nevis"
      df <- rbind(df, nevis_row)
    }
  }
  # Saint Vincent and the Grenadines -> Saint Vincent + Grenadines
  if (any(df[[loc_col]] == "Saint Vincent", na.rm = TRUE)) {
    vincent_row <- df[df[[loc_col]] == "Saint Vincent", ]
    if (nrow(vincent_row) > 0) {
      grenadines_row <- vincent_row
      grenadines_row[[loc_col]] <- "Grenadines"
      df <- rbind(df, grenadines_row)
    }
  }
  df
}

# country 亚组分析
library(maps)
library(dplyr)
library(data.table)

# 读取数据
AR<-data.table::fread(file="country.csv",encoding="UTF-8")
measures = sort(unique(AR$measure_name))

for (measure in measures) {
  # Rate map
  ASDR_2023 <- subset(AR, year==2023 &
                        age_name=='Age-standardized' &
                        metric_name== 'Rate' &
                        measure_name==measure)
  ASDR_2023 <- data.frame(location = ASDR_2023$location_name,
                          val = ASDR_2023$val,
                          upper = ASDR_2023$upper,
                          lower = ASDR_2023$lower)
  ASDR_2023$val <- round(ASDR_2023$val, 1)
  ASDR_2023$lower <- round(ASDR_2023$lower, 1)
  ASDR_2023$upper <- round(ASDR_2023$upper, 1)

  country_asr <- standardize_country_names(ASDR_2023, "location")
  country_asr <- split_composite_countries(country_asr, "location")

  worldData <- map_data('world')
  total <- full_join(worldData, country_asr, by = c('region'='location'))
  p <- ggplot()
  # FIX: pretty() add na.rm = TRUE
  total <- total %>% mutate(val2 = cut(val,
                                       breaks = pretty(val, n = 8, na.rm = TRUE),
                                       include.lowest = TRUE,
                                       right = TRUE))
  A4 <- p + geom_polygon(data = total,
                         aes(x = long, y = lat, group = group, fill = val2),
                         colour = "black", linewidth = 0.2) +
    theme_map() +
    labs(title = paste0("    Age-standardized ", measure, " rate")) +
    theme(
      legend.position = 'right',
      legend.title = element_blank(),
      legend.margin = margin(10, 10, 10, 10),
      panel.background = element_rect(fill = "white", colour = NA),
      plot.background = element_rect(fill = "white", colour = NA)
    )
  A4
  file_path <- file.path(files, paste0('21country_rate_',measure,'.pdf'))
  ggsave(file_path, plot = A4, height = 10, width = 20)
}

for (measure in measures) {
  # Number map
  ASDR_2023 <- subset(AR, year==2023 &
                        age_name=='All ages' &
                        metric_name== 'Number' &
                        measure_name==measure)
  ASDR_2023 <- data.frame(location = ASDR_2023$location_name,
                          val = ASDR_2023$val,
                          upper = ASDR_2023$upper,
                          lower = ASDR_2023$lower)
  ASDR_2023$val <- round(ASDR_2023$val, 1)
  ASDR_2023$lower <- round(ASDR_2023$lower, 1)
  ASDR_2023$upper <- round(ASDR_2023$upper, 1)

  country_asr <- standardize_country_names(ASDR_2023, "location")
  country_asr <- split_composite_countries(country_asr, "location")

  worldData <- map_data('world')
  total <- full_join(worldData, country_asr, by = c('region'='location'))
  p <- ggplot()
  # FIX: pretty() add na.rm = TRUE; reduce n to avoid Set1 palette overflow
  total <- total %>% mutate(val2 = cut(val,
                                       breaks = pretty(val, n = 8, na.rm = TRUE),
                                       include.lowest = TRUE,
                                       right = TRUE))
  A4 <- p + geom_polygon(data = total,
                         aes(x = long, y = lat, group = group, fill = val2),
                         colour = "black", linewidth = 0.2) +
    scale_fill_brewer(palette = "Set1") +
    theme_map() +
    labs(title = paste0("    Number of ", measure, " cases")) +
    theme(legend.position = 'right',
          legend.title = element_blank(),
          legend.margin = margin(10, 10, 10, 10),
          panel.background = element_rect(fill = "white", colour = NA),
          plot.background = element_rect(fill = "white", colour = NA))
  A4
  file_path <- file.path(files, paste0('21country_number_',measure,'.pdf'))
  ggsave(file_path, plot = A4, height = 10, width = 20)
}

# ---------------------- 双变量分析 ---------------------------------
#### 第一步 不同年龄段患病人数金字塔 ####
##### 分组年龄，一般为5岁一个年龄组
age1 <- c("<5 years","5-9 years","10-14 years","15-19 years","20-24 years",
          "25-29 years","30-34 years","35-39 years","40-44 years","45-49 years",
          "50-54 years","55-59 years","60-64 years","65-69 years","70-74 years",
          "75-79 years","80-84 years","85-89 years","90-94 years","95+ years")   ### 20个年龄组

# 提取患病人数的数据
measures <- unique(Global$measure_name)
for (measure in measures) {
  data1<- subset(Global,Global$year==2023& # 提取2023年
                   (Global$age_name %in% age1 ) & # 提取不同年龄段
                   Global$sex_name!="Both"& # 把男女分开
                   Global$metric_name== 'Number' & # 提取人数
                   Global$measure_name==measure) # 提取指标数据

  # 提取分析的数据
  data1<-data1[,c("sex_name","age_name","val","upper","lower")]
  # 年龄数据的处理，替代 year 文字
  data1$age_name<-gsub(" years","",data1$age_name)
  # 因子化,按年龄排序
  data1$age_name <- factor(data1$age_name, levels = c("<5", "5-9", "10-14", "15-19", "20-24", "25-29", "30-34", "35-39", "40-44", "45-49", "50-54", "55-59", "60-64", "65-69", "70-74", "75-79", "80-84", "85-89", "90-94", "95+"))
  # 按照 sex_name 和 age_name 进行排序
  data1 <- data1[order(data1$sex_name, data1$age_name),]
  # 提取整数
  data1$val<-round(data1$val,0)
  data1$Sex<-as.factor(data1$sex_name)
  # 设置颜色
  custom_colors <- c("Male" = "steelblue", "Female" = "#e31a1c")
  p1<-ggplot(data1, aes(x = factor(age_name,levels = unique(age_name)),
                        y = ifelse(Sex == "Male", val, -val), 
                        fill = Sex)) +
    scale_fill_manual(values = custom_colors) +
    geom_bar(stat = 'identity')+  
    coord_flip()+
    labs(x = 'Age', y = paste0('The Numbers of ',measure))+  
    geom_text( 
      aes(label=val,
          hjust = ifelse(Sex == "Male", -0.4, 1.1)
      ),
      size=5)+
    scale_y_continuous(                                 
      labels = abs,                                           
      expand = expansion(mult = c(0.2, 0.2)) )                 

  # 年龄段折线图
  data2<- subset(Global,Global$year==2023& # 提取2023年
                   (Global$age_name %in% age1 ) & # 提取不同年龄段
                   Global$sex_name!="Both"& # 把男女分开
                   Global$metric_name== 'Rate' & # 提取患病率
                   Global$measure_name==measure) # 提取指标数据
  # 提取分析的数据
  data2<-data2[,c("sex_name","age_name","val","upper","lower")]
  # 年龄数据的处理，替代 year 文字
  data2$age_name<-gsub(" years","",data2$age_name)

  # 因子化,按年龄排序
  data2$age_name <- factor(data2$age_name, levels = c("<5", "5-9", "10-14", "15-19", "20-24", "25-29", "30-34", "35-39", "40-44", "45-49", "50-54", "55-59", "60-64", "65-69", "70-74", "75-79", "80-84", "85-89", "90-94", "95+"))
  # 按照 sex_name 和 age_name 进行排序
  data2 <- data2[order(data2$sex_name, data2$age_name),]
  # 取小2位数点
  data2$val<-round(data2$val,2)
  # 性别进行因子化
  data2$Sex<-as.factor(data2$sex_name)
  p2 <- ggplot(data = data2,aes(x=data2$age_name,y=data2$val,color=Sex, group = Sex))+
    geom_line(linewidth=1)+
    geom_point(size=1)+
    labs(x = 'Age', y = paste0('The Rate of ',measure))+  
    scale_color_manual(values=c("steelblue","#e31a1c"))+
    geom_ribbon(aes(ymin=data2$lower,ymax=data2$upper,fill=Sex),alpha=0.1,color=NA)+
    scale_fill_manual(values=c("steelblue","#e31a1c"))

  combined_plot <- ggarrange(p1,p2,ncol = 2, common.legend = FALSE)
  ggsave(file.path(files, paste0('21sex_age_',measure,'.pdf')), plot = combined_plot, width = 20, height = 8)
}

# 绘制 year 与 sex 双轴图
for (measure in measures) {
  # 提取所需要的数据
  data1<- subset(Global,
                 Global$sex_name!="Both"& # 提取所有性别
                   (Global$metric_name %in% c('Number','Rate') ) & # 提取人数及患病率
                   Global$measure_name ==measure) # 提取指标
  # 筛选所需要的数据
  data2 <- data1[,c("sex_name","age_name","metric_name","year","val","upper","lower")] 
  # 绘制图表
  p1 <- ggplot() +
    geom_bar(data = subset(data2, age_name =="All ages"), 
             mapping=aes(x = year, y = val, fill = sex_name), 
             stat = "identity", 
             position = position_dodge(width = 0.8), 
             width = 0.7)+
    geom_errorbar(data = subset(data2, age_name =="All ages"),  
                  mapping=aes(x = year, ymin = lower, ymax = upper, 
                              group =sex_name ), 
                  position = position_dodge(width = 0.8), 
                  width = 0.25, 
                  color = "black")+
    # FIX: add metric_name == 'Rate' filter for line and ribbon
    geom_line(data = subset(data2, age_name =="Age-standardized" & metric_name == 'Rate'),
              aes(x = year, y = val*10000, color = sex_name),
              linewidth = 1) +
    geom_ribbon(data = subset(data2, age_name =="Age-standardized" & metric_name == 'Rate'),
                aes(x = year, ymin = lower*10000, ymax = upper*10000,
                    fill = sex_name),
                alpha = 0.2) +
    scale_y_continuous(
      name = paste0(measure," Number"),
      sec.axis = sec_axis(~ . * 0.0001, name = paste0("Age-standardized ",measure," rate per 100,000"))
    ) +
    scale_fill_manual(values = c("Female" = "#ffaa00", "Male" = "#1240ab"), name = "Number") +
    scale_color_manual(values = c("Female" = "#ffaa00", "Male" = "#1240ab"), name = "Rate") +
    labs(x = "Year") 
  ggsave(file.path(files, paste0('21sex_year_',measure,'.pdf')), plot = p1, width = 10, height = 8)
}

# ----------------------- 趋势性分析 表格 -------------------------
setwd(path)

# ----------------------------------------------------------------------------
# Helper function: calculate EAPC with zero-value protection
# FIX: rename parameter to avoid column name collision; use .data/.env
# ----------------------------------------------------------------------------
calc_eapc <- function(df, group_var, target_measure) {
  # group_var: column name as character, e.g. "location_name" or "sex_name"
  EAPC <- df %>%
    filter(age_name == 'Age-standardized',
           metric_name == 'Rate',
           .data$measure_name == .env$target_measure) %>%
    select(all_of(c(group_var, "year", "val")))

  groups <- unique(EAPC[[group_var]])
  EAPC_cal <- data.frame(
    group = groups,
    EAPC = rep(0, times = length(groups)),
    UCI = rep(0, times = length(groups)),
    LCI = rep(0, times = length(groups)),
    stringsAsFactors = FALSE
  )
  names(EAPC_cal)[1] <- group_var

  for (i in seq_along(groups)) {
    grp <- as.character(groups[i])
    a <- subset(EAPC, EAPC[[group_var]] == grp)
    # Remove zero and NA values to avoid log(0)
    a <- a[a$val > 0 & !is.na(a$val), ]
    if (nrow(a) < 2) {
      message(paste(grp, ": insufficient positive data points (n=", nrow(a), "), skipping EAPC"))
      EAPC_cal[i, "EAPC"] <- NA
      EAPC_cal[i, "LCI"] <- NA
      EAPC_cal[i, "UCI"] <- NA
      next
    }

    a$y <- log(a$val)
    mod_simp_reg <- lm(y ~ year, data = a)
    estimate <- (exp(summary(mod_simp_reg)[["coefficients"]][2, 1]) - 1) * 100
    low <- (exp(summary(mod_simp_reg)[["coefficients"]][2, 1] - 1.96 * summary(mod_simp_reg)[["coefficients"]][2, 2]) - 1) * 100
    high <- (exp(summary(mod_simp_reg)[["coefficients"]][2, 1] + 1.96 * summary(mod_simp_reg)[["coefficients"]][2, 2]) - 1) * 100
    EAPC_cal[i, "EAPC"] <- estimate
    EAPC_cal[i, "LCI"] <- low
    EAPC_cal[i, "UCI"] <- high
  }

  EAPC_cal$EAPC <- round(EAPC_cal$EAPC, 2)
  EAPC_cal$UCI <- round(EAPC_cal$UCI, 2)
  EAPC_cal$LCI <- round(EAPC_cal$LCI, 2)
  EAPC_cal$EAPC_CI <- paste(EAPC_cal$LCI, EAPC_cal$UCI, sep = '-')
  EAPC_cal$EAPC_CI <- paste(EAPC_cal$EAPC_CI, ')', sep = '')
  EAPC_cal$EAPC_CI <- paste('(', EAPC_cal$EAPC_CI, sep = '')
  EAPC_cal$EAPC_CI <- paste(EAPC_cal$EAPC, EAPC_cal$EAPC_CI, sep = ' ')
  EAPC_cal
}

# Helper function: format number/ASR table columns
# FIX: use val_col parameter instead of hardcoded df$val
format_table <- function(df, val_col, round_digits = 0) {
  df[[val_col]] <- round(df[[val_col]], round_digits)
  df$lower <- round(df$lower, round_digits)
  df$upper <- round(df$upper, round_digits)
  out_col <- paste0(val_col, "_fmt")
  df[[out_col]] <- paste(df$lower, df$upper, sep = '-')
  df[[out_col]] <- paste(df[[out_col]], ')', sep = '')
  df[[out_col]] <- paste('(', df[[out_col]], sep = '')
  df[[out_col]] <- paste(df[[val_col]], df[[out_col]], sep = ' ')
  df
}

# ----------------------------------------------------------------------------
# Country-level EAPC table
# ----------------------------------------------------------------------------
EC <- read.csv('country.csv', header = TRUE, stringsAsFactors = FALSE)
measures <- unique(EC$measure_name)
message('country....')

for (measure in measures) {
  # 1990 Number
  EC_1990 <- EC %>%
    filter(year == 1990, age_name == 'All ages', metric_name == 'Number', measure_name == measure) %>%
    select(location_name, val, upper, lower)
  EC_1990 <- format_table(EC_1990, "val", 0)
  names(EC_1990)[names(EC_1990) == "val_fmt"] <- "Num_1990"

  # 2023 Number
  EC_2023 <- EC %>%
    filter(year == 2023, age_name == 'All ages', metric_name == 'Number', measure_name == measure) %>%
    select(location_name, val, upper, lower)
  EC_2023 <- format_table(EC_2023, "val", 0)
  names(EC_2023)[names(EC_2023) == "val_fmt"] <- "Num_2023"

  # 1990 ASR
  ASR_1990 <- EC %>%
    filter(year == 1990, age_name == 'Age-standardized', metric_name == 'Rate', measure_name == measure) %>%
    select(location_name, val, upper, lower)
  ASR_1990 <- format_table(ASR_1990, "val", 2)
  names(ASR_1990)[names(ASR_1990) == "val_fmt"] <- "ASR_1990"

  # 2023 ASR
  ASR_2023 <- EC %>%
    filter(year == 2023, age_name == 'Age-standardized', metric_name == 'Rate', measure_name == measure) %>%
    select(location_name, val, upper, lower)
  ASR_2023 <- format_table(ASR_2023, "val", 2)
  names(ASR_2023)[names(ASR_2023) == "val_fmt"] <- "ASR_2023"

  # EAPC
  # FIX: pass measure as target_measure parameter
  EAPC_cal <- calc_eapc(EC, "location_name", measure)
  names(EAPC_cal)[names(EAPC_cal) == "EAPC_CI"] <- "EAPC_CI"

  # Merge
  Incidence <- merge(EC_1990[, c("location_name", "Num_1990")], ASR_1990[, c("location_name", "ASR_1990")], by = 'location_name')
  Incidence <- merge(Incidence, EC_2023[, c("location_name", "Num_2023")], by = 'location_name')
  Incidence <- merge(Incidence, ASR_2023[, c("location_name", "ASR_2023")], by = 'location_name')
  Incidence <- merge(Incidence, EAPC_cal[, c("location_name", "EAPC_CI")], by = 'location_name')

  dir_path <- file.path(files, paste0("eapc", .Platform$file.sep, measure))
  if (!dir.exists(dir_path)) dir.create(dir_path, recursive = TRUE)
  file_path <- file.path(dir_path, 'country_eapc.csv')
  write.csv(Incidence, file_path, quote = FALSE, row.names = FALSE)
}

# ----------------------------------------------------------------------------
# Sex-level EAPC table
# ----------------------------------------------------------------------------
EC <- read.csv('sex.csv', header = TRUE, stringsAsFactors = FALSE)
measures <- unique(EC$measure_name)
message('sex....')

for (measure in measures) {
  EC_1990 <- EC %>% filter(year == 1990, age_name == 'All ages', metric_name == 'Number', measure_name == measure) %>% select(sex_name, val, upper, lower)
  EC_1990 <- format_table(EC_1990, "val", 0); names(EC_1990)[names(EC_1990) == "val_fmt"] <- "Num_1990"

  EC_2023 <- EC %>% filter(year == 2023, age_name == 'All ages', metric_name == 'Number', measure_name == measure) %>% select(sex_name, val, upper, lower)
  EC_2023 <- format_table(EC_2023, "val", 0); names(EC_2023)[names(EC_2023) == "val_fmt"] <- "Num_2023"

  ASR_1990 <- EC %>% filter(year == 1990, age_name == 'Age-standardized', metric_name == 'Rate', measure_name == measure) %>% select(sex_name, val, upper, lower)
  ASR_1990 <- format_table(ASR_1990, "val", 2); names(ASR_1990)[names(ASR_1990) == "val_fmt"] <- "ASR_1990"

  ASR_2023 <- EC %>% filter(year == 2023, age_name == 'Age-standardized', metric_name == 'Rate', measure_name == measure) %>% select(sex_name, val, upper, lower)
  ASR_2023 <- format_table(ASR_2023, "val", 2); names(ASR_2023)[names(ASR_2023) == "val_fmt"] <- "ASR_2023"

  # FIX: pass measure as target_measure parameter
  EAPC_cal <- calc_eapc(EC, "sex_name", measure)

  Incidence <- merge(EC_1990[, c("sex_name", "Num_1990")], ASR_1990[, c("sex_name", "ASR_1990")], by = 'sex_name')
  Incidence <- merge(Incidence, EC_2023[, c("sex_name", "Num_2023")], by = 'sex_name')
  Incidence <- merge(Incidence, ASR_2023[, c("sex_name", "ASR_2023")], by = 'sex_name')
  Incidence <- merge(Incidence, EAPC_cal[, c("sex_name", "EAPC_CI")], by = 'sex_name')

  dir_path <- file.path(files, paste0("eapc", .Platform$file.sep, measure))
  if (!dir.exists(dir_path)) dir.create(dir_path, recursive = TRUE)
  file_path <- file.path(dir_path, 'sex_eapc.csv')
  write.csv(Incidence, file_path, quote = FALSE, row.names = FALSE)
}

# ----------------------------------------------------------------------------
# Age-level EAPC table
# ----------------------------------------------------------------------------
EC <- read.csv('age.csv', header = TRUE, stringsAsFactors = FALSE)
measures <- unique(EC$measure_name)
message('age....')

for (measure in measures) {
  EC_1990 <- EC %>% filter(year == 1990, metric_name == 'Number', measure_name == measure) %>% select(age_name, val, upper, lower)
  EC_1990 <- format_table(EC_1990, "val", 0); names(EC_1990)[names(EC_1990) == "val_fmt"] <- "Num_1990"

  EC_2023 <- EC %>% filter(year == 2023, metric_name == 'Number', measure_name == measure) %>% select(age_name, val, upper, lower)
  EC_2023 <- format_table(EC_2023, "val", 0); names(EC_2023)[names(EC_2023) == "val_fmt"] <- "Num_2023"

  ASR_1990 <- EC %>% filter(year == 1990, metric_name == 'Rate', measure_name == measure) %>% select(age_name, val, upper, lower)
  ASR_1990 <- format_table(ASR_1990, "val", 2); names(ASR_1990)[names(ASR_1990) == "val_fmt"] <- "ASR_1990"

  ASR_2023 <- EC %>% filter(year == 2023, metric_name == 'Rate', measure_name == measure) %>% select(age_name, val, upper, lower)
  ASR_2023 <- format_table(ASR_2023, "val", 2); names(ASR_2023)[names(ASR_2023) == "val_fmt"] <- "ASR_2023"

  # FIX: pass measure as target_measure parameter
  EAPC_cal <- calc_eapc(EC, "age_name", measure)

  Incidence <- merge(EC_1990[, c("age_name", "Num_1990")], ASR_1990[, c("age_name", "ASR_1990")], by = 'age_name')
  Incidence <- merge(Incidence, EC_2023[, c("age_name", "Num_2023")], by = 'age_name')
  Incidence <- merge(Incidence, ASR_2023[, c("age_name", "ASR_2023")], by = 'age_name')
  Incidence <- merge(Incidence, EAPC_cal[, c("age_name", "EAPC_CI")], by = 'age_name')

  dir_path <- file.path(files, paste0("eapc", .Platform$file.sep, measure))
  if (!dir.exists(dir_path)) dir.create(dir_path, recursive = TRUE)
  file_path <- file.path(dir_path, 'age_eapc.csv')
  write.csv(Incidence, file_path, quote = FALSE, row.names = FALSE)
}

# ----------------------------------------------------------------------------
# Global-level EAPC table
# ----------------------------------------------------------------------------
EC <- read.csv('global.csv', header = TRUE, stringsAsFactors = FALSE)
measures <- unique(EC$measure_name)
message('Global....')

for (measure in measures) {
  EC_1990 <- EC %>% filter(year == 1990, age_name == 'All ages', metric_name == 'Number', measure_name == measure) %>% select(location_name, val, upper, lower)
  EC_1990 <- format_table(EC_1990, "val", 0); names(EC_1990)[names(EC_1990) == "val_fmt"] <- "Num_1990"

  EC_2023 <- EC %>% filter(year == 2023, age_name == 'All ages', metric_name == 'Number', measure_name == measure) %>% select(location_name, val, upper, lower)
  EC_2023 <- format_table(EC_2023, "val", 0); names(EC_2023)[names(EC_2023) == "val_fmt"] <- "Num_2023"

  ASR_1990 <- EC %>% filter(year == 1990, age_name == 'Age-standardized', metric_name == 'Rate', measure_name == measure) %>% select(location_name, val, upper, lower)
  ASR_1990 <- format_table(ASR_1990, "val", 2); names(ASR_1990)[names(ASR_1990) == "val_fmt"] <- "ASR_1990"

  ASR_2023 <- EC %>% filter(year == 2023, age_name == 'Age-standardized', metric_name == 'Rate', measure_name == measure) %>% select(location_name, val, upper, lower)
  ASR_2023 <- format_table(ASR_2023, "val", 2); names(ASR_2023)[names(ASR_2023) == "val_fmt"] <- "ASR_2023"

  # FIX: pass measure as target_measure parameter
  EAPC_cal <- calc_eapc(EC, "location_name", measure)

  Incidence <- merge(EC_1990[, c("location_name", "Num_1990")], ASR_1990[, c("location_name", "ASR_1990")], by = 'location_name')
  Incidence <- merge(Incidence, EC_2023[, c("location_name", "Num_2023")], by = 'location_name')
  Incidence <- merge(Incidence, ASR_2023[, c("location_name", "ASR_2023")], by = 'location_name')
  Incidence <- merge(Incidence, EAPC_cal[, c("location_name", "EAPC_CI")], by = 'location_name')

  dir_path <- file.path(files, paste0("eapc", .Platform$file.sep, measure))
  if (!dir.exists(dir_path)) dir.create(dir_path, recursive = TRUE)
  file_path <- file.path(dir_path, 'global_eapc.csv')
  write.csv(Incidence, file_path, quote = FALSE, row.names = FALSE)
}

# ----------------------------------------------------------------------------
# Region-level EAPC table
# ----------------------------------------------------------------------------
EC <- read.csv('region.csv', header = TRUE, stringsAsFactors = FALSE)
message('region....')
if (nrow(EC) < 2) {
  message('region数据无效跳过')
} else {
  measures <- unique(EC$measure_name)
  for (measure in measures) {
    EC_1990 <- EC %>% filter(year == 1990, age_name == 'All ages', metric_name == 'Number', measure_name == measure) %>% select(location_name, val, upper, lower)
    EC_1990 <- format_table(EC_1990, "val", 0); names(EC_1990)[names(EC_1990) == "val_fmt"] <- "Num_1990"

    EC_2023 <- EC %>% filter(year == 2023, age_name == 'All ages', metric_name == 'Number', measure_name == measure) %>% select(location_name, val, upper, lower)
    EC_2023 <- format_table(EC_2023, "val", 0); names(EC_2023)[names(EC_2023) == "val_fmt"] <- "Num_2023"

    ASR_1990 <- EC %>% filter(year == 1990, age_name == 'Age-standardized', metric_name == 'Rate', measure_name == measure) %>% select(location_name, val, upper, lower)
    ASR_1990 <- format_table(ASR_1990, "val", 2); names(ASR_1990)[names(ASR_1990) == "val_fmt"] <- "ASR_1990"

    ASR_2023 <- EC %>% filter(year == 2023, age_name == 'Age-standardized', metric_name == 'Rate', measure_name == measure) %>% select(location_name, val, upper, lower)
    ASR_2023 <- format_table(ASR_2023, "val", 2); names(ASR_2023)[names(ASR_2023) == "val_fmt"] <- "ASR_2023"

    # FIX: pass measure as target_measure parameter
    EAPC_cal <- calc_eapc(EC, "location_name", measure)

    Incidence <- merge(EC_1990[, c("location_name", "Num_1990")], ASR_1990[, c("location_name", "ASR_1990")], by = 'location_name')
    Incidence <- merge(Incidence, EC_2023[, c("location_name", "Num_2023")], by = 'location_name')
    Incidence <- merge(Incidence, ASR_2023[, c("location_name", "ASR_2023")], by = 'location_name')
    Incidence <- merge(Incidence, EAPC_cal[, c("location_name", "EAPC_CI")], by = 'location_name')

    dir_path <- file.path(files, paste0("eapc", .Platform$file.sep, measure))
    if (!dir.exists(dir_path)) dir.create(dir_path, recursive = TRUE)
    file_path <- file.path(dir_path, 'region_eapc.csv')
    write.csv(Incidence, file_path, quote = FALSE, row.names = FALSE)
  }
}

# -------------------- 趋势分析 图片 ------------------------------
library(ggsci)
library(cowplot)

data1<-data.table::fread(file="global.csv",encoding="UTF-8")
plots <- list()
# 总体
measures <- unique(data1$measure_name)
for (measure in measures) {
  DR <- data1 %>%
    filter(age_name=='Age-standardized',
           metric_name== 'Rate',
           measure_name == measure) %>%
    select("location_name","year","val","upper","lower")
  DN <- data1 %>%
    filter(age_name=='All ages',
           metric_name== 'Number',
           measure_name == measure) %>%
    select("location_name","year","val","upper","lower")
  colnames(DN)[3] <- "numberval"
  colnames(DN)[4] <- "numberupper"
  colnames(DN)[5] <- "numberlower"

  # FIX: remove allow.cartesian = TRUE (not valid for base merge)
  Incidence <- merge(DR,DN,by=c("location_name","year"))
  coeff <- max(Incidence$numberval, na.rm = TRUE) / max(Incidence$val, na.rm = TRUE)
  if (!is.finite(coeff) || coeff == 0) coeff <- 1

  P1<-ggplot(Incidence, aes(x =year))+
    geom_bar(aes(y=numberval), color="#dfc27d",fill="#dfc27d",stat="identity",position = "dodge",width = 0.8,alpha=0.5)+
    geom_line(aes(y=val*coeff),linewidth=0.8,color="#dfc27d")+
    geom_point(aes(y=val*coeff),size=2,color="#dfc27d")+
    theme_classic()+
    labs(title = measure) +
    theme(panel.grid.major = element_line(colour = "grey", linewidth = 0.5))+
    theme(axis.text.x=element_text(angle = 45,hjust=0.5,vjust=0.5,color="black",size=12),
          axis.text.y=element_text(color="black",size=12),
          axis.title.x = element_text(size=12),
          axis.title.y = element_text(size=12),legend.title =element_blank(),
          legend.position="top",
          legend.spacing.y = unit(0.5, "cm"),legend.text=element_text(size=8))+
    scale_y_continuous(sec.axis = sec_axis(~./coeff,name="Age-standardized  rate (per 100,000)"))+
    labs(y="    Number of  cases",x="Year")+
    guides(fill=guide_legend(nrow=3,ncol = 1))+
    guides(shape=guide_legend(nrow=3,ncol=1))
  plots[[as.character(measure)]] <- P1
  file_path <- file.path(files, paste0('90-21_global_',measure,'.pdf'))
  ggsave(file_path,P1,width = 10,height = 8)
}

# FIX: dynamic layout based on actual number of measures
valid_plots <- plots[!sapply(plots, is.null)] 
n_measures <- length(valid_plots)
n_col <- 2
n_row <- ceiling(n_measures / n_col)
combined_plot <- ggarrange(plotlist = valid_plots, nrow = n_row, ncol = n_col, common.legend = FALSE)
file_path <- file.path(files, "combined_90-21_global_plots.pdf")
ggsave(file_path, plot = combined_plot, height = 6 * n_row + 1, width = 10)


# Sex 亚组分析
SEX<-data.table::fread(file="sex.csv",encoding="UTF-8")
SEX$measure_name <- factor(SEX$measure_name, levels=sort(unique(SEX$measure_name)))
SEX$sex_name <- factor(SEX$sex_name, levels=sort(unique(SEX$sex_name)))

A7 <- SEX[age_name == 'Age-standardized' &
            metric_name == 'Rate' ,
          .(sex_name,measure_name, year, val,upper,lower)]
A7_plot<-ggplot(A7,aes(x=year, y=val,colour=sex_name, group=sex_name))+geom_line(linewidth = 1.3)+geom_point(size = 1.5)+ylab(label="Age-standardized rate") + xlab(label="Year")+
  theme_classic()+
  theme(panel.grid.major = element_line(colour = "grey", linewidth = 0.5))+
  facet_wrap(vars(measure_name ),nrow = 2,
             scales = "free_y",
             strip.position = "top")+
  theme(strip.text = element_text(size = 10))+
  guides(colour=guide_legend(title=NULL))+
  scale_color_brewer(palette = "Set2")  # FIX: scale_fill_brewer -> scale_color_brewer
A7_plot
file_path <- file.path(files, "90-21_sex_ASR.pdf")
ggsave(file_path, plot = A7_plot, height = 8, width = 15)

B7 <- SEX[age_name == 'All ages' &
            metric_name == 'Number' ,
          .(sex_name,measure_name, year, val,upper,lower)]
B7_plot<-ggplot(B7,aes(x=year, y=val,colour=sex_name, group=sex_name))+geom_line(linewidth = 1.3)+geom_point(size = 1.5)+ylab(label="Number of cases") + xlab(label="Year")+
  theme_classic()+
  theme(panel.grid.major = element_line(colour = "grey", linewidth = 0.5))+
  facet_wrap(vars(measure_name ),nrow = 2,
             scales = "free_y",
             strip.position = "top")+
  theme(strip.text = element_text(size = 10))+
  guides(colour=guide_legend(title=NULL))+
  scale_color_brewer(palette = "Set2")  # FIX: scale_fill_brewer -> scale_color_brewer
B7_plot
file_path <- file.path(files, "90-21_sex_number.pdf")
ggsave(file_path, plot = B7_plot, height = 8, width = 15)

combined_plot <- ggarrange(A7_plot, B7_plot, nrow = 2, common.legend = FALSE)
combined_plot
# 保存组合后的图形到文件
file_path <- file.path(files, "combined_90-21_sex_number_plots.pdf")
ggsave(file_path, plot = combined_plot, height = 13, width = 18)


# Age 亚组分析
AGE<-data.table::fread(file="age.csv",encoding="UTF-8")
AGE$measure_name <- factor(AGE$measure_name, levels=sort(unique(AGE$measure_name)))
AGE$age_name <- factor(AGE$age_name, levels=c('<5 years', '5-9 years','10-14 years','15-19 years','20-24 years','25-29 years',
                                              '30-34 years','35-39 years','40-44 years','45-49 years','50-54 years','55-59 years','60-64 years',
                                              '65-69 years','70-74 years','75-79 years','80-84 years','85-89 years','90-94 years','95+ years'
                                              ))

A8 <- AGE[metric_name == 'Rate' ,
          .(age_name,measure_name, year, val,upper,lower)]
A8_plot<-ggplot(A8,aes(x=year, y=val,colour=age_name, group=age_name))+geom_line(linewidth = 1.3)+geom_point(size = 1.5)+ylab(label="Age-standardized rate") + xlab(label="Year")+
  theme_classic()+
  theme(panel.grid.major = element_line(colour = "grey", linewidth = 0.5))+
  facet_wrap(vars(measure_name ),nrow = 2,
             scales = "free_y",
             strip.position = "top")+
  theme(strip.text = element_text(size = 10))+
  guides(colour=guide_legend(title=NULL))
A8_plot
file_path <- file.path(files, "90-21_Age_ASR.pdf")
ggsave(file_path, plot = A8_plot, height = 8, width = 15)

B8 <- AGE[metric_name == 'Number' ,
          .(age_name,measure_name, year, val,upper,lower)]
B8_plot<-ggplot(B8,aes(x=year, y=val,colour=age_name, group=age_name))+geom_line(linewidth = 1.3)+geom_point(size = 1.5)+ylab(label="Number of cases") + xlab(label="Year")+
  theme_classic()+
  theme(panel.grid.major = element_line(colour = "grey", linewidth = 0.5))+
  facet_wrap(vars(measure_name ),nrow = 2,
             scales = "free_y",
             strip.position = "top")+
  theme(strip.text = element_text(size = 10))+
  guides(colour=guide_legend(title=NULL))
B8_plot
file_path <- file.path(files, "90-21_Age_number.pdf")
ggsave(file_path, plot = B8_plot, height = 8, width = 15)

combined_plot <- ggarrange(A8_plot, B8_plot, nrow = 2, common.legend = FALSE)
combined_plot
# 保存组合后的图形到文件
file_path <- file.path(files, "combined_90-21_Age_plots.pdf")
ggsave(file_path, plot = combined_plot, height = 15, width = 15)


# ----------------------------------------------------------------------------
# 聚类分析
# ----------------------------------------------------------------------------
library(dplyr)
library(ggplot2)
library(ggsci)
library(factoextra)
library(RColorBrewer)
library(vroom)
library(ggpubr)
library(cowplot)

GBD_cluster<-function(inputcsv='region.csv',age_name='Age-standardized',metric_name='Rate',measures=c('Deaths'),sex_name='Both',horiz=F,cluster_number=4,outdir='output'){
  tmpdir=gsub('result','tmp',outdir)
  dir.create(outdir,recursive=T, showWarnings = FALSE)
  dir.create(tmpdir,recursive=T, showWarnings = FALSE)
  if (is.null(inputcsv) & file.exists(paste0(outdir,'/GBD_table.csv'))) inputcsv=paste0(outdir,'/GBD_table.csv')
  EC <- vroom::vroom(inputcsv)
  write.csv(EC,paste0(tmpdir,'/GBD_table.csv'),quote=F, row.names = FALSE)
  EC$val=as.numeric(EC$val)
  names(EC)=gsub('_name','',names(EC))
  EC$measure[EC$measure=='DALYs (Disability-Adjusted Life Years)']='DALYs'
  EC$measure[EC$measure=='YLDs (Years Lived with Disability)']='YLDs'
  EC$measure[EC$measure=='YLLs (Years of Life Lost)']='YLLs'
  if (!'year' %in% names(EC) & 'year_end' %in% names(EC)) EC$year=EC$year_end
  if (length(unique(EC$year))==1){
    message("Failed to call EAPC if only one year is provided")
    return(invisible(NULL))
  }
  if (!age_name %in% EC$age | !metric_name %in% EC$metric | !all(measures %in% EC$measure)){
    print (unique(EC$age))
    print (unique(EC$metric))
    print (unique(EC$measure))
    message('the variables you selected are not found')
    return(invisible(NULL))
  }
  EAPClst=list()
  for (measure_name in measures){
    EAPC <- subset(EC, EC$age==age_name & EC$sex==sex_name &
                     EC$metric== metric_name &
                     EC$measure==measure_name)

    EAPC <- EAPC[,c("location","year","val")]
    locs <- unique(EC$location)
    EAPC_cal <- data.frame(location=locs,EAPC=rep(0,times=length(locs)),UCI=rep(0,times=length(locs)),LCI=rep(0,times=length(locs)))
    for (i in 1:length(locs)){
      country_cal <- as.character(locs[i])
      a <- subset(EAPC, EAPC$location==country_cal)
      a$y <- log(a$val+1)
      if (nrow(a) < 2 || all(is.na(a$val))) {
        EAPC_cal[i, 2:4] <- NA
        next
      }
      mod_simp_reg<-lm(y~year,data=a)
      estimate <- (exp(summary(mod_simp_reg)[["coefficients"]][2,1])-1)*100
      low <- (exp(summary(mod_simp_reg)[["coefficients"]][2,1]-1.96*summary(mod_simp_reg)[["coefficients"]][2,2])-1)*100
      high <- (exp(summary(mod_simp_reg)[["coefficients"]][2,1]+1.96*summary(mod_simp_reg)[["coefficients"]][2,2])-1)*100
      EAPC_cal[i,2] <- estimate
      EAPC_cal[i,4] <- low
      EAPC_cal[i,3] <- high
    }
    EAPC_incidence <- EAPC_cal[,c(1,2)]
    names(EAPC_incidence)[2] <- paste0('EAPC_',measure_name)
    EAPClst[[measure_name]]=EAPC_incidence
  }

  cluster=EAPClst[[1]]
  if (length(EAPClst)>1) for (i in 2:length(EAPClst)) cluster <- merge(cluster,EAPClst[[i]], by='location')
  data <- unique(cluster)
  loc <- data$location
  rownames(data) <- loc
  data <- data[,-1, drop=FALSE]

  # FIX: keep as matrix for dist(); do NOT convert to numeric vector
  df <- scale(data)
  rownames(df) <- loc

  # Hierarchical clustering
  res.hc <- hclust(dist(df, method="euclidean"), method = "complete")
  # 获取聚类结果和均值
  cluster <- cutree(res.hc, k = cluster_number)
  cluster_means <- sapply(split(df, cluster), mean)

  # 按均值排序确定颜色顺序
  cluster_order <- order(cluster_means, decreasing = TRUE)
  ordered_colors <- pal_npg("nrc")(cluster_number)[cluster_order]

  # 定义图例标签顺序
  if (cluster_number==4) legend_labels <- c("Significant increase", "Moderate increase", 
                                            "Moderate decrease", "Significant decrease")[cluster_order]

  horv <- ifelse(horiz == 'horiz', TRUE, FALSE)

  # FIX: use ordered_colors for k_colors to match legend
  p <- fviz_dend(res.hc, 
                 cex = 0.5, 
                 k = cluster_number, 
                 color_labels_by_k = TRUE,
                 k_colors = ordered_colors,
                 horiz = horv, main='',rect = TRUE)

  if (cluster_number==4){
    # 创建图例数据（确保顺序正确）
    legend_data <- data.frame(
      Group = factor(legend_labels, levels = legend_labels),
      Color = ordered_colors
    )

    # 创建独立的图例（避免多组件警告）
    legend_plot <- ggplot(legend_data, aes(x = Group, y = 1, fill = Group)) +
      geom_tile(width = 0.1, height = 0.1) +
      scale_fill_manual(values = ordered_colors) +
      theme_void() +
      theme(
        legend.position = "right",
        legend.direction = "vertical",
        legend.title = element_blank(),
        legend.text = element_text(size = 8),
        legend.key.size = unit(0.5, "cm")
      )

    # 提取图例
    legend_grob <- get_legend(legend_plot)

    # 将图例覆盖到主图上
    final_plot <- ggdraw() +
      draw_plot(p) +
      draw_plot(
        legend_grob,
        x = 0.05, y = 0.85,
        width = 0.2, height = 0.1
      )
  } else final_plot=p

  # FIX: correct pdf() parameter names to width / height
  pdf_width <- ifelse(horiz != 'horiz', 8, max(8, log2(length(locs))))
  pdf_height <- ifelse(horiz != 'horiz', max(8, log2(length(locs))), 8)

  pdf(paste0(outdir, '/GBD_cluster.pdf'), 
      width = pdf_width, 
      height = pdf_height)
  print(final_plot)
  dev.off()
}

GBD_cluster(inputcsv='region.csv',age_name='Age-standardized',metric_name='Rate',measures=c('DALYs'),sex_name='Both',horiz='horiz',cluster_number=4,outdir='聚类分析')


# ----------------------------------------------------------------------------
# EAPC 世界地图
# ----------------------------------------------------------------------------
library(dplyr)
library(ggplot2)
library(ggsci)
library(factoextra)

AR<-data.table::fread(file="country.csv",encoding="UTF-8")
measures = sort(unique(AR$measure_name))

for (measure in measures) {
  EAPC <- AR %>%
    filter(age_name=='Age-standardized',
           metric_name== 'Rate',
           measure_name == measure) %>%
    select(location_name, year, val)
  country <- unique(EAPC$location_name)
  EAPC_cal <- data.frame(location=country,EAPC=rep(0,times=length(country)),UCI=rep(0,times=length(country)),LCI=rep(0,times=length(country)))
  for (i in 1:length(country)){
    country_cal <- as.character(EAPC_cal[i,1])
    # FIX: use location_name instead of location
    a <- subset(EAPC, EAPC$location_name == country_cal)
    a <- a[a$val > 0 & !is.na(a$val), ]
    if (nrow(a) < 2) next
    a$y <- log(a$val)
    mod_simp_reg<-lm(y~year,data=a)
    estimate <- (exp(summary(mod_simp_reg)[["coefficients"]][2,1])-1)*100
    low <- (exp(summary(mod_simp_reg)[["coefficients"]][2,1]-1.96*summary(mod_simp_reg)[["coefficients"]][2,2])-1)*100
    high <- (exp(summary(mod_simp_reg)[["coefficients"]][2,1]+1.96*summary(mod_simp_reg)[["coefficients"]][2,2])-1)*100
    EAPC_cal[i,2] <- estimate
    EAPC_cal[i,4] <- low
    EAPC_cal[i,3] <- high
  }
  country_asr <- EAPC_cal
  country_asr <- standardize_country_names(country_asr, "location")
  country_asr <- split_composite_countries(country_asr, "location")

  worldData <- map_data('world')
  total <- full_join(worldData,country_asr,by = c('region'='location'))
  p <- ggplot()
  # FIX: pretty() add na.rm = TRUE
  total <- total %>% mutate(val2 = cut(EAPC, breaks = pretty(EAPC, n = 8, na.rm = TRUE),
                                       include.lowest = TRUE,
                                       right = TRUE))
  C1 <- p + geom_polygon(data=total,
                         aes(x=long, y=lat, group = group, fill=val2),
                         colour="black", linewidth = .2) +
    scale_fill_brewer(palette = "Set3") +
    theme_map() +
    labs(title = paste0("Age-standardized ", measure, " Rate")) +
    theme(legend.position = 'right') + 
    theme(legend.title=element_blank(),
          panel.background = element_rect(fill = "white", colour = NA),
          plot.background = element_rect(fill = "white", colour = NA))
  C1
  file_path <- file.path(files, paste0('EAPCmap_',measure,'.pdf'))
  ggsave(file_path,C1,width = 15,height = 8)
}

# ----------------------------------------------------------------------------
# Case change 世界地图
# ----------------------------------------------------------------------------
for (measure in measures) {
  case_2023 <- subset(AR, AR$year==2023 &
                        AR$age_name=='All ages' &
                        AR$metric_name== 'Number' &
                        AR$measure_name==measure)
  case_1990 <- subset(AR, AR$year==1990 &
                        AR$age_name=='All ages' &
                        AR$metric_name== 'Number' &
                        AR$measure_name==measure)
  case_1990 <- case_1990[,c("location_name","val")]
  case_2023 <- case_2023[,c("location_name","val")]
  names(case_1990) <- c('location','case_1990')
  names(case_2023) <- c('location','case_2023')
  country_asr <- merge(case_1990, case_2023, by='location')
  # Zero-division protection
  country_asr$val <- ifelse(
    country_asr$case_1990 == 0,
    NA,
    (country_asr$case_2023 - country_asr$case_1990) / country_asr$case_1990 * 100
  )

  country_asr <- standardize_country_names(country_asr, "location")
  country_asr <- split_composite_countries(country_asr, "location")

  worldData <- map_data('world')
  total <- full_join(worldData,country_asr,by = c('region'='location'))
  p <- ggplot()
  total <- total %>% mutate(val2 = cut(val, breaks = c(-200,-150,-100,-50,0,50,100,150,200),
                                       labels = c("150% to 200% decrease","100% to 150% decrease","50% to 100% decrease","0% to 50% decrease", "0% to 50% increase","50% to 100% increase","100% to 150% increase","150% to 200% increase"),
                                       include.lowest = T,right = T))
  B1 <- p + geom_polygon(data=total,
                         aes(x=long, y=lat, group = group,fill=val2),
                         colour="black",linewidth = .2) +
    scale_fill_manual(values = c("#006400", "#66CD00", "#FFE4C4", "#FF7256", "#FF4040", "#CD3333", "#8B2323", "#998877"))+
    theme_void()+labs(title=paste0(".    Change in the number of ",measure," cases"))+
    theme(legend.position = 'right')+ 
    theme(legend.title=element_blank(),
          panel.background = element_rect(fill = "white", colour = NA),
          plot.background = element_rect(fill = "white", colour = NA))
  file_path <- file.path(files, paste0(measure,"_cases.pdf"))
  ggsave(file_path, plot = B1, height = 8, width = 10)
}
