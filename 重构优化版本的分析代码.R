# 重构之后的代码--更清晰 ------------------------------------------------------------
# ==============================================================================
# 0. 数据准备与严格筛选 (Data Prep & Filtering)
# ==============================================================================
library(readr)
library(dplyr)
library(tidyr)
library(ggplot2)
library(patchwork)
library(easyGBDR)

GBD_edition(edition = 2021)
setwd("D:/analysis/Asia_R/APC_ie")

# 1. 读取并合并数据
df_39 <- GBDread(folder = TRUE, foldername = "D:/analysis/Asia_R/data/Asia/all")
df_asia <- GBDread(folder = TRUE, foldername = "D:/analysis/Asia_R/data/Asia/ASIA")
df_raw <- bind_rows(df_39, df_asia)

# 2. 【严格保留】你定义的年龄分组
apc_age_groups <- c("<5","5 to 9","10 to 14","15 to 19","20 to 24","25 to 29",
                    "30 to 34","35 to 39","40 to 44","45 to 49","50 to 54",
                    "55 to 59","60 to 64","65 to 69","70 to 74","75 to 79",
                    "80 to 84","85 to 89","90 to 94","95 plus")

# 3. 按照你的逻辑筛选 (不修改任何标签)
df <- df_raw |>
  dplyr::filter(age %in% apc_age_groups)

# 检查一下 (应包含 <5 和 95 plus)
unique(df$age)

# 4. 定义绘图用的 Age Level (用于后续模型画图，GBDapc_ie输出后通常会自动转为标准格式)
# 这一步只用于最后的 ggplot 排序，不影响数据筛选
plot_age_levels <- c("0 to 4", "5 to 9", "10 to 14", "15 to 19",
                     "20 to 24", "25 to 29", "30 to 34", "35 to 39",
                     "40 to 44", "45 to 49", "50 to 54", "55 to 59",
                     "60 to 64", "65 to 69", "70 to 74", "75 to 79",
                     "80 to 84", "85 to 89", "90 to 94", "95 to 99")


# ==============================================================================
# PART 1: Incidence 建模分析
# ==============================================================================
# 1.1 提取数据
df_inc <- df |> dplyr::filter(measure == "Incidence")

# 1.2 交互模型 (Interaction)
apc1 <- GBDapc_interact(data=df_inc, startyear=1992, endyear=2021)

# 1.3 绘图展示 (Incidence)
inc_ap <- ggapc_interaction(data=apc1, type="age_period", CI=T, location_name="Asia", measure_name="Incidence", cause_name="Tetanus", rei_name=NULL, sex_name="Both", line_size=1)
inc_ac <- ggapc_interaction(data=apc1, type="age_cohort", CI=T, location_name="Asia", measure_name="Incidence", cause_name="Tetanus", rei_name=NULL, sex_name="Both", line_size=1)
inc_pc <- ggapc_interaction(data=apc1, type="period_cohort", CI=T, location_name="Asia", measure_name="Incidence", cause_name="Tetanus", rei_name=NULL, sex_name="Both", line_size=1)

# 拼图
inc_ap + inc_ac + inc_pc + plot_annotation(tag_levels = "I") + plot_layout(ncol = 1)

# 1.4 导出表格 (Incidence)
write.csv(apcinteract_table(data=apc1, type="age_period", CI=T, digits=2, location_name="Asia", measure_name="Incidence", cause_name="Tetanus", rei_name=NULL, sex_name="Both"), "table1_incidence.csv")
write.csv(apcinteract_table(data=apc1, type="age_cohort", CI=T, digits=2, location_name="Asia", measure_name="Incidence", cause_name="Tetanus", rei_name=NULL, sex_name="Both"), "table2_incidence.csv")
write.csv(apcinteract_table(data=apc1, type="period_cohort", CI=T, digits=2, location_name="Asia", measure_name="Incidence", cause_name="Tetanus", rei_name=NULL, sex_name="Both"), "table3_incidence.csv")

# 1.5 Global IE 建模 (Incidence)
apc_ie_inc <- GBDapc_ie(data=df_inc, startage=0, endage=95, startyear=1992, endyear=2021, measure_name="Incidence", cause_name="Tetanus", sex_name="Both", location_name="Asia", rei_name=NULL)

# 1.6 处理绘图数据 (Incidence)
model_inc <- apc_ie_inc$APC %>%
  mutate(label_fix = case_when(
    apc_name == "Age"    ~ factor(label, levels = plot_age_levels), # 对应模型输出的标签
    apc_name == "Cohort" ~ factor(label, levels = unique(label[apc_name=="Cohort"])),
    apc_name == "Period" ~ factor(label, levels = unique(label[apc_name=="Period"]))
  ))

# Coef 图
ggplot(data=model_inc, aes(x=label_fix, y=coef, group=apc_name)) +
  geom_point(aes(fill=apc_name), shape=21) + geom_line() +
  facet_wrap(vars(apc_name), scales="free_x") +
  theme(axis.text.x = element_text(angle=45, vjust=1, hjust=1)) 

# RR 图
ggplot(data=model_inc, aes(x=label_fix, y=RR, group=apc_name)) +
  geom_point(aes(fill=apc_name), shape=21) + geom_line() +
  facet_wrap(vars(apc_name), scales="free_x") +
  theme(axis.text.x = element_text(angle=45, vjust=1, hjust=1)) 


# ==============================================================================
# PART 2: Deaths 建模分析 (同理复制)
# ==============================================================================
# 2.1 提取数据
df_death <- df |> dplyr::filter(measure == "Deaths")

# 2.2 交互模型
apc2 <- GBDapc_interact(data=df_death, startyear=1992, endyear=2021)

# 2.3 绘图展示 (Deaths)
death_ap <- ggapc_interaction(data=apc2, type="age_period", CI=T, location_name="Asia", measure_name="Deaths", cause_name="Tetanus", rei_name=NULL, sex_name="Both", line_size=1)
death_ac <- ggapc_interaction(data=apc2, type="age_cohort", CI=T, location_name="Asia", measure_name="Deaths", cause_name="Tetanus", rei_name=NULL, sex_name="Both", line_size=1)
death_pc <- ggapc_interaction(data=apc2, type="period_cohort", CI=T, location_name="Asia", measure_name="Deaths", cause_name="Tetanus", rei_name=NULL, sex_name="Both", line_size=1)

# 拼图
death_ap + death_ac + death_pc + plot_annotation(tag_levels = "I") + plot_layout(ncol = 1)

# 2.4 导出表格 (Deaths)
write.csv(apcinteract_table(data=apc2, type="age_period", CI=T, digits=2, location_name="Asia", measure_name="Deaths", cause_name="Tetanus", rei_name=NULL, sex_name="Both"), "table1_deaths.csv")
write.csv(apcinteract_table(data=apc2, type="age_cohort", CI=T, digits=2, location_name="Asia", measure_name="Deaths", cause_name="Tetanus", rei_name=NULL, sex_name="Both"), "table2_deaths.csv")
write.csv(apcinteract_table(data=apc2, type="period_cohort", CI=T, digits=2, location_name="Asia", measure_name="Deaths", cause_name="Tetanus", rei_name=NULL, sex_name="Both"), "table3_deaths.csv")

# 2.5 Global IE 建模 (Deaths)
apc_ie_death <- GBDapc_ie(data=df_death, startage=0, endage=95, startyear=1992, endyear=2021, measure_name="Deaths", cause_name="Tetanus", sex_name="Both", location_name="Asia", rei_name=NULL)

# 2.6 处理绘图数据 (Deaths)
model_death <- apc_ie_death$APC %>%
  mutate(label_fix = case_when(
    apc_name == "Age"    ~ factor(label, levels = plot_age_levels),
    apc_name == "Cohort" ~ factor(label, levels = unique(label[apc_name=="Cohort"])),
    apc_name == "Period" ~ factor(label, levels = unique(label[apc_name=="Period"]))
  ))

# Coef 图
ggplot(data=model_death, aes(x=label_fix, y=coef, group=apc_name)) +
  geom_point(aes(fill=apc_name), shape=21) + geom_line() +
  facet_wrap(vars(apc_name), scales="free_x") +
  theme(axis.text.x = element_text(angle=45, vjust=1, hjust=1))

# RR 图
ggplot(data=model_death, aes(x=label_fix, y=RR, group=apc_name)) +
  geom_point(aes(fill=apc_name), shape=21) + geom_line() +
  facet_wrap(vars(apc_name), scales="free_x") +
  theme(axis.text.x = element_text(angle=45, vjust=1, hjust=1)) 


# ==============================================================================
# DALYs 建模分析 (标准版)
# ==============================================================================

# 1. 定义需要的年龄分组 (严格对应你提供列表)
apc_age_groups <- c("<5","5 to 9","10 to 14","15 to 19","20 to 24","25 to 29",
                    "30 to 34","35 to 39","40 to 44","45 to 49","50 to 54",
                    "55 to 59","60 to 64","65 to 69","70 to 74","75 to 79",
                    "80 to 84","85 to 89","90 to 94","95 plus")

# 2. 筛选数据 (同时筛选年龄 和 DALYs 指标)
# 使用精确匹配，不使用 grepl
df_daly <- df |>
  dplyr::filter(age %in% apc_age_groups) |>
  dplyr::filter(measure == "DALYs (Disability-Adjusted Life Years)")

# 检查一下 (确保有数据)
unique(df_daly$age)
unique(df_daly$measure)

# 3. 运行交互模型 (Interaction)
apc3 <- GBDapc_interact(
  data = df_daly,
  startyear = 1992,
  endyear = 2021
)

# 4. 绘图展示 Interaction (Age-Period / Age-Cohort / Period-Cohort)
daly_ap <- ggapc_interaction(
  data = apc3,
  type = "age_period",
  CI = T,
  location_name = "Asia",
  measure_name = "DALYs (Disability-Adjusted Life Years)",
  cause_name = "Tetanus",
  rei_name = NULL,
  sex_name = "Both",
  line_size = 1
)

daly_ac <- ggapc_interaction(
  data = apc3,
  type = "age_cohort",
  CI = T,
  location_name = "Asia",
  measure_name = "DALYs (Disability-Adjusted Life Years)",
  cause_name = "Tetanus",
  rei_name = NULL,
  sex_name = "Both",
  line_size = 1
)

daly_pc  <- ggapc_interaction(
  data = apc3,
  type = "period_cohort",
  CI = T,
  location_name = "Asia",
  measure_name = "DALYs (Disability-Adjusted Life Years)",
  cause_name = "Tetanus",
  rei_name = NULL,
  sex_name = "Both",
  line_size = 1
)

# 组合展示
library(patchwork)
daly_ap + daly_ac + daly_pc +
  plot_annotation(tag_levels = "I")+
  plot_layout(ncol = 1)


# 5. 绘制表格并导出
table1_daly <- apcinteract_table(
  data = apc3,
  type = "age_period",
  CI = T,
  digits = 2,
  location_name = "Asia",
  measure_name = "DALYs (Disability-Adjusted Life Years)",
  cause_name = "Tetanus",
  rei_name = NULL,
  sex_name = "Both"
)

table2_daly <- apcinteract_table(
  data = apc3,
  type = "age_cohort",
  CI = T,
  digits = 2,
  location_name = "Asia",
  measure_name = "DALYs (Disability-Adjusted Life Years)",
  cause_name = "Tetanus",
  rei_name = NULL,
  sex_name = "Both"
)

table3_daly <- apcinteract_table(
  data = apc3,
  type = "period_cohort",
  CI = T,
  digits = 2,
  location_name = "Asia",
  measure_name = "DALYs (Disability-Adjusted Life Years)",
  cause_name = "Tetanus",
  rei_name = NULL,
  sex_name = "Both"
)

write.csv(table1_daly, "table1_DALYs.csv")
write.csv(table2_daly, "table2_DALYs.csv")
write.csv(table3_daly, "table3_DALYs.csv")


# 6. 用 Global 数据进行 IE 建模
apc_ie_daly <- GBDapc_ie(
  data = df_daly,
  startage = 0,
  endage = 95,
  startyear = 1992,
  endyear = 2021,
  measure_name = "DALYs (Disability-Adjusted Life Years)",
  cause_name = "Tetanus",
  sex_name = "Both",
  location_name = "Asia",
  rei_name = NULL
)

# 7. 写出模型总体结果
model_daly <- apc_ie_daly$APC
write.csv(model_daly, "DALYs_apc_ie_model.csv")

# 写出 age\period\cohort 的 effect
write.csv(apc_ie_daly$Age_effect, "DALYs_apc_ie_age_effect.csv")
write.csv(apc_ie_daly$Period_effect, "DALYs_apc_ie_period_effect.csv")
write.csv(apc_ie_daly$Cohort_effect, "DALYs_apc_ie_cohort_effect.csv")


# 8. 解决了显示顺序之后的各个变量的系数 coef 图 ------------------------------------------

model_daly <- apc_ie_daly$APC
# 定义 Age 顺序
age_levels <- c("0 to 4", "5 to 9", "10 to 14", "15 to 19",
                "20 to 24", "25 to 29", "30 to 34", "35 to 39",
                "40 to 44", "45 to 49", "50 to 54", "55 to 59",
                "60 to 64", "65 to 69", "70 to 74", "75 to 79",
                "80 to 84", "85 to 89", "90 to 94", "95 to 99")

# 分别处理 Age / Cohort / Period
model_daly <- model_daly %>%
  mutate(label_fix = case_when(
    apc_name == "Age"    ~ factor(label, levels = age_levels),
    apc_name == "Cohort" ~ factor(label, levels = unique(label[apc_name=="Cohort"])),
    apc_name == "Period" ~ factor(label, levels = unique(label[apc_name=="Period"]))
  ))

# 绘图 Coef
ggplot(data=model_daly, aes(x=label_fix, y=coef, group=apc_name)) +
  geom_point(aes(fill=apc_name), shape=21) +
  geom_line() +
  facet_wrap(vars(apc_name), scales="free_x") +
  theme(axis.text.x = element_text(angle=45, vjust=1, hjust=1))


# 9. RR 图 ---------------------------------------------------------------------

# 绘图 RR
ggplot(data=model_daly, aes(x=label_fix, y=RR, group=apc_name)) +
  geom_point(aes(fill=apc_name), shape=21) +
  geom_line() +
  facet_wrap(vars(apc_name), scales="free_x") +
  theme(axis.text.x = element_text(angle=45, vjust=1, hjust=1))


# 合并图像的部分 -----------------------------------------------------------------

# ==============================================================================
# 最终的 2x3 矩阵拼图模块 - 修复版 (Final 2x3 Matrix Assembly Module - Fixed)
# ==============================================================================
library(ggplot2)
library(patchwork)
library(dplyr)

# 核心修复：定义一个安全的 breaks 函数，防止空向量报错 
# (Core fix: Define a safe breaks function to prevent empty vector errors)
safe_breaks <- function(x) {
  if (length(x) < 2) return(x) # 如果长度小于2，直接返回原值，不执行 seq
  x[seq(1, length(x), by = 2)]
}

# ------------------------------------------------------------------------------
# 1. 第一行描述性曲线图 (First row descriptive curves)
# ------------------------------------------------------------------------------

# Panel A (Age): 仅旋转标签
inc_ap_fixed <- inc_ap + 
  theme(axis.text.x = element_text(angle = 45, hjust = 1, size = 8, color = "black"))

# Panel B & C (Cohort): 应用安全的标签过滤函数
inc_ac_fixed <- inc_ac + 
  scale_x_discrete(breaks = safe_breaks) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1, size = 8, color = "black"))

inc_pc_fixed <- inc_pc + 
  scale_x_discrete(breaks = safe_breaks) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1, size = 8, color = "black"))


# ------------------------------------------------------------------------------
# 2. 第二行 RR 模型结果图 (Second row RR model plots)
# ------------------------------------------------------------------------------

# Panel D: Age Effect RR
rr_age <- ggplot(data = model_inc %>% filter(apc_name == "Age"), aes(x = label_fix, y = RR)) +
  geom_point(fill = "#F8766D", shape = 21, size = 2.5, color = "black") + 
  geom_line(group = 1, color = "#F8766D", linewidth = 0.8) +
  labs(x = "Age", y = "Relative Risk (RR)") +
  theme_bw() + 
  theme(
    axis.text.x = element_text(angle = 45, vjust = 1, hjust = 1, color = "black", size = 8),
    axis.text.y = element_text(color = "black"),
    panel.grid.minor = element_blank(),
    plot.margin = margin(t = 10, r = 10, b = 10, l = 10)
  )

# Panel E: Period Effect RR
rr_period <- ggplot(data = model_inc %>% filter(apc_name == "Period"), aes(x = label_fix, y = RR)) +
  geom_point(fill = "#00BA38", shape = 21, size = 2.5, color = "black") + 
  geom_line(group = 1, color = "#00BA38", linewidth = 0.8) +
  labs(x = "Period", y = "Relative Risk (RR)") +
  theme_bw() +
  theme(
    axis.text.x = element_text(angle = 45, vjust = 1, hjust = 1, color = "black", size = 8),
    axis.text.y = element_text(color = "black"),
    panel.grid.minor = element_blank(),
    plot.margin = margin(t = 10, r = 10, b = 10, l = 10)
  )

# Panel F: Cohort Effect RR - 同样应用安全过滤函数
rr_cohort <- ggplot(data = model_inc %>% filter(apc_name == "Cohort"), aes(x = label_fix, y = RR)) +
  geom_point(fill = "#619CFF", shape = 21, size = 2.5, color = "black") + 
  geom_line(group = 1, color = "#619CFF", linewidth = 0.8) +
  labs(x = "Birth cohort", y = "Relative Risk (RR)") +
  scale_x_discrete(breaks = safe_breaks) + 
  theme_bw() +
  theme(
    axis.text.x = element_text(angle = 45, vjust = 1, hjust = 1, color = "black", size = 8),
    axis.text.y = element_text(color = "black"),
    panel.grid.minor = element_blank(),
    plot.margin = margin(t = 10, r = 10, b = 10, l = 10)
  )

# ------------------------------------------------------------------------------
# 3. 终极组合：2行 × 3列，统一图例 (Final Assembly: 2x3, unified legend)
# ------------------------------------------------------------------------------

final_combined_figure <- (inc_ap_fixed | inc_ac_fixed | inc_pc_fixed) / 
  (rr_age | rr_period | rr_cohort) +
  plot_annotation(tag_levels = 'A') + 
  plot_layout(guides = 'collect') & 
  theme(
    plot.tag = element_text(size = 14, face = "bold"),
    legend.position = "right", 
    legend.box.margin = margin(l = 10)
  )

# 显示图片 (Display the plot)
print(final_combined_figure)

# 导出图片 (Export the plot)
ggsave("Figure2_Merged_Incidence_APC_Final.tif", plot = final_combined_figure, width = 18, height = 10, dpi = 300, compression = "lzw")



# 优化版1 --------------------------------------------------------------------

library(ggplot2)
library(patchwork)
library(dplyr)

# ------------------------------------------------------------------------------
# STEP 1: 基础主题设置 (Base Theme Setup)
# 针对 3x2 布局的极限空间优化
# ------------------------------------------------------------------------------
clean_theme <- theme_bw() + 
  theme(
    # 字体缩小至6.5，并倾斜45度，确保即便在半宽状态下也不会重叠
    axis.text.x = element_text(size = 6.5, angle = 45, hjust = 1, vjust = 1), 
    axis.text.y = element_text(size = 8),
    axis.title = element_text(size = 10, face = "bold"),
    legend.title = element_text(size = 9, face = "bold"),
    legend.text = element_text(size = 7),
    legend.position = "right",
    legend.key.size = unit(0.35, "cm"), # 稍微压缩图例色块，节省纵向空间
    plot.margin = margin(t = 5, r = 5, b = 5, l = 5) # 压缩各子图边缘留白
  )

# ------------------------------------------------------------------------------
# STEP 2: 左侧发生率图 (Left Column: Interaction Plots)
# 针对性处理图例：A和E保持单列，仅C采用双列
# ------------------------------------------------------------------------------
# A图：默认单列
inc_ap_clean <- inc_ap + clean_theme 

# C图：由于年龄段多，强制使用双列图例
two_col_legend <- guides(
  color = guide_legend(ncol = 2), 
  fill = guide_legend(ncol = 2),
  shape = guide_legend(ncol = 2)
)
inc_ac_clean <- inc_ac + clean_theme + two_col_legend

# E图：默认单列
inc_pc_clean <- inc_pc + clean_theme 


# ------------------------------------------------------------------------------
# STEP 3: 右侧RR模型图 (Right Column: RR Plots)
# ------------------------------------------------------------------------------
df_rr_age <- model_inc %>% filter(apc_name == "Age")
df_rr_period <- model_inc %>% filter(apc_name == "Period")
df_rr_cohort <- model_inc %>% filter(apc_name == "Cohort")

plot_rr <- function(data, x_label, point_color) {
  ggplot(data, aes(x = label_fix, y = RR, group = 1)) +
    geom_line(color = "black", linewidth = 0.7) +
    geom_point(fill = point_color, shape = 21, size = 1.8) + 
    labs(x = x_label, y = "Relative Risk (RR)") +
    clean_theme + 
    theme(legend.position = "none") # RR图不需要图例
}

rr_age_plot <- plot_rr(df_rr_age, "Age Group", "#4A90E2")
rr_period_plot <- plot_rr(df_rr_period, "Period", "#50E3C2")
rr_cohort_plot <- plot_rr(df_rr_cohort, "Birth Cohort", "#B8E986")


# ------------------------------------------------------------------------------
# STEP 4: 重新组合为 3x2 对称矩阵布局 (Combine into a 3x2 Matrix Layout)
# ------------------------------------------------------------------------------
# 使用标准的分隔符： | 表示水平并排， / 表示垂直换行
combined_plot <- (inc_ap_clean | rr_age_plot) /
  (inc_ac_clean | rr_period_plot) /
  (inc_pc_clean | rr_cohort_plot) +
  plot_annotation(tag_levels = 'A') &
  theme(plot.tag = element_text(size = 14, face = 'bold'))

# ------------------------------------------------------------------------------
# STEP 5: 导出PDF (Export)
# 总宽度保持17cm(标准满版宽度)，高度设为24cm以保证各模块均匀分布
# ------------------------------------------------------------------------------
ggsave("Figure2_Combined_Incidence_SCI_V3.pdf", combined_plot, 
       width = 17, height = 24, units = "cm", dpi = 300)




# 优化版本2 2*3-------------------------------------------------------------------

# 加载必要的 R 包 (Load necessary R packages)
library(ggplot2)
library(patchwork)
library(dplyr)

# ==============================================================================
# STEP 1: 基础主题与坐标轴标签函数设置 
# (Base Theme and Axis Label Function Setup)
# ==============================================================================

# 定义统一的纯净学术主题，专门针对多面板排版优化
# (Define a unified clean academic theme, specifically optimized for multi-panel layout)
clean_theme <- theme_bw() + 
  theme(
    # 缩小 X 轴字体并倾斜 45 度以防重叠 (Shrink X-axis font and tilt 45 degrees to prevent overlap)
    axis.text.x = element_text(size = 6.5, angle = 45, hjust = 1, vjust = 1), 
    axis.text.y = element_text(size = 8),
    axis.title = element_text(size = 10, face = "bold"),
    legend.title = element_text(size = 9, face = "bold"),
    legend.text = element_text(size = 7),
    legend.position = "right",
    legend.key.size = unit(0.35, "cm"), # 稍微压缩图例色块 (Slightly compress legend keys)
    plot.margin = margin(t = 5, r = 5, b = 5, l = 5) # 压缩边缘留白 (Compress margin white space)
  )

# 定义安全版本的跳过标签函数，防止 ggplot2 内部测试时报错
# (Define a safe version of the skip label function to prevent errors during ggplot2 internal testing)
skip_labels <- function(x) {
  if (length(x) < 1) return(x)  # 如果向量为空，直接返回 (If vector is empty, return directly)
  x[seq(1, length(x), by = 2)]  # 隔一删一 (Skip every other label)
}

# ==============================================================================
# STEP 2: 格式化左侧发生率交互图 
# (Format Left Column: Incidence Interaction Plots)
# ==============================================================================

# A 图：年龄-时期交互，默认单列图例 
# (Panel A: Age-Period interaction, default single-column legend)
inc_ap_clean <- inc_ap + clean_theme 

# C 图：年龄-队列交互，由于年龄段多，强制使用双列图例节省空间
# (Panel C: Age-Cohort interaction, force two-column legend to save space due to many age groups)
two_col_legend <- guides(
  color = guide_legend(ncol = 2), 
  fill = guide_legend(ncol = 2),
  shape = guide_legend(ncol = 2)
)
inc_ac_clean <- inc_ac + clean_theme + two_col_legend

# E 图：时期-队列交互，应用“隔一个显示”的标签策略清理拥挤的出生队列 X 轴
# (Panel E: Period-Cohort interaction, apply "skip every other" strategy to clean the crowded birth cohort X-axis)
inc_pc_clean <- inc_pc + clean_theme + 
  scale_x_discrete(breaks = skip_labels)


# ==============================================================================
# STEP 3: 提取数据并格式化右侧 RR 模型图 
# (Extract Data and Format Right Column: RR Model Plots)
# ==============================================================================

# 从您的全局 IE 模型中提取子集 (Extract subsets from your Global IE model)
df_rr_age <- model_inc %>% filter(apc_name == "Age")
df_rr_period <- model_inc %>% filter(apc_name == "Period")
df_rr_cohort <- model_inc %>% filter(apc_name == "Cohort")

# 定义标准 RR 绘图函数 (Define standard RR plotting function)
plot_rr <- function(data, x_label, point_color) {
  ggplot(data, aes(x = label_fix, y = RR, group = 1)) +
    geom_line(color = "black", linewidth = 0.7) +
    geom_point(fill = point_color, shape = 21, size = 1.8) + 
    labs(x = x_label, y = "Relative Risk (RR)") +
    clean_theme + 
    theme(legend.position = "none") # RR图不需要图例 (RR plots do not need legends)
}

# 专门为 Cohort (F图) 创建带有跳跃标签的绘图函数
# (Specific plotting function for Cohort (Panel F) with skipped labels)
plot_rr_cohort <- function(data, x_label, point_color) {
  ggplot(data, aes(x = label_fix, y = RR, group = 1)) +
    geom_line(color = "black", linewidth = 0.7) +
    geom_point(fill = point_color, shape = 21, size = 1.8) + 
    labs(x = x_label, y = "Relative Risk (RR)") +
    clean_theme + 
    theme(legend.position = "none") +
    scale_x_discrete(breaks = skip_labels) # 核心修改：隔一删一标签 (Key modification: decimate labels)
}

# 生成 B、D、F 图 (Generate Panels B, D, F)
rr_age_plot <- plot_rr(df_rr_age, "Age Group", "#4A90E2")
rr_period_plot <- plot_rr(df_rr_period, "Period", "#50E3C2")
rr_cohort_plot <- plot_rr_cohort(df_rr_cohort, "Birth Cohort", "#B8E986")


# ==============================================================================
# STEP 4: 拼接组合为 3x2 对称矩阵布局 
# (Combine into a 3x2 Symmetrical Matrix Layout)
# ==============================================================================

# 使用 patchwork 语法：| 表示水平并排，/ 表示垂直换行
# (Using patchwork syntax: | for horizontal alignment, / for vertical line break)
combined_plot <- (inc_ap_clean | rr_age_plot) /
  (inc_ac_clean | rr_period_plot) /
  (inc_pc_clean | rr_cohort_plot) +
  plot_annotation(tag_levels = 'A') & # 自动添加 A-F 标签 (Auto-add A-F tags)
  theme(plot.tag = element_text(size = 14, face = 'bold'))


# ==============================================================================
# STEP 5: 导出为高分辨率出版级 PDF 
# (Export to High-Resolution Publication-Grade PDF)
# ==============================================================================

# 核心修改：宽度保持17cm，高度压缩到17.5cm，使图像呈现标准的长条矩形
# (Key Modification: Keep width at 17cm, compress height to 17.5cm for standard rectangular shapes)
ggsave("Figure2_Combined_Incidence_SCI_Final.pdf", combined_plot, 
       width = 17, height = 17.5, units = "cm", dpi = 300)



# 优化版4 --------------------------------------------------------------------

# 加载必要的 R 包 (Load necessary R packages)
library(ggplot2)
library(patchwork)
library(dplyr)

# ==============================================================================
# STEP 1: 基础主题与坐标轴标签函数设置 
# (Base Theme and Axis Label Function Setup)
# ==============================================================================
clean_theme <- theme_bw() + 
  theme(
    axis.text.x = element_text(size = 6.5, angle = 45, hjust = 1, vjust = 1), 
    axis.text.y = element_text(size = 8),
    axis.title = element_text(size = 10, face = "bold"),
    legend.title = element_text(size = 9, face = "bold"),
    legend.text = element_text(size = 7),
    legend.position = "right",
    legend.key.size = unit(0.35, "cm"), 
    plot.margin = margin(t = 5, r = 5, b = 5, l = 5) 
  )

# 安全版本的跳过标签函数 (Safe version of the skip label function)
skip_labels <- function(x) {
  if (length(x) < 1) return(x)  
  x[seq(1, length(x), by = 2)]  
}

# ==============================================================================
# STEP 2: 格式化左侧发生率交互图 (修复 E 图空白问题)
# (Format Left Column: Incidence Interaction Plots - Fixed Panel E blank issue)
# ==============================================================================
inc_ap_clean <- inc_ap + clean_theme 

two_col_legend <- guides(
  color = guide_legend(ncol = 2), 
  fill = guide_legend(ncol = 2),
  shape = guide_legend(ncol = 2)
)
inc_ac_clean <- inc_ac + clean_theme + two_col_legend

# 修复：移除 scale_x_discrete，不对 easyGBDR 原生图层强行修改，使其恢复显示
# (Fix: Removed scale_x_discrete to avoid forcing changes on the native easyGBDR layer, restoring its display)
inc_pc_clean <- inc_pc + clean_theme 


# ==============================================================================
# STEP 3: 提取数据并格式化右侧 RR 模型图 (仅对 F 图进行抽样)
# (Extract Data and Format Right Column - Decimation only on Panel F)
# ==============================================================================
df_rr_age <- model_inc %>% filter(apc_name == "Age")
df_rr_period <- model_inc %>% filter(apc_name == "Period")
df_rr_cohort <- model_inc %>% filter(apc_name == "Cohort")

plot_rr <- function(data, x_label, point_color) {
  ggplot(data, aes(x = label_fix, y = RR, group = 1)) +
    geom_line(color = "black", linewidth = 0.7) +
    geom_point(fill = point_color, shape = 21, size = 1.8) + 
    labs(x = x_label, y = "Relative Risk (RR)") +
    clean_theme + 
    theme(legend.position = "none") 
}

# F图专属函数：带隔一删一标签 (Panel F exclusive function: with skip labels)
plot_rr_cohort <- function(data, x_label, point_color) {
  ggplot(data, aes(x = label_fix, y = RR, group = 1)) +
    geom_line(color = "black", linewidth = 0.7) +
    geom_point(fill = point_color, shape = 21, size = 1.8) + 
    labs(x = x_label, y = "Relative Risk (RR)") +
    clean_theme + 
    theme(legend.position = "none") +
    scale_x_discrete(breaks = skip_labels) # 仅在这里精简 X 轴 (Only decimate X-axis here)
}

rr_age_plot <- plot_rr(df_rr_age, "Age Group", "#4A90E2")
rr_period_plot <- plot_rr(df_rr_period, "Period", "#50E3C2")
rr_cohort_plot <- plot_rr_cohort(df_rr_cohort, "Birth Cohort", "#B8E986")


# ==============================================================================
# STEP 4 & 5: 拼接并导出 PDF
# (Combine and Export to PDF)
# ==============================================================================
combined_plot <- (inc_ap_clean | rr_age_plot) /
  (inc_ac_clean | rr_period_plot) /
  (inc_pc_clean | rr_cohort_plot) +
  plot_annotation(tag_levels = 'A') & 
  theme(plot.tag = element_text(size = 14, face = 'bold'))

ggsave("Figure2_Combined_Incidence_SCI_Final_Fixed.pdf", combined_plot, 
       width = 17, height = 17.5, units = "cm", dpi = 300)



# 小优化：去掉不必要的字符 ------------------------------------------------------------

# 加载必要的 R 包 (Load necessary R packages)
library(ggplot2)
library(patchwork)
library(dplyr)

# ==============================================================================
# STEP 1: 基础主题与坐标轴标签函数设置 
# (Base Theme and Axis Label Function Setup)
# ==============================================================================
clean_theme <- theme_bw() + 
  theme(
    axis.text.x = element_text(size = 6.5, angle = 45, hjust = 1, vjust = 1), 
    axis.text.y = element_text(size = 8),
    axis.title = element_text(size = 10, face = "bold"),
    legend.title = element_text(size = 9, face = "bold"),
    legend.text = element_text(size = 7),
    legend.position = "right",
    legend.key.size = unit(0.35, "cm"), 
    plot.margin = margin(t = 5, r = 5, b = 5, l = 5) 
  )

# 安全版本的跳过标签函数 (Safe version of the skip label function)
skip_labels <- function(x) {
  if (length(x) < 1) return(x)  
  x[seq(1, length(x), by = 2)]  
}

# ==============================================================================
# STEP 2: 格式化左侧发生率交互图 
# (Format Left Column: Incidence Interaction Plots)
# ==============================================================================
inc_ap_clean <- inc_ap + clean_theme 

two_col_legend <- guides(
  color = guide_legend(ncol = 2), 
  fill = guide_legend(ncol = 2),
  shape = guide_legend(ncol = 2)
)

# 【修改点 1】: 强制修改 C 图的 Y 轴标签，使其与 A、E 图保持绝对一致
# [Modification 1]: Forcefully modify Panel C's Y-axis label to be strictly consistent with Panels A and E
inc_ac_clean <- inc_ac + clean_theme + two_col_legend +
  labs(y = "Rate (per 100,000)") 

inc_pc_clean <- inc_pc + clean_theme 


# ==============================================================================
# STEP 3: 提取数据并格式化右侧 RR 模型图 
# (Extract Data and Format Right Column: RR Model Plots)
# ==============================================================================
df_rr_age <- model_inc %>% filter(apc_name == "Age")
df_rr_period <- model_inc %>% filter(apc_name == "Period")
df_rr_cohort <- model_inc %>% filter(apc_name == "Cohort")

plot_rr <- function(data, x_label, point_color) {
  ggplot(data, aes(x = label_fix, y = RR, group = 1)) +
    geom_line(color = "black", linewidth = 0.7) +
    geom_point(fill = point_color, shape = 21, size = 1.8) + 
    # 【修改点 2】: 移除 (RR)，仅保留 Relative Risk
    # [Modification 2]: Remove (RR), keep only Relative Risk
    labs(x = x_label, y = "Relative Risk") +
    clean_theme + 
    theme(legend.position = "none") 
}

plot_rr_cohort <- function(data, x_label, point_color) {
  ggplot(data, aes(x = label_fix, y = RR, group = 1)) +
    geom_line(color = "black", linewidth = 0.7) +
    geom_point(fill = point_color, shape = 21, size = 1.8) + 
    # 【修改点 2】: 移除 (RR)
    # [Modification 2]: Remove (RR)
    labs(x = x_label, y = "Relative Risk") +
    clean_theme + 
    theme(legend.position = "none") +
    scale_x_discrete(breaks = skip_labels) 
}

# 【修改点 3】: 将 B 图的 X 轴标签从 "Age Group" 改为 "Age"
# [Modification 3]: Changed Panel B's X-axis label from "Age Group" to "Age"
rr_age_plot <- plot_rr(df_rr_age, "Age", "#4A90E2")
rr_period_plot <- plot_rr(df_rr_period, "Period", "#50E3C2")
rr_cohort_plot <- plot_rr_cohort(df_rr_cohort, "Birth Cohort", "#B8E986")


# ==============================================================================
# STEP 4 & 5: 拼接并导出 PDF
# (Combine and Export to PDF)
# ==============================================================================
combined_plot <- (inc_ap_clean | rr_age_plot) /
  (inc_ac_clean | rr_period_plot) /
  (inc_pc_clean | rr_cohort_plot) +
  plot_annotation(tag_levels = 'A') & 
  theme(plot.tag = element_text(size = 14, face = 'bold'))

ggsave("Figure2_Combined_Incidence_SCI_Final_Polished.pdf", combined_plot, 
       width = 17, height = 17.5, units = "cm", dpi = 300)

