library(readxl)
library(sf)
library(rnaturalearth)
library(rnaturalearthdata)
library(tidyverse)
library(gghalves)
library(ggdist)      # for half_violin + slab
library(ggpubr)      # for stat_compare_means()
library(scales)
library(tidyverse)
library(patchwork)

world <- ne_countries(scale = "medium", returnclass = "sf")
setwd("D:/Research/GlobalClimatePerception/内容一/内容一")

#### fig1a 感知/行动全球变化（柱状图） ####
yzx <-read_excel("行动意愿预测值.xlsx")
pop <- read.csv("人口数据.csv") %>%
  gather(key = Year, value = pop, -code) %>%
  mutate(Year = str_remove(string = Year, pattern = "X")) %>%
  mutate(Year = as.integer(Year))
yzx<-left_join(yzx,pop_long,by=c("code"="code","Year"="Year"))
income<-read_excel("收入分组.xlsx")
income_long <- income %>%
  pivot_longer(
    cols      = c(`2010`, `2020`),  # 原来的 2010、2020 两列
    names_to  = "Year",             # 新的“年份”变量
    values_to = "income_group"      # 新的“数值”变量
  ) %>%
  mutate(
    Year = as.integer(Year)         # 把字符型年份转成数值型
  )
income_long <- income_long %>%
  mutate(
    income_group = case_when(
      income_group == "L"~"Low",
      income_group == "LM"~"Middle-Low",
      income_group == "UM"~"Middle-High",
      income_group == "H"~"High",
      TRUE                                    ~ income_group
    )
  )
yzx<-left_join(yzx,income_long,by=c("code","Year"))
yzx$pop1<-yzx$严重性*yzx$pop
write_xlsx(yzx,"df_risk_year.xlsx")
world_attrs <- select(world, adm0_a3, continent)
yzx<-left_join(yzx,world_attrs,by=c("code"="adm0_a3"))
yzx$严重性<-as.numeric(yzx$严重性)
yzx_plot <- yzx %>%
  filter(
    !is.na(Year),
    !is.na(`行动意愿`),
    !is.na(pop),
    !is.na(continent),
    continent != "Seven seas (open ocean)"
  ) %>%
  mutate(
    Year = factor(Year)
  )

df <- yzx_plot %>%
  mutate(Year = factor(Year))

# 加权均值
summ_mean <- df %>%
  group_by(Year) %>%
  summarise(
    sev_wmean = weighted.mean(`行动意愿`, pop, na.rm = TRUE),
    .groups = "drop"
  )

# 两组比较
my_comparisons <- list(c("2010", "2020"))

# ------------------------------------------------------------
# 绘图
# ------------------------------------------------------------
theme_climate <- function(base_size = 18) {
  theme_classic(base_size = base_size) +
    theme(
      axis.line = element_line(size = 0.5, colour = "grey40"),
      axis.ticks = element_line(size = 0.4, colour = "grey40"),
      axis.text = element_text(colour = "black"),
      plot.title = element_text(size = base_size + 4, face = "bold",
                                hjust = 0.5, colour = "black"),
      plot.subtitle = element_text(size = base_size, hjust = 0.5),
      panel.border = element_blank(),
      legend.position = "none",
      strip.background = element_blank(),
      strip.text = element_text(size = base_size, face = "bold")
    )
}
ggplot(df, aes(x = Year, y = `行动意愿`*100, fill = Year)) +
  stat_halfeye(
    adjust = 0.7, width = 0.6, .width = 0,
    justification = -0.3, point_colour = NA, slab_alpha = 0.25
  ) +
  
  geom_boxplot(
    width = 0.25,
    alpha = 0.25,
    outlier.shape = NA,
    colour = NA
  ) +
  
  geom_jitter(
    width = 0.10,
    alpha = 0.35,
    size = 1.3
  ) +
  
  geom_point(
    data = summ_mean,
    aes(x = Year, y = sev_wmean*100),
    shape = 17,
    size = 6,
    color = "#C0392B"
  ) +
  
  # ⭐ 加权均值显示百分比
  geom_text(
    data = summ_mean,
    aes(
      x = as.numeric(Year) + 0.23,
      y = sev_wmean*100,
      label = scales::percent(sev_wmean, accuracy = 1)
    ),
    hjust = 1.85,
    vjust = 0.5,
    size = 6
  ) +
  
  stat_compare_means(
    comparisons = my_comparisons,
    method = "wilcox.test",
    label = "p.signif",
    map_signif_level = TRUE,
    hide.ns = TRUE,
    bracket.size = 0.8,
    tip.length = 0.02,
    size = 7
  ) +
  
  scale_fill_manual(
    values = c("2010" = "#588CBF", "2020" = "#D85540")
  ) +
  
  # ⭐ y 轴改成百分比
  scale_y_continuous(limits = c(0,100)) +
  
  labs(
    x = "Year",
    y = "% willing to act"
  ) +
  theme_climate()

ggsave("D:/Research/GlobalClimatePerception/内容一/内容一/Figures/fig1b.png", dpi = 600, height = 4, width = 4)
  
#### fig1b 感知/行动全球变化（柱状图） ####
yzx <-read_excel("严重性预测值.xlsx")
pop <- read.csv("人口数据.csv") %>%
  gather(key = Year, value = pop, -code) %>%
  mutate(Year = str_remove(string = Year, pattern = "X")) %>%
  mutate(Year = as.integer(Year))
yzx<-left_join(yzx,pop,by=c("code"="code","Year"="Year"))

world_attrs <- select(world, adm0_a3, continent)
yzx<-left_join(yzx,world_attrs,by=c("code"="adm0_a3"))
yzx$严重性<-as.numeric(yzx$严重性)
yzx_plot <- yzx %>%
  filter(
    !is.na(Year),
    !is.na(`严重性`),
    !is.na(pop),
    !is.na(continent),
    continent != "Seven seas (open ocean)"
  ) %>%
  mutate(
    Year = factor(Year)
  )

df <- yzx_plot %>%
  mutate(Year = factor(Year))

# 加权均值
summ_mean <- df %>%
  group_by(Year) %>%
  summarise(
    sev_wmean = weighted.mean(`严重性`, pop, na.rm = TRUE),
    .groups = "drop"
  )

# 两组比较
my_comparisons <- list(c("2010", "2020"))

# ------------------------------------------------------------
# 绘图
# ------------------------------------------------------------
theme_climate <- function(base_size = 18) {
  theme_classic(base_size = base_size) +
    theme(
      axis.line = element_line(size = 0.5, colour = "grey40"),
      axis.ticks = element_line(size = 0.4, colour = "grey40"),
      axis.text = element_text(colour = "black"),
      plot.title = element_text(size = base_size + 4, face = "bold",
                                hjust = 0.5, colour = "black"),
      plot.subtitle = element_text(size = base_size, hjust = 0.5),
      panel.border = element_blank(),
      legend.position = "none",
      strip.background = element_blank(),
      strip.text = element_text(size = base_size, face = "bold")
    )
}

ggplot(df, aes(x = Year, y = `严重性`*100, fill = Year)) +
  stat_halfeye(
    adjust = 0.7, width = 0.6, .width = 0,
    justification = -0.3, point_colour = NA, slab_alpha = 0.25
  ) +
  
  geom_boxplot(
    width = 0.25,
    alpha = 0.25,
    outlier.shape = NA,
    colour = NA
  ) +
  
  geom_jitter(
    width = 0.10,
    alpha = 0.35,
    size = 1.3
  ) +
  
  geom_point(
    data = summ_mean,
    aes(x = Year, y = sev_wmean*100),
    shape = 17,
    size = 6,
    color = "#C0392B"
  ) +
  
  # ⭐ 加权均值显示百分比
  geom_text(
    data = summ_mean,
    aes(
      x = as.numeric(Year) + 0.23,
      y = sev_wmean*100,
      label = scales::percent(sev_wmean, accuracy = 1)
    ),
    hjust = 1.85,
    vjust = 0.5,
    size = 6
  ) +
  
  stat_compare_means(
    comparisons = my_comparisons,
    method = "wilcox.test",
    label = "p.signif",
    map_signif_level = TRUE,
    hide.ns = TRUE,
    bracket.size = 0.8,
    tip.length = 0.02,
    size = 7
  ) +
  
  scale_fill_manual(
    values = c("2010" = "#588CBF", "2020" = "#D85540")
  ) +
  
  # ⭐ y 轴改成百分比
  scale_y_continuous(limits = c(0,100)) +
  
  labs(
    x = "Year",
    y = "% see climate as dangerous"
  ) +
  theme_climate()

ggsave("D:/Research/GlobalClimatePerception/内容一/内容一/Figures/fig1a.png", dpi = 600, height = 4, width = 4)

###################### Fig1c #######################################################
da<-read_excel("行动意愿预测值.xlsx")

# ① world 里所有国家 × 2 年 → 形成完整面板
world_years <- world %>%
  st_drop_geometry() %>%
  select(adm0_a3, name) %>%
  mutate(dummy = 1) %>%
  full_join(data.frame(Year = c(2010, 2020), dummy = 1), by = "dummy") %>%
  select(-dummy)

# ② 与 da 数据合并（无数据国家保持）
world_plot <- world %>%
  left_join(world_years, by = c("adm0_a3", "name")) %>%
  left_join(da, by = c("adm0_a3"="code", "Year"="Year")) %>%
  mutate(
    data_available = !is.na(行动意愿),   # 是否有数据
    act_bin = cut(
      行动意愿,
      breaks = c(-Inf, 0.20, 0.25, 0.30, 0.35, 0.40,
                 0.45, 0.50, 0.55, 0.60, 0.65, 0.70, Inf),
      labels = c("<0.2","0.2–0.25","0.25–0.3","0.3–0.35","0.35–0.4",
                 "0.4–0.45","0.45–0.5","0.5–0.55","0.55–0.6","0.6–0.65",
                 "0.65–0.7",">0.7"),
      include.lowest = TRUE
    ),
    fill_col = ifelse(data_available, as.character(act_bin), "No data"),
    pattern_type = ifelse(data_available, "none", "stripe")
  )

world_plot2 <- world_plot %>% filter(adm0_a3 != "ATA")

world_bbox <- st_as_sfc(st_bbox(world_plot2))

ggplot() +
  # 国家填色
  geom_sf(
    data = world_plot2,
    aes(fill = 行动意愿),
    color = "black", linewidth = 0.3
  ) +
  # 整体外框
  geom_sf(
    data = world_bbox,
    fill = NA,
    color = "black",
    linewidth = 0.3
  ) +
  scale_fill_gradientn(
    name = "% willing to act",
    colours = c("#005a32","#238b45","#78c679","#d9f0a3","#fff7bc",
                "#fee391","#fec44f","#fe9929","#ef6548","#d73027",
                "#b2182b","#7f0000"),
    limits  = c(0.2, 0.7),
    oob     = scales::squish,
    breaks  = c(0.2, seq(0.25,0.65,0.05), 0.7),
    labels  = c("20","25","30","35","40",
                "45","50","55","60","65","70"),
    na.value = "grey85"
  ) +
  coord_sf(ylim = c(-60, 85), expand = FALSE) +
  facet_wrap(~Year, ncol = 2) +
  theme_void() +
  theme(
    strip.text = element_text(size = 18),
    legend.position = "bottom",
    legend.title = element_text(size = 18, hjust = 0.5),
    legend.text = element_text(size = 14)
  ) +
  guides(
    fill = guide_colorbar(
      title.position = "top",
      barwidth = unit(20,"cm"),
      barheight = unit(0.5,"cm")
    )
  )
ggsave("D:/感知研究论文/图片/fig1c.png", dpi = 600, height = 4, width = 12)

######## risk perception
da<-read_excel("严重性预测值.xlsx")

# ① world 里所有国家 × 2 年 → 形成完整面板
world_years <- world %>%
  st_drop_geometry() %>%
  select(adm0_a3, name) %>%
  mutate(dummy = 1) %>%
  full_join(data.frame(Year = c(2010, 2020), dummy = 1), by = "dummy") %>%
  select(-dummy)

# ② 与 da 数据合并（无数据国家保持）
world_plot <- world %>%
  left_join(world_years, by = c("adm0_a3", "name")) %>%
  left_join(da, by = c("adm0_a3"="code", "Year"="Year")) %>%
  mutate(
    data_available = !is.na(严重性),   # 是否有数据
    act_bin = cut(
      严重性,
      breaks = c(-Inf, 0.20, 0.25, 0.30, 0.35, 0.40,
                 0.45, 0.50, 0.55, 0.60, 0.65, 0.70, Inf),
      labels = c("<0.2","0.2–0.25","0.25–0.3","0.3–0.35","0.35–0.4",
                 "0.4–0.45","0.45–0.5","0.5–0.55","0.55–0.6","0.6–0.65",
                 "0.65–0.7",">0.7"),
      include.lowest = TRUE
    ),
    fill_col = ifelse(data_available, as.character(act_bin), "No data"),
    pattern_type = ifelse(data_available, "none", "stripe")
  )

world_plot2 <- world_plot %>% filter(adm0_a3 != "ATA")

world_bbox <- st_as_sfc(st_bbox(world_plot2))

ggplot() +
  # 国家填色
  geom_sf(
    data = world_plot2,
    aes(fill = 严重性),
    color = "black", linewidth = 0.3
  ) +
  # 整体外框
  geom_sf(
    data = world_bbox,
    fill = NA,
    color = "black",
    linewidth = 0.3
  ) +
  scale_fill_gradientn(
    name = "% see climate change dangerous",
    colours = c("#005a32","#238b45","#78c679","#d9f0a3","#fff7bc",
                "#fee391","#fec44f","#fe9929","#ef6548","#d73027",
                "#b2182b","#7f0000"),
    limits  = c(0.2, 0.7),
    oob     = scales::squish,
    breaks  = c(0.2, seq(0.25,0.65,0.05), 0.7),
    labels  = c("20","25","30","35","40",
                "45","50","55","60","65","70"),
    na.value = "grey85"
  ) +
  coord_sf(ylim = c(-60, 85), expand = FALSE) +
  facet_wrap(~Year, ncol = 2) +
  theme_void() +
  theme(
    strip.text = element_text(size = 18),
    legend.position = "bottom",
    legend.title = element_text(size = 18, hjust = 0.5),
    legend.text = element_text(size = 14)
  ) +
  guides(
    fill = guide_colorbar(
      title.position = "top",
      barwidth = unit(20,"cm"),
      barheight = unit(0.5,"cm")
    )
  )
ggsave("D:/感知研究论文/图片/fig1d.png", dpi = 600, height = 4, width = 12)


######## fig1cc risk perception


# ===================== 1. 数据预处理（保持不变） =====================
df_risk_year<-read_excel("df_risk_year.xlsx")
df_act_year<-read_excel("df_act_year.xlsx")
df_risk_year <- df_risk_year %>%
  drop_na(Year, high_risk_pop, risk_mean_pct)
df_act_year <- df_act_year %>%
  drop_na(Year, high_risk_pop, risk_mean_pct)
df_act_year$risk_mean_pct<-df_act_year$risk_mean_pct*100
df_risk_year$risk_mean_pct<-df_risk_year$risk_mean_pct*100
df_risk_year <- df_risk_year %>%
  group_by(Year) %>%
  arrange(Year, risk_mean_pct) %>%
  mutate(
    cum_share = cumsum(high_risk_pop) / sum(high_risk_pop, na.rm = TRUE),
    x_max = cum_share,
    x_min = lag(x_max, default = 0),
    risk_mean_pct = pmin(risk_mean_pct, 100)
  ) %>%
  ungroup()

df_act_year <- df_act_year %>%
  group_by(Year) %>%
  arrange(Year, risk_mean_pct) %>%
  mutate(
    cum_share = cumsum(high_risk_pop) / sum(high_risk_pop, na.rm = TRUE),
    x_max = cum_share,
    x_min = lag(x_max, default = 0),
    risk_mean_pct = pmin(risk_mean_pct, 100)
  ) %>%
  ungroup()

# ===================== 2. 绘图函数（保持不变） =====================
mk_base_plot <- function(df_one_year, ttl, y_label) {
  top10 <- df_one_year %>%
    slice_max(order_by = high_risk_pop, n = 10, with_ties = FALSE) %>%
    mutate(x_mid = (x_min + x_max)/2, y_top = risk_mean_pct)
  
  color_palette <- c(
    "High" = "#2196F3",       # 亮蓝色（高收入组）
    "Middle-High" = "#81C784", # 青绿色（中高收入组）
    "Middle-Low" = "#FFB74D",  # 橙色（中低收入组）
    "Low" = "#EF5350"          # 红色（低收入组）
  )
  
  p <- ggplot(df_one_year) +
    geom_rect(
      aes(xmin = x_min, xmax = x_max, ymin = 0, ymax = risk_mean_pct, fill = income_group_full),
      color = "black", linewidth = 0.05
    ) +
    scale_x_continuous(limits = c(0, 1), breaks = seq(0,1,0.2), labels = seq(0,100,20), expand = c(0,0)) +
    scale_y_continuous(limits = c(0, 100), breaks = seq(0,100,20), labels = seq(0,100,20), expand = c(0,0)) +
    scale_fill_manual(name = "Income Group", values = color_palette,
                      limits = c("High", "Middle-High", "Middle-Low", "Low")) +
    labs(x = NULL, y = y_label, title = ttl) +
    theme_classic() +
    theme(
      legend.position = "none",
      axis.text = element_text(size = 14),
      axis.title.y = element_text(size = 16),
      plot.title = element_text(size = 16, hjust = 0.5),
      panel.border = element_rect(color = "black", fill = NA, size = 0.5),
      plot.margin = margin(5,5,5,5)
    )
  
  if (requireNamespace("ggrepel", quietly = TRUE)) {
    p <- p + ggrepel::geom_text_repel(
      data = top10, aes(x = x_mid, y = y_top, label = code),
      size = 4, nudge_y = 7, segment.size = 0.3, max.overlaps = Inf
    )
  }
  return(p)
}

# 隐藏/显示x轴文本（保持不变）
hide_x_text <- function(p) {p + theme(axis.text.x = element_blank(), axis.ticks.x = element_blank())}
show_x_text <- function(p) {p + theme(axis.text.x = element_text(size = 14), axis.ticks.x = element_line())}

# ===================== 3. 生成四张子图（保持不变） =====================
p_risk_2010 <- hide_x_text(mk_base_plot(df_risk_year %>% filter(Year == 2010), "2010", " ")) +
  plot_annotation(title = "Risk Perception") & theme(plot.title = element_text(size = 18, hjust = 0.5))

p_risk_2020 <- show_x_text(mk_base_plot(df_risk_year %>% filter(Year == 2020), "2020", " "))

p_act_2010 <- hide_x_text(mk_base_plot(df_act_year %>% filter(Year == 2010), "2010", " ")) +
  plot_annotation(title = "Willingness to Act") & theme(plot.title = element_text(size = 18, hjust = 0.5))

p_act_2020 <- show_x_text(mk_base_plot(df_act_year %>% filter(Year == 2020), "2020", " "))

# ===================== 4. 处理图例和x轴标题（图例改为垂直排列） =====================
# 提取图例（垂直排列，适合右侧放置）
legend <- cowplot::get_legend(
  mk_base_plot(df_risk_year %>% filter(Year == 2010), "", "") +
    theme(
      legend.position   = "right",          # 垂直排列
      legend.title      = element_text(size = 14, hjust = 0.5),
      legend.text       = element_text(size = 12),
      legend.key.height = unit(1.2, "cm"),
      legend.margin     = margin(0, 0, 0, 10)
    )
)

# 创建x轴标题（保持不变）
x_title <- ggplot() +
  annotate("text", x = 0.5, y = 0.5, label = "Cumulative population share (%)",
           size = 6) +
  theme_void() +
  theme(plot.margin = margin(b = 10))

# ===================== 5. 拼接布局（图例放最右侧） =====================
# 第一步：拼接四张子图为2×2网格
plot_grid <- (p_risk_2010 + p_act_2010) / (p_risk_2020 + p_act_2020) +
  plot_layout(widths = c(0.9, 1.1), heights = c(1,1))

# 第二步：底部x轴标题（单独一行）
bottom_x <- x_title + theme(plot.margin = margin(t = 10, b = 5))

# 第三步：主图表区域（子图网格 + x轴标题）
main_area <- wrap_plots(
  plot_grid,   # 2×2子图网格
  bottom_x,    # x轴标题
  ncol = 1,    # 纵向排列
  heights = c(10, 0.5)  # 子图与标题的高度比例
)

# 最终布局：主图表区域 + 右侧图例（横向排列）
final_plot <- wrap_plots(
  main_area,   # 左侧主内容区
  legend,      # 右侧图例
  ncol = 2,    # 横向排列
  widths = c(7, 1)  # 主内容区与图例的宽度比例
)

# ===================== 6. 导出图片（适当加宽画布容纳右侧图例） =====================
ggsave(
  "final_plot_legend_right.png",
  final_plot,
  width = 16,
  height = 6,
  dpi = 600,
  bg = "white"
)

 