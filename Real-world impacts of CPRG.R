
pop_total<-read.csv("人口数据总.csv")
pop_long <- pop_total %>%
  pivot_longer(
    cols = X1960:X2024,          # 或者用 matches("^X\\d{4}$")
    names_to  = "Year",
    values_to = "pop"
  ) %>%
  mutate(
    Year = str_remove(Year, "^X"),  # 去掉X
    Year = as.integer(Year)        # 转为数值年份
  )
pop_long$Year<-as.character(pop_long$Year)

oldpop_data<-read.csv("65岁以上人口.csv")
year_cols <- grep("^X\\d{4}\\.\\.YR\\d{4}\\.$", names(oldpop_data), value = TRUE)
oldpop_long <- oldpop_data %>%
  tidyr::pivot_longer(
    cols      = all_of(year_cols),   # 年份列全部展开
    names_to  = "Year_raw",          # 先把原始列名存起来
    values_to = "oldpop"             # 数值列名叫 oldpop
  ) %>%
  mutate(
    # 从列名里提取 4 位数字作为年份
    Year = stringr::str_extract(Year_raw, "\\d{4}"),
    Year = as.character(Year)
  ) %>%
  # 只保留 1960–2024（保险一点）
  dplyr::filter(Year >= 1960, Year <= 2024) %>%
  select(-Year_raw) %>%
  arrange(Year)
oldpop_long$oldpop<-as.numeric(oldpop_long$oldpop)
oldpop_long$Year<-as.character(oldpop_long$Year)

perGDP<-read_excel("人均GDP.xlsx")
perGDP_long <- perGDP %>%
  pivot_longer(
    cols      = `1960`:`2024`,   # 年份列
    names_to  = "Year",
    values_to = "pergdp"
  ) %>%
  mutate(
    Year = as.character(Year)
  )


flood<-read_excel("洪水影响人数.xlsx")
flood_sub <- flood %>%
  filter(Year >= 2010) %>%              # 先保留 Year >= 2010 的
  mutate(
    year = if_else(Year < 2020, 2010L, 2020L)  # <2020 变 2010, 否则 2020
  )
flood_sub <- flood %>%
  filter(
    Year %in% c(2010, 2011, 2012, 2013, 2014, 2020, 2021)
  ) %>%
  mutate(
    year = if_else(Year < 2020, 2010L, 2020L)  # <2018 归到 2010，否则归到 2020
  )
flood_sub$Year<-as.character(flood_sub$Year)
flood_sub$year<-as.character(flood_sub$year)
flood_sub<-left_join(flood_sub,mismatch,by=c("ISO3"="ISO3","year"="Year"))
flood_sub<-left_join(flood_sub,perGDP_long,by=c("ISO3"="code","Year"="Year"))
flood_sub<-left_join(flood_sub,pop_long,by=c("ISO3"="code","Year"="Year"))
flood_sub<-left_join(flood_sub,oldpop_long,by=c("ISO3"="code","Year"="Year"))
flood_sub$dead_ratio<-flood_sub$dead/flood_sub$Affected*100000
mod<-lm(dead_ratio~severity*mismatch_score+log(pergdp)+factor(Year)+log(pop),data=flood_sub)
summary(mod)

flood_sub2 <- flood_sub %>%
  filter(
    !is.na(dead_ratio),
    !is.na(pergdp),
    !is.na(severity),
    !is.na(mismatch_score),
    !is.na(oldpop),
    !is.na(area)
  ) %>%
  mutate(
    severity_f = factor(
      severity,
      levels = c(1, 1.5, 2),
      labels = c("Ⅰ", "Ⅱ", "Ⅲ")
    )
  )

## ==== 2. 回归调整死亡率 dead_adj ====
mod_adj <- lm(
  dead_ratio ~ log(pergdp) + area + oldpop + factor(Year),
  data = flood_sub2
)

flood_sub2 <- flood_sub2 %>%
  mutate(
    dead_adj = resid(mod_adj) + mean(dead_ratio, na.rm = TRUE)
  )

## ==== 3. 按 severity 内把 mismatch_score 分为 20 档 ====
flood_sub2 <- flood_sub2 %>%
  group_by(severity, severity_f) %>%
  mutate(
    mismatch_bin = ntile(mismatch_score, 20)
  ) %>%
  ungroup()

## ==== 4. 先算每个 bin 的均值，找出整体 top2 bin ====
bin_summary_adj <- flood_sub2 %>%
  group_by(severity, severity_f, mismatch_bin) %>%
  summarise(
    mean_dead_adj = mean(dead_adj,       na.rm = TRUE),
    mean_mismatch = mean(mismatch_score, na.rm = TRUE),
    n             = n(),
    .groups       = "drop"
  )

top2_bins <- bin_summary_adj %>%
  arrange(desc(mean_dead_adj)) %>%
  slice(1:2) %>%
  select(severity, mismatch_bin)

## ==== 5. 在 top2 bin 里删掉 dead_adj 最高的 2 条观测 ====
flood_sub2_clean <- flood_sub2 %>%
  left_join(
    top2_bins %>% mutate(target_bin = TRUE),
    by = c("severity", "mismatch_bin")
  ) %>%
  mutate(
    target_bin = if_else(is.na(target_bin), FALSE, target_bin)
  ) %>%
  group_by(severity, mismatch_bin) %>%
  arrange(desc(dead_adj), .by_group = TRUE) %>%
  mutate(row_rank = row_number()) %>%
  ungroup() %>%
  filter(
    !target_bin | row_rank > 2
  )

## ==== 6. 过滤后重新算每个 bin 的均值 ====
bin_summary_filt <- flood_sub2_clean %>%
  group_by(severity, severity_f, mismatch_bin) %>%
  summarise(
    mean_dead_adj = mean(dead_adj,       na.rm = TRUE),
    mean_mismatch = mean(mismatch_score, na.rm = TRUE),
    n             = n(),
    .groups       = "drop"
  )

## ==== 7. 对每个 severity_f 跑回归，提取 β & p 值 ====
reg_res <- bin_summary_filt %>%
  group_by(severity_f) %>%
  do({
    mod      <- lm(mean_dead_adj ~ mean_mismatch, data = .)
    slope_rw <- broom::tidy(mod) %>% dplyr::filter(term == "mean_mismatch")
    
    tibble(
      slope = slope_rw$estimate,
      p_val = slope_rw$p.value
    )
  }) %>%
  ungroup() %>%
  mutate(
    label = sprintf("β = %.3f, p = %.3f", slope, p_val)
  )

## ==== 7.1 给系数标签设一个固定位置（左上角一块区域） ====
x_min  <- min(bin_summary_filt$mean_mismatch, na.rm = TRUE)
x_max  <- max(bin_summary_filt$mean_mismatch, na.rm = TRUE)
y_min  <- min(bin_summary_filt$mean_dead_adj, na.rm = TRUE)
y_max  <- max(bin_summary_filt$mean_dead_adj, na.rm = TRUE)

x_range <- x_max - x_min
y_range <- y_max - y_min

reg_res <- reg_res %>%
  arrange(severity_f) %>%
  mutate(
    # 靠左上角一点的位置
    x = x_min + 0.05 * x_range,
    y = y_max - (row_number() - 1) * 0.06 * y_range
  )

## ==== 8. 画图 ====

# 手动设三种颜色（你可以按喜好改）
cols <- c(
  "Ⅰ" = "#4575B4",
  "Ⅱ" = "#1B7C3D",
  "Ⅲ" = "#D73027"
)

ggplot(bin_summary_filt,
       aes(x = mean_mismatch, y = mean_dead_adj, color = severity_f)) +
  # 点：同色但高透明度
  geom_point(alpha = 0.4, size = 5) +
  # 线：同色 + 95% CI 区间（fill 也按 severity_f）
  geom_smooth(
    aes(fill = severity_f),
    method = "lm",
    se     = TRUE,
    linewidth = 1.2,
    alpha  = 0.15
  ) +
  # 系数和 p：放在左上角一块区域，字号 18
  geom_text(
    data = reg_res,
    aes(x = x, y = y, label = label, color = severity_f),
    hjust = 0, vjust = 1,
    size = 14 / .pt,
    show.legend = FALSE
  ) +
  scale_color_manual(values = cols) +
  scale_fill_manual(values  = cols) +
  labs(
    x     = expression(CPRG[Risk]),
    y     = "Deaths per 100,000 affected",
    color = "Flood severity",
    fill  = "Flood severity"
  ) +
  theme_bw() +
  theme(
    axis.text.y   = element_text(color = "black", size = 14),
    axis.text.x   = element_text(color = "black", size = 14),
    axis.title.y  = element_text(size = 18),
    axis.title.x  = element_text(size = 18),
    panel.grid    = element_blank(),
    legend.position = c(0.85, 0.1),   # 右下角
    legend.text   = element_text(size = 14),
    legend.title  = element_text(size = 14),
    legend.background = element_rect(fill = NA, colour = NA),
    legend.key        = element_rect(fill = NA, colour = NA),
    plot.title    = element_text(size = 14, face = "bold")
  )+
  ggsave("D:/感知研究论文/图片/fig3c1.png", dpi = 600, height = 9, width = 6)



flood_sub <- flood_sub %>%
  mutate(row_id = row_number())

## =========== 1. 只控制 log(pergdp)，生成 dead_adj ===========
flood_sub2 <- flood_sub %>%
  filter(
    !is.na(dead_ratio),
    !is.na(pergdp),
    !is.na(severity),
    !is.na(mismatch_score),
    !is.na(pop)
  ) %>%
  mutate(
    severity_f = factor(
      severity,
      levels = sort(unique(severity))
    )
  )

mod_adj <- lm(
  dead_ratio ~ log(pergdp) + area + factor(Year),
  data = flood_sub2
)

flood_sub2 <- flood_sub2 %>%
  mutate(
    dead_adj = resid(mod_adj) + mean(dead_ratio, na.rm = TRUE)
  )

flood_sub2 <- flood_sub2 %>%
  group_by(severity, severity_f) %>%
  mutate(
    mismatch_bin = ntile(mismatch_score, 20)
  ) %>%
  ungroup()

bin_summary_adj <- flood_sub2 %>%
  group_by(severity, severity_f, mismatch_bin) %>%
  summarise(
    mean_dead_adj = mean(dead_adj,       na.rm = TRUE),
    mean_mismatch = mean(mismatch_score, na.rm = TRUE),
    n             = n(),
    .groups       = "drop"
  )

top2_bins <- bin_summary_adj %>%
  arrange(desc(mean_dead_adj)) %>%
  slice(1:2) %>%
  select(severity, mismatch_bin)


flood_sub2_clean <- flood_sub2 %>%
  left_join(
    top2_bins %>% mutate(target_bin = TRUE),
    by = c("severity", "mismatch_bin")
  ) %>%
  mutate(
    target_bin = if_else(is.na(target_bin), FALSE, target_bin)
  ) %>%
  group_by(severity, mismatch_bin) %>%
  arrange(desc(dead_adj), .by_group = TRUE) %>%
  mutate(row_rank = row_number()) %>%
  ungroup() %>%
  # 如果属于 top2 bin，就去掉前两名；否则全部保留
  filter(
    !target_bin | row_rank > 2
  )


# 被删掉的是：原来在 flood_sub2 里，但不在 flood_sub2_clean 里的那些 row_id
removed_ids <- setdiff(flood_sub2$row_id, flood_sub2_clean$row_id)

flood_sub1 <- flood_sub %>%
  filter(!row_id %in% removed_ids)





flood_trimmed <- flood_sub1 %>%
  filter(
    !is.na(dead_ratio),
    !is.na(mismatch_score),
    !is.na(severity)
  ) %>%
  group_by(severity) %>%
  group_modify(~ {
    n_row <- nrow(.x)
    # 如果这一组样本太少，就不删，直接保留
    if (n_row <= 4) return(.x)
    
    .x %>%
      arrange(dead_ratio) %>%     # 从小到大
      slice(3:(n_row - 2))        # 去掉最小 2 条 & 最大 2 条
  }) %>%
  ungroup()

## 2. mismatch_score > 0 / < 0 分组，并把洪水等级改成罗马数字 Ⅰ/Ⅱ/Ⅲ ----
flood_binned <- flood_trimmed %>%
  filter(mismatch_score != 0) %>%
  mutate(
    mismatch_group = if_else(
      mismatch_score > 0,
      "mismatch > 0",
      "mismatch < 0"
    ),
    mismatch_group = factor(
      mismatch_group,
      levels = c("mismatch < 0", "mismatch > 0")
    ),
    # DFO: severity = 1, 1.5, 2 → 罗马数字 Ⅰ, Ⅱ, Ⅲ
    severity_f = factor(
      severity,
      levels = c(1, 1.5, 2),
      labels = c("Ⅰ", "Ⅱ", "Ⅲ")
    )
  )

## 3. 按 洪水等级 × mismatch_group 汇总均值和标准误 -----------------------
sev_mis_summary <- flood_binned %>%
  group_by(severity_f, mismatch_group) %>%
  summarise(
    n         = n(),
    mean_dead = mean(dead_ratio, na.rm = TRUE),
    sd_dead   = sd(dead_ratio,   na.rm = TRUE),
    se_dead   = sd_dead / sqrt(n),
    .groups   = "drop"
  )

## 4. 每个 洪水等级 做一次 Wilcoxon 检验：dead_ratio ~ mismatch_group ----
ttest_df <- flood_binned %>%
  group_by(severity_f) %>%
  summarise(
    p_value = if (n_distinct(mismatch_group) == 2) {
      wilcox.test(dead_ratio ~ mismatch_group)$p.value
    } else {
      NA_real_
    },
    .groups = "drop"
  ) %>%
  mutate(
    signif_label = case_when(
      is.na(p_value)   ~ "",
      p_value < 0.001  ~ "***",
      p_value < 0.01   ~ "**",
      p_value < 0.05   ~ "*",
      p_value < 0.1    ~ ".",
      TRUE             ~ ""   # hide ns
    )
  ) %>%
  filter(signif_label != "")        # 只保留有显著性的等级

## 5. 为画括号准备坐标（同一张图上画） -------------------------------
# 全局 y 范围
y_min   <- min(sev_mis_summary$mean_dead - sev_mis_summary$se_dead, na.rm = TRUE)
y_max   <- max(sev_mis_summary$mean_dead + sev_mis_summary$se_dead, na.rm = TRUE)
y_range <- y_max - y_min

ann_df <- sev_mis_summary %>%
  group_by(severity_f) %>%
  summarise(
    y_bar_top = max(mean_dead + se_dead, na.rm = TRUE),
    .groups   = "drop"
  ) %>%
  left_join(ttest_df, by = "severity_f") %>%
  filter(signif_label != "") %>%
  mutate(
    x_num   = as.numeric(severity_f),     # Ⅰ、Ⅱ、Ⅲ → 1、2、3
    x_start = x_num - 0.2,               # 左边小竖线
    x_end   = x_num + 0.2,               # 右边小竖线
    x_mid   = x_num,                     # 星号位置
    y_pos   = y_bar_top + 0.05 * y_range,
    y_tip   = y_bar_top + 0.02 * y_range
  )
ggplot(sev_mis_summary,
       aes(x = severity_f, y = mean_dead, fill = mismatch_group)) +
  geom_col(
    position = position_dodge(width = 0.7),
    width    = 0.6,
    color    = "black"
  ) +
  geom_errorbar(
    aes(
      ymin = mean_dead - se_dead,
      ymax = mean_dead + se_dead
    ),
    position = position_dodge(width = 0.7),
    width    = 0.15
  ) +
  # 括号横线
  geom_segment(
    data = ann_df,
    aes(x = x_start, xend = x_end, y = y_pos, yend = y_pos),
    inherit.aes = FALSE
  ) +
  # 左竖线
  geom_segment(
    data = ann_df,
    aes(x = x_start, xend = x_start, y = y_tip, yend = y_pos),
    inherit.aes = FALSE
  ) +
  # 右竖线
  geom_segment(
    data = ann_df,
    aes(x = x_end, xend = x_end, y = y_tip, yend = y_pos),
    inherit.aes = FALSE
  ) +
  # 星号 / 点
  geom_text(
    data = ann_df,
    aes(x = x_mid, y = y_pos + 0.02 * y_range, label = signif_label),
    inherit.aes = FALSE,
    vjust = 0,
    size  = 7
  ) +
  scale_fill_manual(
    breaks = c("mismatch < 0", "mismatch > 0"),
    values = c(
      "mismatch < 0" = "#1b9e77",
      "mismatch > 0" = "#d95f02"
    ),
    labels = c(
      expression(CPRG[Risk] < 0),
      expression(CPRG[Risk] > 0)
    )
  ) +
  scale_y_continuous(
    expand = expansion(mult = c(0, 0.15))  # 下边0，上边多留15%
  ) +
  labs(
    x    = "Flood severity",
    y    = "Deaths per 100,000 affected",
    fill = NULL   # 去掉图例标题
  ) +
  guides(
    fill = guide_legend(
      nrow  = 2,      # 放两排
      byrow = TRUE,
      title = NULL
    )
  ) +
  theme_bw() +
  theme(
    axis.text.y   = element_text(color = "black", size = 14),
    axis.text.x   = element_text(color = "black", size = 14),
    axis.title.y  = element_text(size = 18),
    axis.title.x  = element_text(size = 18),
    panel.grid    = element_blank(),
    legend.position = c(0.2, 0.8),   # 右下角
    legend.text   = element_text(size = 14),
    legend.title  = element_text(size = 14),
    legend.background = element_rect(fill = NA, colour = NA),
    legend.key        = element_rect(fill = NA, colour = NA),
    plot.title    = element_text(size = 14, face = "bold")
  )+
  ggsave("D:/感知研究论文/图片/fig3b1.png", dpi = 600, height = 4.5, width = 6)
  
  
  
  
percum<-read.csv("人均消费数据.csv")
percum_long <- percum %>%
  pivot_longer(
    cols = X1960:X2024,          # 或者用 matches("^X\\d{4}$")
    names_to  = "Year",
    values_to = "percom"
  ) %>%
  mutate(
    Year = str_remove(Year, "^X"),  # 去掉X
    Year = as.integer(Year)        # 转为数值年份
  )
clean_ratio<-read_excel("清洁能源占比.xlsx")
clean_long <- clean_ratio %>%
  pivot_longer(
    cols      = `1960`:`2024`,   # 年份列
    names_to  = "Year",
    values_to = "clean"
  ) %>%
  mutate(
    Year = as.character(Year)
  )
percum_long$Year<-as.character(percum_long$Year)
df_act_year<-read_excel("df_act_year.xlsx")
df_act_year$Year<-as.character(df_act_year$Year)
df3_act_sub <- df3_act %>%
  dplyr::select(ISO3, Year, mismatch_score)
df_act_year<-left_join(df_act_year,df3_act_sub,by=c("code"="ISO3","Year"="Year"))
df_act_year<-left_join(df_act_year,perGDP_long,by=c("code","Year"))
df_act_year<-left_join(df_act_year,percum_long,by=c("code","Year"))
df_act_year<-left_join(df_act_year,clean_long,by=c("code","Year"))
carbon<-read_excel("碳消费.xlsx")
carbon$Year<-as.character(carbon$Year)
df_act_year<-left_join(df_act_year,carbon,by=c("code"="Code","Year"="Year"))


df_plot <- df_act_year %>%
  filter(
    !is.na(PerCO),
    !is.na(mismatch_score),
    !is.na(income_group_full)
  ) %>%
  mutate(
    # mismatch_score > 0 和 ≤ 0 分两组
    mismatch_group = if_else(
      mismatch_score > 0,
      "mismatch > 0",
      "mismatch ≤ 0"
    ),
    mismatch_group = factor(
      mismatch_group,
      levels = c("mismatch ≤ 0", "mismatch > 0")
    ),
    # 收入组顺序：Low → Middle-Low → Middle-High → High
    income_group_full = factor(
      income_group_full,
      levels = c("Low", "Middle-Low", "Middle-High", "High")
    )
  )

## ================== 2. 按 收入组 × mismatch_group 汇总 PerCO ==================
summary_df <- df_plot %>%
  group_by(income_group_full, mismatch_group) %>%
  summarise(
    n          = n(),
    mean_PerCO = mean(PerCO, na.rm = TRUE),
    sd_PerCO   = sd(PerCO,   na.rm = TRUE),
    se_PerCO   = sd_PerCO / sqrt(n),
    .groups    = "drop"
  )

## ================== 3. 每个收入组内做 Wilcoxon 检验 ==================
test_df <- df_plot %>%
  group_by(income_group_full) %>%
  summarise(
    p_value = if (n_distinct(mismatch_group) == 2) {
      wilcox.test(PerCO ~ mismatch_group)$p.value
    } else {
      NA_real_
    },
    .groups = "drop"
  ) %>%
  mutate(
    signif_label = case_when(
      is.na(p_value)   ~ "",
      p_value < 0.001  ~ "***",
      p_value < 0.01   ~ "**",
      p_value < 0.05   ~ "*",
      p_value < 0.1    ~ ".",
      TRUE             ~ ""   # hide ns
    )
  ) %>%
  filter(signif_label != "")      # 只保留有显著性的收入组

## ================== 4. 为括号 & 星号准备坐标 ==================
# 全局 y 范围
y_min   <- min(summary_df$mean_PerCO - summary_df$se_PerCO, na.rm = TRUE)
y_max   <- max(summary_df$mean_PerCO + summary_df$se_PerCO, na.rm = TRUE)
y_range <- y_max - y_min

ann_df <- summary_df %>%
  group_by(income_group_full) %>%
  summarise(
    y_bar_top = max(mean_PerCO + se_PerCO, na.rm = TRUE),
    .groups   = "drop"
  ) %>%
  left_join(test_df, by = "income_group_full") %>%
  filter(signif_label != "") %>%
  mutate(
    x_num   = as.numeric(income_group_full),
    x_start = x_num - 0.2,                 # 左边小竖线
    x_end   = x_num + 0.2,                 # 右边小竖线
    x_mid   = x_num,                       # 星号位置
    y_pos   = y_bar_top + 0.05 * y_range,  # 括号高度
    y_tip   = y_bar_top + 0.02 * y_range   # 竖线底部
  )

## ================== 5. 画 grouped 柱状图 + 误差条 + 括号 + 星号 ==================
ggplot(summary_df,
       aes(x = income_group_full, y = mean_PerCO, fill = mismatch_group)) +
  geom_col(
    position = position_dodge(width = 0.7),
    width    = 0.6,
    color    = "black"
  ) +
  geom_errorbar(
    aes(
      ymin = mean_PerCO - se_PerCO,
      ymax = mean_PerCO + se_PerCO
    ),
    position = position_dodge(width = 0.7),
    width    = 0.15
  ) +
  # 括号横线
  geom_segment(
    data = ann_df,
    aes(x = x_start, xend = x_end, y = y_pos, yend = y_pos),
    inherit.aes = FALSE
  ) +
  # 左竖线
  geom_segment(
    data = ann_df,
    aes(x = x_start, xend = x_start, y = y_tip, yend = y_pos),
    inherit.aes = FALSE
  ) +
  # 右竖线
  geom_segment(
    data = ann_df,
    aes(x = x_end, xend = x_end, y = y_tip, yend = y_pos),
    inherit.aes = FALSE
  ) +
  # 星号
  geom_text(
    data = ann_df,
    aes(x = x_mid, y = y_pos + 0.02 * y_range, label = signif_label),
    inherit.aes = FALSE,
    vjust = 0,
    size  = 7
  ) +
  scale_fill_manual(
    breaks = c("mismatch ≤ 0", "mismatch > 0"),
    values = c(
      "mismatch ≤ 0" = "#1b9e77",
      "mismatch > 0" = "#d95f02"
    ),
    labels = c(
      expression(CPRG[Action] < 0),
      expression(CPRG[Action] > 0)
    )
  ) +
  scale_y_continuous(
    expand = expansion(mult = c(0, 0.15))  # 下边0，上边多留15%
  ) +
  labs(
    x    = "Income group",
    y    = "per-capita CO₂ (tons)",
    fill = NULL
  ) +
  guides(
    fill = guide_legend(
      nrow  = 2,
      byrow = TRUE,
      title = NULL
    )
  ) +
  theme_bw() +
  theme(
    axis.text.y   = element_text(color = "black", size = 14),
    axis.text.x   = element_text(color = "black", size = 14,angle = 20, hjust = 1),
    axis.title.y  = element_text(size = 18),
    axis.title.x  = element_text(size = 18),
    panel.grid    = element_blank(),
    legend.position = c(0.2, 0.8),   # 右下角
    legend.text   = element_text(size = 14),
    legend.title  = element_text(size = 14),
    legend.background = element_rect(fill = NA, colour = NA),
    legend.key        = element_rect(fill = NA, colour = NA),
    plot.title    = element_text(size = 14, face = "bold")
  )+
  ggsave("D:/感知研究论文/图片/fig3b2.png", dpi = 600, height = 4.5, width = 6)

df_resid <- df_act_year %>%
  filter(
    !is.na(PerCO),
    !is.na(percom),
    !is.na(clean),
    !is.na(Year)
  ) %>%
  mutate(Year_f = factor(Year))

mod_perco <- lm(
  PerCO ~ log(percom) + clean + Year_f,
  data = df_resid
)

df_resid <- df_resid %>%
  mutate(PerCO_resid = resid(mod_perco))

## ==== 2. 按 income_group_full 内把 mismatch_score 分为 20 档 ====
bin_df <- df_resid %>%
  filter(
    !is.na(mismatch_score),
    !is.na(income_group_full),
    !is.na(PerCO_resid)
  ) %>%
  # 先统一 income_group_full 的顺序
  mutate(
    income_group_full = factor(
      income_group_full,
      levels = c("Low", "Middle-Low", "Middle-High", "High")
    )
  ) %>%
  group_by(income_group_full) %>%
  mutate(
    mismatch_bin = ntile(mismatch_score, 20)
  ) %>%
  group_by(income_group_full, mismatch_bin) %>%
  summarise(
    mismatch_mean    = mean(mismatch_score, na.rm = TRUE),
    PerCO_resid_mean = mean(PerCO_resid,    na.rm = TRUE),
    n                = n(),
    .groups          = "drop"
  ) %>%
  arrange(income_group_full, mismatch_mean)

## ==== 3. 每个收入组上做线性回归，提取斜率和显著性 ====
reg_res <- bin_df %>%
  group_by(income_group_full) %>%
  do({
    m <- lm(PerCO_resid_mean ~ mismatch_mean, data = .)
    slope_rw <- broom::tidy(m) %>%
      dplyr::filter(term == "mismatch_mean")
    
    tibble(
      slope = slope_rw$estimate,
      p_val = slope_rw$p.value
    )
  }) %>%
  ungroup() %>%
  mutate(
    label = sprintf("β = %.3f, p = %.3f", slope, p_val)
  )

## ==== 3.1 给系数标签设一个固定位置（左上角一块区域） ====
x_min  <- min(bin_df$mismatch_mean,    na.rm = TRUE)
x_max  <- max(bin_df$mismatch_mean,    na.rm = TRUE)
y_min  <- min(bin_df$PerCO_resid_mean, na.rm = TRUE)
y_max  <- max(bin_df$PerCO_resid_mean, na.rm = TRUE)

x_range <- x_max - x_min
y_range <- y_max - y_min

reg_res <- reg_res %>%
  arrange(income_group_full) %>%
  mutate(
    x = x_min + 0.05 * x_range,
    y = y_max +3-(row_number() - 1) * 0.06* y_range
  )

## ==== 4. 画图（风格仿 flood_sub2 那张） ====

# 给四个收入组设颜色（可以按喜好改）
cols <- c(
  "Low"         = "#4575B4",
  "Middle-Low"  = "#1B7C3D",
  "High" = "#D73027",
  "Middle-High"        = "#FDAE61"
)

ggplot(
  bin_df,
  aes(x = mismatch_mean, y = PerCO_resid_mean, color = income_group_full)
) +
  # 点：同色但高透明度
  geom_point(alpha = 0.4, size = 5) +
  # 线：同色 + 95% CI
  geom_smooth(
    aes(fill = income_group_full),
    method    = "lm",
    se        = TRUE,
    linewidth = 1.2,
    alpha     = 0.15
  ) +
  # 系数和 p：放在左上角一块区域，字号 18
  geom_text(
    data = reg_res,
    aes(x = x, y = y, label = label, color = income_group_full),
    hjust = 0, vjust = 1,
    size  = 14 / .pt,
    show.legend = FALSE
  ) +
  scale_color_manual(values = cols) +
  scale_fill_manual(values  = cols) +
  labs(
    x     = expression(CPRG[Action]),
    y     = "per-capita CO₂ (tons)",
    color = "Income group",
    fill  = "Income group"
  ) +
  theme_bw() +
  theme(
    axis.text.y   = element_text(color = "black", size = 14),
    axis.text.x   = element_text(color = "black", size = 14),
    axis.title.y  = element_text(size = 18),
    axis.title.x  = element_text(size = 18),
    panel.grid    = element_blank(),
    legend.position   = c(0.85, 0.1),   # 右下角，和洪水图一致
    legend.text       = element_text(size = 14),
    legend.title      = element_text(size = 14),
    legend.background = element_rect(fill = NA, colour = NA),
    legend.key        = element_rect(fill = NA, colour = NA),
    plot.title        = element_text(size = 14, face = "bold")
  )+
  ggsave("D:/感知研究论文/图片/fig3c2.png", dpi = 600, height = 9, width = 6)



world_bi<-left_join(world,flood_mean,by=c('adm0_a3'="ISO3"))
world_bi <- world_bi %>%
  dplyr::filter(adm0_a3 != "ATA")
n_quant <- 3

world_bi <- world_bi %>%
  mutate(
    sev_q = cut(
      severity_mean,
      breaks = quantile(
        severity_mean,
        probs = seq(0, 1, length.out = n_quant + 1),
        na.rm = TRUE
      ),
      include.lowest = TRUE,
      labels = 1:n_quant
    ),
    dead_q = cut(
      dead_ratio_mean,
      breaks = quantile(
        dead_ratio_mean,
        probs = seq(0, 1, length.out = n_quant + 1),
        na.rm = TRUE
      ),
      include.lowest = TRUE,
      labels = 1:n_quant
    ),
    bi_class = interaction(sev_q, dead_q, sep = "-")  # "1-1" ~ "3-3"
  )

step <- 4; setTxtProgressBar(pb, step)

## ================== 5. 定义 3×3 调色板 ===================
bi_pal <- c(
  "1-1" = "#E8E8E8",
  "2-1" = "#E4ACAC",
  "3-1" = "#C85A5A",
  "1-2" = "#B0D5DF",
  "2-2" = "#AD9EA5",
  "3-2" = "#985356",
  "1-3" = "#64ACBE",
  "2-3" = "#627F8C",
  "3-3" = "#574249"
)

## ================== 6. 地图主图（不带图例） ===================
map_plot <- ggplot(world_bi) +
  geom_sf(aes(fill = bi_class), color = NA) +
  scale_fill_manual(
    values   = bi_pal,
    na.value = "grey90",
    drop     = FALSE,
    guide    = "none"  # 不要默认图例
  ) +
  coord_sf(
    ylim   = c(-60, 85),  # 和你之前那张一样的南北范围
    expand = FALSE
  ) +
  theme_void() +
  theme(
    panel.border = element_rect(
      colour   = "black",
      fill     = NA,
      linewidth = 0.5
    ),
    aspect.ratio = 0.5 / 1   # 固定长宽比，防止导出时被压扁/拉伸
  )

step <- 5; setTxtProgressBar(pb, step)

## ================== 7. 3×3 正方形图例 ===================
legend_df <- expand.grid(
  sev_q  = factor(1:n_quant, levels = 1:n_quant),  # 行：severity_mean
  dead_q = factor(1:n_quant, levels = 1:n_quant)   # 列：dead_ratio_mean
) %>%
  dplyr::mutate(
    bi_class = interaction(sev_q, dead_q, sep = "-")
  )

legend_bi <- ggplot(legend_df, aes(x = dead_q, y = sev_q, fill = bi_class)) +
  geom_tile(color = "white", linewidth = 0.5) +
  scale_fill_manual(values = bi_pal, guide = "none") +
  # 横轴：Mortality rate（死亡率）
  scale_x_discrete(
    name   = "Mortality rate",
    labels = c("Low", "Med", "High"),
    position = "top"
  ) +
  # 纵轴：Severity level（严重性水平）
  scale_y_discrete(
    name   = "Severity level",
    labels = c("Low", "Med", "High")
  ) +
  coord_equal() +
  theme_minimal(base_size = 9) +
  theme(
    axis.text.y   = element_text(color = "black", size = 14),
    axis.text.x   = element_text(color = "black", size = 14),
    axis.title.y  = element_text(size = 18),
    axis.title.x  = element_text(size = 18),
    panel.grid    = element_blank(),
    # 关键：给图例一个白色底板 + 黑色细边
    panel.background = element_rect(fill = NA, colour = NA),
    plot.background  = element_rect(fill = NA, colour = NA),
    # 下面这几行保持无图例
    legend.text   = element_text(size = 12),
    legend.title  = element_text(size = 14),
    legend.background = element_rect(fill = NA, colour = NA),
    legend.key        = element_rect(fill = NA, colour = NA),
    plot.title    = element_text(size = 14, face = "bold")
  )


step <- 6; setTxtProgressBar(pb, step)

## ================== 8. 把图例嵌到地图上（可调位置） ===================
map_with_legend <- map_plot +
  patchwork::inset_element(
    legend_bi,
    left   = -0.08,  # 调整这四个数改变图例位置和大小
    bottom = 0.05,
    right  = 0.37,
    top    = 0.5
  )

map_with_legend+
  ggsave("D:/感知研究论文/图片/fig3a1.png", dpi = 600, height = 5, width = 9)


df_2020 <- df_act_year %>%
  filter(
    Year == 2020,
    !is.na(code),
    !is.na(PerCO),
    !is.na(income_group_full)
  ) %>%
  select(code, Year, PerCO, income_group_full)

## 2. income_group_full 合并为 Low / Med / High ----------------------
df_2020 <- df_2020 %>%
  mutate(
    income_simple = case_when(
      income_group_full == "Low"                        ~ "Low",
      income_group_full == "High"                       ~ "High",
      income_group_full %in% c("Middle-Low","Middle-High") ~ "Med",
      TRUE                                              ~ NA_character_
    )
  )

## 3. 接到 world（按 code = adm0_a3） -------------------------------
world_bi <- world %>%
  left_join(df_2020, by = c("adm0_a3" = "code"))
world_bi <- world_bi %>%
  dplyr::filter(adm0_a3 != "ATA")
## 4. 构造 3×3 双变量分档：PerCO (分位数) × income_simple ---------
n_quant <- 3

world_bi <- world_bi %>%
  mutate(
    ## PerCO 按 3 个分位数切成 3 档
    perco_q = cut(
      PerCO,
      breaks = quantile(
        PerCO,
        probs = seq(0, 1, length.out = n_quant + 1),
        na.rm = TRUE
      ),
      include.lowest = TRUE,
      labels = 1:n_quant
    ),
    ## income_simple 映射为 3 档：Low / Med / High
    income_q = case_when(
      income_simple == "Low"  ~ "1",
      income_simple == "Med"  ~ "2",
      income_simple == "High" ~ "3",
      TRUE                    ~ NA_character_
    ),
    perco_q  = factor(perco_q,  levels = c("1","2","3")),
    income_q = factor(income_q, levels = c("1","2","3")),
    bi_class = interaction(perco_q, income_q, sep = "-")  # "1-1" ~ "3-3"
  )

## 5. 调色板（沿用你之前那套 3×3） --------------------------------
bi_pal <- c(
  "1-1" = "#E8E8E8",
  "2-1" = "#E4ACAC",
  "3-1" = "#C85A5A",
  "1-2" = "#B0D5DF",
  "2-2" = "#AD9EA5",
  "3-2" = "#985356",
  "1-3" = "#64ACBE",
  "2-3" = "#627F8C",
  "3-3" = "#574249"
)

## 6. 地图主图（和你现在 fig3a 那张保持一致的风格） ---------------
map_plot_perco <- ggplot(world_bi) +
  geom_sf(aes(fill = bi_class), color = NA) +
  scale_fill_manual(
    values   = bi_pal,
    na.value = "grey90",
    drop     = FALSE,
    guide    = "none"  # 不要默认图例
  ) +
  coord_sf(
    ylim   = c(-60, 85),  # 和前一张一样的南北范围
    expand = FALSE
  ) +
  theme_void() +
  theme(
    panel.border = element_rect(
      colour   = "black",
      fill     = NA,
      linewidth = 0.5
    ),
    aspect.ratio = 0.5 / 1   # 固定长宽比
  )

step <- 5; setTxtProgressBar(pb, step)

## 7. 3×3 正方形图例：PerCO × Income group ==========================
legend_df_perco <- expand.grid(
  perco_q  = factor(1:n_quant, levels = 1:n_quant),   # x：PerCO
  income_q = factor(1:n_quant, levels = 1:n_quant)    # y：Income group
) %>%
  dplyr::mutate(
    bi_class = interaction(perco_q, income_q, sep = "-")
  )

legend_bi_perco <- ggplot(legend_df_perco,
                          aes(x = perco_q, y = income_q, fill = bi_class)) +
  geom_tile(color = "white", linewidth = 0.5) +
  scale_fill_manual(values = bi_pal, guide = "none") +
  # 横轴：PerCO
  scale_x_discrete(
    name   = "Carbon emissions",
    labels = c("Low", "Med", "High"),
    position = "top"
  ) +
  # 纵轴：Income group
  scale_y_discrete(
    name   = "Income group",
    labels = c("Low", "Med", "High")
  ) +
  coord_equal() +
  theme_minimal(base_size = 9) +
  theme(
    axis.text.y   = element_text(color = "black", size = 14),
    axis.text.x   = element_text(color = "black", size = 14),
    axis.title.y  = element_text(size = 18),
    axis.title.x  = element_text(size = 18),
    panel.grid    = element_blank(),
    panel.background = element_rect(fill = NA, colour = NA),
    plot.background  = element_rect(fill = NA, colour = NA),
    legend.text   = element_text(size = 12),
    legend.title  = element_text(size = 14),
    legend.background = element_rect(fill = NA, colour = NA),
    legend.key        = element_rect(fill = NA, colour = NA),
    plot.title    = element_text(size = 14, face = "bold")
  )

step <- 6; setTxtProgressBar(pb, step)

## 8. 嵌入图例，生成最终双变量地图 ================================
map_perco_income <- map_plot_perco +
  patchwork::inset_element(
    legend_bi_perco,
    left   = -0.08,  # 可以按需要微调位置和大小
    bottom = 0.05,
    right  = 0.37,
    top    = 0.50
  )

map_perco_income+
  ggsave("D:/感知研究论文/图片/fig3a2.png", dpi = 600, height = 5, width = 9)