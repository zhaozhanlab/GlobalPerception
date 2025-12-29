library(tidyverse)
library(readxl)
library(sf)
library(rnaturalearth)
library(rnaturalearthdata)
library(ggplot2)




setwd("D:/感知研究论文/数据")

###数据导入
world <- ne_countries(
  scale       = "medium",  
  returnclass = "sf"        
)


perGDP<-read_excel("人均GDP数据.xlsx")
perGDP_long <- perGDP %>%
  pivot_longer(
    cols      = c(`2010`, `2020`),  # 原来的两列
    names_to  = "Year",
    values_to = "pergdp"
  ) %>%
  mutate(
    Year = as.integer(Year)
  )

pop<-read.csv("人口数据.csv")
pop_long <- pop %>%
  pivot_longer(
    cols      = c(X2010, X2020),   # 原来的两列
    names_to  = "Year",
    values_to = "pop"
  ) %>%
  mutate(
    # 把 "X2010" → 2010
    Year = as.integer(sub("^X", "", Year))
  )

social_data<-read_excel("社会发展数据.xlsx")
social_data$Year<-as.character(social_data$Year)


###perception预处理
###这里展示df的方法
gain <- read.csv("gain.csv")
gain2 <- gain %>%
  gather(key = Year, value = objrisk, -ISO3) %>%
  mutate(Year = str_remove(string = Year, pattern = 'X')) %>%
  mutate(Year = as.integer(Year),
         objrisk = 1-objrisk/100) %>%
  filter(Year %in% c(2010, 2020))

perception <- read_excel('严重性预测值.xlsx') %>%
  select(ISO3 = code, Year, perrisk = 严重性) %>%
  mutate(Year = as.integer(Year))

df <- perception %>%
  left_join(gain2)
# 计算分位数
to_quantile <- function(x){
  x <- suppressWarnings(as.numeric(x))
  x[!is.finite(x)] <- NA
  Fhat <- ecdf(x[!is.na(x)])
  out <- rep(NA_real_, length(x))
  idx <- which(!is.na(x))
  out[idx] <- Fhat(x[idx])
  out
}
# 计算每个国家的mismatch指数
df2 <- df %>%
  group_by(Year) %>%             
  mutate(
    rank_objrisk = to_quantile(objrisk), ###替换为perCO
    rank_perrisk = to_quantile(perrisk)  ###替换为act_willing
  ) %>%
  mutate(
    w_obj = abs(rank_objrisk - 0.5) / 0.5,
    w_per = abs(rank_perrisk - 0.5) / 0.5,
    mismatch_score = (rank_perrisk - rank_objrisk)*sqrt(w_obj*w_per)
  ) 

df3 <- df2 %>%
  select(ISO3, Year, mismatch_score) %>%
  spread(key = Year, value = mismatch_score) %>%
  rename(Y2010 = '2010', Y2020 = '2020') %>%
  mutate(change = Y2020-Y2010,
         direction = ifelse(Y2020 >= Y2010, "Increase", "Decrease")) %>%
  select(ISO3,change,direction) %>%
  left_join(df2,.,by = 'ISO3')

df3_per<-df3 ###perception

###act_willing预处理
perCO2 <- read.csv("perCO2.csv")
perCO2 <- perCO2 %>%
  gather(key = Year, value = perCO, -ISO3,-Name) %>%
  mutate(Year = str_remove(string = Year, pattern = 'X')) %>%
  mutate(Year = as.integer(Year)) %>%
  filter(Year %in% c(2010, 2020))

act_willing <- read_excel('行动意愿预测值.xlsx') %>%
  select(ISO3 = code, Year, act_willing = 行动意愿) %>%
  mutate(Year = as.integer(Year))

df <- act_willing %>%
  left_join(perCO2)


# 计算分位数
to_quantile <- function(x){
  x <- suppressWarnings(as.numeric(x))
  x[!is.finite(x)] <- NA
  Fhat <- ecdf(x[!is.na(x)])
  out <- rep(NA_real_, length(x))
  idx <- which(!is.na(x))
  out[idx] <- Fhat(x[idx])
  out
}
# 计算每个国家的mismatch指数
df2 <- df %>%
  group_by(Year) %>%             
  mutate(
    rank_perCO = to_quantile(perCO), ###替换为perCO
    rank_act_willing = to_quantile(act_willing)  ###替换为act_willing
  ) %>%
  mutate(
    w_perCO = abs(rank_perCO - 0.5) / 0.5,
    w_act_willing = abs(rank_act_willing - 0.5) / 0.5,
    mismatch_score = (rank_act_willing - rank_perCO)*sqrt(w_act_willing*w_perCO)
  ) 

df3 <- df2 %>%
  select(ISO3, Year, mismatch_score) %>%
  spread(key = Year, value = mismatch_score) %>%
  rename(Y2010 = '2010', Y2020 = '2020') %>%
  mutate(change = Y2020-Y2010,
         direction = ifelse(Y2020 >= Y2010, "Increase", "Decrease")) %>%
  select(ISO3,change,direction) %>%
  left_join(df2,.,by = 'ISO3')
 
df3_act<-df3 ###act_willing

perGDP_long$Year<-as.character(perGDP_long$Year)
pop_long$Year<-as.character(pop_long$Year)
social_data$Year<-as.character(social_data$Year)
df3_per$Year<-as.character(df3_per$Year)
df3_act$Year<-as.character(df3_act$Year)
df3_per<-left_join(df3_per,perGDP_long,by=c("ISO3"="code","Year"="Year"))
df3_act<-left_join(df3_act,perGDP_long,by=c("ISO3"="code","Year"="Year"))
df3_per<-left_join(df3_per,pop_long,by=c("ISO3"="code","Year"="Year"))
df3_act<-left_join(df3_act,pop_long,by=c("ISO3"="code","Year"="Year"))
df3_per<-left_join(df3_per,social_data,by=c("ISO3"="code","Year"="Year"))
df3_act<-left_join(df3_act,social_data,by=c("ISO3"="code","Year"="Year"))

##############################Fig,2a1############################################
# Step 1：宽格式
df_wide <- df3_per %>%
  select(ISO3, Year, mismatch_score, change,direction) %>%
  pivot_wider(names_from = Year, values_from = mismatch_score) %>%
  rename(m2010 = `2010`, m2020 = `2020`) %>%
  filter(!is.na(change))

# Step 2：排序国家（按 2010 mismatch_score 最小到最大）
ordered_countries <- df_wide %>%
  arrange(m2010) %>%
  pull(ISO3)

# Step 3：再转换为长数据方便画点
df_long <- df_wide %>%
  pivot_longer(cols = c(m2010, m2020),
               names_to = "year",
               values_to = "mismatch_score") %>%
  mutate(year = ifelse(year == "m2010", 2010, 2020))
df_wide <- df_wide %>%
  mutate(ISO3 = factor(ISO3, levels = ordered_countries))
df_long$ISO3 <- factor(df_long$ISO3, levels = ordered_countries)

## Step 4：按 df_long 的 change 选前 10 / 后 10
change_rank <- df_long %>%
  distinct(ISO3, change)

top_inc <- change_rank %>%
  slice_max(change, n = 10, with_ties = FALSE)

top_dec <- change_rank %>%
  slice_min(change, n = 10, with_ties = FALSE)

top_iso <- bind_rows(top_inc, top_dec)
## 在 df_long2 里取这些国家 2020 年的位置来标注
labels_df <- df_long %>%
  filter(year == 2020) %>%      
  semi_join(top_iso, by = "ISO3")

# Step 5：绘图
ggplot() +
  # segment showing changes
  geom_hline(yintercept = 0, color = 'gray80') +
  geom_segment(data = df_wide,
               aes(x = ISO3, xend = ISO3,
                   y = m2010, yend = m2020,
                   color = direction),
               linewidth = 0.8, alpha = 0.9) +
  
  # two points (2010 & 2020)
  geom_point(data = df_long,
             aes(x = ISO3, y = mismatch_score, color = direction),
             size = 0.6, alpha = 0) +
  geom_text_repel(
    data = labels_df,
    aes(
      x     = ISO3,
      # Increase：向上挪 0.02；Decrease：向下挪 0.05
      y     = mismatch_score + ifelse(direction == "Decrease", -0.05, 0.05),
      label = ISO3,
      color = direction
    ),
    direction        = "both",  
    nudge_x          = 0.8,
    box.padding      = 0.05,
    point.padding    = 0.1,
    segment.color    = "grey50",
    segment.size     = 0.5,
    min.segment.length = 0,
    max.overlaps     = Inf,
    size             = 5,
    show.legend = FALSE
  )+
  
  # color settings
  scale_color_manual(values = c("Increase" = "#D73027",   # 红色
                                "Decrease" = "#4575B4")) + # 蓝色
  
  # themes for Nature Climate Change style
  theme_bw()+
  theme(
    axis.text.y = element_text(color = "black", size = 14),
    axis.title.y = element_text(size = 18),
    axis.title.x = element_text(size = 18),
    axis.text.x = element_blank(),
    axis.ticks.x = element_blank(),
    panel.grid = element_blank(),
    legend.position = c(0.2, 0.8),
    legend.text = element_text(size = 14),
    legend.title = element_text(size = 14),
    #legend.justification = c(0, 1),
    plot.title = element_text(size = 14, face = "bold"),
  ) +
  
  labs(
    x = NULL,
    y = expression(CPRG[Risk]) ,
    color = "Change (2010→2020)",
  )

ggsave("D:/感知研究论文/图片/fig2a1.png", dpi = 600, height = 5, width = 9)

##############################Fig.2a2############################################
# Step 1：宽格式
###该df3为act_willing分位处理得到
df_wide <- df3_act %>%
  select(ISO3, Year, mismatch_score, change,direction) %>%
  pivot_wider(names_from = Year, values_from = mismatch_score) %>%
  rename(m2010 = `2010`, m2020 = `2020`) %>%
  filter(!is.na(change))

# Step 2：排序国家（按 2010 mismatch_score 最小到最大）
ordered_countries <- df_wide %>%
  arrange(m2010) %>%
  pull(ISO3)

# Step 3：再转换为长数据方便画点
df_long <- df_wide %>%
  pivot_longer(cols = c(m2010, m2020),
               names_to = "year",
               values_to = "mismatch_score") %>%
  mutate(year = ifelse(year == "m2010", 2010, 2020))
df_wide <- df_wide %>%
  mutate(ISO3 = factor(ISO3, levels = ordered_countries))
df_long$ISO3 <- factor(df_long$ISO3, levels = ordered_countries)

## Step 4：按 df_long 的 change 选前 10 / 后 10
change_rank <- df_long %>%
  distinct(ISO3, change)

top_inc <- change_rank %>%
  slice_max(change, n = 10, with_ties = FALSE)

top_dec <- change_rank %>%
  slice_min(change, n = 10, with_ties = FALSE)

top_iso <- bind_rows(top_inc, top_dec)
## 在 df_long2 里取这些国家 2020 年的位置来标注
labels_df <- df_long %>%
  filter(year == 2020) %>%      
  semi_join(top_iso, by = "ISO3")

# Step 5：绘图
ggplot() +
  # segment showing changes
  geom_hline(yintercept = 0, color = 'gray80') +
  geom_segment(data = df_wide,
               aes(x = ISO3, xend = ISO3,
                   y = m2010, yend = m2020,
                   color = direction),
               linewidth = 0.8, alpha = 0.9) +
  
  # two points (2010 & 2020)
  geom_point(data = df_long,
             aes(x = ISO3, y = mismatch_score, color = direction),
             size = 0.6, alpha = 0) +
  geom_text_repel(
    data = labels_df,
    aes(
      x     = ISO3,
      # Increase：向上挪 0.02；Decrease：向下挪 0.05
      y     = mismatch_score + ifelse(direction == "Decrease", -0.05, 0.05),
      label = ISO3,
      color = direction
    ),
    direction        = "both",  
    nudge_x          = 0.8,
    box.padding      = 0.05,
    point.padding    = 0.1,
    segment.color    = "grey50",
    segment.size     = 0.5,
    min.segment.length = 0,
    max.overlaps     = Inf,
    size             = 5,
    show.legend = FALSE
  )+
  
  # color settings
  scale_color_manual(values = c("Increase" = "#D73027",   # 红色
                                "Decrease" = "#4575B4")) + # 蓝色
  
  # themes for Nature Climate Change style
  theme_bw()+
  theme(
    axis.text.y = element_text(color = "black", size = 14),
    axis.title.y = element_text(size = 18),
    axis.title.x = element_text(size = 18),
    axis.text.x = element_blank(),
    axis.ticks.x = element_blank(),
    panel.grid = element_blank(),
    legend.position = c(0.2, 0.8),
    legend.text = element_text(size = 14),
    legend.title = element_text(size = 14),
    #legend.justification = c(0, 1),
    plot.title = element_text(size = 14, face = "bold"),
  ) +
  
  labs(
    x = NULL,
    y = expression(CPRG[Action]) ,
    color = "Change (2010→2020)",
  )

ggsave("D:/感知研究论文/图片/fig2a2.png", dpi = 600, height = 5, width = 9)


##############################Fig.2a3/4############################################
##act_willing将数据换为df3_act labs换为action willingness即可
world_years <- world %>%
  st_drop_geometry() %>%
  select(adm0_a3, name) %>%
  mutate(dummy = 1) %>%
  full_join(data.frame(Year = c(2010, 2020), dummy = 1), by = "dummy") %>%
  select(-dummy)
world_years$Year<-as.character(world_years$Year)

world_plot <- world %>%
  left_join(world_years, by = c("adm0_a3", "name")) %>%
  left_join(df3_act, by = c("adm0_a3"="ISO3", "Year"="Year")) %>%
  mutate(
    data_available = !is.na(mismatch_score),   # 是否有数据
    act_bin = cut(
      mismatch_score,
      breaks = c(-Inf, -0.8, -0.6, -0.4, -0.2, 0,
                 0.2, 0.4, 0.6, 0.8, Inf),
      labels = c("<-0.8","-0.8–-0.6","-0.6–-0.4","-0.4–-0.2","-0.2–0",
                 "0–0.2","0.2–0.4","0.4–0.6","0.6–0.8",">0.8"),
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
    aes(fill = mismatch_score),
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
    name   = expression(CPRG[Action]),
    colours = c(
      "#08306B",  # 深蓝
      "#08519C",
      "#2171B5",
      "#6BAED6",
      "#C6DBEF",
      "#FEE0D2",
      "#FC9272",
      "#FB6A4A",
      "#DE2D26",
      "#A50F15"   # 深红
    ),
    limits  = c(-0.8, 0.8),
    oob     = scales::squish,
    # 这里用 seq 正确地生成 -0.6, -0.4, ..., 0.6
    breaks  = c(-0.8, seq(-0.6, 0.6, by = 0.2), 0.8),
    labels  = c("-0.8","-0.6","-0.4","-0.2","0",
                "0.2","0.4","0.6","0.8"),
    na.value = "grey85"
  )+
  coord_sf(ylim = c(-60, 85), expand = FALSE) +
  facet_wrap(~Year, ncol = 2) +
  theme_void() +
  theme(
    strip.text = element_text(size = 14,  margin = margin(t = 0, r = 0, b = 5, l = 0)),
    legend.position = "left",
    legend.title = element_text(size = 14, hjust = 0.5),
    legend.text = element_text(size = 10),
    aspect.ratio = 0.65/1
  ) +
  guides(
    fill = guide_colorbar(
      title.position = "top",
      barwidth = unit(0.5,"cm"),
      barheight = unit(2.5,"cm")
    )
  )
ggsave("D:/感知研究论文/图片/fig2a4.png", dpi = 600, height = 3, width = 5)


##############################Fig.2b############################################
cprg_per <- df3_per %>%
  select(ISO3, Year, mismatch_score) %>%  # 提取三列
  filter(Year == 2020) %>%               # 只保留 2020
  rename(
    CPRG_per = mismatch_score            # 改名
  )
cprg_act <- df3_act %>%
  select(ISO3, Year, mismatch_score) %>%  # 提取三列
  filter(Year == 2020) %>%               # 只保留 2020
  rename(
    CPRG_act = mismatch_score            # 改名
  )

cprg<-left_join(cprg_per,cprg_act,by=c("ISO3"="ISO3","Year"="Year"))
cprg<-left_join(cprg,pop_long,by=c("ISO3"="code","Year"="Year"))
cprg$pop<-cprg$pop/1000000
cprg_plot <- cprg %>%
  mutate(
    # 象限
    quadrant = case_when(
      CPRG_per >= 0 & CPRG_act >= 0 ~ "Q1: +per, +act",
      CPRG_per <  0 & CPRG_act >= 0 ~ "Q2: -per, +act",
      CPRG_per <  0 & CPRG_act <  0 ~ "Q3: -per, -act",
      CPRG_per >= 0 & CPRG_act <  0 ~ "Q4: +per, -act"
    ),
    quadrant = factor(
      quadrant,
      levels = c(
        "Q1: +per, +act",
        "Q2: -per, +act",
        "Q3: -per, -act",
        "Q4: +per, -act"
      )
    ),
    # 人口分档：<10, 10–50, 50–100, 100–500, >500
    pop_cat = cut(
      pop,
      breaks = c(-Inf, 10, 50, 100, 500, Inf),
      labels = c("<10", "10–50", "50–100", "100–500", ">500")
    )
  )

## 2. 现场生成要打标签的点：每个象限人口最大的前 5 个
label_df <- cprg_plot %>%
  group_by(quadrant) %>%
  slice_max(order_by = pop, n = 5, with_ties = FALSE) %>%
  ungroup()

## 3. 画图
p <- ggplot(cprg_plot,
            aes(x = CPRG_per,
                y = CPRG_act)) +
  theme_classic() +
  theme(
    panel.background = element_rect(fill = "white", colour = NA),
    axis.text  = element_text(color = "black")
  ) +
  ## ========= 四个象限背景色 =========
annotate("rect",
         xmin = 0, xmax = 1,
         ymin = 0, ymax = 1,
         fill = "#D73027", alpha = 0.1, colour = NA) +
  annotate("rect",
           xmin = -1, xmax = 0,
           ymin = 0, ymax = 1,
           fill = "grey95", alpha = 0.6, colour = NA) +
  annotate("rect",
           xmin = -1, xmax = 0,
           ymin = -1, ymax = 0,
           fill = "#4575B4", alpha = 0.1, colour = NA) +
  annotate("rect",
           xmin = 0, xmax = 1,
           ymin = -1, ymax = 0,
           fill = "grey95", alpha = 0.6, colour = NA) +
  ## ========= 中间白色虚线框 =========
annotate(
  "rect",
  xmin = -0.5, xmax =  0.5,
  ymin = -0.5, ymax =  0.5,
  fill = "white",
  colour = NA
) +
  annotate(
    "rect",
    xmin = -0.5, xmax =  0.5,
    ymin = -0.5, ymax =  0.5,
    fill   = NA,
    colour = "black",
    linetype = "dashed",
    linewidth = 0.6
  ) +
  ## ========= 坐标轴虚线 =========
geom_hline(
  yintercept = 0,
  linetype   = "dashed",
  colour     = "grey60",
  linewidth  = 0.5
) +
  geom_vline(
    xintercept = 0,
    linetype   = "dashed",
    colour     = "grey60",
    linewidth  = 0.5
  ) +
  ## ========= 点 =========
geom_point(
  aes(size = pop_cat, color = quadrant),
  alpha = 0.4
) +
  ## ========= 标签（每象限前5大人口） =========
geom_text_repel(
  data = label_df,
  aes(
    label = ISO3,
    color = quadrant
  ),
  size          = 8,
  box.padding   = 0.6,
  point.padding = 0.4,
  force         = 3,
  max.overlaps  = 50,
  show.legend   = FALSE
) +
  ## ========= 人口五档固定大小 =========
scale_size_manual(
  name   = "Population (million)",
  values = c(
    "<10"      = 2,
    "10–50"    = 4,
    "50–100"   = 6,
    "100–500"  = 8,
    ">500"     = 10
  )
) +
  scale_color_manual(
    name   = "Quadrant",
    values = c(
      "Q1: +per, +act" = "#1b9e77",
      "Q2: -per, +act" = "#7570b3",
      "Q3: -per, -act" = "#d95f02",
      "Q4: +per, -act" = "#e7298a"
    )
  ) +
  labs(
    x = "CPRG (risk perception)",
    y = "CPRG (action willingness)"
  ) +
  coord_cartesian(xlim = c(-1, 1), ylim = c(-1, 1)) +
  theme(
    axis.text.x  = element_text(color = "black", size = 14),
    axis.text.y  = element_text(color = "black", size = 14),
    axis.title.x = element_text(size = 18),
    axis.title.y = element_text(size = 18),
    legend.position = "none",
    panel.border = element_rect(color = "black", fill = NA, size = 0.6)
  )
+
  ggsave("D:/感知研究论文/图片/fig2b.png", dpi = 600, height = 7, width = 8)


##############################Fig.2c############################################
##act_willing的把数据改为df3_act即可
df3_per <- df3_per %>%
  filter(!is.na(pergdp), !is.na(Year)) %>%
  group_by(Year) %>%
  mutate(
    pergdp_decile = ntile(pergdp, 20)  # 1–20，从农业最低到最高
  ) %>%
  ungroup()

df3_act <- df3_act %>%
  filter(!is.na(pergdp), !is.na(Year)) %>%
  group_by(Year) %>%
  mutate(
    pergdp_decile = ntile(pergdp, 20)
  ) %>%
  ungroup()

df_fit <- df3_act %>%
  filter(
    !is.na(pergdp_decile),
    !is.na(pergdp),
    !is.na(mismatch_score),
    !is.na(Year)
  ) %>%
  group_by(Year, pergdp_decile) %>%
  summarise(
    pergdp_mean   = mean(pergdp, na.rm = TRUE),
    mismatch_mean = mean(mismatch_score, na.rm = TRUE),
    .groups       = "drop"
  ) %>%
  mutate(
    ln_pergdp_mean = log(pergdp_mean)
  )

## 2. 按 Year 计算相关系数：ρ = cor(mismatch_mean, ln_pergdp_mean)
slopes <- df_fit %>%
  group_by(Year) %>%
  summarise(
    rho = cor(mismatch_mean, ln_pergdp_mean, use = "complete.obs", method = "pearson"),
    .groups = "drop"
  )

## 3. 生成在图上的文字标注数据框
x_min <- min(df_fit$ln_pergdp_mean, na.rm = TRUE)
x_max <- max(df_fit$ln_pergdp_mean, na.rm = TRUE)
y_min <- min(df_fit$mismatch_mean,   na.rm = TRUE)
y_max <- max(df_fit$mismatch_mean,   na.rm = TRUE)

ann <- slopes %>%
  arrange(Year) %>%
  mutate(
    # ρ 下标 Year，保留三位小数
    label = sprintf("rho[%s]==%.3f", as.character(Year), rho),
    x = x_min + 0.05 * (x_max - x_min),
    y = y_max - (row_number() * 0.1 * (y_max - y_min))
  )

## 4. 画图
ggplot(df_fit,
       aes(x = ln_pergdp_mean,
           y = mismatch_mean,
           color = factor(Year))) +
  geom_point(alpha = 0.3, size = 5) +
  geom_smooth(method = "lm", se = FALSE, linewidth = 1.2) +
  # ρ_Year 注释（现在是相关系数）
  geom_text(
    data = ann,
    aes(x = x, y = y, label = label, color = factor(Year)),
    parse = TRUE,
    hjust = 0,
    size = 14 / .pt,
    lineheight = 0.8
  ) +
  scale_color_manual(
    name   = "Year",
    values = c(
      "2010" = "#4575B4",
      "2020" = "#D73027"
    )
  ) +
  scale_y_continuous(
    #limits  = c(-0.61, 0.61),
    labels  = function(x) sprintf("%.2f", x)
  ) +
  labs(
    x = "Log GDP (per capita, PPP adjusted)",
    y = expression(CPRG[Action])
  ) +
  theme_classic() +
  theme(
    axis.text.x  = element_text(color = "black", size = 14),
    axis.text.y  = element_text(color = "black", size = 14),
    axis.title.x = element_text(size = 18),
    axis.title.y = element_text(size = 18),
    legend.position = "none",
    panel.border = element_rect(color = "black", fill = NA, size = 1)
  )+
  ggsave("D:/感知研究论文/图片/fig2c2.png", dpi = 600, height = 4.5, width = 6)





##############################Fig.2d############################################
#act_willing的把数据换为df3_act即可

df3_per <- df3_per %>%
  filter(!is.na(Agriculture), !is.na(Year)) %>%
  group_by(Year) %>%
  mutate(
    Agriculture_decile = ntile(Agriculture, 20)  # 1–20，从农业最低到最高
  ) %>%
  ungroup()

df3_act <- df3_act %>%
  filter(!is.na(Agriculture), !is.na(Year)) %>%
  group_by(Year) %>%
  mutate(
    Agriculture_decile = ntile(Agriculture, 20)
  ) %>%
  ungroup()

df_fit <- df3_per %>%
  filter(
    !is.na(Agriculture_decile),
    !is.na(Agriculture),
    !is.na(mismatch_score),
    !is.na(Year)
  ) %>%
  group_by(Year, Agriculture_decile) %>%
  summarise(
    Agriculture_mean = mean(Agriculture, na.rm = TRUE),
    mismatch_mean    = mean(mismatch_score, na.rm = TRUE),
    .groups          = "drop"
  )

## 2. 按 Year 拟合：mismatch_mean ~ Agriculture_mean，提取斜率
slopes <- df_fit %>%
  group_by(Year) %>%
  summarise(
    rho = cor(mismatch_mean,  Agriculture_mean, use = "complete.obs", method = "pearson"),
    .groups = "drop"
  )

## 3. 生成在图上的文字标注数据框
x_min <- min(df_fit$Agriculture_mean, na.rm = TRUE)
x_max <- max(df_fit$Agriculture_mean, na.rm = TRUE)
y_min <- min(df_fit$mismatch_mean,    na.rm = TRUE)
y_max <- max(df_fit$mismatch_mean,    na.rm = TRUE)

ann <- slopes %>%
  arrange(Year) %>%
  mutate(
    # ρ 下标 Year，保留三位小数
    label = sprintf("rho[%s]==%.3f", as.character(Year), rho),
    x = x_min + 0.05 * (x_max - x_min),
    y = y_max - (row_number() * 0.1 * (y_max - y_min))
  )

## 4. 画图 + 拟合线 + ρ 注释
ggplot(df_fit,
       aes(x = Agriculture_mean,
           y = mismatch_mean,
           color = factor(Year))) +
  geom_point(alpha = 0.3, size = 5) +
  geom_smooth(method = "lm", se = FALSE, linewidth = 1.2) +
  # ρ_Year 注释
  geom_text(
    data = ann,
    aes(x = x, y = y, label = label, color = factor(Year)),
    parse = TRUE,
    hjust = 0,
    size = 14 / .pt,
    lineheight = 0.8
  ) +
  scale_color_manual(
    name   = "Year",
    values = c(
      "2010" = "#4575B4",
      "2020" = "#D73027"
    )
  ) +
  labs(
    x = "Share of agricultural population (%)",
    y = expression(CPRG[Risk])
  ) +
  scale_y_continuous(labels = function(x) sprintf("%.2f", x)) +
  theme_classic() +
  theme(
    axis.text.x  = element_text(color = "black", size = 14),
    axis.text.y  = element_text(color = "black", size = 14),
    axis.title.x = element_text(size = 18),
    axis.title.y = element_text(size = 18),
    legend.position = "none",
    panel.border = element_rect(color = "black", fill = NA, size = 1)
  )+
  ggsave("D:/感知研究论文/图片/fig2d1.png", dpi = 600, height = 4.5, width = 6)


##############################Fig.2e############################################
df3_per <- df3_per %>%
  mutate(
    pop_low = if_else(
      mismatch_score < 0,
      pop,
      0
    )
  )
df3_act <- df3_act %>%
  mutate(
    pop_low = if_else(
      mismatch_score < 0,
      pop,
      0
    )
  )
###perception
df_lorenz_core <- df3_per %>%
  filter(
    !is.na(Year),
    !is.na(pop),
    !is.na(pop_low),
    !is.na(objrisk)
  ) %>%
  group_by(Year) %>%
  arrange(objrisk, .by_group = TRUE) %>%
  mutate(
    total_pop      = sum(pop,     na.rm = TRUE),
    total_pop_low  = sum(pop_low, na.rm = TRUE),
    pop_share      = pop     / total_pop,
    pop_low_share  = if_else(total_pop_low > 0, pop_low / total_pop_low, 0),
    cum_pop_share      = cumsum(pop_share),
    cum_pop_low_share  = cumsum(pop_low_share)
  ) %>%
  filter(total_pop_low > 0) %>%
  select(Year, cum_pop_share, cum_pop_low_share) %>%
  ungroup()
df_lorenz_zero <- df_lorenz_core %>%
  distinct(Year) %>%
  mutate(
    cum_pop_share     = 0,
    cum_pop_low_share = 0
  )
df_lorenz <- bind_rows(df_lorenz_zero, df_lorenz_core) %>%
  arrange(Year, cum_pop_share)

ggplot(df_lorenz,
       aes(x = cum_pop_share,
           y = cum_pop_low_share,
           color = factor(Year),
           fill  = factor(Year),
           group = Year)) +
  # 45° 等分线
  geom_abline(
    intercept = 0, slope = 1,
    linetype  = "dashed",
    color     = "#666666",      # 自定义颜色
    linewidth = 0.8
  ) +
  # 面积填充
  geom_area(alpha = 0.2, position = "identity") +
  # 曲线
  geom_line(linewidth = 2, lineend = "round") +
  labs(
    x = "Population share (real risk: low → high)",
    y = expression("Population share (" * CPRG[Risk] * " < 0)"),
    color = "Year",
    fill  = "Year"
  ) +
  scale_x_continuous(limits = c(0, 1), expand = c(0, 0)) +
  scale_y_continuous(
    limits = c(0, 1),
    expand = expansion(mult = c(0, 0.02))  # 上边留 2% 空间
  )+
  
  scale_color_manual(
    values = c(
      "2010" = "#4575B4",
      "2020" = "#D73027"
    )
  ) +
  scale_fill_manual(
    values = c(
      "2010" = "#4575B4",
      "2020" = "#D73027"
    )
  ) +
  theme_classic()+
  theme(
    axis.text.x  = element_text(color = "black", size = 14),
    axis.text.y  = element_text(color = "black", size = 14),
    axis.title.x = element_text(size = 18),
    axis.title.y = element_text(size = 18),
    legend.position = c(0.2, 0.8),
    legend.text = element_text(size = 14),
    legend.title = element_text(size = 14),
    legend.background = element_rect(fill = NA, colour = NA),
    legend.key        = element_rect(fill = NA, colour = NA),
    panel.border = element_rect(color = "black", fill = NA, size = 1)
  )+
  ggsave("D:/感知研究论文/图片/fig2e1.png", dpi = 600, height = 4.5, width = 6)


###act_willing
df_lorenz_core <- df3_act %>%
  filter(
    !is.na(Year),
    !is.na(pop),
    !is.na(pop_low),
    !is.na(perCO)
  ) %>%
  group_by(Year) %>%
  arrange(perCO, .by_group = TRUE) %>%
  mutate(
    total_pop      = sum(pop,     na.rm = TRUE),
    total_pop_low  = sum(pop_low, na.rm = TRUE),
    pop_share      = pop     / total_pop,
    pop_low_share  = if_else(total_pop_low > 0, pop_low / total_pop_low, 0),
    cum_pop_share      = cumsum(pop_share),
    cum_pop_low_share  = cumsum(pop_low_share)
  ) %>%
  filter(total_pop_low > 0) %>%
  select(Year, cum_pop_share, cum_pop_low_share) %>%
  ungroup()
df_lorenz_zero <- df_lorenz_core %>%
  distinct(Year) %>%
  mutate(
    cum_pop_share     = 0,
    cum_pop_low_share = 0
  )
df_lorenz <- bind_rows(df_lorenz_zero, df_lorenz_core) %>%
  arrange(Year, cum_pop_share)

ggplot(df_lorenz,
       aes(x = cum_pop_share,
           y = cum_pop_low_share,
           color = factor(Year),
           fill  = factor(Year),
           group = Year)) +
  # 45° 等分线
  geom_abline(
    intercept = 0, slope = 1,
    linetype  = "dashed",
    color     = "#666666",      # 自定义颜色
    linewidth = 0.8
  ) +
  # 面积填充
  geom_area(alpha = 0.2, position = "identity") +
  # 曲线
  geom_line(linewidth = 2, lineend = "round") +
  labs(
    x = "Population share (emissions: low → high)",
    y = expression("Population share (" * CPRG[Action] * " < 0)"),
    color = "Year",
    fill  = "Year"
  ) +
  scale_x_continuous(limits = c(0, 1), expand = c(0, 0)) +
  scale_y_continuous(
    limits = c(0, 1),
    expand = expansion(mult = c(0, 0.02))  # 上边留 2% 空间
  )+
  
  scale_color_manual(
    values = c(
      "2010" = "#4575B4",
      "2020" = "#D73027"
    )
  ) +
  scale_fill_manual(
    values = c(
      "2010" = "#4575B4",
      "2020" = "#D73027"
    )
  ) +
  theme_classic()+
  theme(
    axis.text.x  = element_text(color = "black", size = 14),
    axis.text.y  = element_text(color = "black", size = 14),
    axis.title.x = element_text(size = 18),
    axis.title.y = element_text(size = 18),
    legend.position = c(0.2, 0.8),
    legend.text = element_text(size = 14),
    legend.title = element_text(size = 14),
    legend.background = element_rect(fill = NA, colour = NA),
    legend.key        = element_rect(fill = NA, colour = NA),
    panel.border = element_rect(color = "black", fill = NA, size = 1)
  )+
  ggsave("D:/感知研究论文/图片/fig2e2.png", dpi = 600, height = 4.5, width = 6)


##############################箱线图存着############################################
df3_per$Year<-as.character(df3_per$Year)
df3_per<-left_join(df3_per,perGDP_long,by=c("ISO3"="code","Year"="Year"))
df3_per <- df3_per %>%
  group_by(Year) %>% 
  mutate(
    pergdp_decile = ntile(pergdp, 10)   # 1–10，1为最低，10为最高
  ) %>%
  ungroup()

df3_per <- df3_per %>%
  drop_na()  ###有一个国家缺乏

data_box <- df3_per %>%
  filter(
    !is.na(pergdp_decile),
    !is.na(mismatch_score),
    !is.na(Year)
  ) %>%
  mutate(
    pergdp_decile = as.numeric(pergdp_decile)
  )

p_main <- ggplot(data_box,
                 aes(x = pergdp_decile,
                     y = mismatch_score)) +
  geom_hline(
    yintercept = 0,
    linetype   = "dashed",
    colour     = "grey60",
    linewidth  = 0.4
  ) +
  geom_boxplot(
    aes(
      group  = interaction(Year, pergdp_decile),
      colour = factor(Year)
    ),
    fill         = NA,
    position     = position_dodge(width = 0.6),
    width        = 0.35,
    outlier.size = 0.8,
    outlier.alpha= 0.6
  ) +
  geom_smooth(
    method = "loess",
    se     = TRUE,
    level    = 0.95,
    span   = 0.8,
    colour  = "#F58787",
    linewidth = 0.6
  )+
  scale_x_continuous(
    breaks = 1:10,
    labels = paste0(10 * (1:10), "%")
  ) +
  scale_color_manual(
    name   = "Year",
    values = c(
      `2010` = "#1b9e77",
      `2020` = "#7570b3"
    )
  ) +
  labs(
    x      = "per capita GDP percentile (%)",
    y      = "CPRG: physical and perceived climate risks"
  ) +
  theme_classic() +
  theme(
    axis.text.x  = element_text(color = "black", size = 12),
    axis.text.y  = element_text(color = "black", size = 12),
    axis.title.x = element_text(size = 14),
    axis.title.y = element_text(size = 14),
    legend.position = "none"
  )+
ggsave("D:/感知研究论文/图片/fig2d.png", dpi = 600, height = 4, width = 7)


