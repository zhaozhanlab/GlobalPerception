######稳健性检测######
######(1.1)CPRG指标######
perception <- read_excel('严重性预测值1220.xlsx') %>%
  select(ISO3 = code, Year, perrisk = 严重性) %>%
  mutate(Year = as.integer(Year))

gain <- read.csv("gain.csv")
gain2 <- gain %>%
  gather(key = Year, value = objrisk, -ISO3) %>%
  mutate(Year = str_remove(string = Year, pattern = 'X')) %>%
  mutate(Year = as.integer(Year),
         objrisk = 1-objrisk/100) %>%
  filter(Year %in% c(2010, 2020))

df <- perception %>%
  left_join(gain2)

CRI<-read_excel("CRI总死亡.xlsx")
CRI <- dplyr::left_join(CRI, world2, by = c("Country" = "subunit"))
CRI <- CRI %>%
  rename(objrisk = CRI1)
CRI$objrisk<-173-CRI$objrisk

CRI <- CRI %>%
  distinct(ISO3, Year, .keep_all = TRUE)

df <- perception %>%
  left_join(CRI)

to_quantile <- function(x){
  x <- suppressWarnings(as.numeric(x))
  x[!is.finite(x)] <- NA
  Fhat <- ecdf(x[!is.na(x)])
  out <- rep(NA_real_, length(x))
  idx <- which(!is.na(x))
  out[idx] <- Fhat(x[idx])
  out
}

df2 <- df %>%
  group_by(Year) %>%
  mutate(
    rank_objrisk = to_quantile(objrisk),
    rank_perrisk = to_quantile(perrisk),
    
    # ====== 1) 你之前的算法：尾部权重大（alpha=1）======
    w_obj_base = abs(rank_objrisk - 0.5) / 0.5,   # = 2*|r-0.5|
    w_per_base = abs(rank_perrisk - 0.5) / 0.5,
    mismatch_base = (rank_perrisk - rank_objrisk) * sqrt(w_obj_base * w_per_base),
    
    # ====== 2) 不考虑权重：等权 ======
    mismatch_eq = (rank_perrisk - rank_objrisk),  # sqrt(1*1)=1
    
    # ====== 3) 尾部权重小 / 中间权重大：倒置权重 ======
    w_obj_mid = 1 - abs(rank_objrisk - 0.5) / 0.5,  # = 1 - 2*|r-0.5|
    w_per_mid = 1 - abs(rank_perrisk - 0.5) / 0.5,
    mismatch_mid = (rank_perrisk - rank_objrisk) * sqrt(w_obj_mid * w_per_mid)
  ) %>%
  ungroup()
mismatch_1<- df2 %>%
  dplyr::select(ISO3, Year, mismatch_base)

mismatch_2<- df2 %>%
  dplyr::select(ISO3, Year, mismatch_base)


mm_join <- mismatch_1 %>%
  dplyr::inner_join(mismatch_2, by = c("ISO3", "Year")) %>%
  dplyr::mutate(
    mismatch_base  = as.numeric(mismatch_base.x),
    mismatch_score = as.numeric(mismatch_base.y)
  ) %>%
  dplyr::filter(!is.na(mismatch_base), !is.na(mismatch_score))

# Spearman ρ + 显著性星号
ct <- cor.test(mm_join$mismatch_base, mm_join$mismatch_score, method = "spearman", exact = FALSE)
rho <- unname(ct$estimate)
p   <- ct$p.value

stars <- ifelse(p < 0.001, "***",
                ifelse(p < 0.01,  "**",
                       ifelse(p < 0.05,  "*", "")))

lab <- sprintf("\u03c1 = %.3f%s", rho, stars)

ggplot(mm_join, aes(x = mismatch_base, y = mismatch_score)) +
  geom_point(alpha = 0.7, size = 2) +
  geom_smooth(method = "lm", se = TRUE, linewidth = 1) +
  # 左上角，大字体
  annotate("text",
           x = -Inf, y = Inf, label = lab,
           hjust = -0.2, vjust = 5, size = 8)+
  theme_bw() +
  labs(
    x = expression(CPRG[Risk]~"(original)"),
    y = expression(CPRG[Risk]~"(recomputed)")
  )+
  theme(
    axis.text.x  = element_text(color = "black", size = 18),
    axis.text.y  = element_text(color = "black", size = 18),
    axis.title.x = element_text(size = 24),
    axis.title.y = element_text(size = 24),
    legend.position = "none",
    panel.border = element_rect(color = "black", fill = NA, size = 1)
  )+
  ggsave("D:/感知研究论文/图片/稳健性1.1a.png", dpi = 600, height = 6, width = 4.5)



#####
act_willing <- read_excel('行动意愿预测1225.xlsx') %>%
  select(ISO3 = code, Year, act_willing = 行动意愿) %>%
  mutate(Year = as.integer(Year))

perCO2 <- read.csv("perCO2.csv")
perCO2 <- perCO2 %>%
  gather(key = Year, value = perCO, -ISO3,-Name) %>%
  mutate(Year = str_remove(string = Year, pattern = 'X')) %>%
  mutate(Year = as.integer(Year)) %>%
  filter(Year %in% c(2010, 2020))
df <- act_willing %>%
  left_join(perCO2)


energy<-read_excel("人均能源消费.xlsx")
energy$perCO<-energy$energy

df <- act_willing %>%
  left_join(energy,by=c("ISO3"="code","Year"="Year"))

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

# 计算每个国家的 mismatch 指数（perCO vs act_willing）
df2 <- df %>%
  group_by(Year) %>%
  mutate(
    rank_perCO       = to_quantile(perCO),
    rank_act_willing = to_quantile(act_willing),
    
    # ====== 1) 尾部权重大（alpha=1）======
    w_perCO_base = abs(rank_perCO - 0.5) / 0.5,          # = 2*|r-0.5|
    w_act_base   = abs(rank_act_willing - 0.5) / 0.5,
    mismatch_base = (rank_act_willing - rank_perCO) * sqrt(w_act_base * w_perCO_base),
    
    # ====== 2) 等权（不加权）======
    mismatch_eq = (rank_act_willing - rank_perCO),
    
    # ====== 3) 中间权重大（倒置权重）======
    w_perCO_mid = 1 - abs(rank_perCO - 0.5) / 0.5,       # = 1 - 2*|r-0.5|
    w_act_mid   = 1 - abs(rank_act_willing - 0.5) / 0.5,
    mismatch_mid = (rank_act_willing - rank_perCO) * sqrt(w_act_mid * w_perCO_mid)
  ) %>%
  ungroup()

mismatch_3<- df2 %>%
  dplyr::select(ISO3, Year, mismatch_base)

mismatch_4<- df2 %>%
  dplyr::select(ISO3, Year, mismatch_base)

mm_join <- mismatch_3 %>%
  dplyr::inner_join(mismatch_4, by = c("ISO3", "Year")) %>%
  dplyr::mutate(
    mismatch_base  = as.numeric(mismatch_base.x),
    mismatch_score = as.numeric(mismatch_base.y)
  ) %>%
  dplyr::filter(!is.na(mismatch_base), !is.na(mismatch_score))

# Spearman ρ + 显著性星号
ct <- cor.test(mm_join$mismatch_base, mm_join$mismatch_score, method = "spearman", exact = FALSE)
rho <- unname(ct$estimate)
p   <- ct$p.value

stars <- ifelse(p < 0.001, "***",
                ifelse(p < 0.01,  "**",
                       ifelse(p < 0.05,  "*", "")))

lab <- sprintf("\u03c1 = %.3f%s", rho, stars)

ggplot(mm_join, aes(x = mismatch_base, y = mismatch_score)) +
  geom_point(alpha = 0.7, size = 2) +
  geom_smooth(method = "lm", se = TRUE, linewidth = 1) +
  # 左上角，大字体
  annotate("text",
           x = -Inf, y = Inf, label = lab,
           hjust = -0.2, vjust = 5, size = 8)+
  theme_bw() +
  labs(
    x = expression(CPRG[Action]~"(original)"),
    y = expression(CPRG[Action]~"(recomputed)")
  )+
  theme(
    axis.text.x  = element_text(color = "black", size = 18),
    axis.text.y  = element_text(color = "black", size = 18),
    axis.title.x = element_text(size = 24),
    axis.title.y = element_text(size = 24),
    legend.position = "none",
    panel.border = element_rect(color = "black", fill = NA, size = 1)
  )+
  ggsave("D:/感知研究论文/图片/稳健性1.1b.png", dpi = 600, height = 6, width = 4.5)



flood<-read_excel("洪水影响人数.xlsx")
flood_sub <- flood %>%
  filter(
    Year %in% c(2010,2020)
  ) %>%
  mutate(
    year = if_else(Year < 2014, 2010L, 2020L)  # <2018 归到 2010，否则归到 2020
  )
flood_sub$Year<-as.character(flood_sub$Year)
flood_sub$year<-as.character(flood_sub$year)
mismatch <- mismatch_1%>%
  select(ISO3, Year,mismatch_base)
mismatch$Year<-as.character(mismatch$Year)
flood_sub<-left_join(flood_sub,mismatch,by=c("ISO3"="ISO3","year"="Year"))
flood_sub<-left_join(flood_sub,perGDP_long,by=c("ISO3"="code","Year"="Year"))
flood_sub<-left_join(flood_sub,pop_long,by=c("ISO3"="code","Year"="Year"))
flood_sub<-left_join(flood_sub,oldpop_long,by=c("ISO3"="code","Year"="Year"))
flood_sub$dead_ratio<-flood_sub$dead/flood_sub$Affected*100000

idx_drop <- flood_sub %>%
  mutate(.rid = row_number()) %>%          # 原数据行号
  filter(!is.na(dead_ratio)) %>%
  slice_max(order_by = dead_ratio, n = 5, with_ties = FALSE) %>%
  pull(.rid)
flood_sub_trim <- flood_sub[-idx_drop, ]

mod_trim1 <- lm(dead_ratio ~ severity*mismatch_base +log(pergdp) +oldpop+factor(Year)+area,
               data = flood_sub_trim)
summary(mod_trim1)

mod_trim2 <- lm(dead_ratio ~ severity*mismatch_base +log(pergdp) +oldpop+factor(Year)+area,
                data = flood_sub_trim)
summary(mod_trim2)

mod_trim3 <- lm(dead_ratio ~ severity*mismatch_base +log(pergdp) +oldpop+factor(Year)+area,
                data = flood_sub)
summary(mod_trim3)


sig_stars <- function(p){
  ifelse(is.na(p), "",
         ifelse(p < 0.001, "***",
                ifelse(p < 0.01,  "**",
                       ifelse(p < 0.05,  "*", ""))))
}

fmt_num <- function(x, digits = 3){
  ifelse(is.na(x), "", formatC(x, format = "f", digits = digits))
}

# =============== 2) tidy models (coef + se) ===============
tidy_one <- function(mod, model_name){
  tt <- broom::tidy(mod) %>%
    mutate(
      stars = sig_stars(p.value),
      est   = fmt_num(estimate),
      se    = fmt_num(std.error),
      cell  = paste0(est, stars, "\n(", se, ")"),
      model = model_name
    ) %>%
    select(term, model, cell)
  
  # fit stats
  gl <- broom::glance(mod)
  stats <- tibble(
    term = c("N", "R-squared", "Adj. R-squared"),
    model = model_name,
    cell = c(
      as.character(gl$nobs),
      fmt_num(gl$r.squared),
      fmt_num(gl$adj.r.squared)
    )
  )
  
  bind_rows(tt, stats)
}

t1 <- tidy_one(mod_trim1, "Model (1)")
t2 <- tidy_one(mod_trim2, "Model (2)")

tab <- bind_rows(t1, t2) %>%
  tidyr::pivot_wider(names_from = model, values_from = cell) %>%
  arrange(match(term, c(
    # 把主要项放前面（可按你习惯调整顺序）
    "severity", "mismatch_base", "severity:mismatch_base",
    "log(pergdp)", "oldpop",
    # 因子项很多，这里先放后面；你也可以把它们去掉不展示
    "factor(Year)", "area",
    "N", "R-squared", "Adj. R-squared"
  )), term)

# =============== 3) 可选：把 term 改成更友好的显示名 ===============
tab <- tab %>%
  mutate(
    term = dplyr::case_when(
      term == "(Intercept)" ~ "Intercept",
      
      # interaction + main
      term %in% c("severity:mismatch_base", "mismatch_base:severity") ~ "severity × CPRG_risk",
      term == "mismatch_base" ~ "CPRG_risk",
      term == "severity" ~ "severity",
      
      # controls
      term == "oldpop" ~ "Older population share",
      term == "log(pergdp)" ~ "log(GDP per capita)",
      
      # factor dummy terms for area (if area is a factor, terms look like areaXXX)
      stringr::str_detect(term, "^area") ~ stringr::str_replace(term, "^area", "Affected area"),
      
      TRUE ~ term
    )
  )

# =============== 4) make three-line table (booktabs) and export ===============
ft <- flextable(tab) %>%
  set_header_labels(term = "") %>%
  autofit() %>%
  theme_booktabs() %>%                   # 三线表风格
  align(align = "center", part = "all") %>%
  align(j = 1, align = "left", part = "all") %>%
  fontsize(size = 11, part = "all") %>%
  line_spacing(space = 1)

doc <- read_docx() %>%
  body_add_par("Regression results", style = "heading 1") %>%
  body_add_flextable(ft) %>%
  body_add_par("Notes: Cells report coefficient estimates with standard errors in parentheses. * p<0.05, ** p<0.01, *** p<0.001.", style = "Normal")

print(doc, target = "稳健性检验1.5a.docx")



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
df_act_year<-read_excel("df_act_year1225.xlsx")
df_act_year$Year<-as.character(df_act_year$Year)
df3_act_sub <- df2 %>%
  dplyr::select(ISO3, Year, mismatch_arith,mismatch_harm,mismatch_rms)
df3_act_sub$Year<-as.character(df3_act_sub$Year)
df_act_year<-left_join(df_act_year,df3_act_sub,by=c("code"="ISO3","Year"="Year"))
df_act_year<-left_join(df_act_year,perGDP_long,by=c("code","Year"))
df_act_year<-left_join(df_act_year,percum_long,by=c("code","Year"))
df_act_year<-left_join(df_act_year,clean_long,by=c("code","Year"))
carbon<-read_excel("碳消费.xlsx")
carbon$Year<-as.character(carbon$Year)
carbon_in<-read_excel("碳消费强度.xlsx")
carbon_in$Year<-as.character(carbon_in$Year)
energy<-read_excel("人均能源消费.xlsx")
energy$Year<-as.character(energy$Year)
df_act_year<-left_join(df_act_year,carbon,by=c("code"="Code","Year"="Year"))
df_act_year<-left_join(df_act_year,energy,by=c("code"="code","Year"="Year"))

df_act_year <- df_act_year %>%
  mutate(
    income = case_when(
      income_group_full == "High"        ~ 4L,
      income_group_full == "Middle-High" ~ 3L,
      income_group_full == "Middle-Low"  ~ 2L,
      income_group_full == "Low"         ~ 1L,
      TRUE ~ NA_integer_
    )
  )

mod_trim3 <- lm(PerCO ~ income*mismatch_arith+log(pergdp)  + clean+percom,
          data =df_act_year)
summary(mod_trim3)

mod_trim4 <- lm(PerCO ~ income*mismatch_harm+log(pergdp)  + clean+percom,
                data =df_act_year)
summary(mod_trim4)

mod_trim5 <- lm(PerCO ~ income*mismatch_rms+log(pergdp)  + clean+percom,
                data =df_act_year)
summary(mod_trim5)

sig_stars <- function(p){
  ifelse(is.na(p), "",
         ifelse(p < 0.001, "***",
                ifelse(p < 0.01,  "**",
                       ifelse(p < 0.05,  "*", ""))))
}
fmt_num <- function(x, digits = 3){
  ifelse(is.na(x), "", formatC(x, format = "f", digits = digits))
}

# =============== 2) tidy models (coef + se) ===============
tidy_one <- function(mod, model_name){
  tt <- broom::tidy(mod) %>%
    mutate(
      stars = sig_stars(p.value),
      est   = fmt_num(estimate),
      se    = fmt_num(std.error),
      cell  = paste0(est, stars, "\n(", se, ")"),
      model = model_name
    ) %>%
    select(term, model, cell)
  
  gl <- broom::glance(mod)
  stats <- tibble(
    term = c("N", "R-squared", "Adj. R-squared"),
    model = model_name,
    cell = c(
      as.character(gl$nobs),
      fmt_num(gl$r.squared),
      fmt_num(gl$adj.r.squared)
    )
  )
  
  bind_rows(tt, stats)
}

t3 <- tidy_one(mod_trim3, "Model (3)")
t4 <- tidy_one(mod_trim4, "Model (4)")

tab <- bind_rows(t3, t4) %>%
  tidyr::pivot_wider(names_from = model, values_from = cell)

# =============== 3) rename terms for display ===============
pretty_term <- function(term){
  term %>%
    str_replace_all("\\bCPRGaction\\b", "CPRGaction") %>%  # 保险起见
    str_replace_all("\\bmismatch_base\\b", "CPRGaction") %>%  # 如果你忘了改变量名，这里也能显示成 CPRGaction
    str_replace_all("^log\\(pergdp\\)$", "log(GDP per capita)") %>%
    str_replace_all("\\bpergdp\\b", "GDP per capita") %>%      # 万一出现未 log 的情况
    str_replace_all("\\bclean\\b", "Clean energy share") %>%
    str_replace_all("\\bpercom\\b", "Consumption per capita") %>%
    str_replace_all("^income:CPRGaction$|^CPRGaction:income$", "income \u00d7 CPRGaction") %>%
    str_replace_all("^income:mismatch_base$|^mismatch_base:income$", "income \u00d7 CPRGaction") %>%
    str_replace_all("^income$", "income") %>%
    str_replace_all("^\\(Intercept\\)$", "Intercept")
}

tab <- tab %>%
  mutate(term = pretty_term(term))

# （可选）调整行顺序：把核心项放前，统计量放最后
order_vec <- c(
  "Intercept",
  "income",
  "CPRGaction",
  "income × CPRGaction",
  "log(GDP per capita)",
  "Clean energy share",
  "Consumption per capita",
  "N", "R-squared", "Adj. R-squared"
)

tab <- tab %>%
  mutate(.ord = match(term, order_vec)) %>%
  arrange(is.na(.ord), .ord, term) %>%
  select(-.ord)

# =============== 4) make three-line table and export ===============
ft <- flextable(tab) %>%
  set_header_labels(term = "") %>%
  autofit() %>%
  theme_booktabs() %>%  # 三线表
  align(align = "center", part = "all") %>%
  align(j = 1, align = "left", part = "all") %>%
  fontsize(size = 11, part = "all") %>%
  line_spacing(space = 1)

doc <- read_docx() %>%
  body_add_par("Regression results", style = "heading 1") %>%
  body_add_flextable(ft) %>%
  body_add_par("Notes: Cells report coefficient estimates with standard errors in parentheses. * p<0.05, ** p<0.01, *** p<0.001.", style = "Normal")

print(doc, target = "稳健性检验1.4b.docx")



####(1.2 换算法)####
perception <- read_excel('严重性预测值1220.xlsx') %>%
  select(ISO3 = code, Year, perrisk = 严重性) %>%
  mutate(Year = as.integer(Year))

gain <- read.csv("gain.csv")
gain2 <- gain %>%
  gather(key = Year, value = objrisk, -ISO3) %>%
  mutate(Year = str_remove(string = Year, pattern = 'X')) %>%
  mutate(Year = as.integer(Year),
         objrisk = 1-objrisk/100) %>%
  filter(Year %in% c(2010, 2020))

df <- perception %>%
  left_join(gain2)


act_willing <- read_excel('行动意愿预测1225.xlsx') %>%
  select(ISO3 = code, Year, perrisk= 行动意愿) %>%
  mutate(Year = as.integer(Year))

perCO2 <- read.csv("perCO2.csv")
perCO2_long <- perCO2 %>%
  pivot_longer(
    cols = -c(ISO3, Name),
    names_to = "Year",
    values_to = "objrisk"   # 这里把值列命名成 objrisk
  ) %>%
  mutate(Year = as.integer(str_remove(Year, "^X"))) %>%
  filter(Year %in% c(2010, 2020))
df <- act_willing %>%
  left_join(perCO2_long)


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



to_minmax <- function(x){
  x <- suppressWarnings(as.numeric(x))
  x[!is.finite(x)] <- NA_real_
  out <- rep(NA_real_, length(x))
  ok <- which(!is.na(x))
  if(length(ok) == 0) return(out)
  xmin <- min(x[ok]); xmax <- max(x[ok])
  if (xmax == xmin) { out[ok] <- 0.5; return(out) }
  out[ok] <- (x[ok] - xmin) / (xmax - xmin)
  out
}
df2_normmed <- df %>%
  group_by(Year) %>%
  mutate(
    r_obj = to_minmax(objrisk),
    r_per = to_minmax(perrisk),
    
    c_obj = median(r_obj, na.rm = TRUE),
    c_per = median(r_per, na.rm = TRUE),
    
    den_obj = max(c_obj, 1 - c_obj),
    den_per = max(c_per, 1 - c_per),
    
    w_obj = abs(r_obj - c_obj) / den_obj,
    w_per = abs(r_per - c_per) / den_per,
    
    mismatch_score = (r_per - r_obj) * sqrt(w_obj * w_per)
  ) %>%
  ungroup()


to_z_normcdf <- function(x){
  x <- suppressWarnings(as.numeric(x))
  x[!is.finite(x)] <- NA_real_
  out <- rep(NA_real_, length(x))
  ok <- which(!is.na(x))
  if (length(ok) == 0) return(out)
  
  mu <- mean(x[ok])
  sdv <- sd(x[ok])
  if (is.na(sdv) || sdv == 0) {  # 全部相等或不可算
    out[ok] <- 0.5
    return(out)
  }
  
  z <- (x - mu) / sdv
  out[ok] <- pnorm(z[ok])   # 映射到 (0,1)
  out
}
df2_normmed_z <- df %>%
  group_by(Year) %>%
  mutate(
    r_obj = to_z_normcdf(objrisk),
    r_per = to_z_normcdf(perrisk),
    
    c_obj = median(r_obj, na.rm = TRUE),
    c_per = median(r_per, na.rm = TRUE),
    
    den_obj = max(c_obj, 1 - c_obj),
    den_per = max(c_per, 1 - c_per),
    
    w_obj = abs(r_obj - c_obj) / den_obj,
    w_per = abs(r_per - c_per) / den_per,
    
    mismatch_score = (r_per - r_obj) * sqrt(w_obj * w_per)
  ) %>%
  ungroup()




m_base <- df2 %>%
  dplyr::select(ISO3, Year, mismatch_score) %>%
  dplyr::rename(mismatch_base = mismatch_score)

m_med <- df2_normmed %>%
  dplyr::select(ISO3, Year, mismatch_score) %>%
  dplyr::rename(mismatch_med = mismatch_score)

m_z <- df2_normmed_z %>%
  dplyr::select(ISO3, Year, mismatch_score) %>%
  dplyr::rename(mismatch_z = mismatch_score)

cmp_med <- dplyr::inner_join(m_base, m_med, by = c("ISO3","Year"))
cmp_z   <- dplyr::inner_join(m_base, m_z,   by = c("ISO3","Year"))

## =========
## 1) Pearson ρ + 显著性星号
## =========
sig_star <- function(p){
  dplyr::case_when(
    is.na(p)      ~ "",
    p < 0.001     ~ "***",
    p < 0.01      ~ "**",
    p < 0.05      ~ "*",
    TRUE          ~ ""
  )
}

pearson_rho_lab <- function(x, y){
  ct <- cor.test(x, y, method = "pearson", use = "complete.obs")
  rho <- unname(ct$estimate)
  sprintf("\u03c1 = %.3f%s", rho, sig_star(ct$p.value))  # ρ
}

lab_med <- pearson_rho_lab(cmp_med$mismatch_base, cmp_med$mismatch_med)
lab_z   <- pearson_rho_lab(cmp_z$mismatch_base,   cmp_z$mismatch_z)

## =========
## 2) 图：极值归一化 vs 原始
## =========
p_med <- ggplot(cmp_med, aes(x = mismatch_base, y = mismatch_med)) +
  geom_point(alpha = 0.5, size = 2) +
  geom_smooth(method = "lm", se = TRUE, linewidth = 1) +
  annotate("text",
           x = -Inf, y = Inf, label = lab_med,
           hjust = -0.2, vjust = 5, size = 8) +
  theme_bw() +
  labs(
    x = expression(CPRG[Action]~"(original)"),
    y = expression(CPRG[Action]~"(extreme~normalization)")
  ) +
  theme(
    axis.text.x  = element_text(color = "black", size = 18),
    axis.text.y  = element_text(color = "black", size = 18),
    axis.title.x = element_text(size = 24),
    axis.title.y = element_text(size = 24),
    legend.position = "none",
    panel.border = element_rect(color = "black", fill = NA, size = 1)
  )+
  ggsave("D:/感知研究论文/图片/稳健性1.2c.png", dpi = 600, height = 6, width = 4.5) 

## =========
## 3) 图：z-score vs 原始
## =========
p_z <- ggplot(cmp_z, aes(x = mismatch_base, y = mismatch_z)) +
  geom_point(alpha = 0.5, size = 2) +
  geom_smooth(method = "lm", se = TRUE, linewidth = 1) +
  annotate("text",
           x = -Inf, y = Inf, label = lab_z,
           hjust = -0.2, vjust = 5, size = 8) +
  theme_bw() +
  labs(
    x = expression(CPRG[Action]~"(original)"),
    y = expression(CPRG[Action]~"(z-score)")
  ) +
  theme(
    axis.text.x  = element_text(color = "black", size = 18),
    axis.text.y  = element_text(color = "black", size = 18),
    axis.title.x = element_text(size = 24),
    axis.title.y = element_text(size = 24),
    legend.position = "none",
    panel.border = element_rect(color = "black", fill = NA, size = 1)
  )+
  ggsave("D:/感知研究论文/图片/稳健性1.2d.png", dpi = 600, height = 6, width = 4.5) 


####(1.3 换权重)
to_quantile <- function(x){
  x <- suppressWarnings(as.numeric(x))
  x[!is.finite(x)] <- NA
  Fhat <- ecdf(x[!is.na(x)])
  out <- rep(NA_real_, length(x))
  idx <- which(!is.na(x))
  out[idx] <- Fhat(x[idx])
  out
}

df2 <- df %>%
  group_by(Year) %>%
  mutate(
    rank_objrisk = to_quantile(objrisk),
    rank_perrisk = to_quantile(perrisk),
    
    # ====== 1) 你之前的算法：尾部权重大（alpha=1）======
    w_obj_base = abs(rank_objrisk - 0.5) / 0.5,   # = 2*|r-0.5|
    w_per_base = abs(rank_perrisk - 0.5) / 0.5,
    mismatch_base = (rank_perrisk - rank_objrisk) * sqrt(w_obj_base * w_per_base),
    
    # ====== 2) 不考虑权重：等权 ======
    mismatch_eq = (rank_perrisk - rank_objrisk),  # sqrt(1*1)=1
    
    # ====== 3) 尾部权重小 / 中间权重大：倒置权重 ======
    w_obj_mid = 1 - abs(rank_objrisk - 0.5) / 0.5,  # = 1 - 2*|r-0.5|
    w_per_mid = 1 - abs(rank_perrisk - 0.5) / 0.5,
    mismatch_mid = (rank_perrisk - rank_objrisk) * sqrt(w_obj_mid * w_per_mid)
  ) %>%
  ungroup()


sig_star <- function(p){
  case_when(
    is.na(p)  ~ "",
    p < 0.001 ~ "***",
    p < 0.01  ~ "**",
    p < 0.05  ~ "*",
    TRUE      ~ ""
  )
}

# 生成 "ρ=..."（这里用Pearson相关，但符号按你要求写ρ）
rho_lab <- function(x, y){
  ct <- cor.test(x, y, method = "pearson", use = "complete.obs")
  sprintf("\u03c1 = %.3f%s", unname(ct$estimate), sig_star(ct$p.value))
}

# 对比函数：base vs other
compare_to_base <- function(data, other_var, label_other){
  d <- data %>%
    select(ISO3, Year, mismatch_base, all_of(other_var)) %>%
    rename(mismatch_other = all_of(other_var)) %>%
    mutate(delta = mismatch_other - mismatch_base)
  
  # 相关
  lab <- rho_lab(d$mismatch_base, d$mismatch_other)
  
  # 回归（看是否只是线性缩放/偏移）
  fit <- lm(mismatch_other ~ mismatch_base, data = d)
  co  <- coef(summary(fit))
  
  # 差值指标
  stats <- d %>%
    summarise(
      n = sum(complete.cases(mismatch_base, mismatch_other)),
      rho = cor(mismatch_base, mismatch_other, use = "complete.obs", method = "pearson"),
      slope = unname(coef(fit)["mismatch_base"]),
      intercept = unname(coef(fit)["(Intercept)"]),
      mae_delta = mean(abs(delta), na.rm = TRUE),
      sd_delta  = sd(delta, na.rm = TRUE),
      rmse_delta = sqrt(mean(delta^2, na.rm = TRUE)),
      max_abs_delta = max(abs(delta), na.rm = TRUE)
    ) %>%
    mutate(method = label_other)
  
  # 图1：散点
  p_scatter <- ggplot(d, aes(x = mismatch_base, y = mismatch_other)) +
    geom_point(alpha = 0.5, size = 2) +
    geom_smooth(method = "lm", se = TRUE, linewidth = 1) +
    annotate("text", x = -Inf, y = Inf, label = lab,
             hjust = -0.2, vjust = 5, size = 8) +
    theme_bw() +
    labs(
      x = expression(CPRG[Action]~"(base)"),
      y = bquote(CPRG[Action]~"(" * .(label_other) * ")")
    ) +
    theme(
      axis.text.x  = element_text(color = "black", size = 18),
      axis.text.y  = element_text(color = "black", size = 18),
      axis.title.x = element_text(size = 24),
      axis.title.y = element_text(size = 24),
      legend.position = "none",
      panel.border = element_rect(color = "black", fill = NA, size = 1)
    )
  
  # 图2：差值分布（可选）
  p_delta <- ggplot(d, aes(x = delta)) +
    geom_histogram(bins = 40, alpha = 0.8) +
    theme_bw() +
    labs(
      x = paste0(label_other, " − base"),
      y = "Count"
    )
  
  list(data = d, stats = stats, scatter = p_scatter, delta = p_delta)
}
res_eq  <- compare_to_base(df2, "mismatch_eq",  "equal-weight")
res_mid <- compare_to_base(df2, "mismatch_mid", "mid-weight")

res_eq$scatter
res_mid$scatter
ggsave("D:/感知研究论文/图片/稳健性1.3c.png",  plot = res_eq$scatter,  width = 4.5, height = 6,dpi = 600)
ggsave("D:/感知研究论文/图片/稳健性1.3d.png", plot = res_mid$scatter, width = 4.5, height = 6,dpi = 600)



###(1.4 换耦合)
to_quantile <- function(x){
  x <- suppressWarnings(as.numeric(x))
  x[!is.finite(x)] <- NA_real_
  ok <- which(!is.na(x))
  out <- rep(NA_real_, length(x))
  if(length(ok) == 0) return(out)
  Fhat <- ecdf(x[ok])
  out[ok] <- Fhat(x[ok])
  out
}

pmean <- function(w1, w2, p){
  if (p == 0) return(sqrt(w1 * w2))              # 几何均值
  ((w1^p + w2^p)/2)^(1/p)
}

df2 <- df %>%
  dplyr::group_by(Year) %>%
  dplyr::mutate(
    rank_objrisk = to_quantile(objrisk),
    rank_perrisk = to_quantile(perrisk),
    gap = rank_perrisk - rank_objrisk,
    w_obj = abs(rank_objrisk - 0.5) / 0.5,
    w_per = abs(rank_perrisk - 0.5) / 0.5,
    
    mismatch_geom  = gap * pmean(w_obj, w_per, 0),    # baseline（几何）
    mismatch_arith = gap * pmean(w_obj, w_per, 1),    # 算术平均
    mismatch_harm  = gap * pmean(w_obj, w_per, -1),   # 调和平均
    mismatch_rms   = gap * pmean(w_obj, w_per, 2)     # RMS
  ) %>%
  dplyr::ungroup()

sig_star <- function(p){
  dplyr::case_when(
    is.na(p)  ~ "",
    p < 0.001 ~ "***",
    p < 0.01  ~ "**",
    p < 0.05  ~ "*",
    TRUE      ~ ""
  )
}

rho_lab <- function(x, y){
  ct <- cor.test(x, y, method = "pearson", use = "complete.obs")
  sprintf("\u03c1 = %.3f%s", unname(ct$estimate), sig_star(ct$p.value))
}

# ---------- 2) long 数据 ----------
cmp_long <- df2 %>%
  dplyr::select(ISO3, Year, mismatch_geom, mismatch_arith, mismatch_harm, mismatch_rms) %>%
  tidyr::pivot_longer(
    cols = c(mismatch_arith, mismatch_harm, mismatch_rms),
    names_to = "spec",
    values_to = "mismatch_x"
  ) %>%
  dplyr::mutate(
    mismatch_y = mismatch_geom,
    spec = dplyr::recode(
      spec,
      mismatch_arith = "Arithmetic mean",
      mismatch_harm  = "Harmonic mean",
      mismatch_rms   = "RMS"
    )
  )

# ---------- 3) 每个 spec 的注释（固定左上角） ----------
ann <- cmp_long %>%
  dplyr::group_by(spec) %>%
  dplyr::summarise(
    lab = rho_lab(mismatch_x, mismatch_y),
    x = -Inf, y = Inf,
    .groups = "drop"
  )

# ---------- 4) 作图 ----------
ggplot(cmp_long, aes(x = mismatch_x, y = mismatch_y)) +
  geom_point(alpha = 0.45, size = 2) +
  geom_smooth(method = "lm", se = TRUE, linewidth = 1) +
  geom_abline(slope = 1, intercept = 0, linetype = "dashed", linewidth = 0.8) +
  facet_wrap(~spec, nrow = 1, scales = "free_x") +  # 如不想自由x轴，把 scales 删掉
  geom_text(
    data = ann,
    aes(x = x, y = y, label = lab),
    inherit.aes = FALSE,
    hjust = -0.2, vjust = 5, size = 8
  ) +
  theme_bw() +
  labs(
    x = expression(CPRG[Action]~"(recomputed)"),
    y = expression(CPRG[Action]~"(original)")
  ) +
  theme(
    axis.text.x  = element_text(color = "black", size = 18),
    axis.text.y  = element_text(color = "black", size = 18),
    axis.title.x = element_text(size = 24),
    axis.title.y = element_text(size = 24),
    legend.position = "none",
    strip.text = element_text(size = 24, face = "bold"),
    panel.border = element_rect(color = "black", fill = NA, size = 1)
  )+
  ggsave("D:/感知研究论文/图片/稳健性1.4b.png", dpi = 600, height = 6, width = 14)



####(换被影响的指标)

###灾害数据
zaihai<-read_excel("灾害滞后.xlsx")
zaihai_sub <- zaihai %>%
  filter(
    Year %in% c(2011, 2012, 2013,2014,2015,2021,2022,2023,2024)
  ) %>%
  mutate(
    year = if_else(Year < 2020, 2010L, 2020L)  # <2018 归到 2010，否则归到 2020
  )
zaihai_sub$Year<-as.character(zaihai_sub$Year)
zaihai_sub$year<-as.character(zaihai_sub$year)
mismatch <- df2 %>%
  select(ISO3, Year,mismatch_base,mismatch_eq,mismatch_mid)
mismatch$Year<-as.character(mismatch$Year)
zaihai_sub<-left_join(zaihai_sub,mismatch,by=c("ISO3"="ISO3","year"="Year"))
zaihai_sub<-left_join(zaihai_sub,perGDP_long,by=c("ISO3"="code","Year"="Year"))
zaihai_sub<-left_join(zaihai_sub,pop_long,by=c("ISO3"="code","Year"="Year"))
zaihai_sub<-left_join(zaihai_sub,oldpop_long,by=c("ISO3"="code","Year"="Year"))
zaihai_sub$dead_ratio<-zaihai_sub$Deaths/zaihai_sub$pop*100000
zaihai_sub$Affected<-zaihai_sub$Affected/100000

temp<-read_excel("年均温度.xlsx")
temp$Year<-as.character(temp$Year)
temp <- temp %>%
  group_by(ISO3, Year) %>%
  summarise(across(where(is.numeric), ~ mean(.x, na.rm = TRUE)), .groups = "drop")

HTD<-read_excel("全球极端灾害指数.xlsx")
HTD<-left_join(HTD,world2,by=c("Country"="subunit"))
HTD$severity<-HTD$LTD
HTD$Year<-as.character(HTD$Year)
zaihai_sub<-left_join(zaihai_sub,HTD,by=c("ISO3"="ISO3","Year"="Year"))
zaihai_sub<-left_join(zaihai_sub,temp,by=c("ISO3"="ISO3","Year"="Year"))
zaihai_temp <- zaihai_sub %>%
  filter(`Disaster Type` == "Extreme temperature")
zaihai_temp <- zaihai_temp %>%
  mutate(dead_ratio = dplyr::coalesce(dead_ratio, 0))
idx_drop <- zaihai_temp %>%
  mutate(.rid = row_number()) %>%
  filter(!is.na(HTD)) %>%
  slice_min(order_by = HTD, n =10, with_ties = FALSE) %>%
  pull(.rid)

zaihai_temp2 <- zaihai_temp[-idx_drop, ]


mod_trim1 <- lm(dead_ratio ~ Affected*mismatch_base +log(pergdp) +oldpop+factor(Year),
               data = zaihai_temp2)
summary(mod_trim1)
mod_trim2 <- lm(dead_ratio ~ Affected*mismatch_base +log(pergdp) +oldpop+factor(Year),
                data = zaihai_temp2)
summary(mod_trim2)


mod_trim3 <- lm(dead_ratio ~ Affected*mismatch_base +log(pergdp) +oldpop+factor(Year),
                data = zaihai_temp2)
summary(mod_trim3)



sig_stars <- function(p){
  ifelse(is.na(p), "",
         ifelse(p < 0.001, "***",
                ifelse(p < 0.01,  "**",
                       ifelse(p < 0.05,  "*", ""))))
}

fmt_num <- function(x, digits = 3){
  ifelse(is.na(x), "", formatC(x, format = "f", digits = digits))
}

tidy_one <- function(mod, model_name){
  tt <- broom::tidy(mod) %>%
    mutate(
      stars = sig_stars(p.value),
      est   = fmt_num(estimate),
      se    = fmt_num(std.error),
      cell  = paste0(est, stars, "\n(", se, ")"),
      model = model_name
    ) %>%
    select(term, model, cell)
  
  gl <- broom::glance(mod)
  stats <- tibble(
    term = c("N", "R-squared", "Adj. R-squared"),
    model = model_name,
    cell = c(
      as.character(gl$nobs),
      fmt_num(gl$r.squared),
      fmt_num(gl$adj.r.squared)
    )
  )
  
  bind_rows(tt, stats)
}

t1 <- tidy_one(mod_trim1, "Model (1)")
t2 <- tidy_one(mod_trim2, "Model (2)")
t3 <- tidy_one(mod_trim3, "Model (3)")

tab <- bind_rows(t1, t2, t3) %>%
  tidyr::pivot_wider(names_from = model, values_from = cell)

# term 显示名
tab <- tab %>%
  mutate(
    term = dplyr::case_when(
      term == "(Intercept)" ~ "Intercept",
      
      # interaction + main
      term %in% c("Affected:mismatch_base", "mismatch_base:Affected") ~ "Affected × CPRG_risk",
      term == "mismatch_base" ~ "CPRG_risk",
      term == "Affected" ~ "Affected",
      
      # controls
      term == "oldpop" ~ "Older population share",
      term == "log(pergdp)" ~ "log(GDP per capita)",
      
      TRUE ~ term
    )
  )

# 行顺序（Year 哑变量排后，统计量最后）
order_vec <- c(
  "Intercept",
  "Affected",
  "CPRG_risk",
  "Affected × CPRG_risk",
  "log(GDP per capita)",
  "Older population share",
  "N", "R-squared", "Adj. R-squared"
)

tab <- tab %>%
  mutate(.ord = match(term, order_vec)) %>%
  arrange(is.na(.ord), .ord, term) %>%
  select(-.ord)

# 输出三线表
ft <- flextable(tab) %>%
  set_header_labels(term = "") %>%
  autofit() %>%
  theme_booktabs() %>%
  align(align = "center", part = "all") %>%
  align(j = 1, align = "left", part = "all") %>%
  fontsize(size = 11, part = "all") %>%
  line_spacing(space = 1)

doc <- read_docx() %>%
  body_add_par("Regression results", style = "heading 1") %>%
  body_add_flextable(ft) %>%
  body_add_par(
    "Notes: Cells report coefficient estimates with standard errors in parentheses. * p<0.05, ** p<0.01, *** p<0.001.",
    style = "Normal"
  )

print(doc, target = "稳健性检验2.1a.docx")


mod_trim1 <- lm(dead_ratio ~ HTD*mismatch_base +log(pergdp) +oldpop+factor(Year)+Annual,
                data = zaihai_temp)
summary(mod_trim1)
mod_trim2 <- lm(dead_ratio ~ LTD*mismatch_base +log(pergdp) +oldpop+factor(Year)+Annual,
                data = zaihai_temp)
summary(mod_trim2)
sig_stars <- function(p){
  ifelse(is.na(p), "",
         ifelse(p < 0.001, "***",
                ifelse(p < 0.01,  "**",
                       ifelse(p < 0.05,  "*", ""))))
}

fmt_num <- function(x, digits = 3){
  ifelse(is.na(x), "", formatC(x, format = "f", digits = digits))
}

tidy_one <- function(mod, model_name){
  tt <- broom::tidy(mod) %>%
    mutate(
      stars = sig_stars(p.value),
      est   = fmt_num(estimate),
      se    = fmt_num(std.error),
      cell  = paste0(est, stars, "\n(", se, ")"),
      model = model_name
    ) %>%
    select(term, model, cell)
  
  gl <- broom::glance(mod)
  stats <- tibble(
    term = c("N", "R-squared", "Adj. R-squared"),
    model = model_name,
    cell = c(
      as.character(gl$nobs),
      fmt_num(gl$r.squared),
      fmt_num(gl$adj.r.squared)
    )
  )
  
  bind_rows(tt, stats)
}

t1 <- tidy_one(mod_trim1, "Model (1): HTD")
t2 <- tidy_one(mod_trim2, "Model (2): LTD")

tab <- bind_rows(t1, t2) %>%
  tidyr::pivot_wider(names_from = model, values_from = cell)

# ---- rename terms to English ----
tab <- tab %>%
  mutate(
    term = dplyr::case_when(
      term == "(Intercept)" ~ "Intercept",
      
      # main effects
      term == "HTD" ~ "Extreme hot days",
      term == "LTD" ~ "Extreme cold days",
      term == "Annual" ~ "Annual mean temperature",
      term == "mismatch_base" ~ "CPRG_risk",
      
      # interactions (both orders)
      term %in% c("HTD:mismatch_base", "mismatch_base:HTD") ~ "Extreme hot days × CPRG_risk",
      term %in% c("LTD:mismatch_base", "mismatch_base:LTD") ~ "Extreme cold days × CPRG_risk",
      
      # controls
      term == "log(pergdp)" ~ "log(GDP per capita)",
      term == "oldpop" ~ "Older population share",
      
      TRUE ~ term
    )
  )

# ---- row order (Year dummies will naturally fall to later rows) ----
order_vec <- c(
  "Intercept",
  "Extreme hot days",
  "Extreme cold days",
  "CPRG_risk",
  "Extreme hot days × CPRG_risk",
  "Extreme cold days × CPRG_risk",
  "Annual mean temperature",
  "log(GDP per capita)",
  "Older population share",
  "N", "R-squared", "Adj. R-squared"
)

tab <- tab %>%
  mutate(.ord = match(term, order_vec)) %>%
  arrange(is.na(.ord), .ord, term) %>%
  select(-.ord)

# ---- export Word (booktabs style) ----
ft <- flextable(tab) %>%
  set_header_labels(term = "") %>%
  autofit() %>%
  theme_booktabs() %>%
  align(align = "center", part = "all") %>%
  align(j = 1, align = "left", part = "all") %>%
  fontsize(size = 11, part = "all") %>%
  line_spacing(space = 1)

doc <- read_docx() %>%
  body_add_par("Regression results", style = "heading 1") %>%
  body_add_flextable(ft) %>%
  body_add_par(
    "Notes: Cells report coefficient estimates with standard errors in parentheses. * p<0.05, ** p<0.01, *** p<0.001.",
    style = "Normal"
  )

print(doc, target = "稳健性2.1b.docx")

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
df_act_year<-read_excel("df_act_year1225.xlsx")
df_act_year$Year<-as.character(df_act_year$Year)
df3_act_sub <- df2 %>%
  dplyr::select(ISO3, Year, mismatch_base)
df3_act_sub$Year<-as.character(df3_act_sub$Year)
df_act_year<-left_join(df_act_year,df3_act_sub,by=c("code"="ISO3","Year"="Year"))
df_act_year<-left_join(df_act_year,perGDP_long,by=c("code","Year"))
df_act_year<-left_join(df_act_year,percum_long,by=c("code","Year"))
df_act_year<-left_join(df_act_year,clean_long,by=c("code","Year"))
carbon<-read_excel("碳消费.xlsx")
carbon$Year<-as.character(carbon$Year)
carbon_cub<-carbon%>%
  filter(
  Year %in% c(2001,2002,2003,2004,2005)
) %>%
  mutate(
    year = if_else(Year < 2000, 2010L, 2020L)  # <2018 归到 2010，否则归到 2020
  )
carbon_cub$year<-as.character(carbon_cub$year)
carbon_cub<-left_join(carbon_cub,percum_long,by=c("Code"="code","Year"="Year"))
carbon_cub<-left_join(carbon_cub,perGDP_long,by=c("Code"="code","Year"="Year"))
carbon_cub<-left_join(carbon_cub,df3_act_sub,by=c("Code"="ISO3","year"="Year"))
carbon_cub<-left_join(carbon_cub,df_act_year,by=c("Code"="code","year"="Year"))
carbon_cub<-left_join(carbon_cub,clean_long,by=c("Code"="code","Year"="Year"))
carbon_cub <- carbon_cub %>%
  mutate(
    income = case_when(
      income_group_full == "High"        ~ 4L,
      income_group_full == "Middle-High" ~ 3L,
      income_group_full == "Middle-Low"  ~ 2L,
      income_group_full == "Low"         ~ 1L,
      TRUE ~ NA_integer_
    )
  )

mod_trim3 <- lm(PerCO ~ income*mismatch_base+log(pergdp)  + clean+percom,
                data =carbon_cub)
summary(mod_trim3)

mod_trim4 <- lm(PerCO ~ income*mismatch_base+log(pergdp)  + clean+percom+factor(Year),
                data =carbon_cub)
summary(mod_trim4)

mod_trim5 <- lm(PerCO ~ income*mismatch_rms+log(pergdp)  + clean+percom,
                data =df_act_year)
summary(mod_trim5)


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
df_act_year<-read_excel("df_act_year1225.xlsx")
df_act_year$Year<-as.character(df_act_year$Year)
df3_act_sub <- df2 %>%
  dplyr::select(ISO3, Year, mismatch_base,mismatch_eq,mismatch_mid)
df3_act_sub$Year<-as.character(df3_act_sub$Year)
df_act_year<-left_join(df_act_year,df3_act_sub,by=c("code"="ISO3","Year"="Year"))
df_act_year<-left_join(df_act_year,perGDP_long,by=c("code","Year"))
df_act_year<-left_join(df_act_year,percum_long,by=c("code","Year"))
df_act_year<-left_join(df_act_year,clean_long,by=c("code","Year"))
carbon<-read_excel("碳消费.xlsx")
carbon$Year<-as.character(carbon$Year)
carbon_in<-read_excel("碳消费强度.xlsx")
carbon_in$Year<-as.character(carbon_in$Year)
energy<-read_excel("人均能源消费.xlsx")
energy$Year<-as.character(energy$Year)
df_act_year<-left_join(df_act_year,carbon,by=c("code"="Code","Year"="Year"))
df_act_year<-left_join(df_act_year,energy,by=c("code"="code","Year"="Year"))
df_act_year<-left_join(df_act_year,carbon_in,by=c("code"="code","Year"="Year"))


carbon_in<-carbon_in%>%
  filter(
    Year %in% c(2005,2006,2007,2008,2009,2015,2016,2017,2018,2019)
  ) %>%
  mutate(
    year = if_else(Year < 2010, 2010L, 2020L)  # <2018 归到 2010，否则归到 2020
  )
carbon_in<-left_join(carbon_in,perGDP_long,by=c("code","Year"))
carbon_in<-left_join(carbon_in,percum_long,by=c("code","Year"))
carbon_in<-left_join(carbon_in,clean_long,by=c("code","Year"))
carbon_in$year<-as.character(carbon_in$year)
carbon_in<-left_join(carbon_in,df_act_year,by=c("code"="code","year"="Year"))





df_act_year <- df_act_year %>%
  mutate(
    income = case_when(
      income_group_full == "High"        ~ 4L,
      income_group_full == "Middle-High" ~ 3L,
      income_group_full == "Middle-Low"  ~ 2L,
      income_group_full == "Low"         ~ 1L,
      TRUE ~ NA_integer_
    )
  )
idx_drop <- df_act_year %>%
  mutate(.rid = row_number()) %>%
  filter(!is.na(INCO)) %>%
  slice_max(order_by = INCO, n = 5, with_ties = FALSE) %>%
  pull(.rid)

df_act_year2 <- df_act_year[-idx_drop, ]
df_act_year$energy<-df_act_year$energy/10000
mod_trim3 <- lm(INCO ~ income*mismatch_base+log(pergdp)  + clean+percom,
                data =carbon_in)
summary(mod_trim3)

mod_trim4 <- lm(energy ~ income*mismatch_base+log(pergdp)  + clean+percom+factor(Year),
                data =df_act_year)
summary(mod_trim4)

sig_stars <- function(p){
  ifelse(is.na(p), "",
         ifelse(p < 0.001, "***",
                ifelse(p < 0.01,  "**",
                       ifelse(p < 0.05,  "*", ""))))
}

fmt_num <- function(x, digits = 3){
  ifelse(is.na(x), "", formatC(x, format = "f", digits = digits))
}

tidy_one <- function(mod, model_name){
  tt <- broom::tidy(mod) %>%
    mutate(
      stars = sig_stars(p.value),
      est   = fmt_num(estimate),
      se    = fmt_num(std.error),
      cell  = paste0(est, stars, "\n(", se, ")"),
      model = model_name
    ) %>%
    select(term, model, cell)
  
  gl <- broom::glance(mod)
  stats <- tibble(
    term  = c("N", "R-squared", "Adj. R-squared"),
    model = model_name,
    cell  = c(
      as.character(gl$nobs),
      fmt_num(gl$r.squared),
      fmt_num(gl$adj.r.squared)
    )
  )
  
  bind_rows(tt, stats)
}

# 两个模型
t3 <- tidy_one(mod_trim3, "Model (1): Consumption-based carbon intensity (INCO)")
t4 <- tidy_one(mod_trim4, "Model (2): energy")

tab <- bind_rows(t3, t4) %>%
  tidyr::pivot_wider(names_from = model, values_from = cell)

# 英文化变量名（按你的变量名来）
tab <- tab %>%
  mutate(
    term = dplyr::case_when(
      term == "(Intercept)" ~ "Intercept",
      
      # main + interaction
      term == "income" ~ "income",
      term == "mismatch_base" ~ "CPRG_risk",
      term %in% c("income:mismatch_base", "mismatch_base:income") ~ "income × CPRG_risk",
      
      # controls
      term == "log(pergdp)" ~ "log(GDP per capita)",
      term == "clean" ~ "Clean energy share",
      term == "percom" ~ "Consumption per capita",
      
      TRUE ~ term
    )
  )

# 行顺序（Year哑变量自动排后，统计量最后）
order_vec <- c(
  "Intercept",
  "income",
  "CPRG_risk",
  "income × CPRG_risk",
  "log(GDP per capita)",
  "Clean energy share",
  "Consumption per capita",
  "N", "R-squared", "Adj. R-squared"
)

tab <- tab %>%
  mutate(.ord = match(term, order_vec)) %>%
  arrange(is.na(.ord), .ord, term) %>%
  select(-.ord)

# 导出三线表到 Word
ft <- flextable(tab) %>%
  set_header_labels(term = "") %>%
  autofit() %>%
  theme_booktabs() %>%
  align(align = "center", part = "all") %>%
  align(j = 1, align = "left", part = "all") %>%
  fontsize(size = 11, part = "all") %>%
  line_spacing(space = 1)

doc <- read_docx() %>%
  body_add_par("Regression results", style = "heading 1") %>%
  body_add_par(
    "Model (1) uses consumption-based carbon intensity (INCO) as the dependent variable. Model (2) uses energy as the dependent variable.",
    style = "Normal"
  ) %>%
  body_add_flextable(ft) %>%
  body_add_par(
    "Notes: Cells report coefficient estimates with standard errors in parentheses. * p<0.05, ** p<0.01, *** p<0.001.",
    style = "Normal"
  )

print(doc, target = "稳健性2.2a.docx")



policy<-read_excel("气候政策.xlsx")
policy <- read_excel("气候政策.xlsx",
                     col_types = c("text", "numeric")) %>%
  mutate(
    date = as.Date(date, origin = "1899-12-30"),  # Excel 1900 system
    Year = year(date)
  )
policy$num<-1
policy_sum <- policy %>%
  mutate(
    Year = as.character(Year),
    num  = as.numeric(num)
  ) %>%
  group_by(code, Year) %>%
  summarise(num_sum = sum(num, na.rm = TRUE), .groups = "drop")
policy_sum <- policy_sum %>%
  mutate(
    year = case_when(
      Year >= 2011 & Year <= 2015 ~ 2010L,
      Year >= 2021 & Year <= 2024 ~ 2020L,
      TRUE ~ as.integer(Year)
    )
  )
policy_sum <- policy_sum %>%
  filter(!Year %in% c(2010, 2020))
policy_sum$year<-as.character(policy_sum$year)
policy_sum<-left_join(policy_sum,df_act_year,by=c("code"="code","year"="Year"))
policy_sum_filt <- policy_sum %>%
  dplyr::filter(is.na(mismatch_base) | (mismatch_base >= -0.5 & mismatch_base <= 0.5)) %>%
  dplyr::arrange(dplyr::desc(num_sum)) %>%
  dplyr::mutate(.rn = dplyr::row_number()) %>%
  dplyr::filter(.rn > 20 | is.na(num_sum)) %>%
  dplyr::select(-.rn)
mod_trim1 <- lm(num_sum ~ income*mismatch_base+log(pergdp)  + clean+factor(Year),
          data =policy_sum)
summary(mod_trim1)

mod_trim2 <- lm(num_sum ~ income*mismatch_base+log(pergdp)  + clean+factor(Year),
                data =policy_sum_filt)
summary(mod_trim2)
