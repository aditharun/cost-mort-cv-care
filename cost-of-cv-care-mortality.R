#https://meps.ahrq.gov/about_meps/Price_Index.shtml#:~:text=Most%20often%2C%20comparisons%20are%20made,2011%2C%20after%20accounting%20for%20inflation

#expenditures in nominal dollars and in the millions of dollars


#underlying cause of death - circulatory diseases
#1999-2023 by Year AAMR with 95% CI


## Read and combine CVD datasets (1999–2020 and 2021–2023)
## Requires: readxl, dplyr
suppressPackageStartupMessages({
library(readxl)
library(dplyr)
library(tidyr)
library(ggplot2)
library(cowplot)
library(ggrepel)
})

file_1999_2020 <- "cvd-1999-2020.xlsx"
file_2021_2023 <- "cvd-2021-2023.xlsx"

cvd_1999_2020 <- read_excel(path = file_1999_2020)
cvd_2021_2023 <- read_excel(path = file_2021_2023)

cvd <- bind_rows(cvd_1999_2020, cvd_2021_2023)

## Optional: inspect the combined data
## print(dim(cvd))
## head(cvd)

## Read MEPS trends (sheet 4) as 'cost'
meps_file <- "MEPS_HC_MedicalConditions_Trends.xlsx"
cost <- read_excel(path = meps_file, sheet = 4)

## Read price index and keep only year and GDP columns
price_index_file <- "price-index.xlsx"
price_index_raw <- read_excel(path = price_index_file)


cost <- cost %>% left_join(price_index_raw) %>% mutate(real_cost = `Measure Values` * GDP * (1/price_index_raw$GDP[price_index_raw$Year == 2022])) %>% select(1,2,4,5,11)

cvd %>% select(2,7,8,9) %>% magrittr::set_colnames(c("year", "aamr", "lb_aamr", "ub_aamr")) -> cvd

cost %>% magrittr::set_colnames(c("year", "condition", "name", "value", "real_cost")) %>% select(-value) -> cost

cost %>% group_by(year, name) %>% summarize(real_cost = sum(real_cost)) %>% ungroup() -> cost

cost_b <- cost %>% mutate(real_cost = real_cost / 1000)

cost_b %>% filter(name == "Estimate") %>% select(year, real_cost) %>% left_join(cvd %>% select(1,2), by=c('year'='year')) %>% filter(!is.na(aamr)) %>% filter(year %in% c(2000:2022))


cost_b %>% pivot_wider(names_from = "name", values_from = "real_cost") %>% magrittr::set_colnames(c("year", "lb_cost", "ub_cost", "cost", "error")) %>% select(-error) -> cost_b

df <- cost_b %>% left_join(cvd, by=c("year"="year")) %>% filter(year %in% c(2000:2022))

m <- lm(aamr ~ cost, data = df)
a_inv <- coef(m)[2] * -1         
b <- coef(m)[1] 
b_inv <- max(df$aamr) + min(df$aamr) - b         

p <- ggplot(df, aes(x = year)) +
  geom_line(aes(y = cost, color = "Cost of CVD Care"), linewidth = 1.1) +
  geom_errorbar(aes(ymin = lb_cost, ymax = ub_cost, color = "Cost of CV Care"), width = 0.25, alpha = 0.3) +
  geom_point(aes(y = cost, color = "Cost of CVD Care"), size = 3.2) +
  
  geom_line(aes(y = (aamr - b_inv)/a_inv, color = "CVD Mortality (AAMR)"), linewidth = 1.1) +
  geom_errorbar(aes(ymin = (lb_aamr - b_inv)/a_inv, ymax = (ub_aamr - b_inv)/a_inv, color = "CVD Mortality (AAMR)"), width = 0.25, alpha = 0.3) +
  geom_point(aes(y = (aamr - b_inv)/a_inv, color = "CVD Mortality (AAMR)"), size = 3.2) +
  
  scale_color_manual(
    values = c("Cost of CVD Care" = "steelblue", "CVD Mortality (AAMR)" = "firebrick"),
    name = NULL
  ) +
  scale_y_continuous(
    name = "Cost of CVD Care\n(Billions USD, 2022 Dollars)",
    limits = c(0, 300),
    breaks = seq(0, 300, 100),
    sec.axis = sec_axis(
      ~ a_inv * . + b_inv,
      name = "CVD Age-adjusted Mortality Rate",
      breaks = seq(220, 380, 40)
    )
  ) +
  scale_x_continuous(
    breaks = 2000:2022,
    labels = function(x) ifelse(x %in% c(2000, 2005, 2010, 2015, 2020), x, "")
  ) +
  labs(x = "Year") +
  theme_classic(base_size = 13) +
  theme(
    legend.position = "bottom",
    legend.title = element_blank(),
    axis.line = element_line(color = "black", linewidth = 0.6),
    axis.ticks = element_line(color = "black"),
    panel.grid = element_blank(),
    panel.border = element_rect(color = "black", fill = NA, linewidth = 0.6), 
    axis.title = element_text(size = 17), 
    axis.text = element_text(size = 15), 
    legend.text = element_text(size = 15)
  )


p_main <- ggplot(df, aes(x = year)) +
  geom_line(aes(y = cost, color = "Cost of CVD Care"), linewidth = 1.1) +
  geom_errorbar(aes(ymin = lb_cost, ymax = ub_cost, color = "Cost of CV Care"), width = 0.25, alpha = 0.3) +
  geom_point(aes(y = cost, color = "Cost of CVD Care"), size = 3.2) +
  
  geom_line(aes(y = aamr, color = "CVD Mortality (AAMR)"), linewidth = 1.1) +
  geom_errorbar(aes(ymin = lb_aamr, ymax = ub_aamr, color = "CVD Mortality (AAMR)"), width = 0.25, alpha = 0.3) +
  geom_point(aes(y = aamr, color = "CVD Mortality (AAMR)"), size = 3.2) +
  
  scale_color_manual(
    values = c("Cost of CVD Care" = "steelblue", "CVD Mortality (AAMR)" = "firebrick"),
    name = NULL
  ) +
  scale_y_continuous(
    name = "Cost of CVD Care\n(Billions USD, 2022 Dollars)",
    limits = c(0, 400),
    breaks = seq(0, 400, 100),
    sec.axis = sec_axis(
      ~ .,
      name = "CVD Age-adjusted Mortality Rate",
      breaks = seq(0, 400, 100)
    )
  ) +
  scale_x_continuous(
    breaks = 2000:2022,
    labels = function(x) ifelse(x %in% c(2000, 2005, 2010, 2015, 2020), x, "")
  ) +
  labs(x = "Year") +
  theme_classic(base_size = 13) +
  theme(
    legend.position = "bottom",
    legend.title = element_blank(),
    axis.line = element_line(color = "black", linewidth = 0.6),
    axis.ticks = element_line(color = "black"),
    panel.grid = element_blank(),
    panel.border = element_rect(color = "black", fill = NA, linewidth = 0.6), 
    axis.title = element_text(size = 17), 
    axis.text = element_text(size = 15), 
    legend.text = element_text(size = 15)
  )

## Ratio plot: AAMR per Billion USD of CV Care
df_ratio <- df %>%
  mutate(ratio = cost / aamr) %>%
  filter(!is.na(ratio))

readr::write_csv(df_ratio, "output.csv")

p_inset <- ggplot(df_ratio, aes(x = year, y = ratio)) +
  geom_line(color = "steelblue4", linewidth = 1.1) +
  geom_point(color = "steelblue4", size = 2.2) +
  scale_x_continuous(
    breaks = c(2000, 2005, 2010, 2015, 2020)
  ) +
  scale_y_continuous(
    name = "Cost / Mortality",
    expand = expansion(mult = c(0.02, 0.06))
  ) +
  labs(x = "Year") +
  theme_classic(base_size = 13) +
  theme(
    axis.line = element_line(color = "black", linewidth = 0.6),
    axis.ticks = element_line(color = "black"),
    panel.border = element_rect(color = "black", fill = NA, linewidth = 0.6),
    axis.text.y = element_text(size = 9)
  ) + geom_vline(xintercept = c(2000, 2010, 2020), color = "grey80", alpha = 0.4, size = 0.3)

## Compose inset (top-left)
final_plot <- ggdraw(p_main) +
  draw_plot(p_inset, x = 0.65, y = 0.15, width = 0.25, height = 0.28)

ggsave(filename = "fig.pdf", plot = final_plot, units = "in", height = 9, width = 10, device = cairo_pdf)

## Scatter of Cost (x) vs Mortality (y) with connecting line and year labels
p2 <- ggplot(df, aes(x = cost, y = aamr)) +
  geom_path(aes(order = year), color = "grey30", linewidth = 0.9) +
  geom_point(color = "black", size = 2.8) +
  ggrepel::geom_text_repel(
    aes(label = year),
    size = 3.5,
    max.overlaps = Inf,
    box.padding = 0.3,
    point.padding = 0.2,
    min.segment.length = 0,
    color = "grey20"
  ) +
  scale_x_continuous(
    name = "Cost of CVD Care (Billions USD, 2022 Dollars)",
    limits = c(70, 300),
    breaks = c(70, 140, 210, 280, 300)
  ) +
  scale_y_continuous(
    name = "CVD Age-adjusted Mortality Rate",
    limits = c(80, 350),
    breaks = c(80, 150, 220, 290, 350)
  ) +
  theme_classic(base_size = 13) +
  theme(
    axis.line = element_line(color = "black", linewidth = 0.6),
    axis.ticks = element_line(color = "black"),
    panel.grid = element_blank(),
    panel.border = element_rect(color = "black", fill = NA, linewidth = 0.6),
    axis.title = element_text(size = 17),
    axis.text = element_text(size = 15)
  )


p3 <- ggplot(df, aes(x = cost, y = aamr)) +
    geom_path(aes(order = year), color = "grey30", linewidth = 0.9) +
    geom_point(color = "black", size = 2.8) +
    ggrepel::geom_text_repel(
        aes(label = year),
        size = 3.5,
        max.overlaps = Inf,
        box.padding = 0.3,
        point.padding = 0.2,
        min.segment.length = 0,
        color = "grey20"
    ) +
    scale_x_continuous(
        name = "Cost of CVD Care (Billions USD, 2022 Dollars)",
        limits = c(70, 280),
        breaks = c(70, 140, 210, 280)
    ) +
    scale_y_continuous(
        name = "CVD Age-adjusted Mortality Rate",
        limits = c(200, 350),
        breaks = c(200, 250, 300, 350)
    ) +
    theme_classic(base_size = 13) +
    theme(
        axis.line = element_line(color = "black", linewidth = 0.6),
        axis.ticks = element_line(color = "black"),
        panel.grid = element_blank(),
        panel.border = element_rect(color = "black", fill = NA, linewidth = 0.6),
        axis.title = element_text(size = 17),
        axis.text = element_text(size = 15)
    )

ggsave(filename = "fig2.pdf", plot = p2, units = "in", height = 7, width = 8, device = cairo_pdf)

## Compose side-by-side panels: A = p_main, B = p2
final_plot_ab <- plot_grid(
  p_main,
  p2,
  labels = c("A", "B"),
  label_size = 18,
  label_fontface = "bold",
  ncol = 2,
  align = "hv",
  rel_widths = c(1, 1)
)

final_plot_ab_v2 <- plot_grid(
  p_main,
  p3,
  labels = c("A", "B"),
  label_size = 18,
  label_fontface = "bold",
  ncol = 2,
  align = "hv",
  rel_widths = c(1, 1)
)

ggsave(filename = "fig_composite_v1.pdf", plot = final_plot_ab, units = "in", height = 9, width = 16, device = cairo_pdf)

ggsave(filename = "fig_composite_v2.pdf", plot = final_plot_ab_v2, units = "in", height = 9, width = 16, device = cairo_pdf)