library(ggplot2)
library(patchwork)

df2 <- data.frame(
  year       = 2010:2025,
  gdp_growth = c(8.33, 6.33, 6.14, 5.85, 2.38, 3.25, 3.95, 2.52,
                 3.97, 2.24, -10.93, 13.42, 2.82, -0.35, 3.52, 3.43),
  credit_pct_gdp = c(30.26, 32.31, 34.04, 37.72, 40.90, 43.87, 42.81, 42.41,
                     43.90, 44.72, 55.31, 47.12, 45.65, 42.95, 39.62, NA)
)
print(names(df2))   # should print: "year" "gdp_growth" "credit_pct_gdp"

# Period averages (pandemic years 2020 and 2021 left out)
periods <- data.frame(start = c(2010, 2014, 2022), end = c(2013, 2019, 2025))
periods$avg <- c(
  mean(df2$gdp_growth[df2$year >= 2010 & df2$year <= 2013]),
  mean(df2$gdp_growth[df2$year >= 2014 & df2$year <= 2019]),
  mean(df2$gdp_growth[df2$year >= 2022 & df2$year <= 2025])
)
periods$label <- paste0(round(periods$avg, 1), "% avg")
print(periods)      # should show 6.7, 3.1, 2.4

blue <- "#0072B2"
grey <- "#A6A6A6"
base <- theme_minimal(base_size = 11) +
  theme(panel.grid.minor = element_blank(),
        plot.title = element_text(face = "bold", size = 11))

p_gdp <- ggplot(df2, aes(x = year, y = gdp_growth)) +
  geom_col(fill = grey, width = 0.7) +
  geom_hline(yintercept = 0, colour = "grey40") +
  geom_segment(data = periods,
               aes(x = start - 0.45, xend = end + 0.45, y = avg, yend = avg),
               colour = blue, linewidth = 1.2, inherit.aes = FALSE) +
  geom_text(data = periods,
            aes(x = start - 0.45, y = avg + 1.8, label = label),
            colour = blue, hjust = 0, size = 3.2, fontface = "bold",
            inherit.aes = FALSE) +
  scale_x_continuous(breaks = c(2010, 2015, 2020, 2025)) +
  labs(title = "Real GDP growth", x = NULL, y = "Annual %") +
  base

p_credit <- ggplot(subset(df2, !is.na(credit_pct_gdp)),
                   aes(x = year, y = credit_pct_gdp)) +
  geom_line(colour = blue, linewidth = 1) +
  geom_point(colour = blue, size = 1.8) +
  annotate("text", x = 2020, y = 59, label = "2020: 55.3%",
           size = 3.2, fontface = "bold") +
  scale_x_continuous(breaks = c(2010, 2015, 2020, 2025), limits = c(2010, 2025)) +
  scale_y_continuous(limits = c(0, 62), breaks = seq(0, 60, 20)) +
  labs(title = "Domestic credit to private sector", x = NULL, y = "% of GDP") +
  base

fig2 <- (p_gdp | p_credit) +
  plot_annotation(
    title    = "Figure 2. Average growth fell from 6.7% to 2.4%, and private credit has fallen back since 2020",
    subtitle = "Peru, annual data, 2010 to 2025. Blue lines are period averages; 2020 and 2021 are left out. Credit ends in 2024.",
    caption  = "Source: World Bank, World Development Indicators, NY.GDP.MKTP.KD.ZG and FS.AST.PRVT.GD.ZS; author calculations."
  )

print(fig2)
ggsave("figure2_peru_growth_credit.png", fig2, width = 10, height = 4.5, dpi = 300)
