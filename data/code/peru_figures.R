library(ggplot2)
library(patchwork)

df <- data.frame(
  year          = 2010:2025,
  inflation_pct = c(1.53, 3.37, 3.61, 2.77, 3.41, 3.40, 3.56, 2.99,
                    1.51, 2.25, 2.00, 4.27, 8.33, 6.46, 2.01, 1.53),
  debt_pct_gdp  = c(25.1, 23.1, 20.7, 19.9, 20.5, 23.7, 23.9, 24.8,
                    25.7, 26.5, 34.3, 35.5, 33.5, 32.4, 32.1, 30.1)
)
print(names(df))   # should print: "year" "inflation_pct" "debt_pct_gdp"

blue <- "#0072B2"
base <- theme_minimal(base_size = 11) +
  theme(panel.grid.minor = element_blank(),
        plot.title = element_text(face = "bold", size = 11))

p_infl <- ggplot(df, aes(x = year, y = inflation_pct)) +
  annotate("rect", xmin = -Inf, xmax = Inf, ymin = 1, ymax = 3, fill = "grey88") +
  annotate("text", x = 2025, y = 0.5, label = "BCRP target 1 to 3%",
           hjust = 1, size = 3.2, colour = "grey30") +
  geom_line(colour = blue, linewidth = 1) +
  geom_point(colour = blue, size = 1.8) +
  annotate("text", x = 2022, y = 8.93, label = "2022: 8.3%",
           size = 3.2, fontface = "bold") +
  scale_x_continuous(breaks = c(2010, 2015, 2020, 2025)) +
  scale_y_continuous(limits = c(0, 10), breaks = seq(0, 10, 2)) +
  labs(title = "Consumer price inflation", x = NULL, y = "Annual %") +
  base

p_debt <- ggplot(df, aes(x = year, y = debt_pct_gdp)) +
  geom_line(colour = blue, linewidth = 1) +
  geom_point(colour = blue, size = 1.8) +
  annotate("text", x = 2021, y = 37.5, label = "2021: 35.5%",
           size = 3.2, fontface = "bold") +
  scale_x_continuous(breaks = c(2010, 2015, 2020, 2025)) +
  scale_y_continuous(limits = c(0, 40), breaks = seq(0, 40, 10)) +
  labs(title = "General government gross debt", x = NULL, y = "% of GDP") +
  base

fig1 <- (p_infl | p_debt) +
  plot_annotation(
    title    = "Figure 1. Inflation returned to target after the 2022 spike, and debt stayed near 30% of GDP",
    subtitle = "Peru, annual data, 2010 to 2025",
    caption  = "Source: World Bank, World Development Indicators, FP.CPI.TOTL.ZG; IMF World Economic Outlook, GGXWDG_NGDP."
  )

print(fig1)
ggsave("figure1_peru_stability.png", fig1, width = 10, height = 4.5, dpi = 300)      
