library(fredr)
library(ggplot2)
library(dplyr)
library(patchwork)
library(scales)
library(broom)

fredr_set_key("4e14644dc5cea0e81946045f9bcf0646")

deq_rates <- fredr(
  series_id = "DRCCLACBS",
  observation_start = as.Date("1995-01-01"),
  observation_end = as.Date("2026-04-01")
)

unemploy_rates <- fredr(
  series_id = "UNRATE",
  observation_start = as.Date("1995-01-01"),
  observation_end = as.Date("2026-04-01"),
  aggregation_method = "eop",
  frequency = "q"
)

credit_card_rates <- fredr(
  series_id = "TERMCBCCALLNS",
  observation_start = as.Date("1995-01-01"),
  observation_end = as.Date("2026-04-01"),
  aggregation_method = "eop",
  frequency = "q"
)

head(deq_rates)
head(unemploy_rates)
head(credit_card_rates)

tables_rates <- deq_rates %>%
  select(date, "Delinquency Rate" = value) %>%
  inner_join(select(unemploy_rates, date, "Unemployment Rate" = value), by = "date") %>%
  inner_join(select(credit_card_rates, date, "Credit Card Interest Rate" = value), by = "date")

head(tables_rates)
nrow(tables_rates)
sum(is.na(tables_rates))

recessions <- list(
  annotate("rect", xmin = as.Date("2007-12-01"), xmax = as.Date("2009-06-30"),
           ymin = -Inf, ymax = Inf, fill = "gray70", alpha = 0.3),
  annotate("rect", xmin = as.Date("2020-02-01"), xmax = as.Date("2021-12-31"),
           ymin = -Inf, ymax = Inf, fill = "gray70", alpha = 0.3)
)

x_scale <- scale_x_date(date_breaks = "3 years", date_labels = "%Y")

plot_unemploy_rates <- ggplot(tables_rates, aes(date, `Delinquency Rate`)) +
  recessions +
  geom_line(color = "steelblue", linewidth = 1) +
  labs(x = NULL, y = "Delinquency (%)") +
  x_scale +
  theme_minimal(base_size = 14) +
  theme(panel.grid.minor = element_blank())

plot_deq_rates <- ggplot(tables_rates, aes(date, `Unemployment Rate`)) +
  recessions +
  geom_line(color = "firebrick", linewidth = 1) +
  labs(x = NULL, y = "Unemployment (%)") +
  x_scale +
  theme_minimal(base_size = 14)
  theme(panel.grid.minor = element_blank())

plot_credit_card_rates <- ggplot(tables_rates, aes(date, `Credit Card Interest Rate`)) +
  recessions +
  geom_line(color = "darkgreen", linewidth = 1) +
  labs(x = "Year", y = "Credit Rate (%)") +
  x_scale +
  theme_minimal(base_size = 14)
  theme(panel.grid.minor = element_blank())

figure_1 <- (plot_unemploy_rates / plot_deq_rates / plot_credit_card_rates) + 
  plot_annotation(
  title = "How Delinquency, Unemployment, and Card Rates Moved Together",
  subtitle = "U.S. quarterly data, 1995 to 2026",
  caption = "Source: Federal Reserve Economic Data (FRED)\nShaded = 2008-09 Recession and 2020-21 COVID Period",
  theme = theme(plot.title = element_text(hjust = 0.5, face = "bold"),
                plot.subtitle = element_text(hjust = 0.5))
)

deskstop_file <- path.expand("~/Desktop/fig1_timeseries.png")
ggsave(filename = deskstop_file, plot = figure_1, width = 11, height = 6, dpi = 300)
file.exists(deskstop_file)

scatter_1 <- ggplot(tables_rates, aes(`Unemployment Rate`, `Delinquency Rate`)) +
  geom_point(color = "steelblue", size = 2, alpha = 0.8) +
  geom_smooth(aes(color = "Linear"), method = "lm", 
              formula = y ~ x, se = FALSE) +
  geom_smooth(aes(color = "Quadratic"), method = "lm",
              formula = y ~ I(x^2), se = FALSE) +
  scale_color_manual(values = c("Linear" = "black", "Quadratic" = "firebrick")) +
  labs(x = "Unemployment Rate (%)", y = "Delinquency Rate (%)", color = NULL) +
  theme_minimal(base_size = 14) +
  theme(panel.grid.minor = element_blank())

scatter_2 <- ggplot(tables_rates, aes(`Credit Card Interest Rate`, `Delinquency Rate`)) +
  geom_point(color = "firebrick", size = 2, alpha = 0.8) +
  geom_smooth(method = "lm", formula = y ~ x, color = "black") +
  labs(x = "Credit Card Interest Rate (%)", y = "Delinquency Rate (%)", color = NULL) +
  theme_minimal(base_size = 14) +
  theme(panel.grid.minor = element_blank())
  
figure_2 <- (scatter_1 + scatter_2) +
  plot_layout(guides = "collect") +
  plot_annotation(
    title = "Delinquency vs. Unemployment and Credit Card Interest Rates",
    subtitle = "U.S. quarterly data, 1995 to 2026",
    caption = "Source: Federal Reserve Economic Data (FRED)",
    theme = theme(plot.title = element_text(hjust = 0.5, face = "bold"),
                  plot.subtitle = element_text(hjust = 0.5))
  ) & theme(legend.position = "bottom")

deskstop_file <- path.expand("~/Desktop/fig2_scatterplot.png")
ggsave(filename = deskstop_file, plot = figure_2, width = 11, height = 6, dpi = 300)
file.exists(deskstop_file)

model <- lm(`Delinquency Rate` ~ `Unemployment Rate` + `Credit Card Interest Rate`, data = tables_rates)
model_quad <- lm(`Delinquency Rate` ~ `Unemployment Rate` + I(`Unemployment Rate`^2) + `Credit Card Interest Rate`, data = tables_rates)
summary(model)
summary(model_quad)
tidy(model, conf.int = TRUE)
plot(model, which = 1)
plot(model, which = 2)
plot(model, which = 3)
summary(model)$r.squared

model_nocovid <- lm(`Delinquency Rate` ~ `Unemployment Rate` + `Credit Card Interest Rate`, 
                    data = filter(tables_rates, date < as.Date("2020-01-01") | date > as.Date("2021-12-31")))
summary(model_nocovid)
tidy(model_nocovid, conf.int = TRUE)
summary(model_nocovid)$r.squared



