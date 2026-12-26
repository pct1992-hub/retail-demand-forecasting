# One small chart per item, to review the weekly table by eye.

source("R/00_config.R")
FIG_DIR <- Sys.getenv("M5_FIG_DIR", "report/figures")
dir.create(FIG_DIR, recursive = TRUE, showWarnings = FALSE)

weekly <- read_csv(file.path(OUT_DIR, "weekly.csv"), show_col_types = FALSE,
                   col_types = cols(events = "c", event_types = "c"))
item_week <- weekly |>
  filter(status == "on_sale") |>
  group_by(volume_group, item_id, week_start) |>
  summarise(units = sum(units), quiet = all(zero_run_weeks >= 8), .groups = "drop") |>
  mutate(volume_group = factor(volume_group, c("high", "medium", "low")),
         panel = fct_reorder(paste0(item_id, " (", volume_group, ")"), as.integer(volume_group)))
quiet <- filter(item_week, quiet)
test_start <- sort(unique(weekly$week_start), decreasing = TRUE)[HOLDOUT_WEEKS]

chart <- ggplot(item_week, aes(week_start, units)) +
  geom_rect(data = quiet, aes(xmin = week_start, xmax = week_start + 7, ymin = -Inf, ymax = Inf),
            inherit.aes = FALSE, fill = "#d9d8d3") +
  geom_vline(xintercept = test_start, linewidth = 0.4, linetype = "dashed", colour = "#666666") +
  geom_line(colour = "#257de0", linewidth = 0.45) +
  facet_wrap(~panel, ncol = 4, scales = "free_y") +
  scale_x_date(date_breaks = "1 year", date_labels = "'%y", limits = range(weekly$week_start) + c(0, 7)) +
  scale_y_continuous(limits = c(0, NA), n.breaks = 4) +
  labs(title = "Many items stop selling for months at a time",
       subtitle = paste0("Weekly units, three test stores combined. Gray: every store that carried the item was in a run of 8 or more zero weeks.\n",
                         "Dashed line: start of the final 52 weeks, held back for testing. Each chart has its own vertical scale."),
       x = NULL, y = NULL, caption = "Source: M5 Forecasting (Walmart), Kaggle") +
  theme_minimal(base_size = 10) +
  theme(panel.grid.minor = element_blank(), panel.grid.major.x = element_blank(),
        panel.grid.major.y = element_line(colour = "#e6e5e0", linewidth = 0.3),
        strip.text = element_text(hjust = 0, face = "bold", colour = "#191919"),
        plot.title = element_text(face = "bold", size = 15), plot.title.position = "plot",
        plot.subtitle = element_text(colour = "#666666"), axis.text = element_text(colour = "#666666"),
        plot.background = element_rect(fill = "#ffffff", colour = NA))
ggsave(file.path(FIG_DIR, "step1_weekly_units.png"), chart, width = 13, height = 10, dpi = 160)
