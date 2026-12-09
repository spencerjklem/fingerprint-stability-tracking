# ---- Setup ----
library(readr)
library(dplyr)
library(tidyr)
library(ggplot2)
library(forcats)
library(RColorBrewer)
library(showtext)

setwd("~/Documents/Information Security & Privacy")

font_add_google("Roboto Serif")
font_add_google("Comfortaa")
showtext_auto()

theme_set(
  theme_gray(base_family = "Roboto Serif") +
    theme(plot.title = element_text(family = "Comfortaa"))
)

save_plot <- function(filename, plot, width = 6.57, height = 4.14) {
  showtext_opts(dpi = 300)
  ggsave(filename, plot, width = width, height = height, units = "in", dpi = 300)
  showtext_opts(dpi = 96)
}

# ---- Data ----
fp <- read_csv(
  "out/participants.csv",
  na = "NA", guess_max = Inf,
  col_types = cols(.default = col_guess(),
                   num_id = col_character(),
                   visitor_id = col_character())
)

# Some lines of data management had to be removed here to protect the participants
# of our study as per our agreement with the ethics board

# These lines merged some num_ids since they were the same individuals that
# accidentally used two ids. These lines also removed some test num_ids that
# were not intended to be part of the data collection.

meta <- c("id", "num_id", "visitor_id", "created_at")

fp_long <- fp |>
  mutate(across(-all_of(meta), as.character)) |>
  pivot_longer(-all_of(meta), names_to = "feature", values_to = "value")

# ---- Visit summary ----
obs_per_user <- fp |>
  group_by(num_id) |>
  summarise(n_obs = n(),
            first_visit = as.Date(min(created_at)),
            last_visit = as.Date(max(created_at)),
            span_days = as.numeric(last_visit - first_visit)) |>
  arrange(desc(n_obs))

print(obs_per_user, n = Inf)
obs_per_user |> count(n_obs, name = "n_users")
sum(obs_per_user$n_obs > 1)

# ---- Within-participant changes ----
changes <- fp_long |>
  group_by(num_id, feature) |>
  arrange(created_at, .by_group = TRUE) |>
  summarise(n = sum(diff(consecutive_id(value)) > 0), .groups = "drop") |>
  filter(n > 0)

changes |> pivot_wider(names_from = num_id, values_from = n, values_fill = 0)

wps <- changes |>
  count(feature, wt = n) |>
  mutate(feature = fct_reorder(feature, n, .desc = TRUE))

wps

feature_labels <- c(
  applePay = "Apple Pay", audio = "Audio",
  audioBaseLatency = "Audio Base Latency",
  canvas.geometry = "Canvas Geometry", canvas.text = "Canvas Text",
  dateTimeLocale = "Date Time Locale", deviceMemory = "Device Memory",
  fonts = "Fonts", fonts_n = "Number of Fonts",
  hardwareConcurrency = "Hardware Concurrency", languages = "Languages",
  plugins = "Plugins", plugins_n = "Number of Plugins",
  screenFrame = "Screen Frame", screenResolution = "Screen Resolution"
)

p_wps <- ggplot(wps, aes(x = feature, y = n, fill = feature)) +
  geom_col(color = "black", width = 0.75) +
  labs(title = "Accumulated Changes by Feature (n = 4)", y = "Number of Changes") +
  scale_x_discrete(labels = feature_labels) +
  scale_y_continuous(breaks = scales::breaks_pretty()) +
  scale_fill_manual(values = c(brewer.pal(8, "Set2"), brewer.pal(7, "Set3")),
                    guide = "none") +
  theme(axis.text.x = element_text(angle = 45, hjust = 1),
        axis.title.x = element_blank(),
        axis.title.y = element_text(margin = margin(r = 20)))

p_wps
save_plot("within_participant_changes.png", p_wps)

# ---- Between-participant distinctiveness ----
bpd <- fp |>
  arrange(created_at) |>
  distinct(num_id, .keep_all = TRUE) |>
  summarise(across(-all_of(meta), n_distinct)) |>
  pivot_longer(everything(), names_to = "feature", values_to = "n_unique") |>
  arrange(desc(n_unique))

p_bpd <- ggplot(bpd, aes(x = fct_reorder(feature, n_unique, .desc = TRUE), y = n_unique)) +
  geom_col(color = "black", width = 0.75) +
  labs(title = "Distribution of Between-Participant Distinctiveness by Feature",
       y = "Between-Participant Distinctiveness") +
  theme(axis.text.x = element_blank(),
        axis.title.x = element_blank(),
        axis.ticks.x = element_blank(),
        panel.grid.major.x = element_blank())

p_bpd
save_plot("between_participant_distinctiveness.png", p_bpd)

bpd_cat <- bpd |>
  slice_head(n = 25) |>
  mutate(category = case_when(
    grepl("^font", feature)   ~ "Fonts",
    grepl("^webGl", feature)  ~ "WebGL",
    grepl("^canvas", feature) ~ "Canvas",
    grepl("^screen", feature) ~ "Screen",
    grepl("^audio", feature)  ~ "Audio",
    feature %in% c("languages", "vendorFlavors") ~ "Browser & Language",
    TRUE ~ "Other"
  )) |>
  arrange(desc(n_unique), category, feature) |>
  mutate(feature = fct_inorder(feature))

p_bpd_top <- ggplot(bpd_cat, aes(x = feature, y = n_unique, fill = category)) +
  geom_col(color = "black", width = 0.75) +
  labs(title = "Most Distinctive Features Between Participants (n = 4)",
       x = "Features", y = "Distinctiveness", fill = "Category") +
  scale_fill_brewer(palette = "Set2") +
  theme(axis.text.x = element_blank(),
        axis.ticks.x = element_blank(),
        axis.title.y = element_text(margin = margin(r = 10)),
        legend.position = "bottom")

p_bpd_top
save_plot("between_participant_distinctiveness_top.png", p_bpd_top, width = 6.4)

# ---- Stability duration: by feature ----
repeat_ids <- obs_per_user$num_id[obs_per_user$n_obs > 1]

max_by_user_feature <- fp_long |>
  filter(num_id %in% repeat_ids) |>
  group_by(num_id, feature) |>
  arrange(created_at, .by_group = TRUE) |>
  mutate(run = consecutive_id(value)) |>
  group_by(num_id, feature, run) |>
  summarise(days = as.numeric(as.Date(max(created_at)) - as.Date(min(created_at))),
            .groups = "drop_last") |>
  summarise(days = max(days), .groups = "drop")

max_by_user <- max_by_user_feature |>
  group_by(num_id) |>
  summarise(max_days = max(days),
            n_features_at_max = sum(days == max(days)))

max_by_user

# ---- Stability duration: whole fingerprint ----
fingerprint_stability <- fp |>
  filter(num_id %in% repeat_ids) |>
  unite("fingerprint", -all_of(meta), sep = "|") |>
  group_by(num_id) |>
  arrange(created_at, .by_group = TRUE) |>
  mutate(run = consecutive_id(fingerprint)) |>
  group_by(num_id, run) |>
  summarise(days = as.numeric(as.Date(max(created_at)) - as.Date(min(created_at))),
            .groups = "drop")

user_stats <- fingerprint_stability |>
  group_by(num_id) |>
  summarise(n_runs = n(),
            mean_days = mean(days),
            var_days = var(days),
            max_days = max(days))

fingerprint_stability |>
  summarise(n_runs = n(), mean_days = mean(days),
            var_days = var(days), sd_days = sd(days))

user_stats |>
  summarise(mean_max = mean(max_days), var_max = var(max_days))

View(fingerprint_stability)
View(user_stats)

# ---- Stability duration: plots ----
ggplot(fingerprint_stability, aes(x = "", y = days)) +
  geom_boxplot(fill = "#66C2A5", width = 0.4, outlier.shape = NA) +
  geom_jitter(width = 0.1, height = 0, alpha = 0.5) +
  stat_summary(fun = mean, geom = "point", shape = 23, size = 3, fill = "white") +
  labs(title = "Duration of Fingerprint Stability",
       x = NULL, y = "Days Fingerprint Remained Identical")

ggplot(fingerprint_stability, aes(x = reorder(num_id, days, FUN = median), y = days)) +
  geom_boxplot(fill = "#8DA0CB") +
  labs(title = "Fingerprint Stability by Participant",
       x = "Participant", y = "Days Fingerprint Remained Identical") +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

p_lsp <- ggplot(user_stats, aes(x = "", y = max_days)) +
  stat_boxplot(geom = "errorbar", width = 0.15) +
  geom_boxplot(width = 0.4, fill = "#66C2A5", color = "black") +
  geom_hline(yintercept = 31, linetype = "dashed", color = "grey40") +
  annotate("text", x = 1, y = 31, label = "31 days", vjust = -0.5) +
  expand_limits(y = 34) +
  labs(title = "Longest Stable Period", x = NULL, y = "Days") +
  theme(axis.ticks.x = element_blank())

p_lsp
save_plot("longest_stable_period.png", p_lsp, width = 4.09)