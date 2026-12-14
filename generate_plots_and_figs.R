library(dplyr)
library(ggplot2)
library(did)
library(broom)
library(fixest)
library(patchwork)

# load data
cam_df <- read.csv("/Users/devin/Documents/eco-726/camera_monthly_panel.csv")
city_df <- read.csv("/Users/devin/Documents/eco-726/citywide_monthly.csv")

# helper to format dynamic event-study output
make_es_df <- function(es_obj) {
  df <- subset(
    data.frame(e = es_obj$egt, estimate = es_obj$att.egt, se = es_obj$se.egt),
    e >= -11 & e <= 6
  )
  df$ci_low <- df$estimate - 1.96 * df$se
  df$ci_high <- df$estimate + 1.96 * df$se
  df
}

# produce att for injuries and collisions
att_collisions <- att_gt(
  yname = "log_total_collisions",
  tname = "t",
  idname = "ID",
  gname = "G",
  data = cam_df,
  panel = TRUE,
  control_group = "notyettreated",
  allow_unbalanced_panel = TRUE
)

att_injuries <- att_gt(
  yname = "log_total_injuries",
  tname = "t",
  idname = "ID",
  gname = "G",
  data = cam_df,
  panel = TRUE,
  control_group = "notyettreated",
  allow_unbalanced_panel = TRUE
)


### Figure 1 ###

es_collisions_df <- make_es_df(aggte(att_collisions, type = "dynamic"))
es_injuries_df <- make_es_df(aggte(att_injuries, type = "dynamic"))

collisions_plot <- ggplot(es_collisions_df, aes(x = e, y = estimate)) +
  geom_hline(yintercept = 0, linetype = "dashed") +
  geom_vline(xintercept = 0, linetype = "dotted") +
  geom_errorbar(aes(ymin = ci_low, ymax = ci_high), width = 0.2, color = "blue") +
  geom_point(color = "blue") +
  scale_x_continuous(breaks = -11:6) +
  labs(title = "", x = NULL, y = "ATT Estimate Collisions") +
  theme_minimal()

injuries_plot <- ggplot(es_injuries_df, aes(x = e, y = estimate)) +
  geom_hline(yintercept = 0, linetype = "dashed") +
  geom_vline(xintercept = 0, linetype = "dotted") +
  geom_errorbar(aes(ymin = ci_low, ymax = ci_high), width = 0.2, color = "orange") +
  geom_point(color = "orange") +
  scale_x_continuous(breaks = -11:6) +
  labs(title = "", x = "Months Since Camera Activation", y = "ATT Estimate Injuries") +
  theme_minimal()

collisions_plot / injuries_plot



### Figure 2 ###

cam_cohorts_df <- unique(cam_df[!is.na(cam_df$G), c("ID", "G")])
cal_months <- sort(unique(cam_df$t[!is.na(cam_df$t) & cam_df$t >= 201501]))

post_collisions_df <- tidy(att_collisions) %>%
  mutate(event_time = time - group) %>%
  filter(event_time >= 0, event_time <= 6, !is.na(estimate), !is.na(std.error))

post_injuries_df <- tidy(att_injuries) %>%
  mutate(event_time = time - group) %>%
  filter(event_time >= 0, event_time <= 6, !is.na(estimate), !is.na(std.error))

roll_rows <- list()
for (i in seq_along(cal_months)) {
  m <- cal_months[i]
  c_sub_df <- filter(post_collisions_df, time <= m)
  i_sub_df <- filter(post_injuries_df, time <= m)
  
  roll_rows[[i]] <- data.frame(
    cal_date = as.Date(paste0(m %/% 100, "-", m %% 100, "-01")),
    active_cams = sum(cam_cohorts_df$G <= m),
    c_est = mean(c_sub_df$estimate),
    i_est = mean(i_sub_df$estimate)
  )
}
roll_df <- bind_rows(roll_rows)

cum_camera <- ggplot(roll_df, aes(x = cal_date, y = active_cams)) +
  geom_col() +
  scale_x_date(date_breaks = "1 year", date_labels = "%Y") +
  labs(title = "Total Active Cameras & Cumulative ATT Over Time", x = NULL, y = "Active Cameras") +
  theme_minimal()

cum_coll_att <- ggplot(roll_df, aes(x = cal_date, y = c_est)) +
  geom_hline(yintercept = 0, linetype = "dashed") +
  geom_line(color = "blue") +
  scale_x_date(date_breaks = "1 year", date_labels = "%Y") +
  labs(subtitle = "Collisions", x = NULL, y = "ATT") +
  theme_minimal()
cum_inj_att <- ggplot(roll_df, aes(x = cal_date, y = i_est)) +
  geom_hline(yintercept = 0, linetype = "dashed") +
  geom_line(color = "orange") +
  scale_x_date(date_breaks = "1 year", date_labels = "%Y") +
  labs(subtitle = "Injuries", x = NULL, y = "ATT") +
  theme_minimal()

cum_camera / cum_coll_att / cum_inj_att


### Figure 3 ###

city_df$cal_date <- as.Date(paste0(city_df$t %/% 100, "-", city_df$t %% 100, "-01"))
city_2024_df <- subset(city_df, t <= 202412)

p_city_c <- ggplot(city_2024_df, aes(x = cal_date, y = city_coll)) +
  geom_line(color = "blue") +
  labs(title = "Citywide Reported Collisions", x = NULL, y = "Collisions") +
  theme_minimal()

p_city_i <- ggplot(city_2024_df, aes(x = cal_date, y = city_inj)) +
  geom_line(color = "orange") +
  labs(title = "Citywide Reported Injuries", x = NULL, y = "Injuries") +
  theme_minimal()

p_city_c / p_city_i



### Table 1 and 2

nyt_c <- mean(post_collisions_df$estimate)
nyt_c_se <- sqrt(mean(post_collisions_df$std.error^2) / nrow(post_collisions_df))
nyt_i <- mean(post_injuries_df$estimate)
nyt_i_se <- sqrt(mean(post_injuries_df$std.error^2) / nrow(post_injuries_df))

# citywide counts minus camera counts
cam_by_t_df <- cam_df %>%
  group_by(t) %>%
  summarise(
    cam_coll = sum(total_collisions, na.rm = TRUE),
    cam_inj = sum(total_injuries, na.rm = TRUE),
    .groups = "drop"
  )

rem_df <- left_join(city_df, cam_by_t_df, by = "t") %>%
  mutate(
    cam_coll = ifelse(is.na(cam_coll), 0, cam_coll),
    cam_inj = ifelse(is.na(cam_inj), 0, cam_inj),
    log_rem_c = log1p(pmax(city_coll - cam_coll, 0)),
    log_rem_i = log1p(pmax(city_inj - cam_inj, 0))
  )

# remainder comparison
rem_stack_df <- data.frame()
for (g in sort(unique(cam_df$G[!is.na(cam_df$G)]))) {
  cam_g_df <- cam_df %>%
    filter(G == g, t >= g, t <= g + 6) %>%
    group_by(t) %>%
    summarise(
      log_c = mean(log_total_collisions, na.rm = TRUE),
      log_i = mean(log_total_injuries, na.rm = TRUE),
      .groups = "drop"
    )
  
  rem_g_df <- filter(rem_df, t >= g, t <= g + 6)
  if (nrow(cam_g_df) > 0 && nrow(rem_g_df) > 0) {
    chunk_df <- merge(cam_g_df, rem_g_df, by = "t")
    chunk_df$stack_g <- g
    chunk_df$post_w <- as.integer(chunk_df$t > g)
    chunk_df$diff_c <- chunk_df$log_c - chunk_df$log_rem_c
    chunk_df$diff_i <- chunk_df$log_i - chunk_df$log_rem_i
    rem_stack_df <- bind_rows(rem_stack_df, chunk_df)
  }
}

rem_mod_c <- feols(diff_c ~ post_w | stack_g, data = rem_stack_df, cluster = ~stack_g)
rem_mod_i <- feols(diff_i ~ post_w | stack_g, data = rem_stack_df, cluster = ~stack_g)

# TWFE
cam_df$treated <- as.integer(cam_df$t >= cam_df$G)
twfe_mod_c <- feols(log_total_collisions ~ treated | ID + t, data = cam_df, cluster = ~ID)
twfe_mod_i <- feols(log_total_injuries ~ treated | ID + t, data = cam_df, cluster = ~ID)

tbl_df <- data.frame(
  Outcome = rep(c("Collisions", "Injuries"), each = 3),
  Method  = rep(c("NYT", "Remainder", "TWFE"), times = 2),
  Log_Est = c(
    nyt_c, coef(rem_mod_c)["post_w"], coef(twfe_mod_c)["treated"],
    nyt_i, coef(rem_mod_i)["post_w"], coef(twfe_mod_i)["treated"]
  ),
  SE = c(
    nyt_c_se, se(rem_mod_c)["post_w"], se(twfe_mod_c)["treated"],
    nyt_i_se, se(rem_mod_i)["post_w"], se(twfe_mod_i)["treated"]
  )
)
tbl_df$Pct_Est <- round((exp(tbl_df$Log_Est) - 1) * 100, 2)
tbl_df$Log_Est <- round(tbl_df$Log_Est, 4)
tbl_df$SE <- round(tbl_df$SE, 4)
print(tbl_df)
