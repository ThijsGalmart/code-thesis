library(npcausal)

filename <- file.choose()
result <- readRDS(filename)

plot.ctseff(result)

plot(result$bw.risk$bw, result$bw.risk$risk)


#### OWN PLOTS ####

library(ggplot2)
library(dplyr)


df <- data.frame(
  a = result$res$a.vals,
  est = result$res$est,
  ci.ll = result$res$ci.ll,
  ci.ul = result$res$ci.ul
)

time_labels <- seq(from = as.POSIXct("2024-01-01 08:00"),
                   to   = as.POSIXct("2024-01-01 09:00"),
                   by   = "10 mins")

time_labels_fmt <- format(time_labels, "%H:%M")

# Plot
ggplot(df, aes(x = a, y = est)) +
  geom_ribbon(aes(ymin = ci.ll, ymax = ci.ul), alpha = 0.2) +
  geom_line(size = 1) +
  scale_x_continuous(
    breaks = seq(0, 60, by = 10),
    labels = time_labels_fmt
  ) +
  labs(
    x = "School start time",
    y = "Sleep quality",
    title = "Dose-response curve of school start time on sleep quality"
  ) +
  theme_minimal(base_size = 14)



####


df_zoom <- df[df$a >= 10 & df$a <= 40, ]

time_labels_zoom <- seq(
  from = as.POSIXct("2024-01-01 08:10"),
  to   = as.POSIXct("2024-01-01 08:40"),
  by   = "10 mins"
)

time_labels_zoom_fmt <- format(time_labels_zoom, "%H:%M")

# Plot (zoom)
ggplot(df_zoom, aes(x = a, y = est)) +
  geom_ribbon(aes(ymin = ci.ll, ymax = ci.ul), alpha = 0.2) +
  geom_line(size = 1) +
  scale_x_continuous(
    breaks = seq(10, 40, by = 10),
    labels = time_labels_zoom_fmt
  ) +
  labs(
    x = "School start time",
    y = "Sleep quality",
    title = "Dose-response curve of school start time on sleep quality"
  ) +
  theme_minimal(base_size = 14)

