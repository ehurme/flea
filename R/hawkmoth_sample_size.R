# How many samples does it take to tell flight, pre-flight warm-up and rest
# apart in the hawkmoth FleaTag recordings? Sensitivity of a window
# classifier to the window length (number of samples), at the recorded 210 Hz
# and at 105 Hz (every second sample, as a stand-in for the 105 Hz burst mode).
# Reads the output of R/hawkmoth_flight_dynamics.R (run that first).
#
# Reference labels per sample, from the full-resolution segmentation:
#   flight    in a flight bout (flight_segment() + wingbeat checks)
#   warm-up   in a warm-up episode, not flight, and the centred 1-s dynamic SD
#             within the warm-up range (warm_lo-warm_hi), so bridged gaps and
#             pauses inside an episode are not labelled warm-up
#   rest      neither, and the centred 1-s dynamic SD below rest_g
#   movement  outside flight and warm-up, 1-s dynamic SD >= warm_lo: mostly
#             0.15-1.8 g without a wingbeat peak (walking, handling); a tag in
#             the field records this too, and it overlaps warm-up in amplitude
#   (other)   the rest (0.1-0.15 g, pauses inside warm-up episodes): not used
# There is no video, so these labels are themselves the accelerometer
# classification over >= 1 s. The analysis therefore asks how short a window
# can be and still reproduce it, not how well either matches true behaviour.
#
# Windows: each recording (at 210 Hz, or decimated to 105 Hz) is cut into
# non-overlapping windows of n samples; a window is kept when all its samples
# carry the same label. At most max_win windows per class and recording are
# drawn at random, so long recordings do not dominate.
#
# Features (short_burst_features() in R/flea_functions.R; orientation-
# invariant, as tag mounting was not standardised):
#   log_dyn    log10 dynamic SD (sqrt of summed per-axis variances)
#   log_jerk   log10 mean |difference between successive samples| x sr
#   static_g   magnitude of the mean acceleration
#   pc1_frac   share of the dynamic variance on the first principal axis
#   zc_hz      upward zero crossings of the first-PC signal per second
#   peak_hz    peak of the summed-axis spectrum (zero-padded FFT), 5 Hz-Nyquist
#   peak_frac  share of the spectral power within +-2 Hz of that peak (after
#              padding, so for short windows this mostly measures smoothness)
# Feature sets: "amplitude" (log_dyn, log_jerk) and "all".
#
# Model: ranger random forest, class-balanced case weights, leave-one-
# recording-out cross-validation (recordings, not moths, are the unit; see
# the flight-dynamics script). Scores: recall per class, balanced accuracy,
# and the flight / warm-up confusion, pooled over held-out recordings, with
# a bootstrap over recordings for the uncertainty.
#
# Outputs (CSV + PNG) go to 2024-Fall-Moth-Barn/Results/flight_dynamics.

library(tidyverse)
library(data.table)
library(ranger)
library(patchwork)
source("./R/flea_functions.R")  # short_burst_features()

# ---- paths & parameters -----------------------------------------------------
res_dir <- "C:/Users/ehurme/Dropbox/MPI/Wingbeat/2024-Fall-Moth-Barn/Results/flight_dynamics"
fd <- readRDS(file.path(res_dir, "flight_dynamics.rds"))
p <- fd$params

n_samples <- c(4, 8, 16, 32, 64, 128, 256, 512)  # window lengths (samples)
decim <- c(`210 Hz` = 1, `105 Hz` = 2)            # keep every k-th sample
rest_g <- 0.1          # 1-s dynamic SD below this is rest (warm-up starts at warm_lo = 0.15 g)
lab_win_s <- 1         # window of the dynamic SD used for the labels (s)
max_win <- 300         # windows per class and recording (random subset)
n_trees <- 300
n_boot <- 500
target_bacc <- 0.95    # "enough samples" = balanced accuracy at or above this
seed <- 1
set.seed(seed)
classes <- c("rest", "movement", "warm-up", "flight")

# ---- reference labels -------------------------------------------------------
rec_sr <- fd$recordings %>% select(rec, sr)
smp <- as.data.table(fd$samples)[, .(rec, t, x, y, z, fly)]
smp[rec_sr, sr := i.sr, on = "rec"]
# centred 1-s dynamic SD from running means of a and a^2
smp[, dyn1 := {
  w <- round(lab_win_s * sr[1])
  v <- function(a) frollmean(a^2, w, align = "center") - frollmean(a, w, align = "center")^2
  sqrt(pmax(v(x) + v(y) + v(z), 0))
}, by = rec]
smp[, in_ep := FALSE]
for (i in seq_len(nrow(fd$warmup))) {
  e <- fd$warmup[i, ]
  smp[rec == e$rec & t >= e$t_start & t <= e$t_end, in_ep := TRUE]
}
smp[, class := fcase(fly, "flight",
                     in_ep & dyn1 >= p$warm_lo & dyn1 <= p$warm_hi, "warm-up",
                     !in_ep & dyn1 < rest_g, "rest",
                     !in_ep & dyn1 >= p$warm_lo, "movement",
                     default = NA_character_)]
lab_summary <- smp[, .(seconds = .N / sr[1]), by = .(rec, class)] %>% as_tibble() %>%
  mutate(class = coalesce(class, "other")) %>%
  pivot_wider(names_from = class, values_from = seconds, values_fill = 0)
print(lab_summary)

# ---- window features --------------------------------------------------------
win <- map_dfr(names(decim), function(rate) {
  k <- decim[[rate]]
  map_dfr(split(smp, by = "rec"), function(d) {
    d <- d[seq(1, .N, by = k)]
    sr <- d$sr[1] / k  # measured rate for the features; tables use the nominal rate
    a <- cbind(d$x, d$y, d$z)
    map_dfr(n_samples, function(n) {
      st <- seq(1, nrow(d) - n + 1, by = n)
      cl <- vapply(st, function(s) {
        u <- unique(d$class[s:(s + n - 1)])
        if (length(u) == 1 && !is.na(u)) u else NA_character_
      }, "")
      keep <- tibble(s = st, class = cl) %>% filter(!is.na(class)) %>%
        group_by(class) %>% slice_sample(n = max_win) %>% ungroup()
      if (!nrow(keep)) return(NULL)
      f <- t(vapply(keep$s, function(s) short_burst_features(a[s:(s + n - 1), , drop = FALSE], sr), numeric(7)))
      bind_cols(tibble(rec = d$rec[1], rate = rate, sr = 210 / k, n = n, duration_s = n / sr,
                       t = d$t[keep$s], class = keep$class), as_tibble(f))
    })
  }) %>% { message(rate, ": ", nrow(.), " windows"); . }
}) %>% mutate(class = factor(class, classes))
print(count(win, rate, n, class, name = "n_win") %>% pivot_wider(names_from = class, values_from = n_win), n = Inf)

# ---- leave-one-recording-out cross-validation -------------------------------
feature_sets <- list(amplitude = c("log_dyn", "log_jerk"),
                     all = c("log_dyn", "log_jerk", "static_g", "pc1_frac", "zc_hz", "peak_hz", "peak_frac"))
balanced_w <- function(y) { f <- table(y); as.numeric(1 / (length(f) * f[as.character(y)])) }

cv <- function(d, fs) {
  pred <- factor(rep(NA, nrow(d)), levels = classes)
  for (r in unique(d$rec)) {
    tr <- d$rec != r
    m <- ranger(x = as.data.frame(d[tr, fs]), y = droplevels(d$class[tr]), num.trees = n_trees,
                case.weights = balanced_w(droplevels(d$class[tr])), seed = seed, num.threads = 4)
    pred[!tr] <- as.character(predict(m, as.data.frame(d[!tr, fs]))$predictions)
  }
  mutate(d, pred = pred)
}
preds <- win %>% group_by(rate, n) %>% group_split() %>%
  map_dfr(function(d) map_dfr(names(feature_sets), function(fs) {
    message("CV: ", d$rate[1], ", ", d$n[1], " samples, ", fs)
    cv(d, feature_sets[[fs]]) %>% mutate(features = fs)
  })) %>%
  select(rec, rate, sr, n, duration_s, features, t, class, pred)

# balanced accuracy pooled over recordings, with a bootstrap over recordings
# (resampling per-recording counts of correct windows per class)
score <- function(d) {
  cnt <- d %>% group_by(rec, class) %>% summarise(ok = sum(pred == class), tot = n(), .groups = "drop") %>%
    complete(rec, class, fill = list(ok = 0L, tot = 0L))
  ok <- xtabs(ok ~ rec + class, cnt); tot <- xtabs(tot ~ rec + class, cnt)
  bacc_of <- function(i) mean(colSums(ok[i, , drop = FALSE]) / colSums(tot[i, , drop = FALSE]))
  rc <- colSums(ok) / colSums(tot)
  boot <- replicate(n_boot, bacc_of(sample(nrow(ok), replace = TRUE)))
  err <- function(from, to) mean(d$pred[d$class == from] == to)
  tibble(n_windows = nrow(d), n_rest = sum(d$class == "rest"), n_move = sum(d$class == "movement"), n_warm = sum(d$class == "warm-up"),
         n_flight = sum(d$class == "flight"),
         recall_rest = rc[["rest"]], recall_move = rc[["movement"]], recall_warm = rc[["warm-up"]], recall_flight = rc[["flight"]],
         bacc = mean(rc), bacc_lo = quantile(boot, 0.025, na.rm = TRUE), bacc_hi = quantile(boot, 0.975, na.rm = TRUE),
         flight_as_warm = err("flight", "warm-up"), warm_as_flight = err("warm-up", "flight"),
         warm_as_rest = err("warm-up", "rest"), warm_as_move = err("warm-up", "movement"),
         move_as_warm = err("movement", "warm-up"), move_as_flight = err("movement", "flight"),
         # the three behaviours of interest only (movement windows left out)
         bacc3 = mean(rc[c("rest", "warm-up", "flight")]))
}
results <- preds %>% group_by(rate, sr, n, duration_s, features) %>% group_modify(~ score(.x)) %>% ungroup()
per_rec <- preds %>% group_by(rate, n, features, rec, class) %>%
  summarise(recall = mean(pred == class), n_windows = n(), .groups = "drop")
confusion <- preds %>% count(rate, n, features, class, pred, name = "n_windows") %>%
  group_by(rate, n, features, class) %>% mutate(frac = n_windows / sum(n_windows)) %>% ungroup()
# smallest window reaching the target, per rate and feature set
needed <- results %>% group_by(rate, features) %>% arrange(n) %>%
  summarise(n_needed = n[which(bacc >= target_bacc)[1]],
            n_needed_lo = n[which(bacc_lo >= target_bacc)[1]], .groups = "drop") %>%
  left_join(distinct(results, rate, sr), by = "rate") %>% mutate(s_needed = n_needed / sr)

write_csv(lab_summary, file.path(res_dir, "sample_size_labels.csv"))
write_csv(results, file.path(res_dir, "sample_size_results.csv"))
write_csv(per_rec, file.path(res_dir, "sample_size_per_recording.csv"))
write_csv(confusion, file.path(res_dir, "sample_size_confusion.csv"))
write_csv(needed, file.path(res_dir, "sample_size_needed.csv"))
print(mutate(results, across(where(is.double), ~ round(.x, 3))), n = Inf, width = Inf)
print(needed)

# ---- figures ----------------------------------------------------------------
theme_set(theme_bw(base_size = 11))
class_cols <- c(rest = "grey45", movement = "purple", `warm-up` = "darkorange", flight = "steelblue")
xs <- scale_x_continuous(trans = "log2", breaks = n_samples)

p_bacc <- ggplot(results, aes(n, bacc, colour = rate, linetype = features)) +
  geom_hline(yintercept = target_bacc, linetype = 3, colour = "grey50") +
  geom_ribbon(aes(ymin = bacc_lo, ymax = bacc_hi, fill = rate), alpha = 0.12, colour = NA) +
  geom_line() + geom_point(size = 1.5) + xs +
  scale_colour_manual(values = c(`210 Hz` = "black", `105 Hz` = "firebrick"), aesthetics = c("colour", "fill")) +
  labs(x = "Burst length (samples)", y = "Balanced accuracy (4 classes)", colour = "Sampling", fill = "Sampling",
       linetype = "Features", title = "Rest / movement / warm-up / flight, leave-one-recording-out")
p_rec <- results %>% filter(features == "all") %>%
  pivot_longer(c(recall_rest, recall_move, recall_warm, recall_flight), names_to = "class", values_to = "recall") %>%
  mutate(class = factor(recode(class, recall_rest = "rest", recall_move = "movement", recall_warm = "warm-up",
                               recall_flight = "flight"), classes)) %>%
  ggplot(aes(n, recall, colour = class, linetype = rate)) + geom_line() + geom_point(size = 1.5) + xs +
  scale_colour_manual(values = class_cols) +
  labs(x = "Burst length (samples)", y = "Recall (all features)", colour = "Class", linetype = "Sampling")
p_conf <- results %>% filter(features == "all") %>%
  pivot_longer(c(flight_as_warm, warm_as_flight, warm_as_rest, warm_as_move, move_as_warm), names_to = "error", values_to = "rate_err") %>%
  mutate(error = recode(error, flight_as_warm = "flight called warm-up", warm_as_flight = "warm-up called flight",
                        warm_as_rest = "warm-up called rest", warm_as_move = "warm-up called movement",
                        move_as_warm = "movement called warm-up")) %>%
  ggplot(aes(n, rate_err, colour = error, linetype = rate)) + geom_line() + geom_point(size = 1.5) + xs +
  labs(x = "Burst length (samples)", y = "Share of windows (all features)", colour = "Error", linetype = "Sampling")
p_feat <- win %>% filter(rate == "210 Hz", n %in% c(8, 32, 128)) %>%
  mutate(n = paste(n, "samples")) %>% mutate(n = fct_inorder(n)) %>%
  ggplot(aes(log_dyn, zc_hz, colour = class)) + geom_point(size = 0.5, alpha = 0.3) +
  facet_wrap(~ n) + scale_colour_manual(values = class_cols) +
  guides(colour = guide_legend(override.aes = list(size = 2, alpha = 1))) +
  labs(x = "log10 dynamic SD (g)", y = "Zero crossings of PC1 (per s)", colour = "Class",
       title = "Two features at 210 Hz")
ggsave(file.path(res_dir, "sample_size.png"), (p_bacc | p_rec) / (p_conf | plot_spacer()) / p_feat +
         plot_layout(heights = c(1, 1, 1.1)),
       width = 12, height = 12, dpi = 150)
message("outputs written to ", res_dir)
