# How many samples per burst does it take to tell flight from perching in
# hummingbirds? The burst-length sensitivity
# analysis of R/hawkmoth_sample_size.R, applied to the captive trials, where
# the labels come from video (BORIS) rather than from the accelerometer.
# Reads the alignment of R/hummingbird_captive_validation.R (run that first).
#
# Classes (BORIS states, hb_boris_state()):
#   perched   all perched states; still perch, and perched activity
#             (grooming, feeding on the feeder) kept as a sub-label
#   flight    all flight states (other flight, hovering, hover-feeding)
# Perched activity was tried as a third class, but it is labelled in only
# three high-rate birds (~100-700 windows) and was never recognised in a
# held-out bird, so it is not a class here; the share of its windows called
# flight is reported. Hovering vs other flight is a separate question,
# answered with richer features by R/hummingbird_behaviour_separability.R.
#
# Rates: "210 Hz" = the 210 Hz trials as recorded; "105 Hz" = those trials
# with every second sample plus the native 105 Hz (S. cyanifrons) trials.
# True sampling rates are 5-12% above nominal (tag clock); features use the
# true rate, tables the nominal rate. The wild burst firmware records 62
# samples at 210 Hz or 155 at 105 Hz per burst; these are marked in the figure.
#
# Windows: non-overlapping bursts of n samples, kept when every sample has the
# same state (and none is unannotated); at most max_win per class and trial.
# Features: short_burst_features() (R/flea_functions.R), orientation-
# invariant; sets "amplitude" (log_dyn, log_jerk) and "all".
# Model: ranger random forest, class-balanced weights, leave-one-individual-out
# cross-validation (two S. cyanifrons were tested with two tags each, so folds
# Scores pooled over held-out birds (balanced accuracy = mean of flight and
# perched recall), bootstrap over birds for the uncertainty.
#
# Outputs (CSV + PNG) go to Results/captive_validation (figures/ for the PNG).

library(tidyverse)
library(data.table)
library(ranger)
library(patchwork)
source("./R/flea_functions.R")  # read_flea_export(), hb_boris_state(), short_burst_features()

# ---- paths & parameters -----------------------------------------------------
out_dir <- "C:/Users/ehurme/Dropbox/MPI/Wingbeat/Colombia25/Hummingbird/Results/captive_validation"
fig_dir <- file.path(out_dir, "figures")
v <- readRDS(file.path(out_dir, "captive_validation.rds"))

n_samples <- c(4, 8, 16, 32, 64, 128, 256, 512)
wild_burst <- tibble(rate = c("210 Hz", "105 Hz"), n = c(62, 155))
max_win <- 300
n_trees <- 300
n_boot <- 500
target_bacc <- 0.95
seed <- 1
set.seed(seed)
classes <- c("perched", "flight")

# individuals (band number; the trial when there is no band), as in
# R/hummingbird_behaviour_separability.R
test_xlsx <- "C:/Users/ehurme/Dropbox/MPI/Wingbeat/Colombia25/Hummingbird/WIN 2025/Accelerometer test trials WIN 2025.xlsx"
birds <- readxl::read_excel(test_xlsx, sheet = "Successful trials", skip = 1, .name_repair = "unique_quiet") %>%
  transmute(trial = as.integer(`Trial ID`), band = na_if(as.character(`Band #`), "NA")) %>%
  filter(!is.na(trial))
trials <- v$align %>% filter(align_ok) %>%
  left_join(select(v$trials, obs, path), by = "obs") %>%
  left_join(birds, by = "trial") %>% mutate(bird = coalesce(band, obs))

# ---- windows ----------------------------------------------------------------
cut_windows <- function(acc, cls, sr, n) {
  st <- seq(1, length(cls) - n + 1, by = n)
  lab <- vapply(st, function(s) {
    u <- unique(cls[s:(s + n - 1)])
    if (length(u) == 1 && !is.na(u)) u else NA_character_
  }, "")
  keep <- tibble(s = st, class = lab) %>% filter(!is.na(class)) %>%
    group_by(class) %>% slice_sample(n = max_win) %>% ungroup()
  if (!nrow(keep)) return(NULL)
  f <- t(vapply(keep$s, function(s) short_burst_features(acc[s:(s + n - 1), , drop = FALSE], sr), numeric(7)))
  bind_cols(keep, as_tibble(f))
}

win <- pmap_dfr(trials, function(obs, sr_nominal, a, k, sr_true, path, bird, species, ...) {
  message("windows: ", obs)
  d <- read_flea_export(path)$data
  t <- a + k * (seq_len(nrow(d)) - 1) / sr_nominal
  st <- hb_boris_state(t, filter(v$boris, obs == !!obs))$state
  # sub-label for cutting windows (a window must be pure in it); the model uses class
  cls <- case_when(st %in% c("Other flight", "Hovering", "Hover-feeding") ~ "flight",
                   st == "Still perch" ~ "still perch",
                   st %in% c("Grooming", "Perched feeding") ~ "perched activity")
  acc <- cbind(d$x, d$y, d$z)
  # (rate label, keep every k-th sample)
  sets <- if (sr_nominal == 210) list(c("210 Hz", 1), c("105 Hz", 2)) else list(c("105 Hz", 1))
  map_dfr(sets, function(z) {
    kk <- as.integer(z[2]); i <- seq(1, nrow(d), by = kk)
    map_dfr(n_samples, function(n) {
      w <- cut_windows(acc[i, ], cls[i], sr_true / kk, n)
      if (is.null(w)) return(NULL)
      mutate(w, obs = obs, bird = bird, species = species, rate = z[1], sr = sr_nominal / kk, n = n,
             duration_s = n / (sr_nominal / kk), native = kk == 1, .before = 1)
    })
  })
}) %>% rename(sub = class) %>%
  mutate(class = factor(if_else(sub == "flight", "flight", "perched"), classes))
print(count(win, rate, n, sub, name = "n_win") %>% pivot_wider(names_from = sub, values_from = n_win), n = Inf)
print(count(filter(win, n == 32), rate, sub, bird, name = "n_win") %>%
        pivot_wider(names_from = sub, values_from = n_win), n = Inf)

# ---- leave-one-individual-out cross-validation ------------------------------
feature_sets <- list(amplitude = c("log_dyn", "log_jerk"),
                     all = c("log_dyn", "log_jerk", "static_g", "pc1_frac", "zc_hz", "peak_hz", "peak_frac"))
balanced_w <- function(y) { f <- table(y); as.numeric(1 / (length(f) * f[as.character(y)])) }

cv <- function(d, fs) {
  pred <- rep(NA_character_, nrow(d))
  for (b in unique(d$bird)) {
    tr <- d$bird != b
    y <- droplevels(d$class[tr])
    m <- ranger(x = as.data.frame(d[tr, fs]), y = y, num.trees = n_trees,
                case.weights = balanced_w(y), seed = seed, num.threads = 4)
    pred[!tr] <- as.character(predict(m, as.data.frame(d[!tr, fs]))$predictions)
  }
  mutate(d, pred = factor(pred, classes))
}
preds <- win %>% group_by(rate, n) %>% group_split() %>%
  map_dfr(function(d) map_dfr(names(feature_sets), function(fs) {
    message("CV: ", d$rate[1], ", ", d$n[1], " samples, ", fs)
    cv(d, feature_sets[[fs]]) %>% mutate(features = fs)
  })) %>%
  select(obs, bird, species, rate, sr, n, duration_s, native, features, sub, class, pred)

score <- function(d) {
  cnt <- d %>% group_by(bird, class) %>% summarise(ok = sum(pred == class), tot = n(), .groups = "drop") %>%
    complete(bird, class, fill = list(ok = 0L, tot = 0L))
  ok <- xtabs(ok ~ bird + class, cnt); tot <- xtabs(tot ~ bird + class, cnt)
  rc <- colSums(ok) / colSums(tot)
  boot <- replicate(n_boot, { i <- sample(nrow(ok), replace = TRUE); mean(colSums(ok[i, , drop = FALSE]) / colSums(tot[i, , drop = FALSE])) })
  called_flight <- function(s) if (any(d$sub == s)) mean(d$pred[d$sub == s] == "flight") else NA_real_
  tibble(n_windows = nrow(d), n_perched = sum(d$class == "perched"), n_active = sum(d$sub == "perched activity"),
         n_flight = sum(d$class == "flight"), n_birds = n_distinct(d$bird),
         recall_perched = rc[["perched"]], recall_flight = rc[["flight"]],
         bacc = mean(rc), bacc_lo = quantile(boot, 0.025, na.rm = TRUE), bacc_hi = quantile(boot, 0.975, na.rm = TRUE),
         still_as_flight = called_flight("still perch"), active_as_flight = called_flight("perched activity"))
}
results <- preds %>% group_by(rate, sr, n, duration_s, features) %>% group_modify(~ score(.x)) %>% ungroup()
confusion <- preds %>% count(rate, n, features, class, pred, name = "n_windows") %>%
  group_by(rate, n, features, class) %>% mutate(frac = n_windows / sum(n_windows)) %>% ungroup()
needed <- results %>% group_by(rate, features) %>% arrange(n) %>%
  summarise(n_needed = n[which(bacc >= target_bacc)[1]],
            n_needed_lo = n[which(bacc_lo >= target_bacc)[1]],
            n_both_95 = n[which(recall_flight >= 0.95 & recall_perched >= 0.95)[1]], .groups = "drop") %>%
  mutate(sr = if_else(rate == "210 Hz", 210, 105), s_needed = n_needed / sr)

write_csv(results, file.path(out_dir, "sample_size_results.csv"))
write_csv(confusion, file.path(out_dir, "sample_size_confusion.csv"))
write_csv(needed, file.path(out_dir, "sample_size_needed.csv"))
write_csv(count(win, rate, n, sub, bird, name = "n_windows"), file.path(out_dir, "sample_size_windows.csv"))
print(mutate(results, across(where(is.double), ~ round(.x, 3))), n = Inf, width = Inf)
print(needed)

# ---- figure -----------------------------------------------------------------
theme_set(theme_bw(base_size = 11))
class_cols <- c(`still perch` = "grey45", `perched activity` = "purple", flight = "steelblue")
rate_cols <- c(`210 Hz` = "black", `105 Hz` = "firebrick")
xs <- scale_x_continuous(trans = "log2", breaks = n_samples)
wild_v <- geom_vline(data = wild_burst, aes(xintercept = n, colour = rate), linetype = 3, show.legend = FALSE)

p_bacc <- ggplot(results, aes(n, bacc, colour = rate, linetype = features)) +
  geom_hline(yintercept = target_bacc, linetype = 3, colour = "grey50") + wild_v +
  geom_ribbon(aes(ymin = bacc_lo, ymax = bacc_hi, fill = rate), alpha = 0.12, colour = NA) +
  geom_line() + geom_point(size = 1.5) + xs +
  scale_colour_manual(values = rate_cols, aesthetics = c("colour", "fill")) +
  labs(x = "Burst length (samples)", y = "Balanced accuracy", colour = "Sampling", fill = "Sampling",
       linetype = "Features", title = "Flight vs perched (video labels), leave-one-bird-out",
       subtitle = "Dotted verticals = wild burst lengths (62 samples at 210 Hz, 155 at 105 Hz)")
lv <- c("flight called flight", "perched called perched", "still perch called flight", "perched activity called flight")
p_rec <- results %>% filter(features == "all") %>%
  pivot_longer(c(recall_flight, recall_perched, still_as_flight, active_as_flight), names_to = "m", values_to = "val") %>%
  mutate(m = factor(recode(m, recall_flight = lv[1], recall_perched = lv[2], still_as_flight = lv[3],
                           active_as_flight = lv[4]), lv)) %>%
  ggplot(aes(n, val, colour = rate)) + geom_line() + geom_point(size = 1.5) + xs +
  facet_wrap(~ m, scales = "free_y", nrow = 2) + scale_colour_manual(values = rate_cols) +
  labs(x = "Burst length (samples)", y = "Share of windows (all features)", colour = "Sampling")
p_feat <- win %>% filter(rate == "210 Hz", n %in% c(8, 32, 128)) %>%
  mutate(n = fct_inorder(paste(n, "samples")), sub = factor(sub, names(class_cols))) %>%
  ggplot(aes(log_dyn, zc_hz, colour = sub)) + geom_point(size = 0.5, alpha = 0.3) +
  facet_wrap(~ n) + scale_colour_manual(values = class_cols) +
  guides(colour = guide_legend(override.aes = list(size = 2, alpha = 1))) +
  labs(x = "log10 dynamic SD (g)", y = "Zero crossings of PC1 (per s)", colour = "Video label", title = "Two features at 210 Hz")
ggsave(file.path(fig_dir, "sample_size.png"), (p_bacc | p_rec) / p_feat + plot_layout(heights = c(1.3, 1)),
       width = 12, height = 9, dpi = 150, bg = "white")
message("outputs written to ", out_dir)
