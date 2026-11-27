# Load necessary libraries
library(data.table)
library(dplyr)
library(zoo)
library(seewave)
library(tuneR)
library(plotly)

read_flea_tag_data <- function(file_path) {

  csv <- grepl(pattern = ".csv", x = file_path)
  metadata <- NA
  if(csv){
    data <- read.csv(file_path)

  }
  if(!csv){
    # Open the file
    lines <- readLines(file_path)

    # Find the index of the line containing "Delete memory by pressing button for 8"
    stop_idx <- grep("Delete memory by pressing button for 8", lines)[1]

    # Split metadata (everything before the line starting with "lineCnt")
    metadata_end_idx <- (grep("^lineCnt", lines) - 1)[1]

    if(!is.na(metadata_end_idx)){
      metadata_lines <- lines[1:metadata_end_idx]

      # Extract the metadata into a list
      metadata <- list()
      for (line in metadata_lines) {
        if (grepl(":", line)) {
          split_line <- strsplit(line, ":")[[1]]
          key <- trimws(split_line[1])
          value <- trimws(split_line[2])
          metadata[[key]] <- value
        }
      }

      # Extract the data part starting from the lineCnt header until the stop point
      data_lines <- lines[metadata_end_idx + 1:(stop_idx - metadata_end_idx - 1)]
    }
    if(is.na(metadata_end_idx)){
      data_lines <- lines[1:(stop_idx - 1)]
    }
    # Read the data into a data frame
    data <- read.csv(text = paste(data_lines, collapse = "\n"))
    if(names(data)[1] != "lineCnt"){
      names(data) <- c("lineCnt","timeMilliseconds","burstCount",
                       "accX_mg","accY_mg","accZ_mg",
                       "ColorSensRed_cnt","ColorSensGreen_cnt",
                       "ColorSensBlue_cnt","ColorSensIR_cnt"  )
    }
  }

  # Return both metadata and data
  return(list(metadata = metadata, data = data))
}

get_true_groups <- function(x) {
  idx <- which(x)
  n <- length(idx)
  if (n == 0) {
    return(data.frame(start = integer(0), end = integer(0)))
  }
  diffs <- diff(idx)
  starts <- idx[c(TRUE, diffs > 1)]
  ends <- idx[c(diffs > 1, TRUE)]
  data.frame(start = starts, end = ends)
}


flea_preprocess <- function(data,
                            sampling_rate = NULL,
                            gain = 8,  # Default to 8G
                            window = 1,
                            flying_column = "rolling_var_PC",
                            flying_threshold = 3.5) {
  # Load required packages
  require(dplyr)
  require(zoo)

  # Check if data is not empty
  if (nrow(data) == 0) {
    stop("Input data is empty.")
  }

  # Validate gain setting
  if (!gain %in% c(2, 4, 8)) {
    stop("Gain must be 2, 4, or 8")
  }

  # Calculate sampling rate if not provided
  if (is.null(sampling_rate)) {
    sampling_rate <- round(1 / mean(diff(data$timeMilliseconds / 1000), na.rm = TRUE))
  }

  # Calculate window size in samples
  window_samples <- round(sampling_rate * window)

  # Convert microgravity units to g based on gain
  # Microgravity units: 1G = 1000 * gain units
  conversion_factor <- 1000
  data <- data %>%
    mutate(
      timeSeconds = timeMilliseconds / 1000,
      accX_g = accX_mg / conversion_factor,
      accY_g = accY_mg / conversion_factor,
      accZ_g = accZ_mg / conversion_factor
    )

  # Initialize new columns
  data$accX_static <- NA
  data$accY_static <- NA
  data$accZ_static <- NA
  data$accX_dynamic <- NA
  data$accY_dynamic <- NA
  data$accZ_dynamic <- NA
  data$VeDBA <- NA
  data$VeSBA <- NA
  data$ODBA <- NA
  data$VM <- NA
  data$ENMO <- NA
  data$pitch <- NA
  data$roll <- NA
  data$yaw <- NA

  # Calculate static acceleration (rolling mean)
  data$accX_static <- rollmeanr(data$accX_g, k = window_samples, fill = NA)
  data$accY_static <- rollmeanr(data$accY_g, k = window_samples, fill = NA)
  data$accZ_static <- rollmeanr(data$accZ_g, k = window_samples, fill = NA)

  # Calculate dynamic acceleration
  data$accX_dynamic <- data$accX_g - data$accX_static
  data$accY_dynamic <- data$accY_g - data$accY_static
  data$accZ_dynamic <- data$accZ_g - data$accZ_static

  # Calculate metrics
  data <- data %>%
    mutate(
      # Vector magnitude (total acceleration)
      VM = sqrt(accX_g^2 + accY_g^2 + accZ_g^2),

      # Overall Dynamic Body Acceleration
      ODBA = abs(accX_dynamic) + abs(accY_dynamic) + abs(accZ_dynamic),

      # Vectorial Dynamic Body Acceleration
      VeDBA = sqrt(accX_dynamic^2 + accY_dynamic^2 + accZ_dynamic^2),

      # Vectorial Static Body Acceleration
      VeSBA = sqrt(accX_static^2 + accY_static^2 + accZ_static^2),

      # Euclidean Norm Minus One
      ENMO = pmax(VM - 1, 0),

      # Orientation angles (in degrees)
      pitch = atan2(accY_static, sqrt(accX_static^2 + accZ_static^2)) * (180/pi),
      roll = atan2(accX_static, sqrt(accY_static^2 + accZ_static^2)) * (180/pi),
      yaw = atan2(accZ_static, sqrt(accX_static^2 + accY_static^2)) * (180/pi)
    )

  # Calculate rolling metrics
  data <- data %>%
    mutate(
      rolling_mean_X = rollmeanr(accX_g, k = window_samples, fill = NA),
      rolling_mean_Y = rollmeanr(accY_g, k = window_samples, fill = NA),
      rolling_mean_Z = rollmeanr(accZ_g, k = window_samples, fill = NA),
      rolling_var_X = rollapplyr(accX_g, width = window_samples, FUN = var, fill = NA),
      rolling_var_Y = rollapplyr(accY_g, width = window_samples, FUN = var, fill = NA),
      rolling_var_Z = rollapplyr(accZ_g, width = window_samples, FUN = var, fill = NA),
      rolling_mean_VeDBA = rollmeanr(VeDBA, k = window_samples, fill = NA),
      rolling_var_VeDBA = rollapplyr(VeDBA, width = window_samples, FUN = var, fill = NA)
    )

  # Calculate principal component
  tryCatch({
    complete_cases <- complete.cases(data[, c("accX_g", "accY_g", "accZ_g")])
    if (sum(complete_cases) > 0) {
      pca <- prcomp(data[complete_cases, c("accX_g", "accY_g", "accZ_g")], scale. = TRUE)
      data$pc[complete_cases] <- pca$x[, 1]

      # Calculate rolling metrics for PC
      data <- data %>%
        mutate(
          rolling_mean_PC = rollmeanr(pc, k = window_samples, fill = NA),
          rolling_var_PC = rollapplyr(pc, width = window_samples, FUN = var, fill = NA)
        )
    }
  }, error = function(e) {
    warning("PCA calculation failed: ", e$message)
    data$pc <- NA
    data$rolling_mean_PC <- NA
    data$rolling_var_PC <- NA
  })

  # Flying detection with shift adjustment
  data$is_flying <- FALSE
  if (!is.null(flying_column)) {
    if (flying_column %in% names(data)) {
      # Create temporary flying indicator
      data$is_flying_temp <- data[[flying_column]] > flying_threshold

      # Replace NAs with FALSE
      data$is_flying_temp[is.na(data$is_flying_temp)] <- FALSE

      # Calculate shift amount (window size in samples)
      shift_amount <- window_samples #- 1

      # Shift flying indicator backward to align with window start
      data$is_flying <- lead(data$is_flying_temp, round(shift_amount/4,0), default = FALSE)

      # Remove temporary column
      data$is_flying_temp <- NULL
    } else {
      warning("Flying column '", flying_column, "' not found. Skipping flying detection.")
    }
  }

  return(data)
}

# Function to plot data with small points highlighting high variability periods and raw VeDBA variability
flea_plot <- function(data,
                      plot_variance = TRUE,
                      plot_vedba = TRUE,
                      plot_pc = TRUE,
                      plot_spectro = TRUE,
                      plot_flying = TRUE,
                      plot_static = TRUE,
                      plot_orientation = TRUE) {

  require(plotly)

  # Prepare flying data points
  high_var_data <- data %>% filter(is_flying == TRUE)

  # Initialize spectro if missing
  if(is.null(data$spectro_freq)) {
    data$spectro_freq <- NA
  }

  # Add all traces with initial visibility
  p <- plot_ly(data, x = ~timeSeconds) %>%
    # Original acceleration signals (0-5)
    add_lines(y = ~accX_g, name = "X-axis", line = list(color = 'dodgerblue'), visible = TRUE) %>%
    add_lines(y = ~rolling_mean_X, name = "Smoothed X", line = list(color = 'lightblue', dash = 'dash'), visible = TRUE) %>%
    add_lines(y = ~accY_g, name = "Y-axis", line = list(color = 'salmon'), visible = TRUE) %>%
    add_lines(y = ~rolling_mean_Y, name = "Smoothed Y", line = list(color = 'lightcoral', dash = 'dash'), visible = TRUE) %>%
    add_lines(y = ~accZ_g, name = "Z-axis", line = list(color = 'mediumseagreen'), visible = TRUE) %>%
    add_lines(y = ~rolling_mean_Z, name = "Smoothed Z", line = list(color = 'lightgreen', dash = 'dash'), visible = TRUE) %>%

    # Static metrics (6-8)
    add_lines(y = ~VeSBA, name = "VeSBA", line = list(color = 'darkblue'), visible = plot_static) %>%
    add_lines(y = ~VM, name = "Vector Magnitude", line = list(color = 'black'), visible = plot_static) %>%
    add_lines(y = ~ENMO, name = "ENMO", line = list(color = 'darkgreen'), visible = plot_static) %>%

    # Variance traces (9-11)
    add_lines(y = ~rolling_var_X, name = "Variance X", line = list(color = 'dodgerblue', dash = 'dot'), visible = plot_variance) %>%
    add_lines(y = ~rolling_var_Y, name = "Variance Y", line = list(color = 'salmon', dash = 'dot'), visible = plot_variance) %>%
    add_lines(y = ~rolling_var_Z, name = "Variance Z", line = list(color = 'mediumseagreen', dash = 'dot'), visible = plot_variance) %>%

    # PC1 trace (12-14)
    add_lines(y = ~pc, name = "PC1", line = list(color = 'lightblue'), visible = plot_pc) %>%
    add_lines(y = ~rolling_mean_PC, name = "Smoothed PC1", line = list(color = 'darkred', dash = 'dash'), visible = plot_pc) %>%
    add_lines(y = ~rolling_var_PC, name = "Variance PC1", line = list(color = 'mediumseagreen', dash = 'dot'), visible = plot_pc) %>%

    # Spectrogram frequency trace (15)
    add_trace(y = ~spectro_freq, name = 'Spectro Freq', type = 'scatter', visible = plot_spectro) %>%

    # VeDBA/ODBA traces (16-19)
    add_lines(y = ~ODBA, name = "ODBA", line = list(color = 'orchid'), visible = plot_vedba) %>%
    add_lines(y = ~VeDBA, name = "VeDBA", line = list(color = 'orange'), visible = plot_vedba) %>%
    add_lines(y = ~rolling_mean_VeDBA, name = "Smoothed VeDBA", line = list(color = 'olive', dash = 'dash'), visible = plot_vedba) %>%
    add_lines(y = ~rolling_var_VeDBA, name = "VeDBA Var", line = list(color = 'purple', dash = 'dot'), visible = plot_vedba) %>%

    # Orientation angles (20-22)
    add_lines(y = ~pitch, name = "Pitch", line = list(color = 'darkorange'), visible = plot_orientation) %>%
    add_lines(y = ~roll, name = "Roll", line = list(color = 'darkred'), visible = plot_orientation) %>%
    add_lines(y = ~yaw, name = "Yaw", line = list(color = 'darkviolet'), visible = plot_orientation) %>%

    # High variability markers (23)
    add_markers(data = high_var_data, y = ~rolling_var_PC, name = "Flying",
                marker = list(color = 'darkcyan', size = 6), visible = plot_flying)

  # Define trace groups and their indices (0-based)
  trace_groups <- list(
    "All" = 0:23,
    "Original" = c(0, 2, 4),        # X, Y, Z axes
    "Smoothed" = c(1, 3, 5),        # Smoothed X, Y, Z
    "Static" = 6:8,                 # VeSBA, VM, ENMO
    "Variance" = 9:11,              # Variance X, Y, Z
    "PC1" = 12:14,                  # PC1, smoothed PC1, var PC1
    "Spectro" = 15,                 # Spectro Freq
    "VeDBA/ODBA" = 16:19,           # ODBA, VeDBA, Smoothed VeDBA, VeDBA Var
    "Orientation" = 20:22,          # Pitch, Roll, Yaw
    "Flying" = 23                   # Flying markers
  )

  # Function to generate visibility list for a group
  create_visible <- function(group_indices, total = 24) {
    visible <- rep(FALSE, total)
    visible[group_indices + 1] <- TRUE  # Convert to 1-based index
    return(visible)
  }

  # Create buttons for each group
  buttons <- lapply(names(trace_groups), function(group_name) {
    list(
      label = group_name,
      method = "restyle",
      args = list(list(visible = create_visible(trace_groups[[group_name]])))
    )
  })

  # Add updatemenus to the plot
  p <- p %>% layout(
    title = "Comprehensive Accelerometer Analysis",
    xaxis = list(title = "Time (seconds)"),
    yaxis = list(title = "Acceleration (g), DBA (g), and Degrees"),
    legend = list(x = 0.1, y = 0.9),
    plot_bgcolor = 'grey100',
    paper_bgcolor = 'grey100',
    updatemenus = list(
      list(
        active = -1,
        type = "buttons",
        buttons = buttons,
        direction = "down",
        x = 1.05,
        xanchor = "left",
        y = 1,
        yanchor = "top"
      )
    )
  )

  return(p)
}



split_by_true_groups <- function(df, flag_column,
                                 buffer = c(start=0,end=0),
                                 min_duration = 2,
                                 sampling_rate = 105) {

  # Check if df is a data frame and flag_column exists
  if (!is.data.frame(df))
    stop("Input must be a data frame.")

  if (!(flag_column %in% colnames(df)))
    stop(paste0("Column '", flag_column, "' not found in the data frame."))

  # Remove rows with NA in the specified column
  df <- df[!is.na(df[[flag_column]]), ]

  # Create grouping variable
  df$group <- with(df, {
    lag_flag <- c(NA, get(flag_column)[-nrow(df)])

    group_start <- get(flag_column) & (is.na(lag_flag) | !lag_flag)

    cumsum(group_start) * get(flag_column)
  })

  # Replace zeros with NA (if any), though this shouldn't occur in this corrected logic
  df$group[df$group == 0] <- NA

  # Split into list of data frames
  result_list <- split(df[!is.na(df$group), ], df$group[!is.na(df$group)], drop = FALSE)

  # Apply buffer to each group if specified and filter out small groups
  result_list_buffered_and_filtered = lapply(result_list, function(x){
    n_rows = nrow(x)

    # Check if group duration meets the minimum requirement
    if(n_rows >= (min_duration * sampling_rate) + sum(buffer)) {
      start_idx = max(1 + buffer["start"],1)
      end_idx   = min(n_rows - buffer["end"], n_rows)

      buffered_x = x[start_idx:end_idx ,]

      return(buffered_x)
    } else {
      return(NULL)
    }
  })

  result_list_buffered_and_filtered[sapply(result_list_buffered_and_filtered, is.null)] <- NULL

  return(result_list_buffered_and_filtered)
}


flea_plot_spectrogram <- function(data, sampling_rate = NULL, window = 1,
                                  var_threshold = 1,
                                  fmin = 5, fmax = 40, n_peaks = 3,
                                  plot_spectro = FALSE, plot_density = TRUE,
                                  overlay_dominant_freq = TRUE, pc = TRUE) {
  if(is.null(sampling_rate)){
    sampling_rate = round(1/median(diff(data$timeSeconds)))
  }

  # Extract high variability data
  high_var_data <- data %>%
    mutate(VeDBA = ifelse(rolling_var_VeDBA < var_threshold, 0, VeDBA),
           VeDBA = ifelse(is.na(rolling_var_VeDBA), 0, VeDBA))

  # Check if we have enough data
  if (nrow(high_var_data) < 2) {
    stop("Not enough high variability data to compute the spectrogram.")
  }

  wav <- Wave(left = data$accZ_mg, samp.rate = sampling_rate, bit = 8)
  if(pc){
    wav <- Wave(left = data$pc, samp.rate = sampling_rate, bit = 8)
  }
  wav <- bwfilter(wav, from = fmin, to = fmax, f = sampling_rate)

  # Calculate the spectrogram using bioacoustics
  # print(sampling_rate*window)

  spec <- spectro(wave = wav, #FFT_size = sampling_rate * window,
                  #flim = c(fmin/1000, fmax/1000),
                  f = sampling_rate,
                  plot = plot_spectro, scale = FALSE)
  if(overlay_dominant_freq){
    par(new=TRUE)
  }
    dom_freq <- dfreq(wav, f=sampling_rate, clip = .3,
                      ovlp=25, threshold=5,
          bandpass = c(fmin, fmax),
          type="l", col="red", lwd=2, plot = overlay_dominant_freq)

  p <- ggspectro(wav, f = sampling_rate, flim = c(fmin/1000, fmax/1000))
  wb <- p + stat_contour(geom="polygon", aes(fill=..level..), bins=30) +
    scale_fill_continuous(name="Amplitude\n(dB)\n", limits=c(-30,0),
                          na.value="transparent", low="white", high="black") + theme_bw()
  if(overlay_dominant_freq){
    wb <- wb+geom_path(data = as.data.frame(dom_freq), aes(x,y,z = NULL), col = 2, lwd = 1)
  }

  if(plot_spectro){
    print(wb)
  }

  density <- meanspec(wav, f = sampling_rate, plot = FALSE)

  peaks <- fpeaks(density, f = sampling_rate, nmax = n_peaks, plot = plot_density)

  # Return the summary
  return(list(wb, dom_freq, density, peaks))
}

# density <- freq[[3]]
# threshold <- 0.8
get_peak_range <- function(density, threshold = 0.8,
                           smooth = TRUE, spar = 0.2, plot_smooth = TRUE){
  idx <- which(density[,2] > threshold)
  peak = density[idx,]
  if(smooth == TRUE){
    sm <- smooth.spline(x = density[,1], y = density[,2], spar = 0.2)
    if(plot_smooth){
      plot(density, type = "l")
      lines(sm, col = 2, lwd = 1)
    }
    idx <- which(sm$y > threshold)
    peak = data.frame(x = sm$x[idx], y = sm$y[idx])
  }
  peak_summary <- summary(peak$x)
  return(list(peak, peak_summary))
}

# helper to convert "HH:MM:SS.xxx" to seconds
to_sec <- function(x) {
  parts <- unlist(strsplit(x, ":"))
  h <- as.numeric(parts[1])
  m <- as.numeric(parts[2])

  # seconds may contain decimals
  s <- as.numeric(parts[3])

  h*3600 + m*60 + s
}


# ---- Hummingbird flight classifiers -----------------------------------------
# Shared by R/hummingbird_activity_budget.R (wild deployments) and
# R/hummingbird_captive_validation.R (captive trials with BORIS video labels).
# Thresholds are in g; see the header of hummingbird_activity_budget.R for
# how they were chosen.

# FleaTag .txt export (data between the lineCnt header and the "Delete memory"
# line) in g, with summed RGB light and the header keys used downstream
read_flea_export <- function(path) {
  l <- readLines(path, warn = FALSE)
  h <- grep("^lineCnt", l)[1]
  e <- grep("^Delete memory", l)[1]
  if (is.na(e)) e <- length(l) + 1
  d <- fread(text = l[h:(e - 1)])
  d[, `:=`(x = accX_mg / 1000, y = accY_mg / 1000, z = accZ_mg / 1000,
           light = ColorSensRed_cnt + ColorSensGreen_cnt + ColorSensBlue_cnt)]
  key <- function(k) trimws(sub(paste0("^", k, ":"), "", grep(paste0("^", k, ":"), l, value = TRUE)[1]))
  list(data = d, hz = as.numeric(key("AccHz")), mode = sub(".*V14: ", "", grep("V14:", l, value = TRUE)[1]),
       tag = toupper(key("ID")))
}

# frequency of the largest spectral peak of x within band (Hz, nominal clock)
dominant_freq <- function(x, sr, band = c(15, 50)) {
  s <- spec.pgram(ts(x, frequency = sr), taper = 0.1, pad = 3, detrend = TRUE, plot = FALSE)
  ok <- s$freq >= band[1] & s$freq <= band[2]
  s$freq[ok][which.max(s$spec[ok])]
}

# wingbeat frequency = peak of the spectrum summed over the three axes. In the
# captive trials the fundamental (21-32 Hz) is mostly on z and its 2nd
# harmonic (fore-aft, twice per stroke) on x; the first PC follows whichever
# axis has most variance and often lands on the harmonic, the summed spectrum
# does not.
wingbeat_freq <- function(a, sr, band = c(15, 50)) {
  a <- sweep(as.matrix(a), 2, colMeans(a))
  s <- spec.pgram(ts(a, frequency = sr), taper = 0.1, pad = 3, detrend = TRUE, plot = FALSE)
  ok <- s$freq >= band[1] & s$freq <= band[2]
  s$freq[ok][which.max(rowSums(as.matrix(s$spec))[ok])]
}

# one row per burst: dynamic SD over the whole burst, wingbeat frequency,
# clipping, light; flight = dyn_sd > flight_g
classify_bursts <- function(d, sr, flight_g = 1, flight_g_lo = 0.5, band = c(15, 50)) {
  d[, {
    a <- cbind(x, y, z)
    dyn_sd <- sqrt(sum(apply(a, 2, var)))
    .(t_s = timeMilliseconds[1] / 1000, dyn_sd = dyn_sd,
      wbf_hz = wingbeat_freq(a, sr, band),
      clipped = mean(abs(a) >= 7.9),
      light = light[.N])
  }, by = burstCount][, `:=`(fly = dyn_sd > flight_g, fly_lo = dyn_sd > flight_g_lo)]
}

# sample-level flight/perch for high-rate data: running dynamic SD over win_s
# (~3 wingbeats) with hysteresis (flight above on_g, perched below off_g);
# flight runs that never reach peak_g are perched movements (shakes), and
# interior runs shorter than min_run_s are merged into their neighbours.
# Returns dyn and fly (NA where the centred window is incomplete).
flight_segment <- function(x, y, z, sr, win_s = 0.1, on_g = 1, off_g = 0.5,
                           peak_g = 2, min_run_s = 0.1) {
  w <- max(3, round(win_s * sr))
  k <- round(min_run_s * sr)
  dyn <- sqrt(frollapply(x, w, var, align = "center") + frollapply(y, w, var, align = "center") +
                frollapply(z, w, var, align = "center"))
  fly <- rep(NA, length(x))
  ok <- which(!is.na(dyn))
  if (!length(ok)) return(list(dyn = dyn, fly = fly))
  dv <- dyn[ok]
  s <- logical(length(dv))
  state <- dv[1] > (on_g + off_g) / 2
  for (i in seq_along(dv)) {
    if (state && dv[i] < off_g) state <- FALSE else if (!state && dv[i] > on_g) state <- TRUE
    s[i] <- state
  }
  r <- rle(s)
  e <- cumsum(r$lengths); b <- e - r$lengths + 1
  weak <- which(r$values & mapply(function(i, j) max(dv[i:j]), b, e) < peak_g)
  if (length(weak)) { r$values[weak] <- FALSE; s <- inverse.rle(r); r <- rle(s) }
  short <- which(r$lengths < k)
  short <- short[short > 1 & short < length(r$lengths)]  # runs touching the edge are truncated, keep them
  if (length(short)) { r$values[short] <- !r$values[short]; s <- inverse.rle(r) }
  fly[ok] <- s
  list(dyn = dyn, fly = fly)
}

# per burst: observed time, flight time, take-offs (n_on) and landings (n_off)
within_burst <- function(d, sr, ...) {
  d[, {
    s <- flight_segment(x, y, z, sr, ...)$fly
    s <- s[!is.na(s)]
    sw <- diff(s)
    .(t_obs_s = length(s) / sr, t_fly_s = sum(s) / sr, n_on = sum(sw == 1), n_off = sum(sw == -1))
  }, by = burstCount]
}

# 0.45 Hz continuous mode, one row per sample: each sample is a random phase of
# the wingbeat cycle, so flight = ||a| - 1 g| > flight_g, extended to samples
# that jump > flight_g from both neighbours next to such a sample (an isolated
# jump is a one-sample transient on the perch); single-sample gaps are filled
classify_continuous <- function(d, flight_g = 0.5) {
  d <- d[, .(burstCount, t_s = timeMilliseconds / 1000, x, y, z, light)]
  d[, light := nafill(light, type = "nocb")]  # light is logged at the end of each burst
  d[, dmag := abs(sqrt(x^2 + y^2 + z^2) - 1)]
  d[, dprev := sqrt((x - shift(x))^2 + (y - shift(y))^2 + (z - shift(z))^2)]
  d[, dnext := shift(dprev, -1)]
  d[, fly_mag := dmag > flight_g]
  d[, fly := fly_mag | (coalesce(dprev, 0) > flight_g & coalesce(dnext, 0) > flight_g &
                          (coalesce(shift(fly_mag), FALSE) | coalesce(shift(fly_mag, -1), FALSE)))]
  d[, fly := fly | (!fly & coalesce(shift(fly), FALSE) & coalesce(shift(fly, -1), FALSE))]
  d
}

# Window / burst features for behaviour classification and flight intensity
# (R/hummingbird_behaviour_separability.R, R/hummingbird_flight_intensity.R).
# a: n x 3 acceleration (g) of one burst or window; sr: sampling rate (Hz,
# preferably the true rate). Groups: amplitude, posture (static acceleration
# and its stability), spectral, and coordination between axes at the wingbeat
# frequency. See the header of hummingbird_behaviour_separability.R.
burst_features <- function(a, sr, band = c(15, 50), clip_g = 7.9) {
  ang <- function(u, w, abs_cos = FALSE) {
    cs <- sum(u * w) / sqrt(sum(u^2) * sum(w^2))
    acos(pmax(-1, pmin(1, if (abs_cos) abs(cs) else cs))) * 180 / pi
  }
  m <- colMeans(a)
  dyn <- sweep(a, 2, m)
  vv <- apply(dyn, 2, var)
  vedba <- sqrt(rowSums(dyn^2))
  s <- spec.pgram(ts(dyn, frequency = sr), spans = 3, taper = 0.1, pad = 1, detrend = TRUE, plot = FALSE)
  P <- s$spec; fr <- s$freq; tot <- rowSums(P)
  inb <- fr >= band[1] & fr <= band[2]
  i0 <- which(inb)[which.max(tot[inb])]; f0 <- fr[i0]
  near <- function(f) abs(fr - f) <= 2
  p_f0 <- colSums(P[near(f0), , drop = FALSE])
  p_2f <- if (2 * f0 + 2 < sr / 2) colSums(P[near(2 * f0), , drop = FALSE]) else rep(NA_real_, 3)
  wide <- fr >= 10 & fr <= min(60, sr / 2)
  ps <- tot[wide] / sum(tot[wide])
  k <- max(3, round(sr / f0))  # one wingbeat
  st <- apply(a, 2, frollmean, n = k, align = "center")
  st <- st[complete.cases(st), , drop = FALSE]
  h <- nrow(st) %/% 2
  pc <- prcomp(dyn)
  ev <- pc$sdev^2 / sum(pc$sdev^2)
  cr <- cor(dyn)
  data.frame(
    log_dyn = log10(sqrt(sum(vv)) + 0.01), dyn_sd = sqrt(sum(vv)),
    vedba = mean(vedba), odba = mean(rowSums(abs(dyn))),
    peak_g = max(sqrt(rowSums(a^2))), clip_frac = mean(abs(a) >= clip_g),
    amp_x = sqrt(p_f0[1]), amp_y = sqrt(p_f0[2]), amp_z = sqrt(p_f0[3]),
    share_x = vv[1] / sum(vv), share_y = vv[2] / sum(vv), share_z = vv[3] / sum(vv),
    jerk = mean(sqrt(rowSums(diff(a)^2))) * sr,
    vedba_cv = sd(vedba) / mean(vedba),
    kurt_vedba = mean((vedba - mean(vedba))^4) / var(vedba)^2,
    mean_x = m[1], mean_y = m[2], mean_z = m[3], static_g = sqrt(sum(m^2)),
    pitch_deg = atan2(m[1], sqrt(m[2]^2 + m[3]^2)) * 180 / pi,
    roll_deg = atan2(m[2], m[3]) * 180 / pi,
    drift_deg = if (h >= 2) ang(colMeans(st[1:h, , drop = FALSE]), colMeans(st[(h + 1):nrow(st), , drop = FALSE])) else NA_real_,
    static_sd = sqrt(sum(apply(st, 2, var))),
    static_mag_sd = sd(sqrt(rowSums(st^2))),
    wbf_hz = f0,
    harm_ratio = log10(sum(p_2f) / sum(p_f0)),
    harm_x = log10(p_2f[1] / p_f0[1]), harm_z = log10(p_2f[3] / p_f0[3]),
    peak_frac = sum(tot[near(f0)]) / sum(tot[wide]),
    spec_entropy = -sum(ps * log(ps)) / log(length(ps)),
    corr_xy = cr[1, 2], corr_xz = cr[1, 3], corr_yz = cr[2, 3],
    coh_xy = s$coh[i0, 1], coh_xz = s$coh[i0, 2], coh_yz = s$coh[i0, 3],
    cos_ph_xy = cos(s$phase[i0, 1]), cos_ph_xz = cos(s$phase[i0, 2]), cos_ph_yz = cos(s$phase[i0, 3]),
    sin_ph_xy = sin(s$phase[i0, 1]), sin_ph_xz = sin(s$phase[i0, 2]), sin_ph_yz = sin(s$phase[i0, 3]),
    pc1_frac = ev[1], pc2_frac = ev[2],
    stroke_grav_deg = ang(pc$rotation[, 1], m, abs_cos = TRUE),
    row.names = NULL)
}

# Features of one short burst (a: n x 3 acceleration in g, n >= 4), for the
# burst-length sensitivity analyses (R/hawkmoth_sample_size.R,
# R/hummingbird_sample_size.R). All are orientation-invariant and defined for
# any burst length; spectral features of very short bursts mostly measure
# smoothness, as the zero-padded spectrum of a few samples is broad.
#   log_dyn    log10 dynamic SD (sqrt of summed per-axis variances)
#   log_jerk   log10 mean |difference between successive samples| x sr
#   static_g   magnitude of the mean acceleration
#   pc1_frac   share of the dynamic variance on the first principal axis
#   zc_hz      upward zero crossings of the first-PC signal per second
#   peak_hz    peak of the summed-axis spectrum (Hann taper, zero-padded FFT), 5 Hz-Nyquist
#   peak_frac  share of the power >= 5 Hz within +-2 Hz of that peak
short_burst_features <- function(a, sr, nfft = 512) {
  n <- nrow(a)
  m <- colMeans(a)
  dyn <- sweep(a, 2, m)
  vv <- colSums(dyn^2) / (n - 1)
  ev <- eigen(crossprod(dyn) / (n - 1), symmetric = TRUE)
  pc <- drop(dyn %*% ev$vectors[, 1])
  zc <- sum(pc[-n] < 0 & pc[-1] >= 0)
  h <- 0.5 - 0.5 * cos(2 * pi * (seq_len(n) - 1) / max(n - 1, 1))
  pad <- matrix(0, nfft, 3); pad[seq_len(n), ] <- dyn * h
  P <- rowSums(Mod(mvfft(pad))^2)[1:(nfft / 2 + 1)]
  fr <- (0:(nfft / 2)) * sr / nfft
  ok <- fr >= 5
  f0 <- fr[ok][which.max(P[ok])]
  c(log_dyn = log10(sqrt(sum(vv)) + 0.001),
    log_jerk = log10(mean(sqrt(rowSums(diff(a)^2))) * sr + 0.001),
    static_g = sqrt(sum(m^2)),
    pc1_frac = ev$values[1] / sum(ev$values),
    zc_hz = zc / (n / sr),
    peak_hz = f0,
    peak_frac = sum(P[ok & abs(fr - f0) <= 2]) / sum(P[ok]))
}

# BORIS labels of the captive hummingbird trials at video times v (s).
# bb: events with columns behavior, start, stop, where Feed is already split
# by its BORIS modifier into "Feed (hovering)" and "Feed (perched)" (see
# R/hummingbird_captive_validation.R). The behaviours are hierarchical
# (Flight > Hovering > Feed (hovering); Perch > Feed (perched), Grooming), so
# each time point gets one exclusive state, most specific first.
#   top   Flight / Perch / NA (not annotated)
#   state one of hb_state_levels, NA where top is NA
hb_state_levels <- c("Other flight", "Hovering", "Hover-feeding", "Still perch", "Grooming", "Perched feeding")
hb_boris_state <- function(v, bb) {
  mark <- function(b) {
    x <- rep(FALSE, length(v)); e <- bb[bb$behavior == b, ]
    for (i in seq_len(nrow(e))) x[v >= e$start[i] & v < e$stop[i]] <- TRUE
    x
  }
  top <- rep(NA_character_, length(v))
  top[mark("Flight")] <- "Flight"
  top[mark("Perch")] <- "Perch"
  hov <- mark("Hovering"); hfeed <- mark("Feed (hovering)"); pfeed <- mark("Feed (perched)"); groom <- mark("Grooming")
  state <- dplyr::case_when(top == "Flight" & hfeed ~ "Hover-feeding",
                            top == "Flight" & hov ~ "Hovering",
                            top == "Flight" ~ "Other flight",
                            top == "Perch" & pfeed ~ "Perched feeding",
                            top == "Perch" & groom ~ "Grooming",
                            top == "Perch" ~ "Still perch")
  list(top = top, state = state)
}
