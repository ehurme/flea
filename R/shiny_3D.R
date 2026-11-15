library(shiny)
library(ggplot2)
library(plotly)
library(dplyr)

# Collapses a logical vector into start/end row indices of its TRUE runs.
# (Same utility as get_true_groups() in R/flea_functions.R; kept local here
# so the straight-flight summary below doesn't pull in that file's
# seewave/tuneR dependencies just for this one helper.)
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

# read_flea_tag_data() and flea_preprocess() below are adapted from
# R/flea_functions.R (used by R/align_boris_flea_shiny.R for FleaTag ACC
# import and VeDBA/flying-detection preprocessing) -- copied and trimmed to
# just what this tab needs (VeDBA + PC-based flying detection) rather than
# `source()`d, so the accelerometer tab doesn't pull in that file's
# seewave/tuneR dependency (only used there for spectrograms).

read_flea_tag_data <- function(file_path) {
  csv <- grepl(pattern = ".csv", x = file_path)
  metadata <- NA
  if (csv) {
    data <- read.csv(file_path)
  }
  if (!csv) {
    lines <- readLines(file_path)
    stop_idx <- grep("Delete memory by pressing button for 8", lines)[1]
    metadata_end_idx <- (grep("^lineCnt", lines) - 1)[1]

    if (!is.na(metadata_end_idx)) {
      metadata_lines <- lines[1:metadata_end_idx]
      metadata <- list()
      for (line in metadata_lines) {
        if (grepl(":", line)) {
          split_line <- strsplit(line, ":")[[1]]
          key <- trimws(split_line[1])
          value <- trimws(split_line[2])
          metadata[[key]] <- value
        }
      }
      data_lines <- lines[metadata_end_idx + 1:(stop_idx - metadata_end_idx - 1)]
    }
    if (is.na(metadata_end_idx)) {
      data_lines <- lines[1:(stop_idx - 1)]
    }
    data <- read.csv(text = paste(data_lines, collapse = "\n"))
    if (names(data)[1] != "lineCnt") {
      names(data) <- c("lineCnt", "timeMilliseconds", "burstCount",
                        "accX_mg", "accY_mg", "accZ_mg",
                        "ColorSensRed_cnt", "ColorSensGreen_cnt",
                        "ColorSensBlue_cnt", "ColorSensIR_cnt")
    }
  }
  list(metadata = metadata, data = data)
}

flea_preprocess <- function(data,
                             sampling_rate = NULL,
                             gain = 8,
                             window = 1,
                             flying_column = "rolling_var_PC",
                             flying_threshold = 3.5) {
  require(dplyr)
  require(zoo)

  if (nrow(data) == 0) stop("Input data is empty.")
  if (!gain %in% c(2, 4, 8)) stop("Gain must be 2, 4, or 8")

  if (is.null(sampling_rate)) {
    sampling_rate <- round(1 / mean(diff(data$timeMilliseconds / 1000), na.rm = TRUE))
  }
  window_samples <- round(sampling_rate * window)

  conversion_factor <- 1000
  data <- data %>%
    mutate(timeSeconds = timeMilliseconds / 1000,
           accX_g = accX_mg / conversion_factor,
           accY_g = accY_mg / conversion_factor,
           accZ_g = accZ_mg / conversion_factor)

  data$accX_static <- rollmeanr(data$accX_g, k = window_samples, fill = NA)
  data$accY_static <- rollmeanr(data$accY_g, k = window_samples, fill = NA)
  data$accZ_static <- rollmeanr(data$accZ_g, k = window_samples, fill = NA)
  data$accX_dynamic <- data$accX_g - data$accX_static
  data$accY_dynamic <- data$accY_g - data$accY_static
  data$accZ_dynamic <- data$accZ_g - data$accZ_static

  data <- data %>%
    mutate(
      VM = sqrt(accX_g^2 + accY_g^2 + accZ_g^2),
      ODBA = abs(accX_dynamic) + abs(accY_dynamic) + abs(accZ_dynamic),
      VeDBA = sqrt(accX_dynamic^2 + accY_dynamic^2 + accZ_dynamic^2),
      VeSBA = sqrt(accX_static^2 + accY_static^2 + accZ_static^2),
      ENMO = pmax(VM - 1, 0),
      pitch = atan2(accY_static, sqrt(accX_static^2 + accZ_static^2)) * (180 / pi),
      roll = atan2(accX_static, sqrt(accY_static^2 + accZ_static^2)) * (180 / pi),
      yaw = atan2(accZ_static, sqrt(accX_static^2 + accY_static^2)) * (180 / pi)
    )

  data <- data %>%
    mutate(
      rolling_mean_VeDBA = rollmeanr(VeDBA, k = window_samples, fill = NA),
      rolling_var_VeDBA = rollapplyr(VeDBA, width = window_samples, FUN = var, fill = NA)
    )

  tryCatch({
    complete_cases <- complete.cases(data[, c("accX_g", "accY_g", "accZ_g")])
    if (sum(complete_cases) > 0) {
      pca <- prcomp(data[complete_cases, c("accX_g", "accY_g", "accZ_g")], scale. = TRUE)
      data$pc[complete_cases] <- pca$x[, 1]
      data <- data %>%
        mutate(rolling_mean_PC = rollmeanr(pc, k = window_samples, fill = NA),
               rolling_var_PC = rollapplyr(pc, width = window_samples, FUN = var, fill = NA))
    }
  }, error = function(e) {
    warning("PCA calculation failed: ", e$message)
    data$pc <- NA
    data$rolling_mean_PC <- NA
    data$rolling_var_PC <- NA
  })

  data$is_flying <- FALSE
  if (!is.null(flying_column) && flying_column %in% names(data)) {
    is_flying_temp <- data[[flying_column]] > flying_threshold
    is_flying_temp[is.na(is_flying_temp)] <- FALSE
    data$is_flying <- lead(is_flying_temp, round(window_samples / 4, 0), default = FALSE)
  }

  data
}

# ACC metrics that can be overlaid on the 3D tracks once an ACC file is
# imported and aligned (Accelerometer tab). Names are the UI labels, values
# are flea_preprocess() output columns; on the track they appear as
# "acc_<column>" (per-frame means of the aligned ACC samples). is_flying
# becomes the fraction of ACC samples in that frame flagged as flying.
acc_metric_choices <- c(
  "ACC VeDBA (g)"            = "VeDBA",
  "ACC ODBA (g)"             = "ODBA",
  "ACC VM (g)"               = "VM",
  "ACC ENMO (g)"             = "ENMO",
  "ACC VeSBA (g)"            = "VeSBA",
  "ACC pitch (deg)"          = "pitch",
  "ACC roll (deg)"           = "roll",
  "ACC yaw (deg)"            = "yaw",
  "ACC rolling var (PC1)"    = "rolling_var_PC",
  "ACC flying (fraction)"    = "is_flying"
)
acc_track_cols <- setNames(paste0("acc_", acc_metric_choices), names(acc_metric_choices))

# ---- Helpers for the merged ACC <-> 3D exports ----
# Track points are irregularly spaced in time (dropped frames, out-of-view
# gaps, filtering), so everything below works on actual timestamps rather
# than sample counts, and refuses to bridge gaps longer than `max_gap` s.

# Velocity / speed / track acceleration for one irregularly sampled series
# (t sorted, unique). Central difference over the real neighbour spacing
# when both neighbours are within max_gap, one-sided when only one is,
# NA when the point is isolated. Height is y; the ground plane is x/z.
irregular_kinematics <- function(t, x, y, z, max_gap) {
  n <- length(t)
  t_prev <- c(NA, t[-n]); t_next <- c(t[-1], NA)
  dt_prev <- t - t_prev;  dt_next <- t_next - t
  ok_prev <- !is.na(dt_prev) & dt_prev <= max_gap + 1e-9
  ok_next <- !is.na(dt_next) & dt_next <= max_gap + 1e-9
  deriv <- function(v) {
    v_prev <- c(NA, v[-n]); v_next <- c(v[-1], NA)
    out <- rep(NA_real_, n)
    both <- ok_prev & ok_next
    out[both] <- (v_next[both] - v_prev[both]) / (t_next[both] - t_prev[both])
    p <- ok_prev & !ok_next
    out[p] <- (v[p] - v_prev[p]) / dt_prev[p]
    q <- ok_next & !ok_prev
    out[q] <- (v_next[q] - v[q]) / dt_next[q]
    out
  }
  vx <- deriv(x); vy <- deriv(y); vz <- deriv(z)
  speed <- sqrt(vx^2 + vy^2 + vz^2)
  data.frame(dt_prev_s = dt_prev, dt_next_s = dt_next,
             vx = vx, vy = vy, vz = vz,
             speed_3d = speed,
             speed_horizontal = sqrt(vx^2 + vz^2),
             vertical_speed = vy,
             heading_xz_deg = atan2(vz, vx) * 180 / pi,
             track_accel = deriv(speed))
}

# Interpolates columns of `vals` (sampled at sorted, unique times t) onto
# query times tq. Linear between the bracketing track points only when they
# are <= max_gap apart; otherwise falls back to the nearest point if it is
# within nearest_tol; otherwise NA. Returns the interpolated columns plus
# how each value was obtained, the bracketing gap and distance to the
# nearest track point, so irregular coverage is visible per row.
interp_irregular <- function(t, vals, tq, max_gap, nearest_tol) {
  n <- length(t)
  i <- findInterval(tq, t)
  il <- ifelse(i >= 1, i, NA_integer_)      # track point at/before tq
  ir <- ifelse(i < n, i + 1L, NA_integer_)  # track point after tq
  tl <- t[il]; tr <- t[ir]
  gap <- tr - tl
  can_interp <- !is.na(gap) & gap <= max_gap + 1e-9 & gap > 0
  w <- (tq - tl) / gap
  dl <- tq - tl; dr <- tr - tq
  near_idx <- ifelse(is.na(dr) | (!is.na(dl) & dl <= dr), il, ir)
  dnear <- abs(tq - t[near_idx])
  use_near <- !can_interp & !is.na(dnear) & dnear <= nearest_tol
  out <- as.data.frame(lapply(vals, function(v) {
    r <- rep(NA_real_, length(tq))
    r[can_interp] <- v[il[can_interp]] * (1 - w[can_interp]) + v[ir[can_interp]] * w[can_interp]
    r[use_near] <- v[near_idx[use_near]]
    r
  }))
  out$track_match <- ifelse(can_interp, "interpolated", ifelse(use_near, "nearest", NA_character_))
  out$track_bracket_gap_s <- gap
  out$dt_to_nearest_track_s <- dnear
  out$nearest_track_idx <- near_idx
  out
}

# Summary stats of ACC series v (at sorted times t) within half-open time
# windows [lo, hi). Cumulative sums make it O(n + windows) even for long
# 100 Hz recordings; max is done per window (windows are short).
window_stats <- function(t, v, lo, hi, prefix, with_sd_max = FALSE) {
  ok <- !is.na(v)
  v0 <- ifelse(ok, v, 0)
  cs_n <- c(0, cumsum(ok)); cs <- c(0, cumsum(v0)); cs2 <- c(0, cumsum(v0^2))
  a <- findInterval(lo, t, left.open = TRUE)  # number of samples < lo
  b <- findInterval(hi, t, left.open = TRUE)  # number of samples < hi
  nn <- cs_n[b + 1] - cs_n[a + 1]
  s  <- cs[b + 1] - cs[a + 1]
  m  <- ifelse(nn > 0, s / nn, NA_real_)
  out <- list()
  out[[paste0(prefix, "_mean")]] <- m
  if (with_sd_max) {
    s2 <- cs2[b + 1] - cs2[a + 1]
    out[[paste0(prefix, "_sd")]] <- ifelse(nn > 1, sqrt(pmax((s2 - nn * m^2) / (nn - 1), 0)), NA_real_)
    out[[paste0(prefix, "_max")]] <- vapply(seq_along(a), function(k) {
      if (b[k] <= a[k]) return(NA_real_)
      x <- v[(a[k] + 1):b[k]]
      if (all(is.na(x))) NA_real_ else max(x, na.rm = TRUE)
    }, numeric(1))
    out[[paste0(prefix, "_sum")]] <- ifelse(nn > 0, s, NA_real_)
  }
  as.data.frame(out)
}

# Number of ACC samples (any value) in each [lo, hi) window.
window_count <- function(t, lo, hi) {
  findInterval(hi, t, left.open = TRUE) - findInterval(lo, t, left.open = TRUE)
}

# Shiny's default upload cap is 5MB, which some FleaTag ACC exports and
# longer track CSVs exceed; raise it to 200MB for both fileInput()s.
options(shiny.maxRequestSize = 200 * 1024^2)

ui <- fluidPage(
  titlePanel("3D Trajectory Viewer"),

  sidebarLayout(
    sidebarPanel(
      fileInput("file", "Upload CSV", accept = ".csv"),
      numericInput("window", "frame Window", value = 300, min = 1),
      selectInput("keypoint", "keypoints", choices = NULL, multiple = TRUE),
      selectInput("colorField", "Color by:",
                  choices = list("Track" = c("frame", "Speed", "TurnAngle", "Heading", "Keypoint"),
                                 "Accelerometer (after import + alignment)" = names(acc_metric_choices))),
      selectInput("accOverlayMetric", "ACC overlay on timeline:",
                  choices = c("None", names(acc_metric_choices)), selected = "None"),
      radioButtons("units", "Display units", choices = c("m", "mm"),
                   selected = "m", inline = TRUE),
      checkboxInput("showSkeleton", "Connect keypoints at current frame (skeleton)", FALSE),
      checkboxInput("fadeTrail", "Fade trail by recency", TRUE),
      sliderInput("xrange", "X Range (m)", min = -10, max = 10, value = c(-2, 2)),
      fluidRow(
        column(6, numericInput("xrangeMin", "X min", value = -2)),
        column(6, numericInput("xrangeMax", "X max", value = 2))
      ),
      sliderInput("yrange", "Y Range (m)", min = -10, max = 10, value = c(-1, 2)),
      fluidRow(
        column(6, numericInput("yrangeMin", "Y min", value = -1)),
        column(6, numericInput("yrangeMax", "Y max", value = 2))
      ),
      sliderInput("zrange", "Z Range (m)", min = -10, max = 10, value = c(-3, 3)),
      fluidRow(
        column(6, numericInput("zrangeMin", "Z min", value = -3)),
        column(6, numericInput("zrangeMax", "Z max", value = 3))
      ),
      sliderInput("maxspeed", "Max Speed (m/s)", min = 0, max = 50, value = 10),
      numericInput("maxspeedNum", "Max Speed (m/s, typed)", value = 10, min = 0),

      # frame slider with 60 FPS
      sliderInput("frame", "frame", min = 0, max = 100, value = 0, step = 1,
                  animate = animationOptions(interval = 1000/10, loop = TRUE)),
      fluidRow(
        column(6, numericInput("frameStartInput", "Range start frame", value = NA)),
        column(6, numericInput("frameEndInput", "Range end frame", value = NA))
      ),
      helpText("Typing both start/end frame above selects that range, same as brushing the timeline below."),

      hr(),
      downloadButton("downloadCSV", "Download filtered data (CSV)"),
      downloadButton("downloadPlot", "Download XY plot (PNG)")
    ),

    mainPanel(
      plotOutput("timeline", height = "150px",
                 brush = brushOpts(id = "timelineBrush", direction = "x", resetOnNew = FALSE)),
      actionButton("clearBrush", "Clear range selection"),
      tabsetPanel(
        tabPanel("XY", plotOutput("xyplot", height = "600px", width = "100%")),
        tabPanel("XZ", plotOutput("xzplot", height = "600px", width = "100%")),
        tabPanel("YZ", plotOutput("yzplot", height = "600px", width = "100%")),
        tabPanel("3D",
                 fluidRow(
                   actionButton("camTop", "Top"),
                   actionButton("camFront", "Front"),
                   actionButton("camSide", "Side"),
                   actionButton("camReset", "Reset"),
                   downloadButton("downloadGif", "Export rotating GIF")
                 ),
                 plotlyOutput("plot3d", height = "600px", width = "100%")),
        tabPanel("Summary",
                 h4("Movement summary"),
                 tableOutput("summaryTable"),
                 h4("Straight/level flights"),
                 fluidRow(
                   column(4, numericInput("maxElevChange", "Max elevation change (m)", value = 0.3, min = 0, step = 0.05)),
                   column(4, numericInput("minDuration", "Min duration (s)", value = 1, min = 0, step = 0.5)),
                   column(4, numericInput("minStraightness", "Min straightness (0-1, net/path distance)", value = 0, min = 0, max = 1, step = 0.05))
                 ),
                 helpText("Straightness = net horizontal (x/z) displacement over the bout divided by the horizontal path length flown; 1 = perfectly straight line, lower = more winding."),
                 tableOutput("straightFlightSummaryTable"),
                 plotOutput("straightFlightPlot", height = "400px"),
                 h4("Individual straight/level flight bouts"),
                 tableOutput("straightFlightTable")),
        tabPanel("Accelerometer",
                 fluidRow(
                   column(6,
                     fileInput("accFile", "Upload FleaTag ACC file (.txt or .csv)",
                               accept = c(".txt", ".csv")),
                     numericInput("accWindow", "Smoothing window (s)", value = 0.5, min = 0.05, step = 0.05),
                     numericInput("accFlyThreshold", "Flying threshold (rolling var, PC1)", value = 0.5, step = 0.1)
                   ),
                   column(6,
                     h4("Align to track time"),
                     numericInput("accOffset", "Offset (s): ACC start relative to track start", value = 0, step = 0.1),
                     numericInput("accNewSR", "Corrected sampling rate (Hz)", value = NA, min = 1, step = 1),
                     sliderInput("accYOffset", "ACC vertical display offset",
                                 min = -3, max = 3, value = -1.2, step = 0.1),
                     helpText("Shifts the ACC trace up/down (display only, doesn't affect the data) ",
                              "so it can be viewed as its own band below/above the track speed ",
                              "instead of overlaid on top of it -- drag to line the two traces up in time."),
                     actionButton("autoAlign", "Auto-align (rough)"),
                     helpText("Auto-align cross-correlates ACC 'flying' bouts against track speed ",
                              "(gaps where the track is out of view are ignored, same as BORIS) to ",
                              "set a starting offset. Then nudge offset/sampling rate by hand until the ",
                              "ACC flight signal (red points) lines up with track speed (black line)."),
                     helpText("Once aligned, ACC metrics are averaged per track frame and can be used in ",
                              "the sidebar's 'Color by' (XY/XZ/YZ/3D views, GIF export) and ",
                              "'ACC overlay on timeline'. They update live as offset/sampling rate change, ",
                              "and are included in the filtered-data CSV download."),
                     downloadButton("downloadAccAligned", "Export aligned ACC data (CSV)")
                   )
                 ),
                 h4("Clock sync (estimate offset from recorded times)"),
                 helpText("Times as HH:MM:SS or HH:MM:SS.sss. Sync frame uses the same frame numbering ",
                          "as the track CSV (60 fps). If no phone-in-video frame is given, the camera ",
                          "start time is used as track frame 0 (assumes camera clock = phone clock)."),
                 fluidRow(
                   column(3, textInput("syncActivation", "Tag activation (phone time)", placeholder = "14:03:12")),
                   column(3, numericInput("syncDelay", "Activation -> ACC start delay (s)", value = 30, step = 1)),
                   column(3, numericInput("syncFrame", "Frame showing phone", value = NA, min = 0, step = 1)),
                   column(3, textInput("syncPhoneAtFrame", "Phone time in that frame", placeholder = "14:05:40.5"))
                 ),
                 fluidRow(
                   column(3, textInput("syncVideoStart", "Video start (camera time)", placeholder = "14:05:01")),
                   column(6, verbatimTextOutput("syncSummary")),
                   column(3, actionButton("syncApply", "Use estimated offset"))
                 ),
                 plotlyOutput("accAlignPlot", height = "500px"),
                 hr(),
                 h4("Merged ACC + 3D exports"),
                 fluidRow(
                   column(6,
                     selectInput("accTrackId", "Tagged individual (track id)", choices = NULL),
                     selectInput("accRefKeypoint", "Reference position for ACC samples",
                                 choices = c("Centroid of selected keypoints" = ".centroid")),
                     numericInput("accMaxGap", "Max track gap to interpolate/differentiate across (s)",
                                  value = 0.2, min = 0.01, step = 0.05),
                     checkboxInput("accExportSpanOnly", "ACC export: only samples within the tracked time span", TRUE)
                   ),
                   column(6,
                     numericInput("accSummaryWindow", "Fixed ACC summary window centred on each 3D point (s)",
                                  value = 0.2, min = 0.01, step = 0.05),
                     helpText("ACC samples + 3D: every aligned ACC sample with the reference track's position, ",
                              "speed, vertical/horizontal speed, heading and track acceleration, interpolated ",
                              "in time only across track gaps <= the max gap (else nearest point within half ",
                              "a frame, else NA). track_match / track_bracket_gap_s say how each row was matched."),
                     helpText("3D points + ACC: every point of the tagged individual (selected keypoints) with ",
                              "ACC summaries in (a) a fixed window centred on the point and (b) the point's own ",
                              "interval (midpoint to previous/next point, capped at half the max gap), which ",
                              "adapts to irregular spacing and doesn't double-count samples between points."),
                     downloadButton("downloadAccAnnotated", "ACC samples + 3D track (CSV)"),
                     downloadButton("downloadPointsAnnotated", "3D points + ACC summaries (CSV)")
                   )
                 ))
      )
    )
  )
)

server <- function(input, output, session) {

  # Reactive data loader
  data <- reactive({
    req(input$file)
    df <- read.csv(input$file$datapath) |> janitor::clean_names()

    # Convert mm -> m
    df <- df %>%
      mutate(x = x / 1000,
             y = y / 1000,
             z = z / 1000) %>%
      arrange(frame)

    # Compute speed (m/s) and heading
    df <- df %>%
      group_by(id, keypoint) %>%
      arrange(frame) %>%
      mutate(dx = x - lag(x),
             dy = y - lag(y),
             dz = z - lag(z),
             dt = (frame - lag(frame)) * (1/60),
             speed = sqrt(dx^2 + dy^2 + dz^2)/dt,
             heading = atan2(dy, dx)) %>%
      ungroup()

    # Turn angle (clamp to [-1, 1] before acos to avoid NaN from floating-point drift)
    df <- df %>%
      group_by(id, keypoint) %>%
      mutate(vx = dx/dt, vy = dy/dt, vz = dz/dt,
             cos_turn = (lag(vx)*vx + lag(vy)*vy + lag(vz)*vz) /
               (sqrt(lag(vx)^2+lag(vy)^2+lag(vz)^2) *
                  sqrt(vx^2+vy^2+vz^2)),
             TurnAngle = acos(pmin(pmax(cos_turn, -1), 1))) %>%
      select(-cos_turn) %>%
      ungroup()

    df
  })

  # Programmatic range pushes (data load, speed-threshold auto-range) are
  # recorded here so the manual-edit observers below can tell "we just set
  # this ourselves" apart from the user actually dragging/typing a value.
  progRange <- reactiveValues(x = NULL, y = NULL, z = NULL)
  xyzManual <- reactiveValues(x = FALSE, y = FALSE, z = FALSE)

  setXRange <- function(rng) {
    progRange$x <- rng
    updateSliderInput(session, "xrange", value = rng)
    updateNumericInput(session, "xrangeMin", value = rng[1])
    updateNumericInput(session, "xrangeMax", value = rng[2])
  }
  setYRange <- function(rng) {
    progRange$y <- rng
    updateSliderInput(session, "yrange", value = rng)
    updateNumericInput(session, "yrangeMin", value = rng[1])
    updateNumericInput(session, "yrangeMax", value = rng[2])
  }
  setZRange <- function(rng) {
    progRange$z <- rng
    updateSliderInput(session, "zrange", value = rng)
    updateNumericInput(session, "zrangeMin", value = rng[1])
    updateNumericInput(session, "zrangeMax", value = rng[2])
  }
  setMaxSpeed <- function(v) {
    updateSliderInput(session, "maxspeed", value = v)
    updateNumericInput(session, "maxspeedNum", value = v)
  }

  # Update frame slider, keypoints, and spatial/speed ranges to match uploaded data
  observe({
    df <- data()

    updateSliderInput(session, "frame",
                      min = min(df$frame), max = max(df$frame),
                      value = min(df$frame))
    updateSelectInput(session, "keypoint",
                      choices = unique(df$keypoint),
                      selected = unique(df$keypoint))

    xr <- range(df$x, na.rm = TRUE)
    yr <- range(df$y, na.rm = TRUE)
    zr <- range(df$z, na.rm = TRUE)
    maxspd <- ceiling(max(df$speed, na.rm = TRUE))

    updateSliderInput(session, "xrange", min = floor(xr[1]), max = ceiling(xr[2]))
    updateSliderInput(session, "yrange", min = floor(yr[1]), max = ceiling(yr[2]))
    updateSliderInput(session, "zrange", min = floor(zr[1]), max = ceiling(zr[2]))
    updateSliderInput(session, "maxspeed", max = maxspd)

    # New file: nothing manually overridden yet, so x/y/z stay free to
    # auto-track the speed threshold (see observer below).
    xyzManual$x <- FALSE
    xyzManual$y <- FALSE
    xyzManual$z <- FALSE
    setXRange(xr)
    setYRange(yr)
    setZRange(zr)
    setMaxSpeed(maxspd)
  })

  # Manual-edit detection: a slider value that doesn't match what we last
  # pushed programmatically means the user dragged it -- stop auto-tracking
  # that axis when the speed threshold changes.
  observeEvent(input$xrange, ignoreInit = TRUE, {
    if (is.null(progRange$x) || !isTRUE(all.equal(as.numeric(input$xrange), as.numeric(progRange$x), tolerance = 1e-6)))
      xyzManual$x <- TRUE
  })
  observeEvent(input$yrange, ignoreInit = TRUE, {
    if (is.null(progRange$y) || !isTRUE(all.equal(as.numeric(input$yrange), as.numeric(progRange$y), tolerance = 1e-6)))
      xyzManual$y <- TRUE
  })
  observeEvent(input$zrange, ignoreInit = TRUE, {
    if (is.null(progRange$z) || !isTRUE(all.equal(as.numeric(input$zrange), as.numeric(progRange$z), tolerance = 1e-6)))
      xyzManual$z <- TRUE
  })

  # Typed min/max boxes -- always a deliberate manual edit (outliers make
  # the sliders hard to drag precisely, this is the point of these fields).
  observeEvent(input$xrangeMin, ignoreInit = TRUE, {
    req(!is.na(input$xrangeMin))
    xyzManual$x <- TRUE
    rng <- c(input$xrangeMin, input$xrange[2])
    if (rng[1] <= rng[2]) setXRange(rng)
  })
  observeEvent(input$xrangeMax, ignoreInit = TRUE, {
    req(!is.na(input$xrangeMax))
    xyzManual$x <- TRUE
    rng <- c(input$xrange[1], input$xrangeMax)
    if (rng[1] <= rng[2]) setXRange(rng)
  })
  observeEvent(input$yrangeMin, ignoreInit = TRUE, {
    req(!is.na(input$yrangeMin))
    xyzManual$y <- TRUE
    rng <- c(input$yrangeMin, input$yrange[2])
    if (rng[1] <= rng[2]) setYRange(rng)
  })
  observeEvent(input$yrangeMax, ignoreInit = TRUE, {
    req(!is.na(input$yrangeMax))
    xyzManual$y <- TRUE
    rng <- c(input$yrange[1], input$yrangeMax)
    if (rng[1] <= rng[2]) setYRange(rng)
  })
  observeEvent(input$zrangeMin, ignoreInit = TRUE, {
    req(!is.na(input$zrangeMin))
    xyzManual$z <- TRUE
    rng <- c(input$zrangeMin, input$zrange[2])
    if (rng[1] <= rng[2]) setZRange(rng)
  })
  observeEvent(input$zrangeMax, ignoreInit = TRUE, {
    req(!is.na(input$zrangeMax))
    xyzManual$z <- TRUE
    rng <- c(input$zrange[1], input$zrangeMax)
    if (rng[1] <= rng[2]) setZRange(rng)
  })

  observeEvent(input$maxspeedNum, ignoreInit = TRUE, {
    req(!is.na(input$maxspeedNum))
    if (!isTRUE(all.equal(input$maxspeedNum, input$maxspeed))) setMaxSpeed(input$maxspeedNum)
  })

  # Speed threshold changed (slider drag or typed box, both land on
  # input$maxspeed): re-derive x/y/z ranges from points that pass the new
  # threshold, but only for axes the user hasn't manually overridden.
  observeEvent(input$maxspeed, ignoreInit = TRUE, {
    df <- data()
    req(nrow(df) > 0)
    df <- df %>% filter(is.na(speed) | speed <= input$maxspeed)
    if (nrow(df) == 0) return(invisible(NULL))
    if (!xyzManual$x) setXRange(range(df$x, na.rm = TRUE))
    if (!xyzManual$y) setYRange(range(df$y, na.rm = TRUE))
    if (!xyzManual$z) setZRange(range(df$z, na.rm = TRUE))
  })

  # Custom frame-range selection from brushing the timeline; overrides the
  # frame/window slider pair when active
  selRange <- reactiveVal(NULL)

  observeEvent(input$timelineBrush, {
    b <- input$timelineBrush
    req(b)
    rng <- c(floor(b$xmin), ceiling(b$xmax))
    selRange(rng)
    updateNumericInput(session, "frameStartInput", value = rng[1])
    updateNumericInput(session, "frameEndInput", value = rng[2])
  })

  observeEvent(input$clearBrush, {
    selRange(NULL)
    updateNumericInput(session, "frameStartInput", value = NA)
    updateNumericInput(session, "frameEndInput", value = NA)
  })

  # Manual start/end frame entry -- same effect as brushing the timeline.
  observeEvent(c(input$frameStartInput, input$frameEndInput), ignoreInit = TRUE, ignoreNULL = TRUE, {
    s <- input$frameStartInput
    e <- input$frameEndInput
    if (is.na(s) || is.na(e) || s > e) return(invisible(NULL))
    selRange(c(s, e))
  })

  # Column backing the selected color field -- mapping this to an actual
  # column name (rather than pre-extracting a vector tied to one data frame's
  # row order) keeps color correct no matter how a downstream df gets
  # reordered/regrouped for plotting.
  color_col <- reactive({
    switch(input$colorField,
           "frame" = "frame",
           "Speed" = "speed",
           "TurnAngle" = "TurnAngle",
           "Heading" = "heading",
           "Keypoint" = "keypoint",
           unname(acc_track_cols[input$colorField]))
  })

  is_discrete_color <- reactive(input$colorField == "Keypoint")

  # Fixed color per keypoint (not per current filter) so a keypoint keeps the
  # same color across frame/range changes instead of repainting as the
  # selection shrinks.
  keypointPalette <- reactive({
    kps <- sort(unique(data()$keypoint))
    setNames(viridisLite::viridis(length(kps)), kps)
  })

  unit_mult <- reactive(if (input$units == "mm") 1000 else 1)

  # Spatial/speed/keypoint-filtered data, independent of the current-frame
  # window. This is the full playable range for the client-side 3D animation;
  # `filtered()` narrows it further to a single trailing window for the 2D
  # plots, skeleton, summary table, and GIF export.
  spatialFiltered <- reactive({
    df <- trackData()
    req(df, input$keypoint)

    df <- df %>%
      filter(keypoint %in% input$keypoint,
             x >= input$xrange[1], x <= input$xrange[2],
             y >= input$yrange[1], y <= input$yrange[2],
             z >= input$zrange[1], z <= input$zrange[2],
             is.na(speed) | speed <= input$maxspeed)

    if (!is.null(selRange())) {
      rng <- selRange()
      df <- df %>% filter(frame >= rng[1], frame <= rng[2])
    }

    # Bug fix: previously nothing grouped rows by individual/keypoint before
    # plotting, so geom_path/plot_ly would draw a spurious connecting line
    # between different flea IDs (and between different keypoints) whenever
    # more than one was selected. `grp` gives each id+keypoint its own line.
    #
    # Bug fix: filtering (speed/xyz range/frame range) can drop the middle
    # of a track, leaving two disjoint runs of frames within the same
    # id+keypoint. Without a further split, geom_path/plot_ly still drew one
    # continuous line straight across the gap -- connecting the end of one
    # run to the start of the next. `seg` bumps whenever frames aren't
    # contiguous, and gets folded into `grp` so each run gets its own line.
    df %>%
      arrange(id, keypoint, frame) %>%
      group_by(id, keypoint) %>%
      mutate(seg = cumsum(c(TRUE, diff(frame) > 1))) %>%
      ungroup() %>%
      mutate(grp = interaction(id, keypoint, seg, drop = TRUE))
  })

  # Filtered data further narrowed to the trailing window around the current
  # frame (skipped when a timeline-brush range selection is active, since
  # that range IS the window in that case).
  filtered <- reactive({
    df <- spatialFiltered()
    if (is.null(selRange())) {
      # NOTE: naming these the same as the `frame` column previously caused
      # dplyr's data mask to resolve BOTH sides of the filter to df$frame,
      # making the window filter a no-op. Keep these names distinct.
      cur_frame <- input$frame
      win <- input$window
      df <- df %>% filter(frame >= (cur_frame - win/2), frame <= (cur_frame + win/2))
    }
    df
  })

  get_color_range <- reactive({
    req(!is_discrete_color())
    df <- filtered()
    vals <- df[[color_col()]]
    req(length(vals) > 0)
    if (startsWith(color_col(), "acc_")) {
      validate(need(any(is.finite(vals)),
                    paste("No ACC values for the shown frames. Upload and align a FleaTag file",
                          "in the Accelerometer tab, or check that the offset puts the ACC",
                          "recording over these frames.")))
    }
    range(vals, na.rm = TRUE)
  })

  # Distance/speed summary per individual + keypoint over the current filter window
  summaryStats <- reactive({
    df <- filtered()
    req(nrow(df) > 0)
    u <- input$units
    df %>%
      group_by(id, keypoint) %>%
      summarise(
        n_frames = n(),
        distance = sum(sqrt(dx^2 + dy^2 + dz^2), na.rm = TRUE) * unit_mult(),
        mean_speed = mean(speed, na.rm = TRUE) * unit_mult(),
        median_speed = median(speed, na.rm = TRUE) * unit_mult(),
        max_speed = max(speed, na.rm = TRUE) * unit_mult(),
        .groups = "drop"
      ) %>%
      rename(!!paste0("distance (", u, ")") := distance,
             !!paste0("mean_speed (", u, "/s)") := mean_speed,
             !!paste0("median_speed (", u, "/s)") := median_speed,
             !!paste0("max_speed (", u, "/s)") := max_speed)
  })

  output$summaryTable <- renderTable(summaryStats(), digits = 3)

  # Contiguous runs where elevation (height, the y column) barely changes --
  # a trailing 1s window whose y-range stays within input$maxElevChange is
  # flagged "level", then merged into bouts and kept if the bout itself
  # lasts >= input$minDuration and is at least input$minStraightness straight.
  # `partial = TRUE` on rollapply is required now that multiple id/keypoint
  # groups can be selected at once: some groups can have fewer rows than
  # win_frames within the current filter window (sparser tracking, shorter
  # visible span, etc), and a plain rollapply() errors ("width must be
  # smaller than length(x)") on any group shorter than the window -- which
  # previously aborted the whole reactive.
  straightFlights <- reactive({
    df <- filtered()
    req(nrow(df) > 0)
    fps <- 60  # matches the fixed frame-rate assumed elsewhere (dt = 1/60)
    win_frames <- max(round(1 * fps), 2)
    max_elev_change <- req(input$maxElevChange)
    min_duration <- req(input$minDuration)
    min_straightness <- req(input$minStraightness)

    df %>%
      group_by(id, keypoint) %>%
      arrange(frame) %>%
      mutate(elev_range = zoo::rollapply(y, width = win_frames,
                                          FUN = function(v) diff(range(v, na.rm = TRUE)),
                                          fill = NA, align = "right", partial = TRUE),
             is_level = !is.na(elev_range) & elev_range <= max_elev_change) %>%
      group_modify(~ {
        empty <- tibble(start = integer(0), end = integer(0), frame_start = integer(0),
                         frame_end = integer(0), duration_s = numeric(0), mean_speed = numeric(0),
                         path_length = numeric(0), net_displacement = numeric(0), straightness = numeric(0))
        runs <- get_true_groups(.x$is_level)
        if (nrow(runs) == 0) return(empty)
        runs$frame_start <- .x$frame[runs$start]
        runs$frame_end   <- .x$frame[runs$end]
        runs$duration_s  <- (runs$frame_end - runs$frame_start) / fps
        runs$mean_speed  <- vapply(seq_len(nrow(runs)), function(i)
          mean(.x$speed[runs$start[i]:runs$end[i]], na.rm = TRUE), numeric(1))
        # Horizontal (ground-plane, x/z) distance flown: path_length is the
        # summed step-to-step distance, net_displacement is straight-line
        # start-to-end distance. straightness = net / path (1 = dead straight).
        runs$path_length <- vapply(seq_len(nrow(runs)), function(i) {
          rows <- runs$start[i]:runs$end[i]
          sum(sqrt(diff(.x$x[rows])^2 + diff(.x$z[rows])^2), na.rm = TRUE)
        }, numeric(1))
        runs$net_displacement <- vapply(seq_len(nrow(runs)), function(i) {
          sqrt((.x$x[runs$end[i]] - .x$x[runs$start[i]])^2 +
               (.x$z[runs$end[i]] - .x$z[runs$start[i]])^2)
        }, numeric(1))
        runs$straightness <- ifelse(runs$path_length > 0, runs$net_displacement / runs$path_length, NA)
        runs
      }) %>%
      ungroup() %>%
      filter(duration_s >= min_duration,
             is.na(straightness) | straightness >= min_straightness)
  })

  straightFlightSummary <- reactive({
    sf <- straightFlights()
    u <- input$units
    m <- unit_mult()
    if (nrow(sf) == 0) {
      return(tibble(id = integer(), keypoint = character(), n_straight_flights = integer(),
                     n_frames = integer(), total_duration_s = numeric(),
                     mean_duration_s = numeric(), median_duration_s = numeric()))
    }
    # Bug fix: dplyr::summarise() evaluates its arguments in order and each
    # new column shadows any same-named column in the data for the rest of
    # the call. `mean_speed = mean(mean_speed, ...)` reassigns `mean_speed`
    # to the aggregated scalar, so the following `median_speed = median(mean_speed, ...)`
    # was taking the median of that already-aggregated value (= itself), not
    # of the per-bout speeds -- which is why mean and median came out
    # identical. Renaming the per-bout source column first avoids the clash.
    sf <- sf %>% rename(bout_speed = mean_speed)
    sf %>%
      group_by(id, keypoint) %>%
      summarise(
        n_straight_flights = n(),
        n_frames = sum(frame_end - frame_start + 1),
        total_duration_s = sum(duration_s),
        mean_duration_s = mean(duration_s),
        median_duration_s = median(duration_s),
        mean_speed = mean(bout_speed, na.rm = TRUE) * m,
        median_speed = median(bout_speed, na.rm = TRUE) * m,
        mean_distance_flown = mean(net_displacement, na.rm = TRUE) * m,
        median_distance_flown = median(net_displacement, na.rm = TRUE) * m,
        mean_straightness = mean(straightness, na.rm = TRUE),
        median_straightness = median(straightness, na.rm = TRUE),
        .groups = "drop"
      ) %>%
      rename(!!paste0("mean_speed (", u, "/s)") := mean_speed,
             !!paste0("median_speed (", u, "/s)") := median_speed,
             !!paste0("mean_distance_flown (", u, ")") := mean_distance_flown,
             !!paste0("median_distance_flown (", u, ")") := median_distance_flown)
  })

  output$straightFlightSummaryTable <- renderTable(straightFlightSummary(), digits = 2)

  # Expands each straight/level flight bout (id, keypoint, frame_start:frame_end)
  # back out into the underlying track points, for the summary viewer plot.
  straightFlightPoints <- reactive({
    sf <- straightFlights()
    req(nrow(sf) > 0)
    df <- filtered()
    sf$bout_id <- seq_len(nrow(sf))
    bind_rows(lapply(seq_len(nrow(sf)), function(i) {
      r <- sf[i, ]
      df %>%
        filter(id == r$id, keypoint == r$keypoint,
               frame >= r$frame_start, frame <= r$frame_end) %>%
        mutate(bout_id = r$bout_id)
    }))
  })

  # Viewer at the bottom of the straight-flight summary: current filtered
  # track (grey) with the identified straight/level bouts highlighted (red),
  # in the horizontal (x/z, ground-plane) view used for the straightness calc.
  output$straightFlightPlot <- renderPlot({
    df_all <- filtered()
    validate(need(nrow(df_all) > 0, "No points match the current filters."))
    pts <- straightFlightPoints()
    validate(need(nrow(pts) > 0, "No straight/level flight bouts match the current thresholds."))

    m <- unit_mult()
    df_all <- df_all %>% mutate(across(c(x, y, z), ~ . * m))
    pts <- pts %>% mutate(across(c(x, y, z), ~ . * m))

    ggplot() +
      geom_path(data = df_all, aes(x = x, y = z, group = grp), color = "grey80", linewidth = 0.3) +
      geom_path(data = pts, aes(x = x, y = z, group = interaction(bout_id, grp)),
                color = "firebrick", linewidth = 1) +
      geom_point(data = pts, aes(x = x, y = z), color = "firebrick", size = 1, alpha = 0.6) +
      coord_fixed() +
      labs(x = paste0("X (", input$units, ")"), y = paste0("Z (", input$units, ")"),
           title = "Grey = filtered track | Red = straight/level flight bouts") +
      theme_minimal()
  })

  output$straightFlightTable <- renderTable({
    u <- input$units
    m <- unit_mult()
    sf <- straightFlights() %>% select(-start, -end)
    sf %>%
      mutate(mean_speed = mean_speed * m, path_length = path_length * m,
             net_displacement = net_displacement * m) %>%
      rename(!!paste0("mean_speed (", u, "/s)") := mean_speed,
             !!paste0("path_length (", u, ")") := path_length,
             !!paste0("net_displacement (", u, ")") := net_displacement)
  }, digits = 2)

  # ---- Accelerometer (FleaTag) import & alignment ----
  # Same offset/sampling-rate correction as R/align_boris_flea_shiny.R, just
  # aligned against this app's track (frame/60 -> seconds) instead of BORIS.

  accRaw <- reactive({
    req(input$accFile)
    read_flea_tag_data(input$accFile$datapath)
  })

  accNativeSR <- reactive({
    raw <- accRaw()
    # CSV uploads have metadata = NA (atomic), where `$` would error -- fall
    # through to inferring the rate from timestamps instead.
    sr <- if (is.list(raw$metadata)) suppressWarnings(as.numeric(raw$metadata$AccHz)) else NA
    if (length(sr) != 1 || is.na(sr)) {
      sr <- round(1 / mean(diff(raw$data$timeMilliseconds / 1000), na.rm = TRUE))
    }
    sr
  })

  observeEvent(accNativeSR(), {
    updateNumericInput(session, "accNewSR", value = accNativeSR())
  })

  accProcessed <- reactive({
    flea_preprocess(accRaw()$data, sampling_rate = accNativeSR(),
                     window = input$accWindow, flying_column = "rolling_var_PC",
                     flying_threshold = input$accFlyThreshold)
  })

  accAligned <- reactive({
    df <- accProcessed()
    req(input$accNewSR)
    df %>% mutate(time_aligned_s = timeSeconds * (accNativeSR() / input$accNewSR) + input$accOffset)
  })

  # Aligned ACC metrics resampled onto the track's frame grid (frame =
  # time_aligned_s * 60, the same track-time axis used by accAlignPlot).
  # ACC usually samples faster than 60 fps, so each frame gets the mean of
  # the ACC samples that fall in it; if it samples slower, frames between
  # ACC samples are linearly interpolated. Frames outside the ACC recording
  # stay NA. Returns NULL (no overlay) until an ACC file is loaded/aligned,
  # so the track views keep working without one.
  accFrameMetrics <- reactive({
    if (is.null(input$accFile) || !isTruthy(input$accNewSR)) return(NULL)
    acc <- tryCatch(accAligned(), error = function(e) NULL)
    if (is.null(acc)) return(NULL)
    acc <- acc %>% filter(!is.na(time_aligned_s))
    if (nrow(acc) == 0) return(NULL)

    src <- intersect(unname(acc_metric_choices), names(acc))
    binned <- acc %>%
      mutate(is_flying = as.numeric(is_flying),
             frame = round(time_aligned_s * 60)) %>%
      group_by(frame) %>%
      summarise(across(all_of(src), ~ mean(.x, na.rm = TRUE)), .groups = "drop") %>%
      mutate(across(all_of(src), ~ ifelse(is.nan(.x), NA_real_, .x)))

    frames <- seq(min(binned$frame), max(binned$frame))
    out <- data.frame(frame = frames)
    for (col in src) {
      ok <- !is.na(binned[[col]])
      out[[paste0("acc_", col)]] <- if (sum(ok) >= 2) {
        approx(binned$frame[ok], binned[[col]][ok], xout = frames, rule = 1)$y
      } else {
        NA_real_
      }
    }
    out
  })

  # Track data with the per-frame ACC metrics joined on. Without an ACC file
  # the acc_* columns are all NA, so the colour options still exist (and
  # explain themselves via get_color_range()) rather than erroring.
  trackData <- reactive({
    df <- data()
    am <- accFrameMetrics()
    if (is.null(am)) {
      for (col in acc_track_cols) df[[col]] <- NA_real_
      return(df)
    }
    df <- df %>% left_join(am, by = "frame")
    for (col in setdiff(acc_track_cols, names(df))) df[[col]] <- NA_real_
    df
  })

  # Rough auto-align: cross-correlate ACC "is_flying" bouts against track
  # speed (both binned into a common time grid) to find the offset that best
  # lines up ACC-detected flight with high track speed. Bins with no track
  # data (out of view -- the same gap problem as BORIS observations) score 0
  # regardless of the ACC value there, so they neither help nor hurt a
  # candidate offset instead of being wrongly treated as "not flying".
  observeEvent(input$autoAlign, {
    trk <- data()
    acc <- accProcessed()
    req(nrow(trk) > 0, nrow(acc) > 0)

    trk <- trk %>% filter(keypoint %in% input$keypoint)
    req(nrow(trk) > 0)

    track_time <- trk$frame / 60
    acc_time <- acc$timeSeconds
    max_time <- max(max(track_time, na.rm = TRUE), max(acc_time, na.rm = TRUE))

    # Keep the FFT-based cross-correlation fast even for long ACC recordings
    # by coarsening the bin size for very long spans; 0.25s is plenty of
    # resolution for a "rough" first pass.
    bin_size <- max(0.25, max_time / 200000)

    bin_signal <- function(t, v, n_bins) {
      bins <- floor(t / bin_size) + 1
      keep <- bins >= 1 & bins <= n_bins & !is.na(v)
      agg <- tapply(v[keep], bins[keep], mean)
      out <- numeric(n_bins)
      out[as.integer(names(agg))] <- agg
      out
    }

    n_track_bins <- floor(max(track_time, na.rm = TRUE) / bin_size) + 1
    n_acc_bins <- floor(max(acc_time, na.rm = TRUE) / bin_size) + 1
    track_signal <- bin_signal(track_time, trk$speed, n_track_bins)
    acc_signal <- bin_signal(acc_time, as.numeric(acc$is_flying), n_acc_bins)

    if (all(track_signal == 0) || all(acc_signal == 0)) {
      showNotification("Auto-align: not enough speed/flying signal to cross-correlate.", type = "warning")
      return(invisible(NULL))
    }

    # stats::convolve(a, b, type="open") (NOT convolve(a, rev(b), ...) -- that
    # computes plain convolution, not cross-correlation) peaks at k where
    # b's own index-1 sample lines up with a's index (k - length(b) + 1).
    # Verified empirically against known impulse/offset pairs.
    cc <- convolve(track_signal, acc_signal, type = "open")
    best_k <- which.max(cc)
    implied_start_bin <- best_k - length(acc_signal) + 1  # acc bin 1 (t=0) lands here in track bins
    offset <- (implied_start_bin - 1) * bin_size

    updateNumericInput(session, "accOffset", value = round(offset, 2))
    showNotification(paste0("Auto-align: offset set to ", round(offset, 2),
                             "s (bin size ", bin_size, "s). Fine-tune by hand from here."),
                      type = "message")
  })

  # ---- Clock sync: phone/camera times -> estimated ACC offset ----
  # shortcut: clock times are seconds-of-day, so recordings spanning midnight
  # give wrong offsets; switch to full date-times if that ever happens.
  parse_clock <- function(x) {
    if (is.null(x) || !nzchar(trimws(x))) return(NA_real_)
    p <- suppressWarnings(as.numeric(strsplit(trimws(x), ":")[[1]]))
    if (length(p) != 3 || anyNA(p)) return(NA_real_)
    sum(p * c(3600, 60, 1))
  }
  stopifnot(parse_clock("01:00:30.5") == 3630.5, is.na(parse_clock("1:30")), is.na(parse_clock("")))

  syncEstimate <- reactive({
    act <- parse_clock(input$syncActivation)
    phone_at_frame <- parse_clock(input$syncPhoneAtFrame)
    video_start <- parse_clock(input$syncVideoStart)
    # Phone time at track frame 0: phone-in-video sync wins, camera start is the fallback
    phone_frame0 <- if (!is.na(phone_at_frame) && !is.na(input$syncFrame)) {
      phone_at_frame - input$syncFrame / 60
    } else video_start
    list(act = act, phone_frame0 = phone_frame0, video_start = video_start,
         from_phone = !is.na(phone_at_frame) && !is.na(input$syncFrame),
         offset = act + input$syncDelay - phone_frame0)
  })

  output$syncSummary <- renderText({
    s <- syncEstimate()
    fmt <- function(sec) if (is.na(sec)) "?" else sprintf("%02d:%02d:%06.3f", sec %/% 3600, (sec %% 3600) %/% 60, sec %% 60)
    lines <- c(
      paste0("Track frame 0 (phone time): ", fmt(s$phone_frame0),
             if (s$from_phone) " [from phone in video]" else if (!is.na(s$video_start)) " [from camera start]" else ""),
      paste0("Est. ACC start (phone time): ", fmt(s$act + input$syncDelay)),
      paste0("Est. offset: ", if (is.na(s$offset)) "need activation + (sync frame or video start)" else paste0(round(s$offset, 2), " s"))
    )
    if (s$from_phone && !is.na(s$video_start)) {
      lines <- c(lines, paste0("Camera clock - phone clock: ", round(s$video_start - s$phone_frame0, 2), " s"))
    }
    paste(lines, collapse = "\n")
  })

  observeEvent(input$syncApply, {
    off <- syncEstimate()$offset
    if (is.na(off)) {
      showNotification("Clock sync: need activation time plus a sync frame/phone time or video start.", type = "warning")
      return(invisible(NULL))
    }
    updateNumericInput(session, "accOffset", value = round(off, 2))
  })

  # Interactive (plotly) so the alignment can be checked by zooming in on
  # individual flights: drag to box-zoom, use the range slider under the
  # x-axis to pan, double-click to reset. `uirevision` keeps the current
  # zoom when offset / sampling rate / vertical offset change, so you can
  # nudge the alignment while staying zoomed in on one bout.
  output$accAlignPlot <- renderPlotly({
    validate(need(input$accFile, "Upload a FleaTag ACC file to align."))
    acc <- accAligned()

    track <- data()
    validate(need(!is.null(track) && nrow(track) > 0,
                  "Upload a tracking CSV (sidebar) to compare against."))
    track_speed <- track %>%
      filter(keypoint %in% input$keypoint) %>%
      group_by(frame) %>%
      summarise(speed = mean(speed, na.rm = TRUE), .groups = "drop") %>%
      mutate(time_s = frame / 60, y_norm = speed / max(speed, na.rm = TRUE))

    # Break the speed line where the track is out of view (missing frames),
    # instead of drawing a straight line across the gap -- easier to see
    # which ACC flights fall in untracked stretches once zoomed in.
    gap_frames <- track_speed$frame[which(diff(track_speed$frame) > 1)] + 0.5
    if (length(gap_frames) > 0) {
      track_speed <- bind_rows(track_speed,
                               tibble(frame = gap_frames, speed = NA_real_,
                                      time_s = gap_frames / 60, y_norm = NA_real_)) %>%
        arrange(frame)
    }

    # Vertical offset is display-only: shifts the ACC band up/down so it can
    # be read as its own row instead of overlapping the track-speed line,
    # while both still share the same x-axis (time) for lining up in time.
    yoff <- input$accYOffset
    acc_flying <- acc %>%
      filter(is_flying) %>%
      mutate(y_norm = VeDBA / max(VeDBA, na.rm = TRUE) + yoff)

    plot_ly() %>%
      add_lines(data = track_speed, x = ~time_s, y = ~y_norm,
                name = "Track speed", connectgaps = FALSE,
                line = list(color = "black", width = 1.5),
                text = ~sprintf("t = %.2f s (frame %.0f)<br>speed = %.3f m/s", time_s, frame, speed),
                hovertemplate = "%{text}<extra></extra>") %>%
      # WebGL markers: ACC recordings can be hundreds of thousands of points,
      # which SVG scatter would make sluggish to zoom/pan.
      add_trace(data = acc_flying, x = ~time_aligned_s, y = ~y_norm,
                type = "scattergl", mode = "markers",
                name = "ACC VeDBA (flying)",
                marker = list(color = "firebrick", size = 4, opacity = 0.35),
                customdata = ~VeDBA,
                hovertemplate = paste0("t = %{x:.2f} s<br>",
                                       "VeDBA = %{customdata:.3f} g<extra></extra>")) %>%
      layout(
        title = list(text = "Black = track speed | Red = ACC VeDBA while flying", font = list(size = 13)),
        xaxis = list(title = "Track time (s)", rangeslider = list(visible = TRUE, thickness = 0.08)),
        yaxis = list(title = "Normalized speed / VeDBA (offset)", fixedrange = FALSE),
        shapes = list(list(type = "line", xref = "paper", x0 = 0, x1 = 1,
                           yref = "y", y0 = yoff, y1 = yoff,
                           line = list(color = "firebrick", dash = "dot", width = 1))),
        legend = list(orientation = "h", x = 0, y = 1.08),
        hovermode = "closest",
        uirevision = "accAlign"
      ) %>%
      config(scrollZoom = TRUE)
  })

  output$downloadAccAligned <- downloadHandler(
    filename = function() paste0("acc_aligned_", Sys.Date(), ".csv"),
    content = function(file) {
      df <- accAligned() %>% mutate(frame_equiv = time_aligned_s * 60)
      write.csv(df, file, row.names = FALSE)
    }
  )

  # ---- Merged ACC <-> 3D exports ----
  # Both exports are for one tagged individual (accTrackId) and use track
  # time = frame / 60 against ACC time_aligned_s (current offset + corrected
  # sampling rate). Positions are in m, velocities in m/s, acceleration in
  # m/s^2; y is height, x/z is the ground plane.

  observe({
    ids <- sort(unique(data()$id))
    updateSelectInput(session, "accTrackId", choices = ids, selected = ids[1])
  })

  observe({
    kps <- req(input$keypoint)
    cur <- isolate(input$accRefKeypoint)
    updateSelectInput(session, "accRefKeypoint",
                      choices = c("Centroid of selected keypoints" = ".centroid", setNames(kps, kps)),
                      selected = if (isTRUE(cur %in% kps)) cur else ".centroid")
  })

  # Track points of the tagged individual, selected keypoints only.
  taggedPoints <- reactive({
    req(input$accTrackId, input$keypoint)
    df <- data() %>%
      filter(as.character(id) == input$accTrackId, keypoint %in% input$keypoint,
             !is.na(x), !is.na(y), !is.na(z))
    validate(need(nrow(df) > 0, "No track points for the chosen individual / keypoints."))
    df
  })

  # One reference position per frame (a single keypoint, or the centroid of
  # the selected keypoints present in that frame -- n_keypoints records how
  # many, since the centroid shifts when keypoints drop out), plus
  # gap-aware kinematics on its irregular timestamps.
  refTrack <- reactive({
    req(input$accMaxGap > 0)
    df <- taggedPoints()
    if (!identical(input$accRefKeypoint, ".centroid")) {
      df <- df %>% filter(keypoint == input$accRefKeypoint)
      validate(need(nrow(df) > 0, "Reference keypoint has no points for this individual."))
    }
    ref <- df %>%
      group_by(frame) %>%
      summarise(x = mean(x), y = mean(y), z = mean(z), n_keypoints = n(), .groups = "drop") %>%
      arrange(frame) %>%
      mutate(t_s = frame / 60)
    bind_cols(ref, irregular_kinematics(ref$t_s, ref$x, ref$y, ref$z, input$accMaxGap))
  })

  accSorted <- reactive({
    accAligned() %>% filter(!is.na(time_aligned_s)) %>% arrange(time_aligned_s)
  })

  # Export 1: every aligned ACC sample annotated with the reference track.
  accAnnotated <- reactive({
    acc <- accSorted()
    ref <- refTrack()
    if (isTRUE(input$accExportSpanOnly)) {
      acc <- acc %>% filter(time_aligned_s >= min(ref$t_s), time_aligned_s <= max(ref$t_s))
    }
    validate(need(nrow(acc) > 0, "No aligned ACC samples fall within the tracked time span."))

    m <- interp_irregular(ref$t_s, ref[, c("x", "y", "z", "vx", "vy", "vz", "track_accel")],
                          acc$time_aligned_s, max_gap = input$accMaxGap, nearest_tol = 0.5 / 60)
    near <- m$nearest_track_idx
    matched <- !is.na(m$track_match)

    bind_cols(acc, tibble(
      frame_equiv               = acc$time_aligned_s * 60,
      track_id                  = input$accTrackId,
      track_reference           = ifelse(input$accRefKeypoint == ".centroid", "centroid", input$accRefKeypoint),
      track_match               = m$track_match,
      track_bracket_gap_s       = m$track_bracket_gap_s,
      dt_to_nearest_track_s     = m$dt_to_nearest_track_s,
      track_nearest_frame       = ref$frame[near],
      track_n_keypoints         = ifelse(matched, ref$n_keypoints[near], NA_integer_),
      track_x_m                 = m$x,
      track_y_m                 = m$y,
      track_z_m                 = m$z,
      track_vx_ms               = m$vx,
      track_vy_ms               = m$vy,
      track_vz_ms               = m$vz,
      # Speed/heading from the interpolated velocity vector (not interpolated
      # directly) so they stay consistent with it and heading doesn't wrap.
      track_speed_3d_ms         = sqrt(m$vx^2 + m$vy^2 + m$vz^2),
      track_speed_horizontal_ms = sqrt(m$vx^2 + m$vz^2),
      track_vertical_speed_ms   = m$vy,
      track_heading_xz_deg      = atan2(m$vz, m$vx) * 180 / pi,
      track_accel_ms2           = m$track_accel
    ))
  })

  # Export 2: every 3D point of the tagged individual annotated with ACC
  # summaries. Two windows per point:
  #  - accwin_*: fixed width (accSummaryWindow) centred on the point --
  #    comparable across points regardless of spacing (may overlap).
  #  - accint_*: the point's own interval, from the midpoint to the previous
  #    point to the midpoint to the next point (same id+keypoint), each half
  #    capped at max_gap/2 (half a frame at series ends). Intervals tile
  #    time without overlap, so accint_VeDBA_integral_gs sums correctly
  #    across points however irregularly they are spaced.
  # _n / _coverage give the ACC samples found vs expected at the corrected
  # sampling rate, so partially covered windows can be filtered out.
  pointsAnnotated <- reactive({
    req(input$accMaxGap > 0, input$accSummaryWindow > 0, input$accNewSR > 0)
    acc <- accSorted()
    validate(need(nrow(acc) > 0, "No aligned ACC samples."))
    max_gap <- input$accMaxGap
    sr <- input$accNewSR
    ta <- acc$time_aligned_s
    acc$flying <- as.numeric(acc$is_flying)

    pts <- taggedPoints() %>%
      select(id, keypoint, frame, x, y, z) %>%
      mutate(t_s = frame / 60) %>%
      arrange(keypoint, frame) %>%
      group_by(keypoint) %>%
      group_modify(~ bind_cols(.x, irregular_kinematics(.x$t_s, .x$x, .x$y, .x$z, max_gap))) %>%
      ungroup() %>%
      mutate(gap_before = is.na(dt_prev_s) | dt_prev_s > max_gap + 1e-9,
             gap_after  = is.na(dt_next_s) | dt_next_s > max_gap + 1e-9)

    acc_summary <- function(lo, hi, prefix) {
      n <- window_count(ta, lo, hi)
      head <- tibble(lo, hi, n, n / ((hi - lo) * sr))
      names(head) <- paste0(prefix, c("_start_s", "_end_s", "_n", "_coverage"))
      ved <- window_stats(ta, acc$VeDBA, lo, hi, paste0(prefix, "_VeDBA"), with_sd_max = TRUE)
      mean_cols <- intersect(c("ODBA", "VM", "ENMO", "VeSBA", "pitch", "roll", "yaw",
                               "rolling_var_PC", "accX_g", "accY_g", "accZ_g"), names(acc))
      means <- lapply(mean_cols, function(col) window_stats(ta, acc[[col]], lo, hi, paste0(prefix, "_", col)))
      fly <- window_stats(ta, acc$flying, lo, hi, paste0(prefix, "_flying"))
      names(fly) <- paste0(prefix, "_flying_frac")
      bind_cols(head, ved, bind_cols(means), fly)
    }

    half_w <- input$accSummaryWindow / 2
    win <- acc_summary(pts$t_s - half_w, pts$t_s + half_w, "accwin")
    win[["accwin_VeDBA_sum"]] <- NULL

    half_frame <- 0.5 / 60
    lo_half <- pmin(ifelse(is.na(pts$dt_prev_s), half_frame, pts$dt_prev_s / 2), max_gap / 2)
    hi_half <- pmin(ifelse(is.na(pts$dt_next_s), half_frame, pts$dt_next_s / 2), max_gap / 2)
    int <- acc_summary(pts$t_s - lo_half, pts$t_s + hi_half, "accint")
    int[["accint_VeDBA_integral_gs"]] <- int[["accint_VeDBA_sum"]] / sr
    int[["accint_VeDBA_sum"]] <- NULL

    pts %>%
      rename(x_m = x, y_m = y, z_m = z, vx_ms = vx, vy_ms = vy, vz_ms = vz,
             speed_3d_ms = speed_3d, speed_horizontal_ms = speed_horizontal,
             vertical_speed_ms = vertical_speed, track_accel_ms2 = track_accel) %>%
      bind_cols(win, int)
  })

  # data.table::fwrite when available -- much faster than write.csv for
  # ACC-length (100 Hz, hours) exports.
  write_csv_fast <- function(df, file) {
    if (requireNamespace("data.table", quietly = TRUE)) {
      data.table::fwrite(df, file)
    } else {
      write.csv(df, file, row.names = FALSE)
    }
  }

  output$downloadAccAnnotated <- downloadHandler(
    filename = function() paste0("acc_with_3d_id", input$accTrackId, "_", Sys.Date(), ".csv"),
    content = function(file) write_csv_fast(accAnnotated(), file)
  )

  output$downloadPointsAnnotated <- downloadHandler(
    filename = function() paste0("3d_points_with_acc_id", input$accTrackId, "_", Sys.Date(), ".csv"),
    content = function(file) write_csv_fast(pointsAnnotated(), file)
  )

  # Single-frame keypoint set used to draw the skeleton overlay
  skeletonFrame <- reactive({
    req(input$showSkeleton)
    df <- filtered()
    df %>%
      filter(frame == input$frame) %>%
      mutate(keypoint = factor(keypoint, levels = input$keypoint)) %>%
      arrange(id, keypoint)
  })

  # 2D plot function
  make2dPlot <- function(df, ax1, ax2, lab1, lab2) {
    validate(need(nrow(df) > 0, "No points match the current filters."))

    m <- unit_mult()
    df <- df %>% mutate(across(c(x, y, z), ~ . * m))
    lims1 <- input[[paste0(ax1, "range")]] * m
    lims2 <- input[[paste0(ax2, "range")]] * m

    max_gap <- max(abs(df$frame - input$frame), 1)
    df <- df %>% mutate(fade = 1 - 0.85 * pmin(abs(frame - input$frame) / max_gap, 1))
    if (!isTRUE(input$fadeTrail)) df$fade <- 1

    p <- ggplot(df, aes(x = .data[[ax1]], y = .data[[ax2]])) +
      geom_path(aes(group = grp, linetype = factor(id)),
                color = "black", alpha = 0.4, linewidth = 0.3) +
      geom_point(aes(color = .data[[color_col()]], shape = factor(id), alpha = fade),
                 size = 2, show.legend = c(color = TRUE, shape = TRUE, alpha = FALSE)) +
      scale_alpha_identity() +
      labs(linetype = "id", shape = "id", x = lab1, y = lab2) +
      coord_fixed(xlim = lims1, ylim = lims2) +
      theme_minimal()

    p <- if (is_discrete_color()) {
      p + scale_color_viridis_d(name = input$colorField, option = "D", na.value = "grey")
    } else {
      p + scale_color_viridis_c(name = input$colorField, option = "D",
                                 limits = get_color_range(), na.value = "grey")
    }

    if (isTRUE(input$showSkeleton)) {
      sk <- skeletonFrame() %>% mutate(across(c(x, y, z), ~ . * m))
      p <- p + geom_path(data = sk, aes(x = .data[[ax1]], y = .data[[ax2]], group = id),
                          color = "red", linewidth = 0.8, inherit.aes = FALSE)
    }
    p
  }

  output$xyplot <- renderPlot({
    make2dPlot(filtered(), "x", "y", paste0("X (", input$units, ")"), paste0("Y (", input$units, ")"))
  })
  output$xzplot <- renderPlot({
    make2dPlot(filtered(), "z", "x", paste0("Z (", input$units, ")"), paste0("X (", input$units, ")"))
  })
  output$yzplot <- renderPlot({
    make2dPlot(filtered(), "z", "y", paste0("Z (", input$units, ")"), paste0("Y (", input$units, ")"))
  })

  # Mini timeline (speed vs frame) for brushing a custom frame range
  output$timeline <- renderPlot({
    df <- data()
    req(df, input$keypoint)
    df <- df %>% filter(keypoint %in% input$keypoint)
    validate(need(nrow(df) > 0, "No data."))
    p <- ggplot(df, aes(x = frame, y = speed, color = factor(id))) +
      geom_line(na.rm = TRUE) +
      geom_vline(xintercept = input$frame, linetype = "dashed") +
      labs(x = "frame", y = "speed (m/s)", color = "id") +
      theme_minimal()

    # Optional ACC metric overlay (red), rescaled onto the speed axis with
    # its real units on a secondary axis. x stays in frames, so brushing a
    # range works the same with or without the overlay.
    metric <- input$accOverlayMetric
    if (!is.null(metric) && metric != "None") {
      am <- accFrameMetrics()
      col <- unname(acc_track_cols[metric])
      if (!is.null(am) && col %in% names(am)) {
        am <- am %>% filter(frame >= min(df$frame), frame <= max(df$frame))
        v_rng <- suppressWarnings(range(am[[col]], na.rm = TRUE))
        sp_max <- suppressWarnings(max(df$speed, na.rm = TRUE))
        if (nrow(am) > 0 && all(is.finite(v_rng)) && is.finite(sp_max) && sp_max > 0) {
          v_span <- if (diff(v_rng) > 0) diff(v_rng) else 1
          am$y_overlay <- (am[[col]] - v_rng[1]) / v_span * sp_max
          p <- p +
            geom_line(data = am, aes(x = frame, y = y_overlay), inherit.aes = FALSE,
                      color = "firebrick", alpha = 0.6, linewidth = 0.4, na.rm = TRUE) +
            scale_y_continuous(sec.axis = sec_axis(~ . / sp_max * v_span + v_rng[1],
                                                   name = metric))
        }
      }
    }
    p
  })

  # Shared prep for the 3D view: scaled/broken-up data, color range, and the
  # true (non-cube) aspect ratio, reused by both the live plot and the GIF export.
  scene3D <- reactive({
    df <- filtered()
    validate(need(nrow(df) > 0, "No points match the current filters."))

    m <- unit_mult()
    df <- df %>% mutate(across(c(x, y, z), ~ . * m))
    cr <- if (is_discrete_color()) NULL else get_color_range()

    # Insert an NA row after each id+keypoint group so plot_ly/rgl draw separate
    # line segments per individual/keypoint instead of one continuous trace.
    df_breaks <- df %>%
      group_by(grp) %>%
      group_modify(~ dplyr::add_row(.x, x = NA_real_, y = NA_real_, z = NA_real_)) %>%
      ungroup()

    # Plotted axes are x -> Width, z -> Length, y -> Height (y/z swapped).
    # Scale each axis by its actual data-range span so the box reflects real
    # proportions instead of plotly's default cube-shaped scene, which was
    # stretching the (usually short) height axis to match the longer ones.
    rx <- diff(input$xrange) * m
    rz <- diff(input$zrange) * m
    ry <- diff(input$yrange) * m
    maxr <- max(rx, rz, ry, na.rm = TRUE)
    aspectratio <- list(x = rx / maxr, y = rz / maxr, z = ry / maxr)

    sk <- NULL
    if (isTRUE(input$showSkeleton)) {
      sk <- skeletonFrame() %>% mutate(across(c(x, y, z), ~ . * m))
    }

    list(df = df, df_breaks = df_breaks, cr = cr, aspectratio = aspectratio,
         skeleton = sk, m = m)
  })

  # 3D plot (y vertical)
  output$plot3d <- renderPlotly({
    s <- scene3D()
    df <- s$df

    dash_types <- c("solid", "dot", "dash", "longdash", "dashdot")
    ids <- sort(unique(df$id))

    discrete <- is_discrete_color()
    pal <- keypointPalette()

    p <- plot_ly(source = "plot3d")
    for (i in seq_along(ids)) {
      d_i <- s$df_breaks %>% filter(id == ids[i])
      marker <- if (discrete) {
        list(size = 3, color = unname(pal[as.character(d_i$keypoint)]))
      } else {
        list(size = 3, color = d_i[[color_col()]],
             colorscale = "Viridis", cmin = s$cr[1], cmax = s$cr[2],
             showscale = (i == 1),
             colorbar = list(title = input$colorField))
      }
      p <- p %>% add_trace(
        data = d_i, x = ~x, y = ~z, z = ~y,  # swap y<->z
        type = "scatter3d", mode = "lines+markers",
        name = paste("id", ids[i]),
        line = list(color = "black", width = 1, dash = dash_types[((i - 1) %% length(dash_types)) + 1]),
        marker = marker
      )
    }

    if (!is.null(s$skeleton)) {
      for (id_i in unique(s$skeleton$id)) {
        d_i <- s$skeleton %>% filter(id == id_i)
        p <- p %>% add_trace(data = d_i, x = ~x, y = ~z, z = ~y,
                              type = "scatter3d", mode = "lines",
                              name = paste("skeleton", id_i),
                              line = list(color = "red", width = 4), showlegend = FALSE)
      }
    }

    p %>% layout(scene = list(
      xaxis = list(title = paste0("Width (", input$units, ")"), range = input$xrange * s$m),
      yaxis = list(title = paste0("Length (", input$units, ")"), range = input$zrange * s$m),
      zaxis = list(title = paste0("Height (", input$units, ")"), range = input$yrange * s$m),
      aspectmode = "manual",
      aspectratio = s$aspectratio
    )) %>% event_register("plotly_relayout")
  })

  # Tracks the 3D view's current camera eye vector, so the GIF export can
  # start from whatever the user is currently looking at instead of a fixed
  # angle. plotly's plot3d trace axes (x=~x, y=~z, z=~y) use the same
  # x/y/z-as-height mapping as the rgl scene built for the GIF
  # (plot3d(df$x, df$z, df$y, ...)), so the eye vector carries over directly
  # without remapping axes.
  cameraEye <- reactiveVal(list(x = 1.25, y = 1.25, z = 1.25))

  observeEvent(event_data("plotly_relayout", source = "plot3d"), {
    ed <- event_data("plotly_relayout", source = "plot3d")
    eye <- ed[["scene.camera"]]$eye
    if (is.null(eye)) {
      ex <- ed[["scene.camera.eye.x"]]
      ey <- ed[["scene.camera.eye.y"]]
      ez <- ed[["scene.camera.eye.z"]]
      if (!is.null(ex) && !is.null(ey) && !is.null(ez)) eye <- list(x = ex, y = ey, z = ez)
    }
    req(eye)
    cameraEye(eye)
  })

  # Camera presets for the 3D view
  observeEvent(input$camTop, {
    eye <- list(x = 0, y = 0, z = 2.5)
    cameraEye(eye)
    plotlyProxy("plot3d", session) %>%
      plotlyProxyInvoke("relayout", scene = list(camera = list(eye = eye)))
  })
  observeEvent(input$camFront, {
    eye <- list(x = 0, y = -2.5, z = 0)
    cameraEye(eye)
    plotlyProxy("plot3d", session) %>%
      plotlyProxyInvoke("relayout", scene = list(camera = list(eye = eye)))
  })
  observeEvent(input$camSide, {
    eye <- list(x = 2.5, y = 0, z = 0)
    cameraEye(eye)
    plotlyProxy("plot3d", session) %>%
      plotlyProxyInvoke("relayout", scene = list(camera = list(eye = eye)))
  })
  observeEvent(input$camReset, {
    eye <- list(x = 1.25, y = 1.25, z = 1.25)
    cameraEye(eye)
    plotlyProxy("plot3d", session) %>%
      plotlyProxyInvoke("relayout", scene = list(camera = list(eye = eye)))
  })

  # Rotating GIF export, rendered offscreen with rgl (same package used
  # elsewhere in this repo, e.g. R/smooth3D_gaps.R) and encoded with gifski.
  output$downloadGif <- downloadHandler(
    filename = function() paste0("trajectory_3d_", Sys.Date(), ".gif"),
    content = function(file) {
      if (!requireNamespace("rgl", quietly = TRUE)) {
        stop("Please install the 'rgl' package: install.packages('rgl')")
      }
      if (!requireNamespace("gifski", quietly = TRUE)) {
        stop("Please install the 'gifski' package: install.packages('gifski')")
      }

      s <- scene3D()
      df <- s$df
      if (is_discrete_color()) {
        cols <- unname(keypointPalette()[as.character(df$keypoint)])
        cols[is.na(cols)] <- "grey70"
      } else {
        pal <- viridisLite::viridis(256)
        idx <- pmin(pmax(round((df[[color_col()]] - s$cr[1]) / diff(s$cr) * 255) + 1, 1), 256)
        cols <- ifelse(is.na(idx), "grey70", pal[idx])
      }

      frame_dir <- tempfile("flea3d_")
      dir.create(frame_dir)
      on.exit(unlink(frame_dir, recursive = TRUE), add = TRUE)

      # Bug fix: open3d(useNULL = TRUE) renders to an offscreen/null device
      # with no real front buffer, so the native OpenGL readback that
      # snapshot3d() falls back to (webshot = TRUE also fell back here,
      # since it needs the separate webshot2 package + Chrome) reads back
      # nothing but black -- confirmed by the "Inserting image..." / "done"
      # gifski output still succeeding despite blank frames. Use a real
      # (visible) rgl window instead, same as R/smooth3D_gaps.R -- a real
      # front buffer is what native snapshot3d actually needs.
      rgl::open3d(windowRect = c(0, 0, 800, 600))
      on.exit(rgl::close3d(), add = TRUE)
      rgl::bg3d("white")
      rgl::plot3d(df$x, df$z, df$y, col = cols, size = 6, type = "p",
                  aspect = c(s$aspectratio$x, s$aspectratio$y, s$aspectratio$z),
                  xlab = paste0("Width (", input$units, ")"),
                  ylab = paste0("Length (", input$units, ")"),
                  zlab = paste0("Height (", input$units, ")"))
      for (g in unique(s$df_breaks$grp)) {
        d_i <- s$df_breaks %>% filter(grp == g)
        rgl::lines3d(d_i$x, d_i$z, d_i$y, color = "black", alpha = 0.4)
      }
      if (!is.null(s$skeleton)) {
        for (id_i in unique(s$skeleton$id)) {
          d_i <- s$skeleton %>% filter(id == id_i)
          rgl::lines3d(d_i$x, d_i$z, d_i$y, color = "red", lwd = 2)
        }
      }

      # Base the oscillation on the 3D tab's current camera instead of a
      # fixed angle. plotly's eye vector and rgl's theta/phi both use the
      # height axis as "up" here (see cameraEye() above), so converting the
      # eye vector to spherical angles gives a reasonable rgl equivalent --
      # not frame-for-frame identical (different renderers/projections),
      # but the same general viewpoint instead of a hardcoded look.
      eye <- cameraEye()
      base_theta <- atan2(eye$x, -eye$y) * 180 / pi
      base_phi <- atan2(eye$z, sqrt(eye$x^2 + eye$y^2)) * 180 / pi

      # Oscillate azimuth back and forth around that viewpoint rather than
      # spinning all the way around
      angles <- base_theta + c(seq(-20, 20, length.out = 15), seq(20, -20, length.out = 15))
      png_files <- file.path(frame_dir, sprintf("frame_%03d.png", seq_along(angles)))
      for (i in seq_along(angles)) {
        rgl::view3d(theta = angles[i], phi = base_phi, fov = 30)
        rgl::snapshot3d(png_files[i], width = 800, height = 600, webshot = FALSE)
      }

      gifski::gifski(png_files, gif_file = file, width = 800, height = 600,
                      delay = 1/12, loop = TRUE)
    }
  )

  output$downloadCSV <- downloadHandler(
    filename = function() paste0("filtered_trajectory_", Sys.Date(), ".csv"),
    content = function(file) write.csv(filtered(), file, row.names = FALSE)
  )

  output$downloadPlot <- downloadHandler(
    filename = function() paste0("xy_plot_", Sys.Date(), ".png"),
    content = function(file) {
      p <- make2dPlot(filtered(), "x", "y", paste0("X (", input$units, ")"), paste0("Y (", input$units, ")"))
      ggsave(file, plot = p, width = 8, height = 6, dpi = 150)
    }
  )
}

shinyApp(ui, server)
