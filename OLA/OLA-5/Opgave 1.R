# Turns raw distance readings into counted people (in/out). Run in RStudio.
#
# Algorithm (threshold customer counting with two sensors):
#  1. Per sensor, the median distance is the "empty doorway" baseline.
#  2. A reading is BLOCKED when it is below RATIO * baseline. Readings without echo are ignored.
#  3. Consecutive blocked readings form a RUN. Runs closer than MERGE_GAP_MS are merged
#     (gaps between arms and torso); runs shorter than MIN_SAMPLES are noise and dropped.
#  4. An A-run and a B-run starting within PAIR_WINDOW_MS of each other are ONE person.
#     A first = "ind" (in), B first = "ud" (out).
#
# Packages: install.packages(c("DBI", "RMariaDB", "ggplot2"))  (DBI/RMariaDB only for the database)

RATIO          <- 0.8
MIN_SAMPLES    <- 2
MERGE_GAP_MS   <- 300
PAIR_WINDOW_MS <- 1000

# Theme colours for the report (the group's pink/brown palette)
BROWN      <- "#4A2F26"   # dark brown (titles, sensor B, "out")
MID_BROWN  <- "#8A5444"   # medium brown
PINK       <- "#C77A7E"   # deep rose (points, sensor A, "in")
LIGHT_PINK <- "#E8B4B0"   # light pink (shaded bands)

# ---- Blocked periods for ONE sensor ---------------------------------------
find_runs <- function(ms, blocked, min_samples = MIN_SAMPLES, merge_gap_ms = MERGE_GAP_MS) {
  s <- numeric(0); e <- numeric(0); n <- numeric(0)
  start <- NA_real_; last <- NA_real_; count <- 0
  
  for (i in seq_along(ms)) {
    if (blocked[i]) {
      if (is.na(start)) { start <- ms[i]; count <- 0 }
      last <- ms[i]
      count <- count + 1
    } else if (!is.na(start)) {
      s <- c(s, start); e <- c(e, last); n <- c(n, count)
      start <- NA_real_
    }
  }
  if (!is.na(start)) { s <- c(s, start); e <- c(e, last); n <- c(n, count) }
  
  out <- data.frame(start = numeric(0), end = numeric(0), n = numeric(0))
  if (length(s) == 0) return(out)
  
  # merge runs that are close together
  ms_ <- s[1]; me_ <- e[1]; mn_ <- n[1]
  for (i in seq_along(s)[-1]) {
    if (s[i] - me_ <= merge_gap_ms) {
      me_ <- e[i]; mn_ <- mn_ + n[i]
    } else {
      out <- rbind(out, data.frame(start = ms_, end = me_, n = mn_))
      ms_ <- s[i]; me_ <- e[i]; mn_ <- n[i]
    }
  }
  out <- rbind(out, data.frame(start = ms_, end = me_, n = mn_))
  out[out$n >= min_samples, , drop = FALSE]
}

# ---- Pair runs from A and B into in/out events ----------------------------
# df needs: measured_at (epoch ms), location ("door_A"/"door_B"), distance_cm
detect_events <- function(df, ratio = RATIO, pair_window_ms = PAIR_WINDOW_MS) {
  df <- df[!is.na(df$distance_cm), ]
  df <- df[order(df$measured_at), ]
  
  runs <- data.frame(start = numeric(0), end = numeric(0),
                     sensor = character(0), n = numeric(0), stringsAsFactors = FALSE)
  baselines <- c(A = NA_real_, B = NA_real_)
  
  for (sensor in c("A", "B")) {
    d <- df[grepl(paste0(sensor, "$"), df$location), ]
    if (nrow(d) == 0) next
    baseline <- median(d$distance_cm)
    baselines[sensor] <- baseline
    r <- find_runs(d$measured_at, d$distance_cm < ratio * baseline)
    if (nrow(r) > 0) {
      runs <- rbind(runs, data.frame(start = r$start, end = r$end,
                                     sensor = sensor, n = r$n, stringsAsFactors = FALSE))
    }
  }
  runs <- runs[order(runs$start), ]
  
  events <- data.frame(time_ms = numeric(0), direction = character(0),
                       gap_ms = numeric(0), stringsAsFactors = FALSE)
  unpaired <- 0
  pending <- NULL
  
  for (i in seq_len(nrow(runs))) {
    run <- runs[i, ]
    if (!is.null(pending) && run$sensor != pending$sensor &&
        run$start - pending$start <= pair_window_ms) {
      events <- rbind(events, data.frame(
        time_ms = pending$start,
        direction = ifelse(pending$sensor == "A", "ind", "ud"),
        gap_ms = run$start - pending$start,
        stringsAsFactors = FALSE))
      pending <- NULL
    } else {
      if (!is.null(pending)) unpaired <- unpaired + 1
      pending <- run
    }
  }
  if (!is.null(pending)) unpaired <- unpaired + 1
  
  list(events = events, unpaired = unpaired, baselines = baselines)
}

# ---- Load data -------------------------------------------------------------
load_from_db <- function(since, until, host = "localhost", user = "iot",
                         dbname = "retail", password = Sys.getenv("DB_PASSWORD")) {
  con <- DBI::dbConnect(RMariaDB::MariaDB(), host = host, user = user,
                        password = password, dbname = dbname)
  on.exit(DBI::dbDisconnect(con))
  df <- DBI::dbGetQuery(con,
                        "SELECT measured_at, location, distance_cm FROM measurements
     WHERE timestamp BETWEEN ? AND ?",
                        params = list(since, until))
  df$measured_at <- as.numeric(df$measured_at)  # BIGINT arrives as integer64
  df
}

# CSV downloaded from the NodeMCU web page (readings.csv):
# date,time,measured_at,sensor,distance_cm
load_from_csv <- function(path) {
  d <- read.csv(path, stringsAsFactors = FALSE)
  data.frame(
    measured_at = as.numeric(d$measured_at),
    location    = paste0("door_", d$sensor),
    distance_cm = suppressWarnings(as.numeric(d$distance_cm)),
    stringsAsFactors = FALSE
  )
}

# Put the readings in the MySQL table on AWS (same design as in the assignment).
# The database must be reachable from your computer (port 3306 open for your IP in the
# security group), or run this script on the EC2 instance.
save_to_mysql <- function(raw, host, user = "iot", dbname = "retail",
                          password = Sys.getenv("DB_PASSWORD")) {
  con <- DBI::dbConnect(RMariaDB::MariaDB(), host = host, user = user,
                        password = password, dbname = dbname)
  on.exit(DBI::dbDisconnect(con))
  rows <- data.frame(
    timestamp   = format(as.POSIXct(raw$measured_at / 1000, origin = "1970-01-01",
                                    tz = "Europe/Copenhagen"), "%Y-%m-%d %H:%M:%OS3"),
    location    = raw$location,
    distance_cm = raw$distance_cm,
    measured_at = bit64::as.integer64(sprintf("%.0f", raw$measured_at)),
    stringsAsFactors = FALSE
  )
  DBI::dbAppendTable(con, "measurements", rows)
}

# ---- ONE sensor: count persons (no direction) -------------------------------
# CSV from one_sensor_csv_logger.ino: date,time,measured_at,distance_cm
load_single_csv <- function(path) {
  d <- read.csv(path, stringsAsFactors = FALSE)
  data.frame(
    measured_at = as.numeric(d$measured_at),
    location    = "door_1",
    distance_cm = suppressWarnings(as.numeric(d$distance_cm)),
    stringsAsFactors = FALSE
  )
}

# CSV from the ORIGINAL logger code: date,time,distance_cm  (time has milliseconds)
load_old_csv <- function(path) {
  d <- read.csv(path, stringsAsFactors = FALSE)
  t <- as.POSIXct(paste(d$date, d$time), format = "%Y-%m-%d %H:%M:%OS",
                  tz = "Europe/Copenhagen")
  data.frame(
    measured_at = round(as.numeric(t) * 1000),
    location    = "door_1",
    distance_cm = suppressWarnings(as.numeric(d$distance_cm)),
    stringsAsFactors = FALSE
  )
}

# Blocked -> clear = one person. baseline = empty-doorway distance (cm). If NULL, the
# median of all readings is used (works when the doorway is empty most of the time).
count_single <- function(df, baseline = NULL, ratio = RATIO,
                         min_samples = MIN_SAMPLES, merge_gap_ms = MERGE_GAP_MS) {
  df <- df[!is.na(df$distance_cm), ]
  df <- df[order(df$measured_at), ]
  if (is.null(baseline)) baseline <- median(df$distance_cm)
  runs <- find_runs(df$measured_at, df$distance_cm < ratio * baseline,
                    min_samples, merge_gap_ms)
  list(count = nrow(runs), runs = runs, baseline = baseline)
}

plot_single <- function(df, res) {
  library(ggplot2)
  d <- df[!is.na(df$distance_cm), ]
  t0 <- min(d$measured_at)
  d$t <- (d$measured_at - t0) / 1000
  p <- ggplot(d, aes(t, distance_cm)) +
    geom_point(size = 0.8, colour = PINK) +
    geom_hline(yintercept = res$baseline * RATIO, linetype = "dashed", colour = "grey40") +
    labs(x = "Time (s)", y = "Distance (cm)",
         title = paste("Registered persons:", res$count),
         subtitle = "Dashed line = threshold; pink = blocked periods") +
    theme_minimal() +
    theme(plot.title = element_text(colour = BROWN, face = "bold"))
  if (nrow(res$runs) > 0) {
    r <- data.frame(xmin = (res$runs$start - t0) / 1000,
                    xmax = (res$runs$end - t0) / 1000 + 0.05)
    p <- p + geom_rect(data = r, aes(xmin = xmin, xmax = xmax, ymin = -Inf, ymax = Inf),
                       inherit.aes = FALSE, fill = LIGHT_PINK, alpha = 0.6)
  }
  p
}

# ---- ONE sensor in open space: "echo = someone is there" --------------------
# Use this when the empty doorway gives NO echo (empty field), and a person gives a series
# of valid readings. A burst of valid readings = one person. The slope of the distance
# during the burst shows the direction relative to the sensor:
#   slope < 0 : distance shrinks   = person walks TOWARDS the sensor
#   slope > 0 : distance grows     = person walks AWAY from the sensor
# (this only works if the sensor points along the walking direction)
count_presence <- function(df, max_cm = 200, gap_ms = 1000, min_samples = 3) {
  d <- df[!is.na(df$distance_cm) & df$distance_cm < max_cm, ]
  d <- d[order(d$measured_at), ]
  empty <- data.frame(start = numeric(0), end = numeric(0), n = integer(0),
                      min_cm = numeric(0), slope_cm_per_s = numeric(0),
                      direction = character(0), stringsAsFactors = FALSE)
  if (nrow(d) == 0) return(list(count = 0, bursts = empty))
  
  burst_id <- cumsum(c(TRUE, diff(d$measured_at) > gap_ms))
  bursts <- do.call(rbind, lapply(split(d, burst_id), function(b) {
    t <- (b$measured_at - min(b$measured_at)) / 1000
    slope <- if (length(t) >= 2 && var(t) > 0) cov(t, b$distance_cm) / var(t) else NA_real_
    data.frame(start = min(b$measured_at), end = max(b$measured_at), n = nrow(b),
               min_cm = min(b$distance_cm), slope_cm_per_s = slope,
               stringsAsFactors = FALSE)
  }))
  bursts <- bursts[bursts$n >= min_samples, , drop = FALSE]
  bursts$direction <- ifelse(is.na(bursts$slope_cm_per_s), NA_character_,
                             ifelse(bursts$slope_cm_per_s < 0, "mod_sensor", "vaek_fra_sensor"))
  rownames(bursts) <- NULL
  list(count = nrow(bursts), bursts = bursts)
}

plot_presence <- function(df, res) {
  library(ggplot2)
  d <- df[!is.na(df$distance_cm), ]
  t0 <- min(df$measured_at)
  d$t <- (d$measured_at - t0) / 1000
  p <- ggplot(d, aes(t, distance_cm)) +
    geom_point(size = 1, colour = PINK) +
    labs(x = "Time (s)", y = "Distance (cm)",
         title = paste("Registered persons:", res$count),
         subtitle = "Each pink band = one registered person (blocked -> clear)") +
    theme_minimal() +
    theme(plot.title = element_text(colour = BROWN, face = "bold"))
  if (nrow(res$bursts) > 0) {
    r <- data.frame(xmin = (res$bursts$start - t0) / 1000 - 0.05,
                    xmax = (res$bursts$end - t0) / 1000 + 0.05)
    p <- p + geom_rect(data = r, aes(xmin = xmin, xmax = xmax, ymin = -Inf, ymax = Inf),
                       inherit.aes = FALSE, fill = LIGHT_PINK, alpha = 0.6)
  }
  p
}

# Example (open space, no wall):
# raw <- load_old_csv("distance.csv")
# res <- count_presence(raw)          # max_cm = 200, gap_ms = 1000
# print(res$bursts); cat("Registered persons:", res$count, "\n")
# print(plot_presence(raw, res))     # graph for the report
# cat("Actual:", 15, " Registered:", res$count, "\n")   # validation on a NEW recording

# Example (one sensor):
# raw <- load_single_csv("one_sensor.csv")
# res <- count_single(raw)            # or count_single(raw, baseline = 120)
# cat("Registered persons:", res$count, " (actual:", 10, ")\n")
# print(plot_single(raw, res))
# save_to_mysql(raw, host = "<EC2-IP>")

# ---- Plot ------------------------------------------------------------------
plot_events <- function(df, events) {
  library(ggplot2)
  d <- df[!is.na(df$distance_cm), ]
  t0 <- min(d$measured_at)
  d$t <- (d$measured_at - t0) / 1000
  d$sensor <- ifelse(grepl("A$", d$location), "Sensor A", "Sensor B")
  
  p <- ggplot(d, aes(t, distance_cm, colour = sensor)) +
    geom_point(size = 0.8) +
    labs(x = "Time (s)", y = "Distance (cm)",
         title = "Sensor readings (pink = in, brown = out)", colour = NULL) +
    scale_colour_manual(values = c("Sensor A" = PINK, "Sensor B" = BROWN)) +
    theme_minimal() +
    theme(plot.title = element_text(colour = BROWN, face = "bold"))
  
  if (nrow(events) > 0) {
    events$t <- (events$time_ms - t0) / 1000
    p <- p + geom_vline(data = events, aes(xintercept = t, linetype = direction),
                        colour = ifelse(events$direction == "ind", PINK, BROWN),
                        alpha = 0.6)
  }
  p
}

# ===========================================================================
# RUN: edit these, then run the script in RStudio (Source)
# ===========================================================================
# Option 0: straight from GitHub. Use the RAW link (raw.githubusercontent.com, not the
# "blob" page) and write spaces as %20. Works if the repository is public.
# fil <- "https://raw.githubusercontent.com/<bruger>/<repo>/main/distance%20opgave%201.csv"
# head(read.csv(fil))                # check the columns first
# raw <- load_old_csv(fil)           # one sensor, original logger format
# res <- count_presence(raw)

# Option 1: from the database (uncomment and set the time window)
# raw <- load_from_db(since = "2026-12-02 10:00:00", until = "2026-12-02 10:20:00")
# Option 2: from the CSV downloaded from the NodeMCU web page
# raw <- load_from_csv("readings.csv")
# ... and store it in MySQL on AWS:
# save_to_mysql(raw, host = "<EC2-IP>")

expected_in  <- NA   # people you actually walked in  (for validation)
expected_out <- NA   # people you actually walked out

if (exists("raw", inherits = FALSE)) {
  res <- detect_events(raw)
  n_in  <- sum(res$events$direction == "ind")
  n_out <- sum(res$events$direction == "ud")
  
  cat("Readings:", nrow(raw), "\n")
  cat("Baselines (cm): A =", round(res$baselines["A"], 1),
      " B =", round(res$baselines["B"], 1), "\n")
  cat("Detected: in =", n_in, " out =", n_out, " unpaired runs =", res$unpaired, "\n")
  
  if (!is.na(expected_in) && !is.na(expected_out)) {
    exp_total <- expected_in + expected_out
    cat("Expected: in =", expected_in, " out =", expected_out, "\n")
    cat("Total error:", (n_in + n_out) - exp_total,
        sprintf("(%.0f%%)\n", 100 * abs((n_in + n_out) - exp_total) / max(exp_total, 1)))
  }
  
  print(plot_events(raw, res$events))
}
getwd()
file.exists("OLA/OLA-5/distance opgave 1.csv")
