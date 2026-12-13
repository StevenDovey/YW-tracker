#07.12.26 #41
library(dplyr)
library(readr)
library(jsonlite)
library(stringr)
library(parallel)
setwd(dirname(rstudioapi::getSourceEditorContext()$path))

# ==== 0. SETTINGS ===========================================================
tree_dir     <- "../CabalaRuns/output"
regime_dir   <- "../CabalaRuns/FR380Series_Inputs/Regimes"
scenario_dir <- "../CabalaRuns/FR380Series_Inputs/Scenarios"
site_dir     <- "../CabalaRuns/FR380Series_Inputs/Sites"
species_dir  <- "../CabalaRuns/FR380Series_Inputs/Species"
blossim_dir  <- "blossim"
growlogs_dir <- "growlogs"
psp_tree_file <- "../PSP/FR380_tree_data.csv"            # measured PSP trees, drawn on the viewer charts
out_dir      <- "data"
csv_dir      <- "data/csv"
tmp_dir      <- "data/tmp"                                # per-trial viewer data held on disk between the build phases
log_dir      <- "data/tmp/logs"                           # one saved file per finished log job (trial and harvest age)
ingrowth     <- TRUE                                      # log runs: trees join the stand in the year they pass breast height
max_workers  <- 20                                       # 16 physical cores; more workers add little
mem_reserve_gb <- 8                                      # memory kept free for Windows, RStudio and this session
job_gb       <- function(age) 0.5 + 5.1 * age / 22       # estimated peak memory of a log job by harvest age: 5.6 GB at age 22 (16 old jobs froze a 61 GB PC)
trial_gb     <- 2                                       # estimated peak memory of one trial build (branches, roots and viewer data)
n_cores      <- min(detectCores() - 2, max_workers)       # worker processes for the trial and log builds

seed              <- 1                                   # stochastic realisation (Blossim and root draws); change to redraw
stub_keep         <- 0.85                                # long-term share of length a dead stub keeps
root_share        <- c(bole = 0.45, tap = 0.22, lateral = 0.25, sinker = 0.08)  # root bole 40-54% of root mass (Watson and O'Loughlin 1990)
tap_len_m         <- 0.5                                 # tap root below the bole: short and blunt (48-112 cm from ground level at age 8, Balneaves and de la Mare 1989)
dropper_share     <- 0.7                                 # share of the tap root volume held by the droppers under the stump
root_reach_share  <- 0.5                                 # share of CABALA root width a lateral reaches from the stem (0.5 = rooted zone centred on the tree)
bole_depth_m      <- 0.6                                 # root bole depth, cut to the rooting depth while that is shallower
lat_split         <- 0.3                                 # share of lateral length in the thick first section (roots taper to ~1 cm within a few metres)
max_fine_roots    <- 48
fine_roots_per_kg <- 15

# Branch model: grows each stem's branches shoot by shoot.
# Annual shoot length, air temperature and branch breeding value set the number of whorls per shoot.
# The bud and cone tables set branches per whorl.
# Stocking, the tree's DBH relative to the stand and the region coefficients set each branch's growth potential.
# Diameter, angle, azimuth and yearly survival follow from that growth potential.
source(file.path(blossim_dir, "branched_stem.R"))
blossim_params <- load_blossim_params(file.path(blossim_dir, "parameters_blossim.csv"))
blossim_tables <- list(
  pos_table     = load_cluster_position_table(file.path(blossim_dir, "cluster_position_table.csv")),
  bud_probs     = load_cluster_bud_probs(file.path(blossim_dir, "cluster_bud_probs.csv")),
  num_cones     = load_cluster_num_cones(file.path(blossim_dir, "cluster_num_cones.csv")),
  bark_freq     = load_bark_freq_table(file.path(blossim_dir, "bark_freq_table.csv")),
  ba_bark_coeff = load_ba_bark_coeff(file.path(blossim_dir, "ba_bark_coeff.csv")),
  region_params = load_region_params(file.path(blossim_dir, "blossim_region_params.csv")),
  region_map    = read.csv(file.path(blossim_dir, "growth_region_blossim_region.csv")),
  trial_regions = read.csv(file.path(blossim_dir, "fr380_blossim_regions.csv"))
)

# Site values per trial: location, elevation, mean annual air temperature, site index, 300 Index and density index (OWBHD)
site_inputs <- read.csv(file.path(growlogs_dir, "fr380_site_inputs.csv"))
# Mean annual precipitation (mm) of each trial's plot 1, from the measured plot summary
site_precip <- read_csv("../PSP/FR380_plot_summary.csv", show_col_types = FALSE) %>%
  filter(Crop == "all", SubPlot == 1) %>% distinct(Subexp, Precip)

# Log job files and the log CSV and viewer file writer
source("log_outputs.R")

dir.create(csv_dir, showWarnings = FALSE)

output_lines  <- character(0)
add_output    <- function(...) output_lines <<- c(output_lines, paste0(...))
clear_console <- function() { cat("\014"); cat(output_lines, sep = "\n") }

# Runs fun(id) for each id on the workers and shows "<label>: done of total" after each one finishes.
# A worker starts the next id only while the estimated memory (gb) of the running ids fits in budget_gb; when nothing is running
# the next id starts whatever its estimate. Ids are taken in the order given, skipping those that do not fit yet.
# While it waits, the progress line is refreshed every 5 seconds with what each running job reports through progress().
# With keep_going a failed job is recorded and the rest carry on; the failures come back as attr(, "failures").
run_jobs <- function(cl, ids, fun, gb, budget_gb, label, what = as.character(ids), progress = NULL, keep_going = FALSE) {
  queue   <- ids
  running <- setNames(numeric(0), character(0))
  working <- setNames(character(0), character(0))
  idle    <- seq_along(cl)
  results <- vector("list", length(ids))
  n_done  <- 0
  failures <- data.frame(job = character(0), error = character(0))
  add_output(label, ": 0 of ", length(ids))
  clear_console()
  show <- function() {
    output_lines[length(output_lines)] <<- paste0(label, ": ", n_done, " of ", length(ids), ", running ", length(running),
                                                  if (nrow(failures) > 0) paste0(", failed ", nrow(failures)),
                                                  if (is.finite(budget_gb)) paste0(", est. memory ", round(sum(running), 1), " of ", round(budget_gb, 1), " GB"),
                                                  if (length(working) > 0) paste0("\n  now: ", paste0(working, if (!is.null(progress)) paste0(" ", progress(working)), collapse = ", ")))
    clear_console()
  }
  while (length(queue) > 0 || length(running) > 0) {
    repeat {
      fits <- queue[gb[match(queue, ids)] <= budget_gb - sum(running) | length(running) == 0]
      if (length(idle) == 0 || length(fits) == 0) break
      w <- idle[1]
      parallel:::sendCall(cl[[w]], fun, list(fits[1]), tag = fits[1])
      running[as.character(w)] <- gb[match(fits[1], ids)]
      working[as.character(w)] <- what[match(fits[1], ids)]
      idle  <- idle[-1]
      queue <- queue[queue != fits[1]]
    }
    while (!is.null(progress) && !any(socketSelect(lapply(cl, function(node) node$con), timeout = 5))) show()
    r <- parallel:::recvOneResult(cl)
    if (inherits(r$value, "try-error")) {
      if (!keep_going) stop(label, ", ", what[match(r$tag, ids)], ": ", r$value)
      failures <- rbind(failures, data.frame(job = what[match(r$tag, ids)], error = trimws(as.character(r$value))))
    } else {
      results[match(r$tag, ids)] <- list(r$value)
    }
    n_done  <- n_done + 1
    running <- running[names(running) != as.character(r$node)]
    working <- working[names(working) != as.character(r$node)]
    idle    <- c(idle, r$node)
    show()
  }
  attr(results, "failures") <- failures
  results
}

# ==== 1. HELPERS ============================================================

source("branch_model.R")

# Root architecture draws for one tree: tap lean, laterals with bends, one branch and two sinkers each, fine root anchors.
# Laterals leave the root bole at different depths; the shallowest is the longest (Watson and O'Loughlin 1990).
root_draws <- function() {
  n_lat <- 5 + floor(runif(1) * 4)
  az0   <- runif(1) * 2 * pi
  tilt  <- 6 * runif(1) * pi / 180
  lean  <- runif(1) * 2 * pi
  u     <- matrix(runif(n_lat * 12), n_lat)
  b     <- matrix(runif(n_lat * 5), n_lat)
  j     <- seq_len(n_lat) - 1
  origin <- 0.8 * b[, 1]
  origin[which.min(origin)] <- 0
  lat <- data.frame(
    lateral     = j + 1,
    azimuth     = az0 + (j + (u[, 1] - 0.5) * 0.5) * 2 * pi / n_lat,
    dip         = (4 + 10 * u[, 2]) * pi / 180,
    bend_az     = (u[, 3] - 0.5) * 0.6,
    bend_dip    = (8 + 15 * u[, 4]) * pi / 180,
    origin      = origin,
    reach       = 1 - 0.5 * origin,
    max_depth   = pmin(1, 0.1 + origin * bole_depth_m + 0.4 * u[, 2]),
    branch_age  = ifelse(b[, 2] < 0.1, 4 + 40 * b[, 2], 8 + 8 * (b[, 2] - 0.1) / 0.9),
    branch_at   = 1.5 - origin / 0.8 + 0.2 * (b[, 3] - 0.5),
    branch_az   = sample(c(-1, 1), n_lat, replace = TRUE) * (25 + 25 * b[, 4]) * pi / 180,
    branch_len  = 0.4 + 0.3 * b[, 5],
    sink1_at    = 0.3 + 0.7 * u[, 5],
    sink2_at    = 1.0 + 1.0 * u[, 6],
    sink1_depth = 0.7 + 0.3 * u[, 7],
    sink2_depth = 0.7 + 0.3 * u[, 8],
    sink1_tilt  = 0.1 + 0.3 * u[, 9],
    sink2_tilt  = 0.1 + 0.3 * u[, 10],
    sink1_az    = u[, 11] * 2 * pi,
    sink2_az    = u[, 12] * 2 * pi
  )
  # Droppers: vertical roots from under the stump; the first reaches the full rooting depth
  n_drop <- 3 + floor(runif(1) * 3)
  v      <- matrix(runif(n_drop * 4), n_drop)
  drop <- data.frame(
    az      = runif(1) * 2 * pi + (seq_len(n_drop) - 1 + (v[, 1] - 0.5) * 0.5) * 2 * pi / n_drop,
    tilt    = (5 + 15 * v[, 2]) * pi / 180,
    depth   = c(1, 0.7 + 0.3 * v[-1, 3]),
    fork_az = v[, 4] * 2 * pi
  )
  f <- matrix(runif(max_fine_roots * 4), max_fine_roots)
  fine <- data.frame(
    lateral = (seq_len(max_fine_roots) - 1) %% n_lat,
    at      = 0.3 + 0.7 * f[, 1],
    az      = f[, 2] * 2 * pi,
    down    = (20 + 50 * f[, 3]) * pi / 180,
    length  = 0.15 + 0.25 * f[, 4]
  )
  list(lat = lat, tap = c(sin(tilt) * cos(lean), -cos(tilt), sin(tilt) * sin(lean)), fine = fine, drop = drop)
}

# One trial: branches, foliage, roots and their CSVs, the viewer data (without logs) and the inputs for the log runs
build_trial <- function(path) {

  # ==== 2. INPUTS: CABALA tree and stand outputs, regime, site, species =====
  trial    <- str_extract(basename(path), "(?<=FR_380_)\\d+(?=_LowK)")
  scenario <- paste0("FR380_", trial, "_1")
  # Progress of this trial, read by the main session while it waits (trial_progress)
  progress <- function(text) writeLines(text, file.path(tmp_dir, paste0(scenario, "_progress.txt")))
  progress("reading")

  regime   <- fromJSON(file.path(regime_dir, paste0(scenario, "_End22.json")), simplifyVector = FALSE)
  scen     <- fromJSON(file.path(scenario_dir, paste0(scenario, ".json")), simplifyVector = FALSE)$Data
  latitude <- fromJSON(file.path(site_dir, paste0(scen$Site, ".json")), simplifyVector = FALSE)$Data$Latitude
  density  <- fromJSON(file.path(species_dir, paste0(scen$Species, ".json")), simplifyVector = FALSE)$Data$density
  planting <- regime$Data[[which(sapply(regime$Data, function(e) e$Type) == "Planting")[1]]]
  prunings <- Filter(function(e) e$Type == "Pruning", regime$Data)
  thinings <- Filter(function(e) e$Type == "Thinning", regime$Data)

  raw <- read_csv(path, show_col_types = FALSE,
                  col_select = c(tree_id, date, tree_age_yr, row, col, treeht, treediam,
                                 treecrownwidth, treelcrown, treesurvive, population, thintree, DeathType,
                                 leafarea, WfrTree, wcrswtree, wcrhwtree)) %>%
    arrange(tree_id, date)

  dates   <- sort(unique(raw$date))
  ages    <- raw %>% distinct(date, tree_age_yr) %>% arrange(date)
  # Death cause: the engine's death type in the first month the tree is dead and not thinned (NA for trees alive at the end or thinned).
  death_names <- c(CarbonStarvation = "starvation", ZeroVolume = "zero", GrowthDecline = "growth", DroughtRemoval = "drought")
  trees   <- raw %>% group_by(tree_id) %>% summarise(row = first(row), col = first(col), pop = first(population),
                                                     death = unname(death_names[DeathType[treesurvive == 0 & thintree == 0][1]]), .groups = "drop")
  n_trees <- nrow(trees)
  n_dates <- length(dates)
  age     <- ages$tree_age_yr
  within  <- planting$Spacing$WithinRowDistance
  between <- planting$Spacing$BetweenRowDistance

  stand <- read_csv(file.path(tree_dir, paste0(scenario, ".csv")), skip = 1, show_col_types = FALSE, name_repair = "unique_quiet",
                    col_select = c(wDate, ht, ba, stocking, rootdepth, rootwidthwithin, rootwidthbetween))
  stand <- stand[match(dates, stand$wDate), ]

  by_tree <- function(x) matrix(x, nrow = n_trees, ncol = n_dates, byrow = TRUE)
  ht_m   <- by_tree(raw$treeht)
  dbh_mm <- by_tree(raw$treediam * 10)
  lc_m   <- by_tree(raw$treelcrown)
  cw_m   <- by_tree(raw$treecrownwidth)
  alive  <- by_tree(raw$treesurvive)
  la_m2  <- by_tree(raw$leafarea)

  max_age_yr <- floor(max(raw$tree_age_yr))
  ann_k      <- sapply(seq_len(max_age_yr), function(yr) which.min(abs(age - yr)))
  prune_k    <- vapply(prunings, function(e) which(dates >= as.Date(e$Date))[1], integer(1))
  prune_h    <- vapply(prunings, function(e) e$PruningHeight, numeric(1))
  thin_k     <- vapply(thinings, function(e) which(dates >= as.Date(e$Date))[1], integer(1))

  # ==== 3. CROWN SERIES: running maxima while alive (m) =====================
  # A branch never shrinks or comes back to life when CABALA height, crown base or width dips
  cmax   <- function(x) t(apply(x * (alive == 1), 1, cummax))
  ht_max <- cmax(ht_m)
  cb_max <- cmax(ht_m - pmin(lc_m, ht_m))
  cw_max <- cmax(cw_m)
  dbh_max <- cmax(dbh_mm)
  k_end  <- apply(alive, 1, function(a) if (any(a == 1)) max(which(a == 1)) else NA)

  # ==== 4. BRANCH MODEL INPUTS FOR THIS TRIAL ===============================
  # Region sets the site, stocking and diameter-growth coefficients and the branch survival intercept.
  # Mean annual air temperature from the site file raises whorls per shoot.
  # Branch habit, large-branch probability and scale factor come from parameters_blossim.csv.
  site          <- site_inputs[site_inputs$scenario == scenario, ]
  growth_region <- blossim_tables$trial_regions$growth_modelling_region[blossim_tables$trial_regions$scenario == scenario]
  region_name   <- blossim_tables$region_map$blossim_region[blossim_tables$region_map$growth_modelling_region == growth_region]
  region_row    <- blossim_tables$region_params[toupper(blossim_tables$region_params$region) == toupper(region_name), ]
  mean_temp     <- site$mean_temp_c
  bm <- new_blossim_model(blossim_params, blossim_tables$pos_table, blossim_tables$bud_probs, blossim_tables$num_cones,
                          blossim_tables$bark_freq, blossim_tables$ba_bark_coeff, region_row, mean_temp,
                          blossim_params$gfplus_branch_habit_default)

  # Stand values at each integral age: arithmetic mean DBH of live trees.
  # Pre-thin stocking: the stocking just before any regime thinning in that year (0 when none).
  amd_mm  <- sapply(ann_k, function(k) mean(dbh_mm[alive[, k] == 1, k]))
  prethin <- sapply(seq_len(max_age_yr), function(a) {
    lo <- if (a == 1) 0 else ann_k[a - 1]
    tk <- thin_k[thin_k > lo & thin_k <= ann_k[a]]
    if (length(tk) == 0) 0 else stand$stocking[tk[1] - 1]
  })

  fol <- list(cabala = list(k = matrix(0, n_trees, n_dates), lead = matrix(0, n_trees, n_dates), top = matrix(0, n_trees, n_dates), n = matrix(0L, n_trees, n_dates)),
              blossim = list(k = matrix(0, n_trees, n_dates), lead = matrix(0, n_trees, n_dates), top = matrix(0, n_trees, n_dates), n = matrix(0L, n_trees, n_dates)))
  branch_list <- vector("list", n_trees)
  dh_list     <- vector("list", n_trees)
  root_list   <- vector("list", n_trees)

  for (i in seq_len(n_trees)) {
    if (i %% 10 == 1) progress(paste0("branches ", round(100 * (i - 1) / n_trees), "%"))
    ke    <- k_end[i]
    a_end <- if (is.na(ke)) 0 else min(floor(age[ke]), max_age_yr)
    g <- data.frame(dbh_mm = dbh_max[i, ann_k], height_mm = ht_max[i, ann_k] * 1000, ba_m2ha = stand$ba[ann_k],
                    sph = stand$stocking[ann_k], mth_mm = stand$ht[ann_k] * 1000, amd_mm = amd_mm, prethin_sph = prethin)
    init <- which(round(g$height_mm) > blossim_params$branched_stem_breast_height_mm)[1]   # Blossim rounds heights to mm (stem_shoot_heights)

    if (!is.na(init) && init <= a_end) {
      # ==== 5. BRANCHES: set once, grown year by year ======================
      # Annual tree DBH and height (running max), stand basal area, stocking, height, mean DBH and pre-thin stocking drive the stem.
      # Each branch then gets a length factor from its size in its whorl.
      r  <- blossim_tree(bm, g, init, a_end, rng_new(seed * 100000 + i))
      b  <- r$b
      set.seed(seed * 100000 + n_trees + i)
      cl_max <- ave(b$final_diam_mm, b$shoot, b$cluster, FUN = max)
      b$length_factor <- sqrt(b$final_diam_mm / cl_max) * (0.85 + 0.3 * runif(nrow(b)))
      b$x0 <- b$shoot - 1

      # ==== 6. BRANCH LIFE EVENTS: formed, died (two ways), pruned ==========
      # Months are 1-based here; n_dates + 1 means never.
      # CABALA death: the month the crown base (running max) passes the branch.
      # Blossim death: the end of the first year the branch survival model marks the branch dead.
      kf   <- findInterval(b$position_m, ht_max[i, ], left.open = TRUE) + 1
      kd_c <- pmax(findInterval(b$position_m + 0.01, cb_max[i, ], left.open = TRUE) + 1, kf)
      kd_b <- pmax(ifelse(is.na(b$blossim_death_age), n_dates + 1, ann_k[pmin(b$blossim_death_age, max_age_yr)]), kf)
      kp   <- sapply(b$position_m, function(p) min(c(prune_k[prune_h > p], n_dates + 1)))
      sin_a <- sin(b$angle_deg * pi / 180)

      for (opt in c("cabala", "blossim")) {
        kd <- if (opt == "cabala") kd_c else kd_b

        # ==== 7. DEAD STUB LENGTH AND DIAMETER AT DEATH ==================
        ks <- pmin(pmax(kd - 1, kf), n_dates)
        b[[paste0("stub_length_m_", opt)]] <- ifelse(kd <= n_dates, live_length(ht_max[i, ks], cb_max[i, ks], cw_max[i, ks], b$position_m, sin_a, b$length_factor), 0)
        death_age <- ifelse(kd <= n_dates, age[pmin(kd, n_dates)], Inf)
        b[[paste0("diam_at_death_mm_", opt)]] <- ifelse(kd <= n_dates, mapply(function(x0, a0, d, t) diam_at(x0, a0, d, t), b$x0, b$first_record_age, r$dh, pmin(death_age, max(age))), NA)

        # ==== 8. FOLIAGE (pipe model): leaf area shared by live branch cross-section
        # The leader takes a mean branch share. k is m2 leaf per mm2 of branch cross-section.
        live  <- outer(kf, seq_len(n_dates), "<=") & outer(kd, seq_len(n_dates), ">") & outer(kp, seq_len(n_dates), ">")
        dmat  <- t(sapply(seq_len(nrow(b)), function(j) diam_at(b$x0[j], b$first_record_age[j], r$dh[[j]], pmin(age, death_age[j]))))
        w_sum <- colSums(dmat^2 * live)
        nl    <- colSums(live)
        w_lead <- ifelse(w_sum > 0, w_sum / pmax(nl, 1), 1)
        fol[[opt]]$k[i, ]    <- la_m2[i, ] / (w_sum + w_lead)
        fol[[opt]]$lead[i, ] <- la_m2[i, ] * w_lead / (w_sum + w_lead)
        fol[[opt]]$top[i, ]  <- apply(live * b$position_m, 2, max)
        fol[[opt]]$n[i, ]    <- nl
      }
      b$kf <- kf; b$kd_c <- kd_c; b$kd_b <- kd_b; b$kp <- kp
      b$tree <- i
      branch_list[[i]] <- b
      dh_list[[i]]     <- r$dh
    }

    # ==== 9. ROOT ARCHITECTURE DRAWS: set once per tree ====================
    set.seed(seed * 100000 + 2 * n_trees + i)
    root_list[[i]] <- root_draws()
  }

  progress("roots and files")
  br <- bind_rows(branch_list)
  dh <- unlist(dh_list, recursive = FALSE)

  # ==== 10. ROOT ZONE AND ROOT MASS PER MONTH ===============================
  # Root form from radiata excavations (Watson and O'Loughlin 1990; docs/plan_root_form.md), sized by CABALA:
  # The root bole is a short wide cone under the stem, with a short blunt tap root below it.
  # Droppers from under the stump and sinkers from under the laterals reach CABALA stand rootdepth.
  # Laterals reach root_reach_share of CABALA's root width from the stem, along the row (rootwidthwithin) and across rows (rootwidthbetween).
  # Coarse root volume = (sapwood + heartwood coarse root mass) / wood density, split bole, tap, laterals, sinkers.
  # Each lateral is a thick first section (lat_split of its length, tapering to half its base radius) and a cone to the tip.
  # The viewer sets each lateral's base radius so the lateral and its branch together hold its share of the CABALA volume.
  depth_m    <- stand$rootdepth
  reach_within  <- stand$rootwidthwithin * root_reach_share
  reach_between <- stand$rootwidthbetween * root_reach_share
  n_lat_tree <- sapply(root_list, function(r) nrow(r$lat))
  vol_m3     <- by_tree((raw$wcrswtree + raw$wcrhwtree) / density)
  v_bole     <- vol_m3 * root_share[["bole"]]
  v_tap      <- vol_m3 * root_share[["tap"]]
  v_lat      <- vol_m3 * root_share[["lateral"]] / n_lat_tree
  v_sink     <- vol_m3 * root_share[["sinker"]] / (2 * n_lat_tree)
  bole_len   <- matrix(pmin(bole_depth_m, depth_m), n_trees, n_dates, byrow = TRUE)
  r_bole     <- sqrt(3 * v_bole / (pi * bole_len * (1 + 0.5 + 0.25)))
  tap_len    <- pmax(pmin(tap_len_m, depth_m - bole_len[1, ]), 0.02)
  drop_all   <- bind_rows(lapply(root_list, `[[`, "drop"))
  # Fine root count follows fine root mass (WfrTree, tonnes)
  n_fine  <- pmin(round(by_tree(raw$WfrTree) * 1000 * fine_roots_per_kg), max_fine_roots)

  lat_all  <- bind_rows(lapply(seq_len(n_trees), function(i) cbind(tree = i, root_list[[i]]$lat)))
  fine_all <- lapply(root_list, `[[`, "fine")

  # ==== 11. INPUTS FOR THE LOG RUNS =========================================
  # Each live tree stands for 10000 / plot area stems per hectare.
  # Tree growth: DBH and height of every live tree at each integral age (dead and thinned trees drop out).
  # Stand growth: basal area, stocking, mean top height (tallest by DBH, 100 stems/ha) and mean DBH of the live trees.
  # Prunes: every live tree is pruned up to the regime pruning height, with no minimum lift or green crown limit.
  # Thins: the trees CABALA marks thinned on that date, with the stand values left after the thin.
  # Harvest ages: every integral age after the first age all trees pass breast height, or any tree with ingrowth on.
  thin_m    <- by_tree(raw$thintree)
  weighting <- 10000 / (n_trees * within * between)
  n_top     <- max(1, round(100 / weighting))
  stand_values <- function(k) {
    live <- alive[, k] == 1
    d <- dbh_mm[live, k]
    h <- ht_m[live, k]
    data.frame(ba_m2ha = sum(pi * (d / 2000)^2) * weighting, sph = sum(live) * weighting,
               mth_m = mean(h[order(-d)][seq_len(min(n_top, length(d)))]), arith_mean_dbh_mm = mean(d))
  }
  tree_growth <- bind_rows(lapply(seq_len(max_age_yr), function(a) {
    live <- alive[, ann_k[a]] == 1
    data.frame(tree_id = trees$tree_id[live], age = a, dbh_mm = dbh_mm[live, ann_k[a]],
               height_mm = ht_m[live, ann_k[a]] * 1000, weighting = weighting)
  }))
  stand_growth <- bind_rows(lapply(seq_len(max_age_yr), function(a) cbind(age = a, stand_values(ann_k[a]))))
  prune_events <- lapply(seq_along(prune_k), function(p) data.frame(
    age = round(age[prune_k[p]]), type = "prune", tree_ids = paste(trees$tree_id[alive[, prune_k[p] - 1] == 1], collapse = ";"),
    pruning_strategy = "Height", minimum_lift_length_m = "0", maximum_pruned_height_m = as.character(prune_h[p]),
    minimum_green_crown_remaining_m = "0", residual_ba_m2ha = "", residual_sph = "", residual_mth_m = "", residual_arith_mean_dbh_mm = ""))
  thin_events <- lapply(thin_k, function(k) {
    s <- stand_values(k)
    data.frame(age = round(age[k]), type = "thin", tree_ids = paste(trees$tree_id[thin_m[, k] == 1 & thin_m[, k - 1] == 0], collapse = ";"),
               pruning_strategy = "", minimum_lift_length_m = "", maximum_pruned_height_m = "", minimum_green_crown_remaining_m = "",
               residual_ba_m2ha = as.character(s$ba_m2ha), residual_sph = as.character(s$sph), residual_mth_m = as.character(s$mth_m),
               residual_arith_mean_dbh_mm = as.character(s$arith_mean_dbh_mm))
  })
  stand_events <- as.data.frame(bind_rows(c(prune_events, thin_events)))
  first_ht   <- tapply(ave(tree_growth$height_mm, tree_growth$tree_id, FUN = cummax), tree_growth$age, if (ingrowth) max else min)
  start_age  <- min(as.numeric(names(first_ht))[first_ht > 1400])
  plant_date <- as.Date(planting$Date)
  site_p <- list(function_set = "P.Rad default", latitude = as.character(site$latitude), longitude = as.character(site$longitude),
                 altitude = as.character(site$elevation_m), site_index = as.character(site$si_age20),
                 the_300_index = as.character(site$i300_age20), growth_modelling_region = growth_region,
                 mean_annual_air_temperature_lenz = as.character(site$mean_temp_c), planted_stocking = as.character(weighting * n_trees),
                 plant_year = format(plant_date, "%Y"), plant_month = as.character(as.integer(format(plant_date, "%m"))),
                 species = "P.RAD", owbhd_index_kgm3 = as.character(site$owbhd_index_kgm3),
                 owbhd_index_age = as.character(site$owbhd_index_age), gf_plus_wood_density = "", random_seed = as.character(seed))
  growlogs_input <- list(tree_growth = tree_growth, stand_growth = stand_growth, stand_events = stand_events,
                         site_p = site_p, harvest_ages = seq(start_age + 1, max_age_yr), ingrowth = ingrowth)

  # ==== 12. VIEWER DATA (logs are added after the log runs) =================
  # Branch and root month indices are 0-based for JavaScript; n_dates means never
  fol_json <- function(f) list(k = signif(f$k, 4), lead = round(f$lead, 3), top = round(f$top * 100))
  out <- list(
    scenario     = scenario,
    latitude     = latitude,
    dates        = as.character(dates),
    age_yr       = age,
    spacing      = list(between_rows_m = between, within_rows_m = within),
    units        = list(ht = "cm", dbh = "mm", cw = "cm", lc = "cm", la = "0.01 m2",
                        alive = "0/1", stand_ba = "m2/ha", stand_ht = "cm", stand_sph = "stems/ha",
                        root_depth = "cm", ht_max = "cm", cb_max = "cm", cw_max = "cm",
                        foliage_k = "m2 per mm2", foliage_lead = "m2", foliage_top = "cm",
                        bole_len = "cm", r_bole = "mm", v_tap = "cm3", v_lat = "cm3", v_sink = "cm3",
                        br_pos = "mm", br_az = "0.1 deg", br_ang = "0.1 deg", br_fr = "0.001", br_ld = "mm",
                        br_x0 = "yr", br_a0 = "yr", br_dh = "0.1 mm"),
    blossim      = list(region = region_name, mean_annual_temp_c = round(mean_temp, 2)),
    site         = list(region = site$psp_region, latitude = round(site$latitude, 2), elevation_m = site$elevation_m,
                        mat_c = site$mean_temp_c, map_mm = site_precip$Precip[site_precip$Subexp == as.integer(sub("FR380_(\\d+)_1", "\\1", scenario))],
                        si = round(site$si_age20, 1), i300 = round(site$i300_age20, 1)),
    trees        = trees,
    ht           = round(ht_m * 100),
    dbh          = round(dbh_mm),
    cw           = round(cw_m * 100),
    lc           = round(lc_m * 100),
    alive        = alive,
    thin         = by_tree(raw$thintree),
    la           = round(la_m2 * 100),
    ann_ht_idx   = as.integer(ann_k - 1),
    stand_ba     = round(stand$ba, 2),
    stand_ht     = round(stand$ht * 100),
    stand_sph    = round(stand$stocking),
    root_depth   = round(depth_m * 100),
    params       = list(stub_keep = stub_keep),
    ht_max       = round(ht_max * 100),
    cb_max       = round(cb_max * 100),
    cw_max       = round(cw_max * 100),
    foliage      = list(cabala = fol_json(fol$cabala), blossim = fol_json(fol$blossim)),
    branches     = list(
      start    = c(0L, cumsum(tabulate(br$tree, n_trees))),
      pos      = round(br$position_m * 1000),
      az       = round(br$azimuth_deg * 10),
      ang      = round(br$angle_deg * 10),
      fr       = round(br$length_factor * 1000),
      kf       = br$kf - 1L,
      kd_c     = br$kd_c - 1L,
      kd_b     = br$kd_b - 1L,
      kp       = br$kp - 1L,
      ld_c     = round(br$stub_length_m_cabala * 1000),
      ld_b     = round(br$stub_length_m_blossim * 1000),
      x0       = br$x0,
      a0       = br$first_record_age,
      dh_start = c(0L, cumsum(lengths(dh))),
      dh       = round(unlist(dh) * 10)
    ),
    roots        = list(
      lat_split = lat_split,
      bole_len  = round(bole_len[1, ] * 100),
      reach_within  = round(reach_within * 100),
      reach_between = round(reach_between * 100),
      tap_len   = round(tap_len * 100, 1),
      dropper_share = dropper_share,
      drop_start = c(0L, cumsum(sapply(root_list, function(r) nrow(r$drop)))),
      drop      = lapply(drop_all, round, 4),
      r_bole    = round(r_bole * 1000),
      v_tap     = round(v_tap * 1e6, 2),
      v_lat     = round(v_lat * 1e6, 2),
      v_sink    = round(v_sink * 1e6, 2),
      n_fine    = n_fine,
      tap       = round(t(sapply(root_list, `[[`, "tap")), 4),
      lat_start = c(0L, cumsum(n_lat_tree)),
      lat       = lapply(lat_all[, -(1:2)], round, 4),
      fine      = lapply(c("lateral", "at", "az", "down", "length"), function(v) round(t(sapply(fine_all, `[[`, v)), 3)) |>
                    setNames(c("lateral", "at", "az", "down", "length"))
    ),
    prunings     = lapply(seq_along(prunings), function(p) list(k = prune_k[p] - 1L, height_m = prune_h[p]))
  )

  # ==== 13. CSV EXPORTS: branches, roots, tree by month =====================
  date_or_na <- function(k) as.Date(ifelse(k <= n_dates, as.character(dates[pmin(k, n_dates)]), NA))
  write_csv(tibble(
    tree_id                  = trees$tree_id[br$tree],
    shoot_year               = br$shoot,
    cluster                  = br$cluster,
    rank                     = br$rank,
    cluster_cones            = br$cluster_cones,
    position_m               = br$position_m,
    azimuth_deg              = br$azimuth_deg,
    angle_deg                = br$angle_deg,
    bark_inclusion           = br$bark_inclusion,
    final_diam_mm            = br$final_diam_mm,
    length_factor            = br$length_factor,
    date_formed              = date_or_na(br$kf),
    date_dead_cabala         = date_or_na(br$kd_c),
    date_dead_blossim        = date_or_na(br$kd_b),
    date_pruned              = date_or_na(br$kp),
    diam_at_death_mm_cabala  = br$diam_at_death_mm_cabala,
    diam_at_death_mm_blossim = br$diam_at_death_mm_blossim,
    stub_length_m_cabala     = br$stub_length_m_cabala,
    stub_length_m_blossim    = br$stub_length_m_blossim,
    annual_diam_mm           = sapply(dh, function(d) paste(round(d, 2), collapse = ";"))
  ), file.path(csv_dir, paste0(scenario, "_branches.csv")))

  write_csv(lat_all %>% mutate(tree_id = trees$tree_id[tree], .before = 1) %>% select(-tree),
            file.path(csv_dir, paste0(scenario, "_roots.csv")))

  write_csv(tibble(
    tree_id                = rep(trees$tree_id, times = n_dates),
    date                   = rep(dates, each = n_trees),
    alive                  = as.vector(alive),
    ht_max_m               = as.vector(ht_max),
    crown_base_m           = as.vector(cb_max),
    cw_max_m               = as.vector(cw_max),
    leaf_area_m2           = as.vector(la_m2),
    live_branches_cabala   = as.vector(fol$cabala$n),
    leaf_per_mm2_cabala    = as.vector(fol$cabala$k),
    leader_leaf_m2_cabala  = as.vector(fol$cabala$lead),
    top_branch_m_cabala    = as.vector(fol$cabala$top),
    live_branches_blossim  = as.vector(fol$blossim$n),
    leaf_per_mm2_blossim   = as.vector(fol$blossim$k),
    leader_leaf_m2_blossim = as.vector(fol$blossim$lead),
    top_branch_m_blossim   = as.vector(fol$blossim$top),
    root_depth_m           = rep(depth_m, each = n_trees),
    lateral_reach_within_m  = rep(reach_within, each = n_trees),
    lateral_reach_between_m = rep(reach_between, each = n_trees),
    bole_depth_m           = as.vector(bole_len),
    bole_radius_m          = as.vector(r_bole),
    bole_vol_m3            = as.vector(v_bole),
    tap_vol_m3             = as.vector(v_tap),
    lateral_vol_m3         = as.vector(v_lat),
    sinker_vol_m3          = as.vector(v_sink),
    fine_roots             = as.vector(n_fine)
  ), file.path(csv_dir, paste0(scenario, "_tree_month.csv")))

  saveRDS(list(out = out, harvest_ages = growlogs_input$harvest_ages), file.path(tmp_dir, paste0(scenario, ".rds")))
  list(scenario = scenario, growlogs = growlogs_input,
       summary = paste0(scenario, ": ", region_name, ", ", round(mean_temp, 1), " C, ", nrow(br), " branches"))
}

# ==== 14. BUILD THE TRIALS IN PARALLEL ======================================
# Each worker builds one trial at a time with the settings and functions above.
# The viewer data of each trial is written to tmp_dir, so only the log run inputs come back to this session.
tree_files <- list.files(tree_dir, pattern = "_tree_outputs\\.csv$", full.names = TRUE)
dir.create(tmp_dir, showWarnings = FALSE)
work_dir   <- getwd()
# A trial is rebuilt only when what it is built from has changed: its CABALA tree and stand outputs, its regime, scenario, site
# and species files, the branch tables, the site inputs, this script or branch_model.R. The checksums of those files are kept
# with the trial's result in tmp_dir.
trial_scenario  <- function(path) paste0("FR380_", str_extract(basename(path), "(?<=FR_380_)\\d+(?=_LowK)"), "_1")
trial_signature <- function(path) {
  scenario <- trial_scenario(path)
  scen     <- fromJSON(file.path(scenario_dir, paste0(scenario, ".json")), simplifyVector = FALSE)$Data
  unname(tools::md5sum(c(path, file.path(tree_dir, paste0(scenario, ".csv")), file.path(regime_dir, paste0(scenario, "_End22.json")),
                         file.path(scenario_dir, paste0(scenario, ".json")), file.path(site_dir, paste0(scen$Site, ".json")),
                         file.path(species_dir, paste0(scen$Species, ".json")), list.files(blossim_dir, full.names = TRUE),
                         file.path(growlogs_dir, "fr380_site_inputs.csv"), "build_tree_json.R", "branch_model.R")))
}
trial_progress <- function(scenarios) sapply(scenarios, function(scenario) {
  file <- file.path(tmp_dir, paste0(scenario, "_progress.txt"))
  if (file.exists(file)) paste(readLines(file, warn = FALSE), collapse = "") else "starting"
})
built_file <- function(path) file.path(tmp_dir, paste0(trial_scenario(path), "_built.rds"))
signatures <- lapply(tree_files, trial_signature)
built      <- mapply(function(path, signature) file.exists(built_file(path)) && file.exists(file.path(tmp_dir, paste0(trial_scenario(path), ".rds"))) &&
                       identical(readRDS(built_file(path))$signature, signature), tree_files, signatures)
add_output("Trials: ", length(tree_files), ", already built: ", sum(built), ", to build: ", sum(!built))
clear_console()
if (any(!built)) {
  cl <- makeCluster(min(n_cores, sum(!built)))
  clusterExport(cl, setdiff(ls(globalenv()), "cl"))
  invisible(clusterEvalQ(cl, { setwd(work_dir); suppressMessages({ library(dplyr); library(readr); library(jsonlite); library(stringr) }) }))
  new_trials <- run_jobs(cl, tree_files[!built], build_trial, rep(trial_gb, sum(!built)), ps::ps_system_memory()$avail / 2^30 - mem_reserve_gb, "Trials built",
                         what = sapply(tree_files[!built], trial_scenario), progress = trial_progress)
  stopCluster(cl)
  unlink(list.files(tmp_dir, pattern = "_progress\\.txt$", full.names = TRUE))
  for (n in seq_along(new_trials)) saveRDS(list(signature = signatures[[which(!built)[n]]], result = new_trials[[n]]), built_file(tree_files[!built][n]))
}
trials <- lapply(tree_files, function(path) readRDS(built_file(path))$result)
clear_console()

# ==== 15. LOG RUNS IN PARALLEL ==============================================
# One job per trial and harvest age: the stand is grown to that age, felled and every stem bucked into logs by grade.
# Longest jobs (oldest ages) go first so the workers finish together. A job starts only while the estimated memory of the running jobs (job_gb) fits in the free memory less mem_reserve_gb, so many young jobs run together but few old ones.
# Each finished job is saved to log_dir with the inputs it used, so a stopped run keeps its results.
# On a rerun, a job is skipped when its saved file was made from identical inputs.
# The inputs include a checksum of every file in growlogs_dir, so any change to its code, grade table or prices reruns every job.
dir.create(log_dir, showWarnings = FALSE)
jobs   <- bind_rows(lapply(seq_along(trials), function(t) data.frame(trial = t, scenario = trials[[t]]$scenario, harvest_age = trials[[t]]$growlogs$harvest_ages)))
# A quick run (QuickRunBuildTree.R) cuts logs only at its chosen ages and at each trial's oldest age.
quick_ages <- if (exists("quick_log_ages")) quick_log_ages else NULL
if (exists("quick_log_ages")) rm(quick_log_ages)
if (!is.null(quick_ages)) {
  jobs <- jobs[jobs$harvest_age %in% quick_ages | jobs$harvest_age == ave(jobs$harvest_age, jobs$trial, FUN = max), ]
  add_output("Quick run: logs at ages ", paste(quick_ages, collapse = ", "), " and each trial's oldest age")
}
jobs   <- jobs[order(-jobs$harvest_age), ]
jobs$file <- file.path(work_dir, log_job_file(jobs$scenario, jobs$harvest_age))
growlogs_checksum <- growlogs_checksum_now()
inputs <- lapply(trials, function(tr) c(tr$growlogs, list(growlogs_checksum = growlogs_checksum)))
jobs$done <- mapply(function(f, t) file.exists(f) && identical(readRDS(f)$input, inputs[[t]]), jobs$file, jobs$trial)
todo   <- which(!jobs$done)
add_output("Log jobs: ", nrow(jobs), ", already done: ", sum(jobs$done), ", to run: ", length(todo))
clear_console()
cl <- makeCluster(n_cores)
clusterExport(cl, c("work_dir", "growlogs_dir", "jobs", "inputs"))
# Workers load the log code one at a time: the first compiles its C++ parts into growlogs/src/build and the rest reuse that build,
# as workers compiling together into one folder fail.
for (w in seq_along(cl)) invisible(clusterEvalQ(cl[w], { setwd(file.path(work_dir, growlogs_dir)); source("cabala_logs.R") }))
budget_gb <- ps::ps_system_memory()$avail / 2^30 - mem_reserve_gb
log_run <- run_jobs(cl, todo, function(j) {
  gc(reset = TRUE)
  g <- inputs[[jobs$trial[j]]]
  r <- grow_and_buck(g$tree_growth, g$stand_growth, g$stand_events, g$site_p, jobs$harvest_age[j], ingrowth = g$ingrowth)
  saveRDS(list(input = g,
               logs  = if (is.null(r$logs)) NULL else cbind(harvest_age = jobs$harvest_age[j], r$logs),
               stems = cbind(harvest_age = jobs$harvest_age[j], r$stem_volumes),
               defects = if (is.null(r$defects)) NULL else cbind(harvest_age = jobs$harvest_age[j], r$defects),
               heap_peak_gb = sum(gc()[, 6]) / 1024), paste0(jobs$file[j], ".part"))
  # written under another name first, so a run stopped mid-save leaves no half-written job file
  file.rename(paste0(jobs$file[j], ".part"), jobs$file[j])
  rm(r)
  gc()
  NULL
}, job_gb(jobs$harvest_age[todo]), budget_gb, "Log jobs done", what = paste0(jobs$scenario[todo], " age ", jobs$harvest_age[todo]), keep_going = TRUE)
stopCluster(cl)
# A failed log job is left out of the outputs and tried again on the next run.
failed_jobs <- attr(log_run, "failures")
write.csv(failed_jobs, file.path(log_dir, "failed_log_jobs.csv"), row.names = FALSE)
if (nrow(failed_jobs) > 0) add_output("Log jobs failed: ", nrow(failed_jobs), " (", file.path(log_dir, "failed_log_jobs.csv"), ")\n  ", paste(failed_jobs$job, failed_jobs$error, sep = ": ", collapse = "\n  "))

# ==== 16. LOG YIELD, CSV AND VIEWER FILES ===================================
# Written by write_log_outputs() (log_outputs.R) from the saved trial data and the saved log jobs.
# write_logs_now.R calls the same function, to see the results of a run that is still going or was stopped.
write_log_outputs(sapply(trials, `[[`, "scenario"))
for (tr in trials) add_output(tr$summary)
clear_console()

datasets <- setdiff(sub("\\.js$", "", list.files(out_dir, pattern = "\\.js$")), "index")
writeLines(paste0("window.CABALA_INDEX = ", toJSON(datasets), ";"), file.path(out_dir, "index.js"))
