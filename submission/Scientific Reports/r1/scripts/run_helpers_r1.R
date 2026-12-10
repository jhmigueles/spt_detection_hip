# ==============================================================================
# run_helpers_r1.R
# Helpers that control how 01_optimisation.R runs its jobs: in parallel, with logs,
# retries after technical GGIR failures, and resuming after an interruption.
# They do not change the data, the settings or the seeds, so they do not affect
# the results. GGIR working folders are kept in a local folder outside the synced
# project folder, because parallel GGIR runs sometimes hung inside it.
# ==============================================================================

OPT = file.path(R1, "results/optimisation")
MASTER_LOG = file.path(OPT, "logs", "master.log")
WORK_DIR = normalizePath(file.path(tools::R_user_dir("spt_detection_hip_r1", "cache"), "work"),
                         winslash = "/", mustWork = FALSE)

say = function(...) {
  msg = paste0("[", format(Sys.time(), "%Y-%m-%d %H:%M:%S"), "] ", paste(...))
  cat(msg, "\n")
  try(cat(msg, "\n", file = MASTER_LOG, append = TRUE), silent = TRUE)
}

# RAM in GB (Windows; NA elsewhere)
ram_gb = function(what = c("total", "free")) {
  what = match.arg(what)
  if (.Platform$OS.type != "windows") return(NA_real_)
  cmd = if (what == "total") "(Get-CimInstance Win32_ComputerSystem).TotalPhysicalMemory/1GB" else
    "(Get-CimInstance Win32_OperatingSystem).FreePhysicalMemory/1MB"
  out = tryCatch(suppressWarnings(system2("powershell", c("-NoProfile", "-Command", shQuote(cmd, type = "cmd")),
                                          stdout = TRUE, stderr = FALSE)), error = function(e) NA)
  suppressWarnings(as.numeric(gsub(",", ".", utils::tail(out, 1))))
}

setup_run = function(jobs_at_once = 3, cores_per_job = NA, gb_per_worker = 1) {
  dir.create(file.path(OPT, "logs"), recursive = TRUE, showWarnings = FALSE)
  dir.create(WORK_DIR, recursive = TRUE, showWarnings = FALSE)
  if (file.exists(file.path(OPT, "finished.txt"))) file.remove(file.path(OPT, "finished.txt"))
  # with Rscript, an error stops the script with a non-zero exit status (it can then be run again and resumes)
  if (!interactive()) options(error = function() {
    say("STOPPED with error:", geterrmessage())
    quit(save = "no", status = 1)
  })
  if (is.na(cores_per_job)) {
    ram = ram_gb("total")
    max_workers = parallel::detectCores() - 2
    if (is.finite(ram)) max_workers = min(max_workers, floor((ram - 4 - jobs_at_once) / gb_per_worker))
    cores_per_job = max(2, floor(max_workers / jobs_at_once))
  }
  JOBS_AT_ONCE <<- jobs_at_once
  CORES_PER_JOB <<- cores_per_job
  # worker processes: same package library as this session, without the project .Rprofile
  Sys.setenv(R_LIBS = paste(.libPaths(), collapse = .Platform$path.sep))
  empty_profile = file.path(WORK_DIR, "empty_Rprofile.R")
  writeLines("# intentionally empty", empty_profile)
  Sys.setenv(R_PROFILE_USER = empty_profile)
  say("===== 01_optimisation.R started |", R.version.string, "| GGIR", format(packageVersion("GGIR")),
      "| ParBayesianOptimization", format(packageVersion("ParBayesianOptimization")),
      "| cores:", parallel::detectCores(), "| RAM (GB):", round(ram_gb("total"), 1),
      "| free RAM (GB):", round(ram_gb("free"), 1), "| GGIR cores per job:", CORES_PER_JOB,
      "| working folder:", WORK_DIR)
}

# Runs one job in a worker: skips it if its result exists, writes its log,
# saves its result, and returns an error object instead of stopping
run_one = function(job, FUN) {
  out = file.path(OPT, paste0(job$id, "_result.rds"))
  logfile = file.path(OPT, "logs", paste0(job$id, ".log"))
  tryCatch({
    if (file.exists(out)) return(readRDS(out))
    log = file(logfile, open = "at")
    sink(log); sink(log, type = "message")
    on.exit({ sink(type = "message"); sink(); close(log) })
    cat("\n=====", job$id, "started", format(Sys.time()), "| process", Sys.getpid(),
        "| GGIR", format(packageVersion("GGIR")), "| GGIR cores", CORES_PER_JOB, "| GGIR cluster port",
        tryCatch(get("defaultClusterOptions", envir = asNamespace("parallel"))$port, error = function(e) NA), "=====\n")
    res = FUN(job)
    cat("Best parameters:\n"); print(unlist(res$params))
    cat("=====", job$id, "finished", format(Sys.time()), "=====\n")
    saveRDS(res, file.path(WORK_DIR, basename(out)))
    stopifnot(file.copy(file.path(WORK_DIR, basename(out)), out, overwrite = TRUE))
    res
  }, error = function(e) {
    msg = conditionMessage(e)
    cat("\n[", format(Sys.time()), "] ERROR in", job$id, ":", msg, "\n", file = logfile, append = TRUE)
    structure(list(id = job$id, error = msg), class = "job_error")
  })
}

run_jobs = function(jobs, FUN, export = character()) {
  ids = sapply(jobs, `[[`, "id")
  todo = !file.exists(file.path(OPT, paste0(ids, "_result.rds")))
  say("Jobs:", length(jobs), "| already finished:", sum(!todo), "| to run:", paste(ids[todo], collapse = ", "))
  n = min(JOBS_AT_ONCE, max(1, sum(todo)))
  # ports: one for this session's cluster and one per worker for GGIR's clusters;
  # they change between runs, so a port left busy by an interrupted run is not reused
  port = 11000L + (as.integer(Sys.time()) %% 400L) * 2L
  cl = parallel::makeCluster(n, port = port, setup_timeout = 600)
  on.exit(parallel::stopCluster(cl))
  parallel::clusterCall(cl, setwd, getwd())
  parallel::clusterExport(cl, c("R1", "CORES_PER_JOB", export), envir = globalenv())
  pids = unlist(parallel::clusterApply(cl, seq_len(n), function(i, p) {
    source(file.path(R1, "scripts/run_helpers_r1.R"))
    parallel:::setDefaultClusterOptions(port = p + i, setup_timeout = 600)
    library(data.table); library(ParBayesianOptimization); library(GGIR)
    source(file.path(R1, "scripts/functions_r1.R"))
    source(file.path(R1, "scripts/evaluation_function_r1.R"))
    Sys.getpid()
  }, p = port + 1000L))
  say("Running", sum(todo), "jobs,", n, "at a time with", CORES_PER_JOB, "GGIR cores each | worker processes:",
      paste(pids, collapse = ", "))
  # clusterApplyLB hands out one job at a time, so a free worker takes the next job
  res = setNames(parallel::clusterApplyLB(cl, jobs, run_one, FUN = FUN), ids)
  failed = names(res)[sapply(res, inherits, "job_error")]
  for (f in failed) say("FAILED:", f, "-", res[[f]]$error)
  if (length(failed))
    stop("Jobs failed: ", paste(failed, collapse = ", "), ". Run the script again: finished jobs ",
         "are skipped, unfinished ones resume from their checkpoint.")
  say("Jobs finished:", paste(ids, collapse = ", "))
  res
}

# GGIR runs occasionally fail for technical reasons (e.g. a parallel worker that
# does not start). The evaluation is deterministic, so a failed run is retried
# up to 3 times; every run and failure is written to the job log.
with_retries = function(f, tries = 3) function(params) {
  for (attempt in seq_len(tries)) {
    t0 = Sys.time()
    cat("\n[", format(t0), "] evaluation:", paste(names(params), signif(unlist(params), 4), sep = " = ", collapse = ", "),
        "| free RAM (GB):", round(ram_gb("free"), 1), "\n")
    r = tryCatch(f(params), error = function(e) e)
    secs = round(as.numeric(difftime(Sys.time(), t0, units = "secs")))
    if (!inherits(r, "error") && is.finite(r$Score)) {
      cat("[", format(Sys.time()), "] done in", secs, "s | objective (h):", round(-r$Score, 4), "\n")
      return(r)
    }
    msg = if (inherits(r, "error")) conditionMessage(r) else paste("non-finite score:", r$Score)
    cat("[", format(Sys.time()), "] evaluation FAILED after", secs, "s (attempt", attempt, "of", tries, "):", msg,
        "| free RAM (GB):", round(ram_gb("free"), 1), "\n")
    Sys.sleep(60)
  }
  stop("evaluation failed ", tries, " times: ", msg)
}

# bayesOpt() with a checkpoint after every iteration (in WORK_DIR). If a checkpoint
# with a complete initialisation exists, the optimisation continues from it
# (failed iterations without a score are run again); otherwise it starts with the seed.
bayes_opt_resumable = function(objective, job) {
  wrapper = function(threshold, spt_min_block_dur, spt_max_gap_dur, spt_max_gap_ratio)
    tryCatch(objective(list(threshold = threshold, spt_min_block_dur = spt_min_block_dur,
                            spt_max_gap_dur = spt_max_gap_dur, spt_max_gap_ratio = spt_max_gap_ratio)),
             error = function(e) list(Score = NA, Pred = NA))
  ckpt = file.path(WORK_DIR, paste0(job$id, "_bayesopt.rds"))
  opt = if (file.exists(ckpt)) tryCatch(readRDS(ckpt), error = function(e) NULL) else NULL
  if (!is.null(opt)) {
    ss = opt$scoreSummary
    if (nrow(ss) < job$init || !all(is.finite(ss$Score[seq_len(job$init)]))) {
      cat("Checkpoint without a complete initialisation: starting again\n")
      opt = NULL
    }
  }
  if (!is.null(opt)) {
    opt$scoreSummary = opt$scoreSummary[is.finite(opt$scoreSummary$Score)]
    opt$FUN = wrapper
    left = job$iters - (nrow(opt$scoreSummary) - job$init)
    cat("Resuming from checkpoint,", left, "iterations left\n")
    if (left > 0) opt = addIterations(opt, iters.n = left, saveFile = ckpt, errorHandling = 5, verbose = 1)
    opt$resumed = TRUE
  } else {
    set.seed(job$seed)
    opt = bayesOpt(FUN = wrapper, bounds = job$bounds, initPoints = job$init,
                   iters.n = job$iters, acq = "ei", verbose = 1, errorHandling = 5, saveFile = ckpt)
  }
  n_done = sum(is.finite(opt$scoreSummary$Score)) - job$init
  if (n_done < job$iters)
    stop("optimisation stopped after ", n_done, " of ", job$iters, " iterations (", opt$stopStatus,
         "); it continues from the checkpoint when the script is run again")
  opt
}

# Copies a GGIR test-set output folder from WORK_DIR to its final folder in data/processed
copy_output = function(job_id, to) {
  from = file.path(WORK_DIR, paste0("output_", job_id))
  if (!dir.exists(from)) return(invisible(dir.exists(to)))
  if (dir.exists(to)) {
    prev = "data/processed/previous_r1_runs"
    dir.create(prev, showWarnings = FALSE)
    file.rename(to, file.path(prev, paste0(basename(to), "_", format(Sys.time(), "%Y%m%d%H%M%S"))))
  }
  dir.create(to, recursive = TRUE)
  file.copy(dir(from, full.names = TRUE), to, recursive = TRUE)
  if (length(dir(from, recursive = TRUE)) != length(dir(to, recursive = TRUE)))
    stop("copy of ", from, " to ", to, " is incomplete")
  unlink(from, recursive = TRUE)
  invisible(TRUE)
}
