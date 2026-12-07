# A fake run for testing the monitor window without nimble or workers.
#   Rscript dev/fake_run.R <log_dir> <main_pid> [debug]
# Writes run_info.dcf for 2 workers whose "main session" is <main_pid>,
# then opens the monitor window. Write lines to worker_1.log / worker_2.log
# to simulate progress.
args <- commandArgs(trailingOnly = TRUE)
pkgload::load_all(".", quiet = TRUE, export_all = TRUE)
d <- args[1]; dir.create(d, recursive = TRUE, showWarnings = FALSE)
d <- normalizePath(d, winslash = "/")
main_pid <- as.integer(args[2])
write_run_info(d, list(run_name = "fake", engine = "nimble", log_dir = d, n_workers = 2,
                       start_time = format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
                       main_pid = main_pid, main_name = process_names(main_pid),
                       worker_pids = "", worker_name = "", refresh = 5, stall_minutes = 60,
                       bars_per_worker = NA, notify_on = "", code_dir = package_code_dir(),
                       monitor_pid = "", debug = if (length(args) > 2) "TRUE" else "FALSE"))
ruler <- "|-------------|-------------|-------------|-------------|"
for (k in 1:2) writeLines(c("Compiling", ruler), worker_log_file(d, k))
cat("monitor pid:", launch_monitor(d), "\n")
