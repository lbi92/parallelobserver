# inst/ - files installed with the package

Everything in `inst/` is copied into the installed package as it is.

## scripts/monitor_main.R

The monitor program. It runs in its own R process, started by
`monitored_cluster()`, `monitored_run()`, `nimbleMCMC_parallel()` or
`attach_monitor()`:

```
Rscript monitor_main.R <log_dir> [--rstudio | --background]
```

- `<log_dir>`: the run's log folder.
- `--rstudio`: it runs in a tab of RStudio's Terminal pane.
- `--background`: no window (e.g. on a server without a screen); it draws
  nothing and only writes `status.txt` in the log folder.

It only reads the run's files, so closing it never affects the run. When
the run was started with the package loaded from its source folder
(`pkgload::load_all()`), it uses the R files of that folder, so the monitor
always runs the same code as the run; otherwise it uses the installed
package. The work itself is done by `monitor_loop()` in `R/monitor.R`.

You normally never start it by hand; use `attach_monitor(log_dir)` to
reopen a monitor.
