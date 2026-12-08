## GoFigr 2.1.0.

It addresses the notice that `scriptName` is scheduled for archival on
2026-12-29: gofigR no longer depends on `scriptName`.

## Jupyter kernel hooks (`enable(auto_publish = TRUE)`)

This version adds support for Jupyter notebooks running IRkernel. One part of
it modifies the running kernel, so we describe it here.

**What it does.** When, and only when, the user calls
`enable(auto_publish = TRUE)` inside a Jupyter kernel, gofigR replaces two
methods on the running kernel's executor object (`send_plot` and
`handle_value`) with wrappers that publish a completed plot and otherwise call
the originals. The `handle_value` wrapper also calls IRkernel's unexported
`set_last_value`, so that `.Last.value` keeps working as it does without
gofigR.

**It is opt-in.** `auto_publish` defaults to `FALSE`. With the default,
gofigR does not touch the kernel's objects, replaces nothing, and reads
nothing from IRkernel's namespace; an explicit `publish()` in a notebook only
sends output through the documented `jupyter.base_display_func` option, which
is what `IRdisplay::publish_mimebundle()` calls. This is the same arrangement
as the existing `auto_publish` behaviour outside Jupyter, where the user's
explicit request is what turns on interception of `plot()` and `print()`.

**Why it is needed.** The purpose of auto-publish is to record every figure a
notebook cell displays, without the user wrapping each one in `publish()`, and
to show the published figure in place of the kernel's own rendering. gofigR
needs the plot itself for that (the ggplot object or the recorded plot): it
re-renders it with the revision's watermark and stores the object and its
data with the revision.

We read the IRkernel 1.3.2 and IRdisplay 1.1 sources for a supported way to
do this. IRkernel exports no hook or callback for plots or cell values (its
exports are `main`, `installspec`, `comm_manager`, the logging functions and
its option defaults). The one documented extension point on this path is the
`jupyter.base_display_func` option, through which the kernel sends a plot
after rendering it. It is not sufficient: it receives only the rendered bytes
(a PNG), not the plot object; it cannot tell a kernel plot from any other
`display()` call; and a cell's visible value does not pass through it at all.
The plot object is available only in the executor's `send_plot` (a completed
recorded plot) and `handle_value` (a visible value such as a ggplot object),
which is why those two methods are wrapped.

**It fails safely.** If the executor cannot be found, or does not have the two
methods (for example with a different IRkernel version), nothing is replaced,
the user gets a warning, and auto-publish is switched off for the session. The
call to `set_last_value` is guarded and wrapped in `tryCatch()`. The changes
last only for the life of the kernel process; nothing is written to the user's
library or files. `IRkernel` and `IRdisplay` are in `Suggests` and are used
conditionally.

## Other changes since 1.1.3

See `NEWS.md`. In brief: Clean Room (`reproducible()`), sign-in through the
browser instead of a password prompt, `use_asset()`, and fixes to the
configuration file location and to configuration through environment
variables.

## Reverse dependencies

There are no reverse dependencies on CRAN.
