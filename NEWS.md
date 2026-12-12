# gofigR (development version)

* `embed_html()`: embed a published figure in an HTML report as a static
  image, with a band showing its review status (Unchecked, Approved, Approval
  revoked) that refreshes from GoFigr when the report is opened and falls back
  to the status at generation when GoFigr cannot be reached. `get_review()`
  reads the status; `embed_script()` returns the refresh script for pages that
  place it once.
* `gofigr_GET()` and the other request helpers accept a vector of acceptable
  status codes.

# gofigR 2.1.0

* Jupyter (IRkernel) support: `enable(auto_publish = TRUE)` hooks the kernel's
  display so every plot a cell shows is published, and published figures are
  shown as rich output (image + published-revision widget + the GoFigr figure
  mime type the GoFigr canvas renders natively). `enable()` shows a startup
  widget in notebooks.
* `use_asset()`: materialize a GoFigr asset revision in the working directory
  and link it to figures published afterwards.
* The config file location is now resolved when it is needed
  (`default_config_path()`) instead of when the package was installed, which
  pointed binary installs at the wrong home directory. `CONFIG_PATH` is
  deprecated.
* `GF_API_KEY`, `GF_URL` and the other environment variables now work without
  a config file.
* The `scriptName` package is no longer required.
* `nanoparquet` is now installed with the package (moved from `Suggests` to
  `Imports`). Without it, `publish()` skipped the figure's data frame with a
  warning and Clean Room was switched off.
* The Clean Room gadget works on R older than 4.4 (it used `%||%`, which base
  R only has from 4.4).
* `ggplot2` moved from `Suggests` to `Imports` (it is needed to publish any
  figure); `utils`, `grDevices` and `tools` are declared in `Imports`.
* `openxlsx` is declared in `Suggests`; `read.xlsx()` says so when it is not
  installed.
* `publish()` attaches the plot object to the revision as an RDS file again;
  2.0.x had stopped doing so by mistake.

# gofigR 2.0.2

* Watermarks use the short redirect URL; other links keep the full app URL.
* `sync_file()` no longer reports a hash mismatch for gzip-compressed files
  such as RDS.
* An API key limited to one workspace selects that workspace automatically.

# gofigR 2.0.0

* Clean Room: `reproducible()` records a function together with its
  parameters, data and packages so a figure can be re-run later. Parameters
  can be declared with `slider()`, `dropdown()`, `checkbox()`, `text_input()`
  and `static()`, and explored in an interactive gadget.
* `gfconfig()` signs in through the browser (device authorization) instead of
  asking for a password.
* Short revision IDs for more compact QR codes.
* `auto_assign` in `enable()` and `publish()`: let the server assign a
  revision to a figure by image content.
* Analysis-scoped assets.
* Git state and other execution details are recorded as revision metadata.
* New helpers `get_app_url()`, `get_app_short_url()`, `server_info()` and
  `list_sessions()`.

# gofigR 0.2.1

* Initial CRAN submission. This release supports both automatic and manual
publication of figures to GoFigr.io.
