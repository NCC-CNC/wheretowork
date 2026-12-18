# Changelog

## wheretowork 1.5.0

#### New features

- A “Solution not clustered” warning is now shown when spatial
  clustering could not improve on the initial solution, with suggestions
  for what to try instead. This mostly affects large projects solved
  with CBC ([\#469](https://github.com/NCC-CNC/wheretowork/issues/469)).

#### Minor changes and bug fixes

- Fixed solutions with spatial clustering selecting far less area than
  expected when CBC reached its time limit. CBC now starts from the
  initial solution, which was previously ignored, and the initial
  solution is used if the clustered solution does not meet the Goals,
  area budget or other constraints
  ([\#469](https://github.com/NCC-CNC/wheretowork/issues/469)).
- Reduced the memory use and time needed to prepare data when generating
  solutions for very large (e.g., national-scale) datasets.
- Added `threads` and `gurobi_control_2` parameters to
  [`min_set_result()`](https://ncc-cnc.github.io/wheretowork/reference/min_set_result.md)
  and
  [`min_shortfall_result()`](https://ncc-cnc.github.io/wheretowork/reference/min_shortfall_result.md),
  for setting the number of Gurobi threads and extra Gurobi parameters
  for spatial clustering in scripted workflows. The application still
  uses the defaults.
- Fixed an error (“The linear constraint cannot be meet `threshold`”)
  when generating area budget solutions with Weights enabled and a Theme
  with a 100% Goal, if the area budget was large enough to meet all of
  the Goals
  ([\#521](https://github.com/NCC-CNC/wheretowork/issues/521)).

#### Documentation

- Explained why spatial clustering sometimes cannot improve a solution,
  and what to do about it
  ([\#469](https://github.com/NCC-CNC/wheretowork/issues/469)).

#### Infrastructure changes

- Packages only needed for the application (e.g., shiny, leaflet) are
  now suggested rather than imported, so `wheretowork` can be installed
  for scripted workflows without them.
  [`run_app()`](https://ncc-cnc.github.io/wheretowork/reference/run_app.md)
  checks that they are installed, and offers to install any that are
  missing in interactive sessions
  ([\#512](https://github.com/NCC-CNC/wheretowork/issues/512)).
- Updated to prioritizr 9.0.2 from CRAN, replacing the development
  version from GitHub
  ([\#514](https://github.com/NCC-CNC/wheretowork/issues/514)).
- Updated to rcbc 0.1.0.9003, for the CBC starting solution fix
  ([\#469](https://github.com/NCC-CNC/wheretowork/issues/469)).

## wheretowork 1.4.0

#### New features

- Planning unit areas and boundary lengths are now calculated correctly
  for spatial data with coordinate reference systems in units other than
  meters (e.g., feet), and for geographic (longitude/latitude) data,
  where areas and lengths are calculated geodesically
  ([\#475](https://github.com/NCC-CNC/wheretowork/issues/475)).
- Uploaded files are now limited to 1 GB each (set by
  `upload_size_limit` in the app configuration), and files that exceed
  the limit, or are rejected by a reverse proxy, now show a readable
  “File too large” message
  ([\#283](https://github.com/NCC-CNC/wheretowork/issues/283)).
- Area budget solutions are now faster to generate after changing Weight
  factors or the Weight importance, since the best and worst values for
  each objective are cached and reused
  ([\#507](https://github.com/NCC-CNC/wheretowork/issues/507)).

#### Minor changes and bug fixes

- Projects without any Themes now show a clear error message when
  uploaded, instead of a cryptic error
  ([\#281](https://github.com/NCC-CNC/wheretowork/issues/281)).
- Fixed the map freezing when layers were re-ordered while a solution
  was being added to the map
  ([\#465](https://github.com/NCC-CNC/wheretowork/issues/465)).
- Fixed switching the solver to or from Gurobi returning the previous
  solver’s cached solution
  ([\#473](https://github.com/NCC-CNC/wheretowork/issues/473)).

#### Documentation

- Corrected the documented effect of Weight factors: only the relative
  sizes of the factors matter, a single Weight has the same effect
  whatever its factor, and Weights do not override the Goals
  ([\#474](https://github.com/NCC-CNC/wheretowork/issues/474)).
- Explained how cost and area are represented in minimum set solutions
  with and without Weights, and that Weight values for vector data
  should be summed over each planning unit
  ([\#329](https://github.com/NCC-CNC/wheretowork/issues/329)).
- Explained why some data produce many equally good solutions, with
  banded or scattered spatial patterns, and how to avoid this
  ([\#470](https://github.com/NCC-CNC/wheretowork/issues/470)).
- Documented the file size limit, coordinate reference system
  recommendations, and that boundary lengths must be in meters.
- Updated authors and contact details
  ([\#340](https://github.com/NCC-CNC/wheretowork/issues/340)).

#### Infrastructure changes

- Updated to the development version of prioritizr (9.0.1.3) for
  supplying best and worst values to the reference point approach
  ([\#507](https://github.com/NCC-CNC/wheretowork/issues/507)).
- Refactored duplicate code into helper functions
  ([\#468](https://github.com/NCC-CNC/wheretowork/issues/468)).

## wheretowork 1.3.1

#### New features

- Area budget solutions now use multi-objective optimization to account
  for Weights, with the Goals and each Weight as separate objectives
  combined using the reference point approach. Weights are no longer
  applied as hard constraints, so positive and negative Weights can be
  combined with an area budget without making the problem infeasible.
  Negative Weights no longer severely restrict the area selected, since
  solutions must use at least 99% of the area budget when the Goals
  cannot all be met within it (set by `min_budget_proportion` in the app
  configuration). When the Goals can all be met within the area budget,
  solutions must meet all of the Goals, but do not need to use all of
  the area budget. Each objective is rescaled using its best and worst
  possible values given the area budget, Includes and Excludes. As with
  no area budget, the factors set the relative importance of the Weights
  compared with each other, and the Weights together have a fixed
  importance (by default a quarter of that of the Goals), so enabling
  many Weights does not override the Goals
  ([\#323](https://github.com/NCC-CNC/wheretowork/issues/323),
  [\#414](https://github.com/NCC-CNC/wheretowork/issues/414),
  [\#446](https://github.com/NCC-CNC/wheretowork/issues/446)).
- Added a “Weight importance” setting, shown when the area budget is
  turned on, to set how important the Weights are compared with the
  Goals. When turned off, the default (`weight_importance` in the app
  configuration) is used.

#### Minor changes and bug fixes

- Fixed spatial clustering having no effect on area budget solutions
  after a solution was generated with a different spatial clustering
  setting.

#### Infrastructure changes

- Updated to prioritizr 9.0.1 (and terra 1.9-50) for multi-objective
  optimization
  ([\#446](https://github.com/NCC-CNC/wheretowork/issues/446)).
- Docker images are now built and pushed to Docker Hub by a GitHub
  Actions workflow, replacing the deprecated Docker Hub automated
  builds. Pushes to `dev` and `master` update the `dev` and `latest`
  tags, and `vX.Y.Z` tags create `release-X.Y.Z` images
  ([\#476](https://github.com/NCC-CNC/wheretowork/issues/476)).
- Fixed R CMD check halting at the DESCRIPTION check in the GitHub
  Actions workflows, since R 4.4 no longer accepts
  `_R_CHECK_LICENSE_: "maybe"`. Also fixed an intermittent test failure
  for categorical variables when simulated data skipped a category.
- Fixed intermittent test failures when simulated theme names contained
  accented characters
  ([\#482](https://github.com/NCC-CNC/wheretowork/issues/482)).

## wheretowork 1.3.0

#### New features

- Added “Satellite with labels” and “Topography” basemaps. The “Gray
  scale” and “Monochrome” basemaps now accept a CARTO API key via the
  `CARTO_API_KEY` environmental variable
  ([\#433](https://github.com/NCC-CNC/wheretowork/issues/433)).
- Selecting an area budget below the area of enabled includes now shows
  a prompt on “Optimize” to adjust the settings
  ([\#346](https://github.com/NCC-CNC/wheretowork/issues/346)).
- Includes and excludes now show their total area in km² in the new
  solution sidebar, calculated from the planning unit areas, and the
  solution results show the actual area selected, accounting for
  overlapping includes and excludes
  ([\#346](https://github.com/NCC-CNC/wheretowork/issues/346),
  [\#461](https://github.com/NCC-CNC/wheretowork/issues/461)).
- Added the number of goals met to the solution summary
  ([\#322](https://github.com/NCC-CNC/wheretowork/issues/322),
  [\#463](https://github.com/NCC-CNC/wheretowork/issues/463)).

#### Minor changes and bug fixes

- Themes containing a single feature are now displayed as multi-feature
  themes, so the feature name is shown within the theme
  ([\#343](https://github.com/NCC-CNC/wheretowork/issues/343)).
- Fixed solutions exceeding the area budget for irregularly sized
  planning unit polygons
  ([\#444](https://github.com/NCC-CNC/wheretowork/issues/444)).
- Fixed project import failing for layers with all zero values
  ([\#443](https://github.com/NCC-CNC/wheretowork/issues/443)).
- Fixed a JavaScript console error when selecting “upload shapefile” as
  the import method
  ([\#241](https://github.com/NCC-CNC/wheretowork/issues/241)).
- Increased the file upload and `future` package size limits to 4GB to
  support large projects
  ([\#440](https://github.com/NCC-CNC/wheretowork/issues/440)).

#### Infrastructure changes

- Partner groups now only see their own built-in projects
  ([\#437](https://github.com/NCC-CNC/wheretowork/issues/437)).
- Cleaned up the Dockerfile to resolve build warnings
  ([\#447](https://github.com/NCC-CNC/wheretowork/issues/447)).
- Replaced the tracked `.env` file with a `.env.example` template; copy
  it to `.env` to configure Docker Compose
  ([\#456](https://github.com/NCC-CNC/wheretowork/issues/456)).

## wheretowork 1.2.7

#### Minor changes and bug fixes

- Special characters (e.g., é, è, ê, à, ç, ô, î, ù, ë, ï, œ, æ) are now
  supported in the layer display name (table of contents, new solution,
  solution results).

## wheretowork 1.2.6

#### Minor changes and bug fixes

- Rasters are pre-reprojected to EPSG:3857 directly before being added
  to Leaflet maps to avoid display issues.

## wheretowork 1.2.5

#### Infrastrucure changes

- Updated to rocker/shiny:4.4.1 AS base in Dockerfile. This uses Ubuntu
  LTS 22.04 which aligns with our GitHub Actions ubuntu-runner.

## wheretowork 1.2.4

#### Minor changes and bug fixes

- Updated Gurobi to version 12.0.0
- Replaced gurobi.loc file to the new Gurobi Gives Back free version

## wheretowork 1.2.3

#### Minor changes and bug fixes

- Added `data_prep_date` attribute on `write_project`
- Solution setting tab names back to “single goals” and “group goal”.
- Fixed update solution bug (multi-theme and single-theme status logic).
- Thousand comma separated values in charts and tables.
- Activated the pointer cursor on the colour picker. Thanks
  [@XavierCLL](https://github.com/XavierCLL).
- Adjusted tooltip position of solution charts. Thanks
  [@XavierCLL](https://github.com/XavierCLL).

## wheretowork 1.1.3

#### Minor changes and bug fixes

- fixed shapefile uploads, bug
  [\#396](https://github.com/NCC-CNC/wheretowork/issues/396)

## wheretowork 1.1.2

#### Minor changes and bug fixes

- New `downloadable` field for `Features`, `Weights`, `Includes`,
  `Excludes` and `Solutions`. When `downloadable` is set to `FALSE`, the
  spatial layer will not be available for export. Sensitive layers not
  to be downloaded can be explicitly set in the [Where To Work data prep
  workflow](https://github.com/NCC-CNC/wtw-data-prep).

## wheretowork 1.0.2

#### Minor changes and bug fixes

- Multiple layer download bug fix, issue
  [\#391](https://github.com/NCC-CNC/wheretowork/issues/391).

## wheretowork 1.0.1

#### Minor changes and bug fixes

- Updated wheretowork pkgdown site

## wheretowork 1.0.0

#### Notice

- Official Where To Work version 1.

#### Minor changes and bug fixes

- Boundary data required for spatial clustering has changed to the
  prioritizr 8.0.4 format. This includes a better approach for rescaling
  data to avoid numerical issues during optimization. Earlier versions
  of the package recommended the use of the
  [`scales::rescale()`](https://scales.r-lib.org/reference/rescale.html)
  to rescale such data. Now we use
  [`prioritizr::rescale_matrix()`](https://prioritizr.net/reference/rescale_matrix.html)
  function to rescale boundary length data.
- Where To Work can still load older boundary data generated from
  previous projects, however it is recommended that new projects prep
  data with prioritizr \>= 8.0.4 and wheretowork 1.0.0.
- The `renv.lock` file only includes application dependencies from
  Imports, Depends and LinksTo found within the DESCRIPTION file. It
  does not include the Suggests packages needed for development. This
  reduces the bloat on deployment and installing wheretowork for data
  prep. The steps to contribute to package development include cloning
  wheretowork, running
  [`renv::restore()`](https://rstudio.github.io/renv/reference/restore.html),
  and then manually
  [`renv::install`](https://rstudio.github.io/renv/reference/install.html)
  the Suggests packages referencing the correct version. Example
  `renv::install(testthat@3.3.2.1.1)`. Gurobi is not a CRAN package.
  Follow the gurobi installation guide found on the prioritizr.net
  article:
  <https://prioritizr.net/articles/gurobi_installation_guide.html>.

#### Major changes

- Requires R version 4.4.1
- Migrated from raster package to terra package.
- Updated all CRAN package dependencies to latest version as of August,
  2024.
- Updated REMOTE leaflet package dependency to latest version as of
  August, 2024.
- Added backwards compatibility for boundary data.
- Removed
  [`leaflet.extras2::addHistory`](https://trafficonese.github.io/leaflet.extras2/reference/addHistory.html)
  button. This feature is not compatible with Shiny \>= 1.7.0 when they
  removed the bundled copy of fontawesome to the fontawesome package.
- Updated license agreement.
- Updated `renv.lock` file only records application dependencies from
  Imports, Depends and LinksTo.

#### Minor changes and bug fixes

- The `write_project` function now includes the wheretowork and
  prioritizr package version number to the `attribute.yaml`.
- The `read_project` function checks if the prioritizr version number
  does not exist or is \< version 8.0.4. If true, then `update_bm`
  method is called on the Dataset class to update the boundary data to
  the new format.
- Replaced pryr with lobstr for tracking memory usage.
- Removed `readNamedRaster`, this function was never called.
- Removed raster layer names as a .txt in `writeNamedRaster` function.
  The
  [`terra::writeRaster`](https://rspatial.github.io/terra/reference/writeRaster.html)
  function by default keeps layer names.

#### Infrastrucure changes

- Updated to rocker/shiny:4.4.0 AS base in Dockerfile.

## wheretowork 0.0.0.9000

- Initial package version.
