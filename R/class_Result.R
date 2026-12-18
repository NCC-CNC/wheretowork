#' @include internal.R class_Solution.R
NULL

#' Result class
#'
#' Definition for the Result class.
#'
#' @seealso [new_result()].
#'
#' @export
Result <- R6::R6Class(
  "Result",
  public = list(
    #' @field id `character` value.
    id = NULL,

    #' @field values `numeric` vector.
    values = NULL,

    #' @field area `numeric` value.
    area = NULL,

    #' @field perimeter `numeric` value or `NA_real_`.
    perimeter = NULL,

    #' @field theme_coverage `numeric` value.
    theme_coverage = NULL,

    #' @field weight_coverage `numeric` value.
    weight_coverage = NULL,

    #' @field include_coverage `numeric` value.
    include_coverage = NULL,
    
    #' @field exclude_coverage `numeric` value.
    exclude_coverage = NULL,    

    #' @field theme_settings `data.frame` object.
    theme_settings = NULL,

    #' @field weight_settings `data.frame` object.
    weight_settings = NULL,

    #' @field include_settings `data.frame` object.
    include_settings = NULL,
    
    #' @field exclude_settings `data.frame` object.
    exclude_settings = NULL,    

    #' @field parameters `list` of [Parameter] objects.
    parameters = NULL,

    #' @field clustered `logical` value.
    clustered = NULL,

    #' @description
    #' Create a new Result object.
    #' @param id `character` value.
    #' @param values `numeric` vector.
    #' @param area `numeric` value.
    #' @param perimeter `numeric` value or `NA_real_`.
    #' @param theme_coverage `numeric` vector.
    #' @param weight_coverage `numeric` vector.
    #' @param include_coverage `numeric` vector.
    #' @param exclude_coverage `numeric` vector.
    #' @param theme_settings `logical` value.
    #' @param weight_settings `tbl_df` data frame.
    #' @param include_settings `tbl_df` data frame.
    #' @param exclude_settings `tbl_df` data frame.
    #' @param parameters `list` of [Parameter] objects.
    #' @param clustered `logical` value.
    #' @return A new Result object.
    ## constructor
    initialize = function(id, values,
                          area, perimeter,
                          theme_coverage, weight_coverage, include_coverage,
                          exclude_coverage, theme_settings, weight_settings, 
                          include_settings, exclude_settings, parameters,
                          clustered = NA) {
      ### assert that arguments are valid
      assertthat::assert_that(
        ### id
        assertthat::is.string(id),
        assertthat::noNA(id),
        ### values
        is.numeric(values),
        assertthat::noNA(values),
        ### area
        assertthat::is.number(area),
        assertthat::noNA(area),
        ### perimeter
        inherits(perimeter, c("numeric")),
        ### theme_coverage
        is.numeric(theme_coverage),
        assertthat::noNA(theme_coverage),
        ### weight_coverage
        is.numeric(weight_coverage),
        assertthat::noNA(weight_coverage),
        ### include_coverage
        is.numeric(include_coverage),
        assertthat::noNA(include_coverage),
        ### exclude_coverage
        is.numeric(exclude_coverage),
        assertthat::noNA(exclude_coverage),        
        #### theme_settings
        inherits(theme_settings, "data.frame"),
        nrow(theme_settings) == length(theme_coverage),
        identical(theme_settings$id, names(theme_coverage)),
        #### weight_settings
        inherits(weight_settings, "data.frame"),
        nrow(weight_settings) == length(weight_coverage),
        #### include_settings
        inherits(include_settings, "data.frame"),
        nrow(include_settings) == length(include_coverage),
        #### exclude_settings
        inherits(exclude_settings, "data.frame"),
        nrow(exclude_settings) == length(exclude_coverage),        
        #### parameters
        is.list(parameters),
        all_list_elements_inherit(parameters, "Parameter"),
        #### clustered
        assertthat::is.flag(clustered)
      )
      ### perimeter, not NA_real_
      if (!is.na(perimeter)) {
        assertthat::is.number(perimeter)
        assertthat::noNA(perimeter)
      }      
      
      if (nrow(weight_settings) > 0) {
        assertthat::assert_that(
          identical(weight_settings$id, names(weight_coverage))
        )
      }
      if (nrow(include_settings) > 0) {
        assertthat::assert_that(
          identical(include_settings$id, names(include_coverage))
        )
      }
      if (nrow(exclude_settings) > 0) {
        assertthat::assert_that(
          identical(exclude_settings$id, names(exclude_coverage))
        )
      }      
      ### set fields
      self$id <- id
      self$area <- area
      self$perimeter <- perimeter
      self$values <- values
      self$theme_coverage <- theme_coverage
      self$weight_coverage <- weight_coverage
      self$include_coverage <- include_coverage
      self$exclude_coverage <- exclude_coverage
      self$theme_settings <- theme_settings
      self$weight_settings <- weight_settings
      self$include_settings <- include_settings
      self$exclude_settings <- exclude_settings
      self$parameters <- parameters
      self$clustered <- clustered
    },

    #' @description
    #' Print the object.
    #' @param ... not used.
    print = function(...) {
      message("Result object")
      invisible(self)
    },

    #' @description
    #' Generate a `character` summarizing the representation of the object.
    #' @param start `character` symbol used to start the setting list.
    #'   Defaults to `"["`.
    #' @param end `character` symbol used to start the setting list.
    #'   Defaults to `"]"`.
    #' @return `character` value.
    repr = function(start = "[", end = "]") {
      paste0("Result object")
    }

  )
)

#' New Result
#'
#' Create a new [Result] object. This object is used to store information
#' used to generate a [Solution] object.
#'
#' @param values `numeric` status of planning units.
#'
#' @param area `numeric` total area (m^2) of selected planning units.
#'
#' @param perimeter `numeric` total perimeter (m) of selected planning units. Or
#'   `NA_real_` (see Details for more information).
#'
#' @param theme_coverage `numeric` vector containing the proportion of each
#'  feature within each theme that is covered by the result.
#'
#' @param weight_coverage `numeric` vector containing the proportion of each
#'  weight that is covered by the result.
#'
#' @param include_coverage  `numeric`  vector containing the proportion of each
#'  include that is covered by the result.
#'  
#' @param exclude_coverage  `numeric`  vector containing the proportion of each
#'  exclude that is covered by the result.
#'
#' @param theme_settings `data.frame` containing the theme settings.
#'
#' @param weight_settings `data.frame` containing the weight settings.
#'
#' @param include_settings  `data.frame` containing the include settings.
#' 
#' @param exclude_settings  `data.frame` containing the exclude settings.
#'
##' @param parameters  `list` of [Parameter] objects.
#"
#' @param id `character` identifier value.
#'
#' @param clustered `logical` value indicating if spatial clustering changed
#'  the solution. `FALSE` means that the solver could not improve on the
#'  initial solution (generated without spatial clustering), so the initial
#'  solution was used. Defaults to `NA`, meaning that spatial clustering was
#'  not performed.
#'
#' @return A [Result] object.
#' 
#' @details If the boundary matrix was skipped (see `new_dataset_from_auto`), 
#'   The `min_set_result` function returns a total_perimeter of `NA_real_`.
#'
#' @examples
#' # find data file paths
#' f1 <- system.file(
#'   "extdata", "projects", "sim_raster", "sim_raster_spatial.tif",
#'   package = "wheretowork"
#' )
#' f2 <- system.file(
#'   "extdata",  "projects", "sim_raster", "sim_raster_attribute.csv.gz",
#'   package = "wheretowork"
#' )
#' f3 <- system.file(
#'   "extdata",  "projects", "sim_raster", "sim_raster_boundary.csv.gz",
#'   package = "wheretowork"
#' )
#'
#' # create new dataset
#' d <- new_dataset(f1, f2, f3)
#' # create variables
#' v1 <- new_variable_from_auto(dataset = d, index = 1)
#' v2 <- new_variable_from_auto(dataset = d, index = 2)
#' v3 <- new_variable_from_auto(dataset = d, index = 3)
#' v4 <- new_variable_from_auto(dataset = d, index = 4)
#' v5 <- new_variable_from_auto(dataset = d, index = 5)
#' v6 <- new_variable_from_auto(dataset = d, index = 6)
#'
#' # create a weight using a variable
#' w <- new_weight(
#'   name = "Human Footprint Index", variable = v1,
#'   factor = -90, status = FALSE, id = "W1"
#' )
#'
#' # create features using variables
#' f1 <- new_feature(
#'   name = "Possum", variable = v2,
#'   goal = 0.2, status = FALSE, current = 0.5, id = "F1"
#' )
#' f2 <- new_feature(
#'   name = "Forests", variable = v3,
#'   goal = 0.3, status = FALSE, current = 0.9, id = "F2"
#' )
#' f3 <- new_feature(
#'   name = "Shrubs", variable = v4,
#'   goal = 0.6, status = TRUE, current = 0.4, id = "F3"
#' )
#'
#' # create themes using the features
#' t1 <- new_theme("Species", f1, id = "T1")
#' t2 <- new_theme("Ecoregions", list(f2, f3), id = "T2")
#'
#' # create an include using a variable
#' incl <- new_include(
#'   name = "Protected areas", variable = v5,
#'   status = FALSE, id = "I1"
#' )
#' 
#' # create an exclude using a variable
#' encl <- new_exclude(
#'   name = "Urban areas", variable = v6,
#'   status = FALSE, id = "E1"
#' )
#'
#' # create parameters
#' p1 <- new_parameter(name = "Spatial clustering")
#' p2 <- new_parameter(name = "Optimality gap")
#'
#' # create solution settings using the themes and weight
#' ss <- new_solution_settings(
#'   themes = list(t1, t2), weights = list(w), includes = list(incl),
#'   excludes = list(encl), parameters = list(p1, p2)
#' )
#'
#' # create solution values
#' values <- sample(
#'   c(0, 1), length(d$get_planning_unit_indices()), replace = TRUE
#' )
#'
#' # create object
#' r <- new_result(
#'   values = values,
#'   area = 12,
#'   perimeter = 10,
#'   theme_coverage = calculate_coverage(values, ss$get_theme_data()),
#'   weight_coverage = calculate_coverage(values, ss$get_weight_data()),
#'   include_coverage = calculate_coverage(values, ss$get_include_data()),
#'   exclude_coverage = calculate_coverage(values, ss$get_exclude_data()),
#'   theme_settings = ss$get_theme_settings(),
#'   weight_settings = ss$get_weight_settings(),
#'   include_settings = ss$get_include_settings(),
#'   exclude_settings = ss$get_exclude_settings(),
#'   parameters = ss$parameters
#' )
#'
#' # print object
#' print(r)
#'
#' @export
new_result <- function(values, area, perimeter,
                       theme_coverage, weight_coverage, include_coverage,
                       exclude_coverage, theme_settings, weight_settings, 
                       include_settings, exclude_settings,
                       parameters,
                       id = uuid::UUIDgenerate(),
                       clustered = NA) {
  Result$new(
    id = id,
    values = values,
    area = area,
    perimeter = perimeter,
    theme_coverage = theme_coverage,
    weight_coverage = weight_coverage,
    include_coverage = include_coverage,
    exclude_coverage = exclude_coverage,
    theme_settings = theme_settings,
    weight_settings = weight_settings,
    include_settings = include_settings,
    exclude_settings = exclude_settings,
    parameters = parameters,
    clustered = clustered
  )
}
