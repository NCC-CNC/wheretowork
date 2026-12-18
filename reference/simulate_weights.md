# Simulate weights

This function simulates
[Weight](https://ncc-cnc.github.io/wheretowork/reference/Weight.md)
objects.

## Usage

``` r
simulate_weights(dataset, n, continuous = TRUE)
```

## Arguments

- dataset:

  [Dataset](https://ncc-cnc.github.io/wheretowork/reference/Dataset.md)
  object.

- n:

  `integer` number of weights to simulate.

- continuous:

  `logical` should the data be continuous? Defaults to `TRUE`.

## Value

A `list` of simulated
[Weight](https://ncc-cnc.github.io/wheretowork/reference/Weight.md)
objects.

## See also

[new_weight](https://ncc-cnc.github.io/wheretowork/reference/new_weight.md).

## Examples

``` r
# find data file paths
f1 <- system.file(
  "extdata", "projects", "sim_raster", "sim_raster_spatial.tif",
  package = "wheretowork"
)
f2 <- system.file(
  "extdata",  "projects", "sim_raster", "sim_raster_attribute.csv.gz",
  package = "wheretowork"
)
f3 <- system.file(
  "extdata",  "projects", "sim_raster", "sim_raster_boundary.csv.gz",
  package = "wheretowork"
)

# create new dataset
d <- new_dataset(f1, f2, f3)

# simulate data
x <- simulate_weights(dataset = d, n = 2)
# print results
print(x)
#> [[1]]
#> Weight
#>   id:       e4331586-f1d9-43a7-80dd-cd83a09f2df1
#>   name:     Transportation network
#>   variable: .../sim_raster_spatial.tif#Transportation_network [total: 133.47 ha]
#>   pane:  ef864fb2-d905-4626-a1e6-b3af230827eb-Transportation_network
#>   current:  0.38
#>   visible:  TRUE
#>   invisible:  NA
#>   loaded:  TRUE
#>   hidden:  FALSE
#>   downloadable:  TRUE
#>   status:   TRUE
#>   factor:   0
#> 
#> [[2]]
#> Weight
#>   id:       ece6c75e-3e29-4c23-9aed-83fa9f2caac3
#>   name:     Population count
#>   variable: .../sim_raster_spatial.tif#Population_count [total: 153.48 ha]
#>   pane:  93e0c83e-6ee4-4dac-8c02-e308ee7c98bd-Population_count
#>   current:  0.41
#>   visible:  TRUE
#>   invisible:  NA
#>   loaded:  TRUE
#>   hidden:  FALSE
#>   downloadable:  TRUE
#>   status:   TRUE
#>   factor:   0
#> 

```
