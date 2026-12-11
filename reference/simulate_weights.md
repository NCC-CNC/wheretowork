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
#>   id:       da21e381-9876-4c33-9d12-99831ed0ea20
#>   name:     Transportation network
#>   variable: .../sim_raster_spatial.tif#Transportation_network [total: 133.47 ha]
#>   pane:  56294b08-10e6-4514-9a85-3960b6b37310-Transportation_network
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
#>   id:       b92de71f-b6c7-40eb-b2df-4fa94fe07be0
#>   name:     Population count
#>   variable: .../sim_raster_spatial.tif#Population_count [total: 153.48 ha]
#>   pane:  e3ad5713-b65f-4fd7-acd1-fc998c43fb7b-Population_count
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
