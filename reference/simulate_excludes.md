# Simulate excludes

This function simulates
[Exclude](https://ncc-cnc.github.io/wheretowork/reference/Exclude.md)
objects.

## Usage

``` r
simulate_excludes(dataset, n)
```

## Arguments

- dataset:

  [Dataset](https://ncc-cnc.github.io/wheretowork/reference/Dataset.md)
  object.

- n:

  `integer` number of objects to simulate.

## Value

A `list` of simulated
[Exclude](https://ncc-cnc.github.io/wheretowork/reference/Exclude.md)
objects.

## See also

[new_exclude](https://ncc-cnc.github.io/wheretowork/reference/new_exclude.md).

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
x <- simulate_excludes(dataset = d, n = 2)
# print results
print(x)
#> [[1]]
#> Exclude
#>   id:       5af190a4-4fca-4d38-b3d4-13b7fb030bae
#>   name:     Uplands
#>   variable: .../sim_raster_spatial.tif#Uplands [total: 134 ]
#>   pane:  cd3c3958-e275-43b6-97ab-fcf4997d955f-Uplands
#>   visible:  TRUE
#>   invisible:  NA
#>   loaded:  TRUE
#>   hidden:  FALSE
#>   downloadable:  TRUE
#>   status:   FALSE
#>   overlap:   NA
#> 
#> [[2]]
#> Exclude
#>   id:       9fdc2c61-47f0-40a1-abd4-c05e4ad75e86
#>   name:     Expensive land
#>   variable: .../sim_raster_spatial.tif#Expensive_land [total: 142 ]
#>   pane:  b12faf86-7213-41d6-b1ca-a917fe149366-Expensive_land
#>   visible:  TRUE
#>   invisible:  NA
#>   loaded:  TRUE
#>   hidden:  FALSE
#>   downloadable:  TRUE
#>   status:   FALSE
#>   overlap:   NA
#> 
```
