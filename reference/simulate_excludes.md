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
#>   id:       2700d438-3d67-4330-a4a6-3471bc9695c2
#>   name:     Uplands
#>   variable: .../sim_raster_spatial.tif#Uplands [total: 134 ]
#>   pane:  13ad5a3b-0882-4fea-baca-29d8b64db938-Uplands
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
#>   id:       c94e25a9-bb45-4813-8724-a6d1b99a2367
#>   name:     Expensive land
#>   variable: .../sim_raster_spatial.tif#Expensive_land [total: 142 ]
#>   pane:  dbdf53b4-d8a5-4cf1-b951-d4e79ab206a6-Expensive_land
#>   visible:  TRUE
#>   invisible:  NA
#>   loaded:  TRUE
#>   hidden:  FALSE
#>   downloadable:  TRUE
#>   status:   FALSE
#>   overlap:   NA
#> 
```
