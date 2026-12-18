# Standardise Column Names in a Data Frame

This function takes a data frame and standardises its column names by
converting them to lower case, replacing special characters with
underscores, and ensuring that names are syntactically valid R names.

## Usage

``` r
clean_names(dat)
```

## Arguments

- dat:

  A data frame whose column names need to be standardized.

## Value

A data frame with standardised column names. All column names are
converted to lower case, special characters are replaced with
underscores, and redundant underscores at the end of names are removed.

## Examples

``` r
# Create a data frame with various column names
dat <- data.frame("NAmE1" = 1:3, "name-2" = 4:6, "nAMe.-72" = 7:9)

# Clean the column names
cleaned_dat <- clean_names(dat)

# Closing brackets do not leave a trailing underscore: "Length (mm)" becomes "length_mm"
clean_names(data.frame("Length (mm)" = 1, check.names = FALSE))
#>   length_mm
#> 1         1

# Check the result
print(cleaned_dat)
#>   name1 name_2 name_72
#> 1     1      4       7
#> 2     2      5       8
#> 3     3      6       9
```
