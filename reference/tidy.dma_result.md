# Tidy a dma_result object

Suppose we have a dma_result and want to make a table. We can put the
estimates, standard errors and confidence intervals in a tidy data
frame.

## Usage

``` r
tidy.dma_result(x, ...)
```

## Arguments

- x:

  An object of class `dma_result`.

- ...:

  Additional arguments (ignored).

## Value

A data.frame with columns: term, estimate, std.error, conf.low,
conf.high.
