# Sequential neural network module function factory

Here we choose the architecture of the sequential network for fitting
the Riesz representer.

## Usage

``` r
sequential_module(layers = 1, hidden = 20, dropout = 0.1)
```

## Arguments

- layers:

  \[numeric(1)\]  
  Number of hidden layers.

- hidden:

  \[numeric(1)\]  
  Number of hidden units.

- dropout:

  \[numeric(1)\]  
  Dropout rate.

## Value

What we get back is a function. Tell it how many inputs we have and it
gives us a torch nn_module.
