# Run MERIDIAN

Launches the MERIDIAN Shiny application.

## Usage

``` r
run_app(...)
```

## Arguments

- ...:

  Options passed to
  [`golem::with_golem_options()`](https://rdrr.io/pkg/golem/man/with_golem_options.html).

## Value

A Shiny application object.

## Examples

``` r
if (interactive()) {
MERIDIAN::run_app()
}
```
