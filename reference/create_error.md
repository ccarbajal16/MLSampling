# Create a custom error condition

Create a custom error condition

## Usage

``` r
create_error(message, class, call = sys.call(-1), ...)
```

## Arguments

- message:

  Error message

- class:

  Error class name

- call:

  Call expression

- ...:

  Additional named fields stored on the condition.

## Value

error condition object
