# Transform to TsparseMatrix/dgTMatrix

To implement adaption needed after Matrix ver. 1.4-2 since
`as(from, "dgTMatrix")` no longer allowed.

## Usage

``` r
As_TsparseMatrix(from, do_drop0 = TRUE, do_asUniqueT = TRUE)
```

## Arguments

- from:

  A matrix

- do_drop0:

  whether to run `drop0`

- do_asUniqueT:

  whether to run `asUniqueT` to ensure that there are no duplicate
  entries in the triplet representation

## Value

A matrix. Virtual class is `TsparseMatrix`. Class `dgTMatrix` expected.

## Details

This function is made to replace `as(from, "dgTMatrix")` and
`as(drop0(from), "dgTMatrix")` in `SSBtools` and related packages.

With the later introduction of `do_asUniqueT = TRUE` as the default, the
function also replaces `uniqTsparse(As_TsparseMatrix(x))`, using
`asUniqueT()` instead of `uniqTsparse()`, which will be deprecated in
Matrix version 1.7-7.

## Note

`Matrix:::.as.via.virtual` in development version of package `Matrix`
(date 2022-08-13) used to generate code.
