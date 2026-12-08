# Check that torch and its backend are installed

The backend (lantern / libtorch) is installed separately via
[`torch::install_torch()`](https://torch.mlverse.org/docs/reference/install_torch.html)
and cannot load in the session that installed it, the usual cause of the
"Lantern is not loaded" error.

## Usage

``` r
check_torch_backend()
```

## Value

`TRUE`, invisibly; errors otherwise.
