
# bssvd 0.2.0.9000

* Tidied documentation and tests

* `make_matrix_and_offset()` returns one offset for each component
  count. Element `r` is the offset for the first `r` components.
  Independent-sex results concatenate the female and male offsets
  within each count.

# bssvd 0.2.0

* Added functions `coef_hfd()`, `coef_hmd()`, and `coef_lfp()`

# bssvd 0.1.2

* Finished `data_ssvd_hfd()`
* Changed names of datasets to `oecd_lfp_dataset`and `asfr_dataset`.
* Added `hmd_statistics_subset` to `inst/extdata`
* Added `>= 0.3.4` to **poputils** dependency (to give version of
  `combine_age()` where bug for `"five"` age group fixed


# bssvd 0.1.1

* Changed default value for `n_comp` argument of `data_ssvd_hmd()`
  from 10 to 5.

# bssvd 0.1.0

* Includes functions `data_ssvd_lfp()` and `data_ssvd_hmd()`
* Added website

