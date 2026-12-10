
suppressPackageStartupMessages({
  library(bssvd)
  library(bage)
  library(dplyr)
  library(command)
})

cmd_assign(.wmd19 = "ssvd_wmd/undesa_pd_2019_wmd_marital_status.xlsx",
           .out = "../data/WMD_E.rda")

WMD_E <- data_ssvd_wmd(.wmd19, status = "ever") |>
  mutate(version = "v2019") |>
  ssvd()

save(WMD_E, file = .out, compress = "bzip2")

