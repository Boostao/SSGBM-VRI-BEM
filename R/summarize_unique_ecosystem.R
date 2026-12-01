#' Create summary data of unique ecosystem
#'
#' Generates a data of unique BGC label and habitat combinations for the Look up Table starting point
#'
#' @param vri_bem_tbl duckdb tbl object that represent the vri bem
#' @return tbl that contains the frequency of each unique ecosystem
#' @import dplyr
#' @export
summarize_unique_ecosystem <- function(vri_bem_tbl) {

  bind_rows(
    vri_bem_tbl |> filter(SDEC_1 > 0) |> group_by(BGC_ZONE, BGC_SUBZON, BGC_VRT, BGC_PHASE, BEU_MC = BEUMC_S1) |> summarise(N = n()),
    vri_bem_tbl |> filter(SDEC_2 > 0) |> group_by(BGC_ZONE, BGC_SUBZON, BGC_VRT, BGC_PHASE, BEU_MC = BEUMC_S2) |> summarise(N = n()),
    vri_bem_tbl |> filter(SDEC_3 > 0) |> group_by(BGC_ZONE, BGC_SUBZON, BGC_VRT, BGC_PHASE, BEU_MC = BEUMC_S3) |> summarise(N = n())
  ) |> 
    group_by(BGC_ZONE, BGC_SUBZON, BGC_VRT, BGC_PHASE, BEU_MC) |> 
    summarise(FREQ = sum(N))
}
