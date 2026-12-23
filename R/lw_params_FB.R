#' Get length-weight parameters from FishBase
#'
#' @description
#' `lw_params_FB` extracts the *a* and *b* parameters of the length-weight
#' relationship (\eqn{W = a \times L^b}) as estimated by
#' [Froese et al. 2014](https://doi.org/10.1111/jai.12299).
#' It works with taxa identified at different taxonomic ranks.
#'
#' @details
#' For taxa identified above species level, *a* is the geometric mean and *b*
#' the arithmetic mean across all species in the group, with available
#' estimates, assuming that each species is equally likely. Their standard
#' deviations combine the uncertainty within species and the variation among
#' species:
#'
#' \deqn{SD = \sqrt{\frac{1}{n} \sum_{i=1}^{n} SD_i^2 +
#' \frac{1}{n} \sum_{i=1}^{n} (x_i - \bar{x})^2}}{
#' SD = sqrt(mean(SD_i^2) + mean((x_i - mean(x))^2))}
#'
#' where \eqn{n} is the number of species in the group, \eqn{x_i} is the
#' estimate of \eqn{log_{10}(a)}{log10(a)} or \eqn{b} for species \eqn{i},
#' \eqn{SD_i} is its standard deviation, and \eqn{\bar{x}}{mean(x)} is the mean
#' of \eqn{x_i} across species.
#'
#' Further information about the method used by FishBase to
#' obtain the species-level estimates can be found in
#' [Froese et al. 2014](https://doi.org/10.1111/jai.12299) and
#' [here](https://fishbase.se/fishonline/english/fol_fishbasegoesfishbayes.htm)
#' on FishBase.
#'
#' @inheritParams morphometric_traits_FB
#'
#' @return A data frame with the provided name(s), *a* and *b*, the standard
#' deviations of log10(*a*) and *b*, and the method used.
#'
#' @importFrom dplyr ends_with
#'
#' @inherit load_fish_taxonomy author
#'
#' @references
#' Froese R., Thorson J. T. and Reyes R. B. Jr. (2014) A Bayesian approach for
#' estimating length-weight relationships in fishes. J Appl Ichthyol, 30(1):78-85
#' <https://doi.org/10.1111/jai.12299>
#'
#' @examplesIf interactive()
#' # Length-weight parameters of fishes identified to species, genus or family level
#' species <- c("Dentex dentex", "Labrus sp.", "Scombridae spp.")
#' ranks <- c("species", "genus", "family")
#' taxa <- build_fish_taxonomy(species, ranks)
#' lw_params_FB(taxa)
#'
#' @export
lw_params_FB <- function(names,
                         FB_version = latest_release("FB")) {

  # Checks
  check_string(FB_version)
  version <- check_version("FB", FB_version)
  names <- check_names_arg(names, version = version)

  # Load taxonomy
  taxo <- load_fish_taxonomy("FB", version = version)

  # Get lw params for all species
  ab_spe <- taxo %>%
    dplyr::left_join(rfishbase::estimate(fields = c("SpecCode",
                                                    "a", "sd_log10a",
                                                    "b", "sd_b",
                                                    "Method_ab"),
                                         version = version),
                     by = "SpecCode")

  # Join
  ab <- names %>%
    dplyr::left_join(
      ab_spe %>%
        dplyr::select("Species", "a", "sd_log10a", "b", "sd_b", "Method_ab"),
      by = c("species" = "Species"))

  # LW params at higher ranks

  # Average across all species in each taxonomic group, assuming each is
  # equally likely. Many values are already estimated by FishBase at the genus
  # or family level based on body shape, so they are shared by several species.
  # They are repeated on purpose, to give every species equal weight.
  # Using FishBase's genus- or family-level estimates directly is not
  # straightforward: many genera have more than one (e.g. 260 genera in
  # December 2026), as they differ by body shape.
  # Limitation: species are not restricted to those occurring in the study area.

  for (i in c("Genus", "Family", "Order", "Class")) {
    i_low <- tolower(i)
    if (i_low %in% names$id.rank) {

      # Get mean value for each taxonomic group
      # SDs combine the uncertainty within species and the variation among species.
      ab_i <- ab_spe %>%
        dplyr::filter(!is.na(.data$a)) %>% # need to remove NAs to get correct n
        dplyr::group_by(dplyr::across(dplyr::all_of(i))) %>%
        dplyr::summarise(n = dplyr::n(),
                         a_i = 10^mean(log10(.data$a), na.rm = TRUE), # geometric mean
                         sd_log10a_i = sqrt(
                           mean(.data$sd_log10a^2, na.rm = TRUE) +
                             mean((log10(.data$a) - mean(log10(.data$a), na.rm = TRUE))^2, na.rm = TRUE)
                         ),
                         b_i = mean(.data$b, na.rm = TRUE),
                         sd_b_i = sqrt(
                           mean(.data$sd_b^2, na.rm = TRUE) +
                             mean((.data$b - mean(.data$b, na.rm = TRUE))^2, na.rm = TRUE)
                         ),
                         Method_ab_i = paste("Average parameters based on estimates for",
                                             .data$n, "species within this", i_low)) %>%
        dplyr::rename("{i_low}" := dplyr::all_of(i)) %>%
        dplyr::select(-"n")

      # Join
      ab <- ab %>%
        dplyr::left_join(ab_i, by = i_low) %>%
        dplyr::mutate(a = ifelse(.data$id.rank == i_low,
                                 .data$a_i,
                                 .data$a),
                      sd_log10a = ifelse(.data$id.rank == i_low,
                                         .data$sd_log10a_i,
                                         .data$sd_log10a),
                      b = ifelse(.data$id.rank == i_low,
                                 .data$b_i,
                                 .data$b),
                      sd_b = ifelse(.data$id.rank == i_low,
                                    .data$sd_b_i,
                                    .data$sd_b),
                      Method_ab = ifelse(.data$id.rank == i_low,
                                         .data$Method_ab_i,
                                         .data$Method_ab)) %>%
        dplyr::select(-dplyr::ends_with("_i"))
    }
  }

  # Out
  ab %>%
    dplyr::select(1, "a", "sd_log10a", "b", "sd_b", "method_ab" = "Method_ab")

}
