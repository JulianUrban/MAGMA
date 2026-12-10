#' row_ordinal
#'
#' Computes descriptive statistics and effect size for ordinal data
#'
#' This function computes descriptive statistics and effect size for ordinal data.
#'
#' @param Data A data set
#' @param group A character specifying the grouping variable
#' @param variable Variables for which the effect should be estimated
#'
#' @author Julian Urban
#'
#' @importFrom stats median
#' @importFrom stats IQR
#'
#' @return A vector containing the adjusted d-ratio in dependency of
#' sample size.
#' @noRd
#'
row_ordinal<- function(Data,
                       group,
                       variable) {

  class_variables <- unique(sapply(Data[, variable], class))

  if(class_variables != "numeric" &
     class_variables != "double" &
     class_variables != "integer") {
    Data[, variable] <- sapply(Data[, variable], as.numeric)
    warning("Some ordinal variables were not specifide as numeric variables.
             These variables were recoded to compute descriptive statistics.
             Please check scale level of 'covariates_ordinal'.")
  }

  group_values <- sort(unlist(unique(Data[, group])))
  table_statistics <- lapply(variable,
                             function(var) {
                               table(unlist(Data[ , group]),
                                     unlist(Data[, var]))
                             })

  overall_stats <- sapply(c(1:length(variable)),
                          function(index) {
                            c(sum(table_statistics[[index]]),
                              stats::median(unlist(Data[, variable[index]]), na.rm = TRUE),
                              stats::IQR(unlist(Data[, variable[index]]), na.rm = TRUE)
                            )
                          })

  group_stats <- sapply(c(1:length(variable)),
                        function(index) {
                          sapply(group_values,
                                 function(gr) {
                                   c(sum(table_statistics[[index]][as.character(gr), ]),
                                     stats::median(unlist(Data[unlist(Data[, group] == gr), variable[index]]), na.rm = TRUE),
                                     stats::IQR(unlist(Data[unlist(Data[, group] == gr), variable[index]]), na.rm = TRUE)
                                   )
                                 })

                        })

  effect_sizes <- round(sapply(variable,
                               effect_ordinal,
                               Data = Data,
                               group = group),
                        digits = 2)

  if(length(variable) > 1) {
  output <- rbind(overall_stats, group_stats, effect_sizes) %>%
    t()
  } else {
    output <- t(c(overall_stats, group_stats, effect_sizes))
  }

  return(output)
}

#' effect_ordinal
#'
#' Computes descriptive statistics and effect size for ordinal data
#'
#' This function computes descriptive statistics and effect size for ordinal
#' data.
#'
#' @param Data A data set
#' @param group A character specifying the grouping variable
#' @param variable Variables for which the effect should be estimated
#'
#' @author Julian Urban
#'
#' @importFrom stats qnorm
#' @importFrom stats wilcox.test
#'
#' @return A vector or matrix containing ordinal effect sizes
#' @noRd
#'
effect_ordinal <- function(Data,
                           group,
                           variable) {

  group_values <- sort(unlist(unique(Data[, group])))

  if(length(group_values) == 2) {
    index_matrix <- matrix(data = c(1, 2),
                           ncol = 2)
  } else if(length(group_values) == 3) {
    index_matrix <- matrix(data = c(1, 1, 2, 2, 3, 3),
                           ncol = 2)
  } else if(length(group_values) == 4) {
    index_matrix <- matrix(data = c(1, 1, 1, 2, 2, 3,
                                    2, 3, 4, 3, 4, 4),
                           ncol = 2)}

  suppressWarnings({
  effects <- sapply(c(1:nrow(index_matrix)), function(row) {
    group_1 <- index_matrix[row, 1]
    group_2 <- index_matrix[row, 2]
    groups_temp <- group_values[c(group_1, group_2)]
    Data_temp <- Data[unlist(Data[, group]) %in% groups_temp, ]
    Data_temp[, variable] <- sapply(Data_temp[, variable], as.numeric)
    sapply(variable, function(var) {
      Data_eff <- Data_temp[!is.na(Data_temp[, var]), ]
      if(length(table(Data_eff[, group])) > 1) {
        p_value <- stats::wilcox.test(unlist(Data_eff[,
                                                     var]) ~ unlist(Data_eff[, group]))[["p.value"]]
        effect <- stats::qnorm(p_value/2)/sqrt(nrow(Data_eff[!is.na(Data_eff[,
                                                                               var]), ]))
        return(effect)
      } else {
        effect <- NA
        return(effect)
      }
    })
  })
  })
  d_effects <- (2 * effects) / sqrt(1 - effects ^2)

  return(d_effects)
}


#' row_nominal
#'
#' Computes descriptive statistics and effect size for nominal data
#'
#' This function computes descriptive statistics and effect size for nominal data.
#'
#' @param Data A data set
#' @param group A character specifying the grouping variable
#' @param variable Variables for which the effect should be estimated
#'
#' @author Julian Urban
#'
#' @importFrom stats median
#' @importFrom stats IQR
#'
#' @return A vector containing the adjusted d-ratio in dependency of
#' sample size.
#' @noRd
#'
row_nominal <- function(Data,
                       group,
                       variable) {

  group_values <- sort(unlist(unique(Data[, group])))
  table_statistics <- lapply(variable,
                             function(var) {
                               table(unlist(Data[ , group]),
                                     unlist(Data[, var]))
                             })

  overall_stats <- vapply(table_statistics, 
                          function(tab) {
                            counts <- colSums(tab)
                            mode_names <- names(counts)[counts > 0 & counts == max(counts)]
                            mode_value <- if(length(mode_names) == 1L) {
                              as.numeric(mode_names)
                              } else if(length(mode_names) == 2L) {
                                as.numeric(paste(mode_names, collapse = "."))
                                } else {
                                  NA
                                  }
                            c(sum(counts), mode_value, ncol(tab))
                            }, numeric(3))

  modi_check <- sapply(c(1:length(variable)),
                      function(index) {
                        sapply(group_values,
                               function(gr) {
                                 length(
                                   as.numeric(
                                     names(
                                       which(
                                         table_statistics[[index]][as.character(gr), ]
                                         == max(
                                           table_statistics[[index]][as.character(gr), ])
                                       )))
                                 )
                               })
                      })

  if(sum(modi_check > 1) != 0) {
    bimodal_variables <- which(modi_check == 2, arr.ind = TRUE)
    multimodal_variables <- which(modi_check > 2, arr.ind = TRUE)

    group_stats <- sapply(seq_along(variable),
                          function(index) {
                            tab <- table_statistics[[index]]
                            sapply(seq_along(group_values),
                                   function(gr_index) {
                                     group_label <- as.character(group_values[gr_index])
                                     counts <- tab[group_label, ]
                                     N <- sum(counts)
                                     num_cats <- length(counts)
                                     mode_names <- colnames(tab)[which(counts == max(counts))]
                                     
                                     if (any(bimodal_variables[, 2] == index &
                                             bimodal_variables[, 1] == gr_index)) {
                                       modi <- as.numeric(paste(mode_names, collapse = "."))
                                       warning(paste("Variable", variable[index], "in group", group_label,
                                                     "has two modes. Both are returned, separated by a '.'."))
                                       } else if (any(multimodal_variables[, 2] == index &
                                                      multimodal_variables[, 1] == gr_index)) {
                                         modi <- NA
                                         warning(paste("Variable", variable[index], "in group", group_label,
                                                       "has more than two modes. Returning 'NA'."))
                                         } else {
                                           modi <- as.numeric(mode_names)
                                           }
                                     c(N, modi, num_cats)
                                     })
                            })
    } else {
      group_stats <- sapply(c(1:length(variable)),
                            function(index) {
                              sapply(group_values,
                                     function(gr) {
                                       c(sum(table_statistics[[index]][as.character(gr), ]),
                                         as.numeric(
                                           names(
                                             which(
                                               table_statistics[[index]][as.character(gr), ]
                                               == max(
                                                 table_statistics[[index]][as.character(gr), ])
                                             ))),
                                         length(table_statistics[[index]][as.character(gr), ])
                                       )
                                     })
                              
                            })
  }

  effect_sizes <- round(effect_nominal(Data, group, variable), digits = 2)

  if(length(variable) > 1) {
    output <- rbind(overall_stats, group_stats, t(effect_sizes)) %>%
      t()
  } else {
    output <- t(c(overall_stats, group_stats, effect_sizes))
  }

  return(output)
}

#' effect_nominal
#'
#' Computes descriptive statistics and effect size for nominal data
#'
#' This function computes descriptive statistics and effect size for nominal
#' data.
#'
#' @param Data A data set
#' @param group A character specifying the grouping variable
#' @param variable Variables for which the effect should be estimated
#'
#' @author Julian Urban
#'
#' @importFrom stddiff stddiff.category
#'
#' @return A vector or matrix containing nominal effect sizes
#' @noRd
#'
effect_nominal <- function(Data,
                           group,
                           variable) {

  group_values <- sort(unlist(unique(Data[, group])))

  if(length(group_values) == 2) {
    index_matrix <- matrix(data = c(1, 2),
                           ncol = 2)
  } else if(length(group_values) == 3) {
    index_matrix <- matrix(data = c(1, 1, 2, 2, 3, 3),
                           ncol = 2)
  } else if(length(group_values) == 4) {
    index_matrix <- matrix(data = c(1, 1, 1, 2, 2, 3,
                                    2, 3, 4, 3, 4, 4),
                           ncol = 2)}

  effects <- sapply(c(1:nrow(index_matrix)),
                    function(row) {
                      group_1 <- index_matrix[row, 1]
                      group_2 <- index_matrix[row, 2]
                      groups_temp <- group_values[c(group_1, group_2)]
                      Data_temp <- Data[unlist(Data[, group]) %in% groups_temp, ]
                      Data_temp[, group] <- as.numeric(Data_temp[, group])
                      Data_temp[, variable] <- sapply(variable, function(var) {
                        as.numeric(Data_temp[, var])
                      })
                      sapply(variable,
                             function(var) {
                                 Data_eff <- Data_temp[!is.na(Data_temp[, var]), ]
                                 if(length(table(Data_eff[, group])) > 1) {
                                   effect <- stddiff::stddiff.category(data = Data_temp,
                                                                       gcol = which(colnames(Data_temp) == group),
                                                                       vcol= which(colnames(Data_temp) == var))[1, "stddiff"]
                                   return(effect)
                                 } else {
                                   effect <- NA
                                   return(effect)
                                 }

                             })
                    })

  return(effects)
}
