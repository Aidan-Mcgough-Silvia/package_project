
#' Calculate the survival rate of Titanic passengers
#'
#' Calculates the proportion of passengers who survived
#' based on the Survived column of the dataset.
#'
#' @param data A data frame containing a Survived column.
#' The column should contain 1 for survived and 0 for
#' did not survive.
#'
#' @return A numeric value representing the proportion
#' of passengers who survived.
#'
#' @export
#'
#' @examples
#' survival_rate(titanic)

survival_rate <- function(data) {

  if (!is.data.frame(data)) {
    stop("data must be a data frame.", call. = FALSE)
  }

  if (!"Survived" %in% names(data)) {
    stop("The dataset must contain a Survived column.",
         call. = FALSE)
  }

  if (!is.numeric(data$Survived)) {
    stop("Survived must be numeric.", call. = FALSE)
  }

  if (any(!is.na(data$Survived) &
          !data$Survived %in% c(0, 1))) {
    stop("Survived must contain only 0 and 1.",
         call. = FALSE)
  }

  if (all(is.na(data$Survived))) {
    stop("Survived cannot contain only missing values.",
         call. = FALSE)
  }

  mean(data$Survived, na.rm = TRUE)
}

