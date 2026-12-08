best <- function(state, outcome) {
  data <- read.csv("outcome-of-care-measures.csv", colClasses = "character")
  if(!state %in% data$State) stop("invalid state")
  if(!outcome %in% c("heart attack", "heart failure", "pneumonia")) stop("invalid outcome")
  col <- if(outcome == "heart attack") 11 else if(outcome == "heart failure") 17 else 23
  data <- data[data$State == state, ]
  data[, col] <- suppressWarnings(as.numeric(data[, col]))
  data <- data[!is.na(data[, col]), ]
  data[order(data[, col], data$Hospital.Name), ][1, 2]
}
