rankhospital <- function(state, outcome, num = "best") {
  data <- read.csv("outcome-of-care-measures.csv", colClasses = "character")
  if(!state %in% data$State) stop("invalid state")
  if(!outcome %in% c("heart attack", "heart failure", "pneumonia")) stop("invalid outcome")
  col <- if(outcome == "heart attack") 11 else if(outcome == "heart failure") 17 else 23
  data <- data[data$State == state, ]
  data[, col] <- suppressWarnings(as.numeric(data[, col]))
  data <- data[!is.na(data[, col]), ]
  data <- data[order(data[, col], data$Hospital.Name), ]
  if(num == "best") num <- 1
  if(num == "worst") num <- nrow(data)
  if(num > nrow(data)) return(NA)
  data[num, 2]
}
