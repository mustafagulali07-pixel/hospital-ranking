rankall <- function(outcome, num = "best") {
  data <- read.csv("outcome-of-care-measures.csv", colClasses = "character")
  if(!outcome %in% c("heart attack", "heart failure", "pneumonia")) stop("invalid outcome")
  col <- if(outcome == "heart attack") 11 else if(outcome == "heart failure") 17 else 23
  data[, col] <- suppressWarnings(as.numeric(data[, col]))
  states <- sort(unique(data$State))
  result <- data.frame(hospital = character(), state = character())
  for(st in states) {
    sub <- data[data$State == st, ]
    sub <- sub[!is.na(sub[, col]), ]
    sub <- sub[order(sub[, col], sub$Hospital.Name), ]
    n <- if(num == "best") 1 else if(num == "worst") nrow(sub) else num
    hosp <- if(n > nrow(sub)) NA else sub[n, 2]
    result <- rbind(result, data.frame(hospital = hosp, state = st))
  }
  result
}
