# Check if required packages are installed
required_packages <- c("shiny", "caret", "e1071", "ggplot2", "DT")

missing_packages <- required_packages[!(required_packages %in% installed.packages()[,"Package"])]

if(length(missing_packages) > 0) {
  cat("Missing packages:", paste(missing_packages, collapse=", "), "\n")
  cat("Please install them using:\n")
  cat("install.packages(c('", paste(missing_packages, collapse="', '"), "'))\n", sep="")
} else {
  cat("All required packages are installed!\n")
  cat("You can run the app with: shiny::runApp('app.R')\n")
}
