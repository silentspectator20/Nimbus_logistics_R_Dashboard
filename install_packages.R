# Run once before launching the dashboard
pkgs <- c("shiny", "shinydashboard", "dplyr", "tidyr", "stringr", "ggplot2",
          "DT", "pROC")
new <- pkgs[!pkgs %in% rownames(installed.packages())]
if (length(new)) install.packages(new, repos = "https://cloud.r-project.org")
cat("All packages ready. Now run: shiny::runApp()\n")
