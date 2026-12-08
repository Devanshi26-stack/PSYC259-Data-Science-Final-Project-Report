# PSYC259-Data-Science-Final-Project-Report
This is part of my second-year project. It examines whether psychological attitudes about gender (for example, beliefs that men make better political leaders) predict outcomes for women across countries. The data comes from large public datasets such as the World Values Survey and the World Bank.

For this final project, I improved my code in three areas:

- Efficiency: I replaced copied code with functions, read files with `map()`, and split one long script into smaller files.
- Fidelity: I added checks that stop the code when something goes wrong, and I join datasets by country codes instead of country names.
- Reproducibility: I use relative paths with `here()`, numbered scripts, and also create codebooks

The following packages will be required to utilize this data: 
install.packages(c("here", "dplyr", "purrr", "tibble", "readxl", "writexl", "countrycode", "ggplot2", "tidyr", "knitr", "rmarkdown")) 

Thanks! 
