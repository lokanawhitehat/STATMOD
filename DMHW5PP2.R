install.packages("tidyverse")

# Load libraries
library(tidyverse)

# Load data
er_data <- read.table("er10.txt", header=TRUE)

# View first few rows
head(er_data)
