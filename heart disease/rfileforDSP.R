library(RMariaDB)
  getwd()
  setwd("C:/Users/SHOP WITH HOPE/Desktop/workingwithR")
  path <- "C:/ProgramData/MySQL/MySQL Server 8.0/Uploads/user.cnf"
  database <- "hospital_data"
  con <- dbConnect(RMariaDB :: MariaDB(), default.file=path,group=database)
  dbListTables(con)
  
  data <- dbReadTable(con,"hos_table")