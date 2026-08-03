rm(list = ls())
library(tidyverse)
library(lubridate)
library(readxl)
library(tidyselect)
library(tidyxl)
library(skimr)
library(parsnip)
library(data.table)
library(Hmisc)
# library(qs2)
library(fs)

limsd <- path("/Volumes", "LIMS_data", "lims")
 

gp_locs <-
  fread(file.path(limsd, "searches", "searches", "gpcodes20220422.txt"), sep = "|", header = F) 


#setwd(telnet_d)



norm_cmd <- function(file) {
  sprintf("tr '\\r' '\\n' < %s", shQuote(file))
}

read_level <- function(file, level, sep="|", col_names = NULL) {
  cmd <- sprintf(
    "%s | awk -F'|' '$1==\"%s\"'",
    norm_cmd(file),
    level
  )
  
  temp1 <- 
    tryCatch(
    fread(cmd = cmd, sep = sep, fill = Inf, quote = ""),
    error = function(e) NULL
    )
  if (is.null(temp1) || nrow(temp1) == 0) {
    return(NULL)
  }
  temp1[, V1 := NULL]
  if(!is.null(col_names)) {
    n <- min(length(col_names), ncol(temp1))
    setnames(temp1, 
             old = names(temp1)[1:n],
             new = col_names[1:n])
   }
  temp1
}

# l1_names <- c("mrn", "sex", "dob", "nhsn")
# l2_names <- c("mrn", "req", "dtsr", "sno", "clin_det", "loc", "clin", "loc_code", "gmc", "ereqno")
# l3_names <- c("mrn", "req", "s1", "results", "auth", "dta", "dtp")


read_test_dict <- function(file) {
  dt <- fread(file, sep = "`", header = FALSE, fill = TRUE, quote = "")
  dt
}

td <- read_test_dict(file.path(limsd, "searches", "searches", "lsdd20241027a.txt"))

clean_names <- function(x) {
  x <- trimws(x)
  
  # replace spaces and problematic chars
  x <- gsub("[^A-Za-z0-9]+", "_", x)
  
  # remove leading/trailing underscores
  x <- gsub("^_+|_+$", "", x)
  
  # ensure not empty
  x[x == ""] <- "unnamed"
  
  # make unique
  x <- make.unique(x, sep = "_")
  
  x
}



build_test_dict <- function(dt) {
  dict <- list()
  
  for (i in seq_len(nrow(dt))) {
    row <- dt[i]
    
    set_name <- row[[1]]
    n_tests  <- as.integer(row[[4]])
    
    # test names start at column 5
    names_raw <- unlist(row[, 5:(4 + n_tests), with = FALSE])
    
    dict[[set_name]] <- clean_names(names_raw)
  }
  
  dict
}

tda <- 
  build_test_dict(td)


get_test <- function(test){
  dt3[J(test)]
}

parse_test_group <- function(dt = dt3, test, dict = lsdd1, value_col=4) {
  
  dtemp <-
    dt[J(test)] |>
    #filter(s1 == test) |>
    mutate(results = str_remove_all(results, "\\[|\\*")) |>
    separate(results, into = lsdd1[[test]], sep = "\\{", extra = "drop") 
  
}

parse_test_group2 <- function(dt = dt3, test, dict = lsdd1, value_col = "res") {
  
  cols <- dict[[test]]
  
  dtemp <- dt[s1 == test,][
    , (value_col) := gsub("\\[|\\*", "", get(value_col))
  ][
    , (cols) := tstrsplit(get(value_col), "{", fixed = TRUE)
  ][
    , (value_col) := NULL
  ]
  
  dtemp
}

maybe_add <- function(lst, name, dt) {
  if (!is.null(dt) && nrow(dt) > 0) {
    lst[[name]] <- dt
  }
  lst
}


build_dataset <- function(file, test_dict) {
  # file <- inpf_vd
  # test_dict  <- lsdd1
  
  l1_names <- c("mrn", "sex", "dob", "nhsn")
  l2_names <- c("mrn", "req", "dtsr", "sno", "clin_det", "loc", "clin", "loc_code", "gmc", "ereqno")
  l3_names <- c("mrn", "req", "s1", "res", "auth", "dta", "dtp")
  patients <- read_level(file, "1", col_names = l1_names)
  
  requests <- read_level(file, "2", col_names = l2_names)
  
  comments4 <- read_level(file, "4")
   comments5 <- read_level(file, "5")
  
  ## Level 3 once
  # lvl3 <- fread(
  #   cmd = sprintf("%s | awk -F'|' '$1==\"3\"'", norm_cmd(file)),
  #   sep = "|", fill = TRUE, quote = ""
  # )
  
  lvl3 <- read_level(file, level = "3", col_names = l3_names)
  
  ## Detect sets
  present_sets <- unique(lvl3$s1)
  valid_sets <- intersect(present_sets, names(test_dict))
  
  ## Parse results
  results <- setNames(vector("list", length(valid_sets)), valid_sets)
  # t1 <- "A1"  
  for (test in valid_sets) {
    results[[test]] <- 
      parse_test_group2(dt = lvl3, test, test_dict)
    gc()
  }
  
  ## Build final structure
  data <- list(
    patients = patients,
    requests = requests,
    results  = results
  )
  
   data <- maybe_add(data, "comments4", comments4)
   data <- maybe_add(data, "comments5", comments5)
   
  data
}


work1 <- function(in_file) {
  
   in_file1 <- 
    normalizePath(in_file, mustWork = F)
  

    
  lsdd <-
    build_test_dict(read_test_dict(file.path(limsd, "searches", "searches", "lsdd20241027a.txt")))

  l1 <-
    build_dataset(file = in_file1, test_dict = lsdd)
  

  out_file <-
    str_replace(in_file1, "^.*\\/(.+)\\.txt", "\\1.rds")

  l1 |>
    saveRDS(file = path("/Volumes", "LIMS_data", "data", "processed", out_file))
}            

# inf1 <- normalizePath("~/Library/CloudStorage/Dropbox/projects/telnet_auto/hiaa20260306.txt")

  
  work1(path("/Volumes", "LIMS_data", "data", "a1a220251004.txt"))
  
 #  w1 <- 
 #    read_rds(path("/Volumes", "LIMS_data", "data", "processed", "a1a220251004.rds"))
 # 
 # readRDS("data/processed/away_20260424.rds") |> str(max.level = 1)           

