# Shared setup for testthat tests
# This file is automatically sourced before tests run

library(dplyr)
library(rvest)
library(glue)
library(stringr)
library(xml2)

# The project's functions, as in README "Quick Start"
for (f in list.files(here::here("R"), "\\.R$", full.names = TRUE)) source(f)

# The robots.txt table (data/robots_txt.csv), also from the tests' folder and
# the temporary folders the harvest tests run in
assign("ROBOTS_FILE", here::here(ROBOTS_FILE), envir = globalenv())

# A robots.txt table of the given hosts and rules (ROBOTS_FILE) for one test
local_robots <- function(host, disallow = NA, allow = NA, institution = NA, env = parent.frame()) {
  f <- withr::local_tempfile(fileext = ".csv", .local_envir = env)
  utils::write.csv(data.frame(institution, host, disallow, allow), f, row.names = FALSE, na = "")
  old <- ROBOTS_FILE
  assign("ROBOTS_FILE", f, envir = globalenv())
  withr::defer(assign("ROBOTS_FILE", old, envir = globalenv()), envir = env)
}
