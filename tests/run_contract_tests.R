# Blocker assertion only: this is not scientific or lifecycle qualification.
args <- commandArgs(TRUE)
library(scworkbench)
err <- tryCatch({wb_operation_pack_validate("scwbNetworks",
  lib.loc=if(length(args))args[[1L]] else NULL);NULL},error=identity)
stopifnot(inherits(err,"error"),grepl(
  "Graph operations require existing graph source and terminal owners.",
  conditionMessage(err),fixed=TRUE))
cat("EXPECTED_CURRENT_SDK_ADMISSION_BLOCKER_REPRODUCED\n")
