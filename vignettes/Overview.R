## ----setup, include=FALSE-----------------------------------------------------
library("ClimMobTools")

## ----fetch-quiet, include=FALSE-----------------------------------------------
# The vignette needs the ClimMob server and PlackettLuce. When the server
# cannot be reached or is still preparing the export (for example on CRAN
# machines), or PlackettLuce is missing, the code is shown but not run.
# One attempt only, so the build never waits for the export
options(ClimMobTools.tries = 1)
has_pl = requireNamespace("PlackettLuce", quietly = TRUE)
# a demo key with read access to the public 'breadwheat' project
my_key = "d39a3c66-5822-4930-a9d4-50e7da041e77"
dat = tryCatch(suppressMessages(getDataCM(key = my_key,
                                          project = "breadwheat",
                                          userowner = "gosset")),
               error = function(e) NULL)
online = has_pl && is.data.frame(dat) && nrow(dat) > 0
knitr::opts_chunk$set(eval = online)

## ----fetch, message=FALSE, echo=TRUE------------------------------------------
library("ClimMobTools")
library("PlackettLuce")

# a demo key with read access to the public 'breadwheat' project;
# for your own projects use Sys.getenv("CLIMMOB_KEY")
my_key = "d39a3c66-5822-4930-a9d4-50e7da041e77"

dat = getDataCM(key = my_key,
                 project = "breadwheat",
                 userowner = "gosset")


names(dat) = gsub("firstassessment_|package_|lastassessment_|registration_", "",
                   names(dat))


## ----plrankings, message=FALSE, echo=TRUE-------------------------------------
R = rankTricot(dat, 
                items = c("item_A","item_B","item_C"), 
                input = c("overallperf_pos","overallperf_neg"))

mod = PlackettLuce(R)

summary(mod)

## ----design, message=FALSE, eval=TRUE, echo=TRUE------------------------------
set.seed(123)
design = randomise(npackages = 30,
                   itemnames = c("Var1", "Var2", "Var3", "Var4", "Var5", "Var6"),
                   ncomp = 3)

head(design)

# each variety is tested the same number of times
table(unlist(design))

