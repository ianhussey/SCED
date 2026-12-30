
library(roxygen2)
#setwd("~/git/")
#devtools::create("sced")
setwd("~/git/sced")

devtools::document()

#devtools::build_vignettes()
devtools::check(vignettes = FALSE)
#devtools::check()


#devtools::install()
# or from github, after push
devtools::install_github("ianhussey/sced")

library(sced)

?sced

detach("package:sced", unload=TRUE)
