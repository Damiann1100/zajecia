library(workflowr)
wflow_git_config(
  user.name = "Damiann1100",
  user.email = "nowaczykdamiann@gmail.com",
  overwrite = TRUE
)

wflow_start(directory = "C:/Users/Damian/Desktop/Zajęcia/R/Nowaczyk/workflowr",
            name = "zajecia",
            existing = TRUE)

wflow_build()

wflow_publish(c("analysis/*Rmd", "docs/*html"))

wflow_git_remote(
  "origin",
  user = "Damiann1100",
  repo = "zajecia",
  action = "set_url"
)
getwd()

wflow_publish(c("analysis/_site.yml", "analysis/cv.Rmd"), "Dodanie CV")
wflow_git_push()
wflow_build()
wflow_publish()
wflow_status()
wflow_build("analysis/cv.Rmd", republish = TRUE)

wflow_start(
  directory = "C:/Users/Damian/Desktop/Zajęcia/R/Nowaczyk/workflowr",
  name = "zajecia",
  existing = TRUE
)

wflow_publish("analysis/_site.yml", "Dodanie prezentacji")

workflowr::wflow_build()
dir.create("docs/prezentacja", recursive = TRUE, showWarnings = FALSE)
file.copy(
  from = "analysis/prezentacja/prezentacja.html",
  to = "docs/prezentacja/prezentacja.html",
  overwrite = TRUE
)

setwd("C:/Users/Damian/Desktop/Zajęcia/R/Nowaczyk/workflowr")
workflowr::wflow_build(republish = TRUE)