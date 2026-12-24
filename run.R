if (!file.exists("data/household_power_consumption.txt")) {
  stop("Extract household_power_consumption.txt into data/ (see README.md).")
}
dir.create("plots", showWarnings = FALSE)
for (script in sort(list.files("scripts", pattern = "[.]R$", full.names = TRUE))) {
  message("Running ", script)
  source(script, encoding = "UTF-8")
}
