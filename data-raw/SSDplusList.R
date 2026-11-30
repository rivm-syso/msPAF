# make SSDplusList, the list of SSD datasets available to this version of the package
Gross2025 <- readRDS("data/Gross2025.RDS")
SSD2026betaOrg <- readRDS("data/SSD2026betaOrg.RDS")
SSDplusList <- list(
  Gross2025 = Gross2025,
  SSD2026betaOrg = SSD2026betaOrg
)
usethis::use_data(SSDplusList, overwrite = T)
