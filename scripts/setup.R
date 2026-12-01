# Restore the R package versions recorded in renv.lock into a project library (renv/library/).
# Run once from the repository root: Rscript scripts/setup.R
# Quarto is not an R package: install it separately (https://quarto.org/docs/get-started/).
if (!requireNamespace("renv", quietly=TRUE)) install.packages("renv", repos="https://cloud.r-project.org")
renv::activate(project=".")
renv::load(project=".")
renv::restore(project=".", lockfile="renv.lock", prompt=FALSE)
message("Packages restored. Scripts in this repository now run with the locked versions.")
