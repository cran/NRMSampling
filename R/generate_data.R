# Run this script ONCE from your package root to create data/sample_nrm.rda
# and data/sample_spatial.rda

n <- 100L

strata_levels <- c("forest", "agriculture", "grassland")

sample_nrm <- data.frame(
  plot_id   = seq_len(n),
  biomass   = round(stats::runif(n, 5, 50), 2),
  soil_loss = round(stats::runif(n, 0.1, 10), 2),
  strata    = sample(strata_levels, n, replace = TRUE),
  cluster   = sample(1:10, n, replace = TRUE),
  size      = round(stats::runif(n, 1, 100), 2),
  stringsAsFactors = FALSE
)
sample_nrm$carbon <- round(0.47 * sample_nrm$biomass, 3)

m <- 100L
sample_spatial <- data.frame(
  id        = seq_len(m),
  lon       = round(stats::runif(m, 77, 78), 5),
  lat       = round(stats::runif(m, 30, 31), 5),
  biomass   = round(stats::runif(m, 5, 50), 2),
  soil_loss = round(stats::runif(m, 0.1, 10), 2),
  strata    = sample(c("forest", "agriculture"), m, replace = TRUE),
  cluster   = sample(1:5, m, replace = TRUE),
  stringsAsFactors = FALSE
)
sample_spatial$ndvi <- round(0.02 * sample_spatial$biomass +
                             stats::rnorm(m, 0, 0.05), 3)
sample_spatial$ndvi <- pmax(0, pmin(1, sample_spatial$ndvi))

# Write to tempdir() to comply with CRAN policies; move files to data/ manually
# or call this script from your build tooling with an appropriate output path.
out_dir <- file.path(tempdir(), "NRMSampling_data")
if (!dir.exists(out_dir)) dir.create(out_dir, recursive = TRUE)

save(sample_nrm,     file = file.path(out_dir, "sample_nrm.rda"),     compress = "bzip2")
save(sample_spatial, file = file.path(out_dir, "sample_spatial.rda"),  compress = "bzip2")

message("Done. Datasets saved to ", out_dir)
message(sprintf("  sample_nrm:     %d rows x %d cols", nrow(sample_nrm),     ncol(sample_nrm)))
message(sprintf("  sample_spatial: %d rows x %d cols", nrow(sample_spatial), ncol(sample_spatial)))
