# List of packages
packages <- c("PhotoGEA", "lattice", "readxl", "dplyr", "stringr")

# Install missing packages
new_packages <- packages[!(packages %in% installed.packages()[,"Package"])]
if(length(new_packages)) install.packages(new_packages, dependencies = TRUE)

# Load all packages
invisible(lapply(packages, library, character.only = TRUE))

cat("All packages loaded successfully!\n")
#set genera file path
setwd("C:/Users/dsani2/OneDrive - University of Illinois - Urbana/Desktop/Research_Data/Data/2025_/Aci/ACi1_07_25")
# Define the file paths as a vector
file_paths <- c(
  "C:\\Users\\dsani2\\OneDrive - University of Illinois - Urbana\\Desktop\\Research_Data\\Data\\2025_\\Aci\\ACi1_07_25\\duplicateofthisfolder\\2025-07-25-0849_enejibern5aci.xlsx",
  "C:\\Users\\dsani2\\OneDrive - University of Illinois - Urbana\\Desktop\\Research_Data\\Data\\2025_\\Aci\\ACi1_07_25\\duplicateofthisfolder\\2025-07-25-0847_enejimcgrath2aci.xlsx",
  "C:\\Users\\dsani2\\OneDrive - University of Illinois - Urbana\\Desktop\\Research_Data\\Data\\2025_\\Aci\\ACi1_07_25\\duplicateofthisfolder\\2025-07-25-0849_enejimcgath1aci.xlsx",
  "C:\\Users\\dsani2\\OneDrive - University of Illinois - Urbana\\Desktop\\Research_Data\\Data\\2025_\\Aci\\ACi1_07_25\\duplicateofthisfolder\\2025-07-25-0849_enejimcgath1aci_0.xlsx",
  "C:\\Users\\dsani2\\OneDrive - University of Illinois - Urbana\\Desktop\\Research_Data\\Data\\2025_\\Aci\\ACi1_07_25\\duplicateofthisfolder\\2025-07-25-0851_enejibern4aci.xlsx",
  "C:\\Users\\dsani2\\OneDrive - University of Illinois - Urbana\\Desktop\\Research_Data\\Data\\2025_\\Aci\\ACi1_07_25\\duplicateofthisfolder\\2025-07-25-0858_enejibern3.xlsx"
)






# Load each file, storing the result in a list
licor_exdf_list <- lapply(file_paths, function(fpath) {
  read_gasex_file(fpath, 'time')
})


for(i in seq_along(licor_exdf_list)) {
  print(sort(names(licor_exdf_list[[i]]$main_data)))
}

# Get the names of all columns that are present in all of the Licor files
columns_to_keep <- do.call(identify_common_columns, licor_exdf_list)
columns_to_keep = append(columns_to_keep, 'gsw:OK')

# Extract just these columns
licor_exdf_list <- lapply(licor_exdf_list, function(x) {
  x[ , columns_to_keep, TRUE]
})

# Use `rbind` to combine all the data
licor_data <- do.call(rbind, licor_exdf_list)


# Create a new identifier column formatted like `instrument - species - plot`

licor_data[ , 'curve_identifier'] <-
  paste(licor_data[, 'instrument'], licor_data[ , 'ring id'], licor_data[ , 'sample id'], sep = ' - ')

# Make sure the data meets basic requirements
check_response_curve_data(licor_data, 'curve_identifier', 15, 'CO2_r_sp')

#reorganize the sequence of co2 setpoints
licor_data[licor_data[, 'curve_identifier'] == 'bern6 - R20N - c', 'CO2_r_sp']

# Remove points with duplicated `CO2_r_sp` values and order by `Ci`
licor_data <- organize_response_curve_data(
  licor_data,
  'curve_identifier',
  c(8,9),
  'Ci'
)


# Plot all A-Ci curves in the data set
xyplot(
  A ~ Ci | curve_identifier,
  data = licor_data$main_data,
  type = 'b',
  pch = 16,
  auto = TRUE,
  grid = TRUE,
  xlab = paste('Intercellular CO2 concentration [', licor_data$units$Ci, ']'),
  ylab = paste('Net CO2 assimilation rate [', licor_data$units$A, ']')
)

# Plot all PhiPS2-Ci curves in the data set
xyplot(
  PhiPS2 ~ Ci | curve_identifier,
  data = licor_data$main_data,
  type = 'b',
  pch = 16,
  auto = TRUE,
  grid = TRUE,
  xlab = paste('Intercellular CO2 concentration [', licor_data$units$Ci, ']'),
  ylab = paste('Operating efficiency of photosystem II [', licor_data$units$PhiPS2, ']')
)

# Plot all gsw-Ci curves in the data set
xyplot(
  gsw ~ Ci | curve_identifier,
  data = licor_data$main_data,
  type = 'b',
  pch = 16,
  auto = TRUE,
  grid = TRUE,
  xlab = paste('Intercellular CO2 concentration [', licor_data$units$Ci, ']'),
  ylab = paste('Stomtatal conductance to H2O [', licor_data$units$gsw, ']')
)


# Make a plot to check humidity control
xyplot(
  RHcham + `Humidifier_%` + `Desiccant_%` ~ Ci | curve_identifier,
  data = licor_data$main_data,
  type = 'b',
  pch = 16,
  auto = TRUE,
  grid = TRUE,
  ylim = c(0, 100),
  xlab = paste('Intercellular CO2 concentration [', licor_data$units$Ci, ']')
)


# Make a plot to check CO2 control

xyplot(
  CO2_s + CO2_r + CO2_r_sp ~ Ci | curve_identifier,
  data = licor_data$main_data,
  type = 'b',
  pch = 16,
  auto = TRUE,
  grid = TRUE,
  xlab = paste('Intercellular CO2 concentration [', licor_data$units$Ci, ']'),
  ylab = paste0('CO2 concentration (', licor_data$units$CO2_r, ')')
)

# Make a plot to check stability criteria
xyplot(
  `A:OK` + `gsw:OK` + Stable ~ Ci | curve_identifier,
  data = licor_data$main_data,
  type = 'b',
  pch = 16,
  auto = TRUE,
  grid = TRUE,
  xlab = paste('Intercellular CO2 concentration [', licor_data$units$Ci, ']')
)

# Only keep points where stability was achieved
#licor_data <- licor_data[licor_data[, 'Stable'] == 2, , TRUE]

# Remove any curves that have fewer than three remaining points #Not always needed
#npts <- by(licor_data, licor_data[, 'curve_identifier'], nrow)
#ids_to_keep <- names(npts[npts > 2])
#licor_data <- licor_data[licor_data[, 'curve_identifier'] %in% ids_to_keep, , TRUE]

REMOVE_PONTS <- TRUE ##This remove an enitre curve; it is necessary when you observe that the curve does not ift
if (REMOVE_PONTS) {
  licor_data <- remove_points(
    licor_data,
    list(curve_identifier = 'mcgrath1 - R25N - a')
  )
  
  licor_data <- remove_points(
    licor_data,
    list(curve_identifier = "bern 5 - R20S - a")
  )
  
}

# Calculate total pressure in the Licor chamber
licor_data <- calculate_total_pressure(licor_data)

licor_data <- set_variable(
  licor_data, 'gmc', 'mol m^(-2) s^(-1) bar^(-1)',
  value = Inf
)

# Calculate Cc
licor_data <- apply_gm(licor_data)

# Calculate temperature-dependent values of C3 photosynthetic parameters
licor_data <- calculate_arrhenius(licor_data, c3_arrhenius_sharkey)


# The default optimizer uses randomness, so we will set a seed to ensure the
# results from this fit are always identical
set.seed(1234)

# Code for debugging: here we fit each curve sequentially to figure out which
# one is causing a problem
#tmp <- lapply(unique(licor_data[, 'curve_identifier']), function(cid) {
#  exdf_subset <- licor_data[licor_data[, 'curve_identifier'] == cid, , TRUE]
#  print(exdf_subset[1, 'curve_identifier'])
#  print(exdf_subset[, 'Cc'])
#  fit_c3_aci(exdf_subset, Ca_atmospheric = 420)
#})

# Fit the C3 A-Ci curves
c3_aci_results <- consolidate(by(
  licor_data,                       # The `exdf` object containing the curves
  licor_data[, 'curve_identifier'], # A factor used to split `licor_data` into chunks
  fit_c3_aci,                       # The function to apply to each chunk of `licor_data`
  Ca_atmospheric = 420              # Additional argument passed to `fit_c3_aci`
))

# Plot the C3 A-Cc fits (including limiting rates)
plot_c3_aci_fit(c3_aci_results, 'curve_identifier', 'Ci', ylim = c(-10, 80))
