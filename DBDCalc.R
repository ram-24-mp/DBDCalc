# For updates and bug fixes, please see the actively maintained version of DBDCalc:
# https://github.com/ram-24-mp/DBDCalc

# package start up
script_version <- "1.2"

required_packages <- c(
  "jsonlite", "readxl", "writexl", "ggplot2", "scales",
  "rstudioapi"
)
# Minimum versions required by this script.
# These are conservative compatibility floors; increase them only
# if the script begins relying on newer package functionality.
min_versions <- c(
  jsonlite   = "1.8.0",
  readxl     = "1.4.0",
  writexl    = "1.5.0",
  ggplot2    = "3.4.0",
  scales     = "1.2.0",
  rstudioapi = "0.15.0"
)
get_latest_r_version <- function() {
  
  urls <- c(
    "https://cran.r-project.org/bin/windows/base/release.htm",
    "https://cran.r-project.org/bin/macosx/",
    "https://cran.r-project.org/"
  )
  
  for (u in urls) {
    
    txt <- tryCatch(
      readLines(u, warn = FALSE),
      error = function(e) NULL
    )
    
    if (is.null(txt)) next
    
    x <- paste(txt, collapse = "\n")
    
    m <- regmatches(
      x,
      gregexpr(
        "\\bR[- ]([0-9]+\\.[0-9]+\\.[0-9]+)\\b",
        x,
        perl = TRUE
      )
    )[[1]]
    
    if (length(m) == 0) next
    
    vers <- sub("^R[- ]", "", m)
    vers <- unique(vers[nzchar(vers)])
    
    if (length(vers) == 0) next
    
    return(
      as.character(
        sort(numeric_version(vers), decreasing = TRUE)[1]
      )
    )
  }
  
  NA_character_
}


check_r_version_current <- function() {
  
  current_r <- as.character(getRversion())
  latest_r <- get_latest_r_version()
  
  if (is.na(latest_r) || !nzchar(latest_r)) {
    
    message("Could not check whether R is up to date.")
    
    return(invisible(FALSE))
  }
  
  comparison <- tryCatch(
    utils::compareVersion(current_r, latest_r),
    error = function(e) NA_integer_
  )
  
  if (is.na(comparison)) {
    
    message("Could not compare the installed R version with the latest CRAN version.")
    
    return(invisible(FALSE))
  }
  
  if (comparison < 0) {
    
    stop(
      paste0(
        "Your R version is out of date (current: ", current_r,
        ", latest: ", latest_r, ").\n\n",
        
        "Please update R using the instructions for your operating system:\n\n",
        
        "Windows:\n",
        "install.packages('installr')\n",
        "installr::updateR()\n\n",
        
        "macOS:\n",
        "Download and install the latest version from:\n",
        "https://cran.r-project.org/bin/macosx/\n\n",
        
        "Linux:\n",
        "Update R using your distribution's package manager ",
        "and the appropriate CRAN repository.\n",
        "Ubuntu instructions: https://cran.r-project.org/bin/linux/ubuntu/\n\n",
        
        "Restart R and run the script again."
      ),
      call. = FALSE
    )
  }
  
  message("R is up to date.")
  
  invisible(TRUE)
}


check_installed_version <- function(pkg, min_version) {
  
  if (!requireNamespace(pkg, quietly = TRUE)) {
    return(FALSE)
  }
  
  installed_version <- tryCatch(
    as.character(utils::packageVersion(pkg)),
    error = function(e) NA_character_
  )
  
  if (
    length(installed_version) != 1L ||
    is.na(installed_version) ||
    !nzchar(installed_version)
  ) {
    return(FALSE)
  }
  
  comparison <- tryCatch(
    utils::compareVersion(installed_version, min_version),
    error = function(e) NA_integer_
  )
  
  if (is.na(comparison)) {
    return(FALSE)
  }
  
  comparison >= 0
}


install_missing_packages <- function(pkgs) {
  
  missing <- pkgs[
    !vapply(
      pkgs,
      requireNamespace,
      logical(1),
      quietly = TRUE
    )
  ]
  
  if (length(missing) == 0L) {
    return(invisible(FALSE))
  }
  
  message(
    "The following required packages are missing and will be installed: ",
    paste(missing, collapse = ", ")
  )
  
  installation_error <- tryCatch(
    {
      utils::install.packages(
        missing,
        dependencies = TRUE,
        repos = "https://cloud.r-project.org"
      )
      
      NULL
    },
    error = function(e) e
  )
  
  # Check again after installation rather than assuming it succeeded.
  still_missing <- missing[
    !vapply(
      missing,
      requireNamespace,
      logical(1),
      quietly = TRUE
    )
  ]
  
  if (length(still_missing) > 0L) {
    
    error_message <- if (inherits(installation_error, "error")) {
      paste0(
        "\nInstallation error: ",
        conditionMessage(installation_error)
      )
    } else {
      ""
    }
    
    stop(
      paste0(
        "Installation of the following required packages was unsuccessful:\n",
        paste(still_missing, collapse = ", "),
        error_message,
        "\n\n",
        "Please install these packages manually using:\n",
        "install.packages(c(",
        paste(sprintf('"%s"', still_missing), collapse = ", "),
        "), dependencies = TRUE)\n\n",
        "Then restart R and run the script again."
      ),
      call. = FALSE
    )
  }
  
  message(
    "Successfully installed the missing packages: ",
    paste(missing, collapse = ", ")
  )
  
  invisible(TRUE)
}


check_outdated_packages <- function(version_requirements) {
  
  outdated <- names(version_requirements)[
    !vapply(
      names(version_requirements),
      function(pkg) {
        check_installed_version(
          pkg,
          version_requirements[[pkg]]
        )
      },
      logical(1)
    )
  ]
  
  if (length(outdated) > 0L) {
    
    stop(
      paste0(
        "These packages are missing or too old and must be updated:\n",
        paste(outdated, collapse = ", "),
        "\n\n",
        "Run:\n",
        "install.packages(c(",
        paste(sprintf('"%s"', outdated), collapse = ", "),
        "), dependencies = TRUE)\n\n",
        "Then restart R and run the script again."
      ),
      call. = FALSE
    )
  }
  
  invisible(TRUE)
}


check_loaded_package_versions <- function(version_requirements) {
  
  loaded_packages <- loadedNamespaces()
  
  packages_to_check <- intersect(
    names(version_requirements),
    loaded_packages
  )
  
  if (length(packages_to_check) == 0L) {
    return(invisible(TRUE))
  }
  
  loaded_versions <- vapply(
    packages_to_check,
    function(pkg) {
      
      version <- tryCatch(
        as.character(getNamespaceVersion(pkg)),
        error = function(e) NA_character_
      )
      
      if (
        length(version) != 1L ||
        is.na(version) ||
        !nzchar(version)
      ) {
        return(NA_character_)
      }
      
      version
    },
    character(1)
  )
  
  outdated_loaded <- packages_to_check[
    vapply(
      packages_to_check,
      function(pkg) {
        
        loaded_version <- loaded_versions[[pkg]]
        
        if (is.na(loaded_version) || !nzchar(loaded_version)) {
          return(TRUE)
        }
        
        comparison <- tryCatch(
          utils::compareVersion(
            loaded_version,
            version_requirements[[pkg]]
          ),
          error = function(e) NA_integer_
        )
        
        is.na(comparison) || comparison < 0
      },
      logical(1)
    )
  ]
  
  if (length(outdated_loaded) > 0L) {
    
    stop(
      paste0(
        "An outdated package namespace is already loaded in this R session:\n",
        paste(outdated_loaded, collapse = ", "),
        "\n\n",
        "Restart R before running this script.\n",
        "Do not source this script again in the same session after updating packages.\n\n",
        "Run:\n",
        "install.packages(c(",
        paste(sprintf('"%s"', outdated_loaded), collapse = ", "),
        "), dependencies = TRUE)\n\n",
        "Then restart R and run the script again."
      ),
      call. = FALSE
    )
  }
  
  invisible(TRUE)
}


load_required_packages <- function(pkgs) {
  
  for (pkg in pkgs) {
    
    suppressPackageStartupMessages(
      library(pkg, character.only = TRUE)
    )
  }
  
  invisible(TRUE)
}


check_for_script_update <- function(current_version) {
  
  latest_version <- tryCatch({
    
    x <- jsonlite::fromJSON(
      "https://api.github.com/repos/ram-24-mp/DBDCalc/releases/latest",
      simplifyVector = FALSE
    )
    
    tag <- x$tag_name
    
    # The GitHub API must provide exactly one nonempty version tag.
    if (
      !is.character(tag) ||
      length(tag) != 1L ||
      is.na(tag)
    ) {
      NA_character_
      
    } else {
      
      tag <- trimws(tag)
      tag <- sub("^[vV]", "", tag)
      
      # Accept ordinary numeric dotted versions, such as 1.2 or 1.2.3.
      if (
        !nzchar(tag) ||
        !grepl("^[0-9]+(\\.[0-9]+)*$", tag)
      ) {
        NA_character_
      } else {
        tag
      }
    }
    
  }, error = function(e) NA_character_)
  
  
  if (
    length(latest_version) != 1L ||
    is.na(latest_version) ||
    !nzchar(latest_version)
  ) {
    
    message("Could not check for script updates.")
    
    return(invisible(FALSE))
  }
  
  
  # Validate the version stored in this script as well.
  if (
    !is.character(current_version) ||
    length(current_version) != 1L ||
    is.na(current_version) ||
    !grepl("^[0-9]+(\\.[0-9]+)*$", current_version)
  ) {
    
    message(
      "Could not check for script updates: the local script version is invalid."
    )
    
    return(invisible(FALSE))
  }
  
  
  comparison <- tryCatch(
    utils::compareVersion(latest_version, current_version),
    error = function(e) NA_integer_
  )
  
  if (is.na(comparison)) {
    
    message(
      "Could not check for script updates: the version comparison failed."
    )
    
    return(invisible(FALSE))
  }
  
  
  if (comparison > 0) {
    
    message(sprintf(
      "A newer version is available: %s (current: %s)",
      latest_version,
      current_version
    ))
    
    return(invisible(TRUE))
  }
  
  message("Script is up to date.")
  
  invisible(FALSE)
}


# Startup checks and package loading

check_r_version_current()

# Do not continue if an older version of a required namespace
# is already loaded in this R session.
check_loaded_package_versions(min_versions)

# Install missing packages and verify that installation succeeded.
install_missing_packages(required_packages)

# Confirm that all required minimum package versions are installed.
check_outdated_packages(min_versions)

# Load the required packages.
load_required_packages(required_packages)

# Check whether a newer script release is available.
check_for_script_update(script_version)

# clean workspace
read_bool <- function(prompt) {
  
  if (!interactive()) {
    stop(
      "This script requires an interactive R session.",
      call. = FALSE
    )
  }
  
  repeat {
    
    answer <- readline(prompt = prompt)
    
    if (length(answer) != 1L ||
        is.na(answer) ||
        !nzchar(trimws(answer))) {
      
      stop(
        "Input was interrupted or no response was provided.",
        call. = FALSE
      )
    }
    
    answer <- tolower(trimws(answer))
    
    if (answer %in% c("true", "t", "yes", "y", "1")) {
      return(TRUE)
    }
    
    if (answer %in% c("false", "f", "no", "n", "0")) {
      return(FALSE)
    }
    
    cat("Invalid response. Please enter True or False.\n")
  }
}
to_clear <- read_bool(
  "Clear R environment? (True or False) "
)

if (to_clear) {
  rm(
    list = setdiff(
      ls(all.names = TRUE),
      "read_bool"
    )
  )
}
# --------------------------------------------------
# REMOVE OBJECTS FROM PREVIOUS DBDCalc RUNS
# --------------------------------------------------

# Preserve unrelated objects in the user's R environment,
# but remove objects belonging to a previous DBDCalc run.

dbdcalc_objects_to_reset <- c(
  "interval_thicknesses_list",
  "interval_transitions_list",
  "boundary_depths",
  "mass_dat",
  "density_dat",
  "clay_OM_dat",
  "clay_per",
  "OM_per",
  
  "interval_constant",
  "finished_dimensions",
  "dim_defaults",
  "internal_diameter",
  "internal_diameter_uncer",
  "interval_thickness",
  "surface_area",
  "surface_area_uncer",
  "core_length",
  "n_intervals_exact",
  "rounded_intervals",
  "max_intervals",
  "n_intervals",
  
  "DBD_table",
  "boundary_rows",
  "section_rows",
  "thick_valid",
  "how_many_thick",
  "transition_valid",
  "transition",
  "previous_transition",
  "thickness",
  "bounds",
  "segment_lengths",
  "segment_ratios",
  "nearest_integer",
  "ratio_tolerance",
  "intervals_per_segment",
  "t",
  "start",
  "end",
  "n_segment_intervals",
  "seg_bounds",
  "actual_thicknesses",
  
  "wet_weights",
  "mass_matrix",
  "complete_mass_rows",
  "W_input",
  "sigma_W_input",
  "D_input",
  "sigma_D_input",
  "dry_mass_input",
  "dry_mass_uncertainty_input",
  
  "constant_density",
  "density_inputs",
  "has_particle_density",
  "particle_density",
  "particle_density_uncer",
  "particle_density_source",
  "particle_density_clay_percent",
  "particle_density_OM_percent",
  "density_matrix",
  "rho_input",
  "sigma_rho_input",
  "clay_OM_matrix",
  "clay_input",
  "OM_input",
  
  "W",
  "sigma_W",
  "D",
  "sigma_D",
  "rho",
  "sigma_rho",
  "T",
  
  "new_names",
  "dbd_column",
  "dbd_uncertainty_column",
  "porosity_column",
  "porosity_uncertainty_column",
  "DBD_interval",
  "DBD_uncertainty_interval",
  "dbd_interval_values",
  "interp_values",
  "depth",
  "DBD_result",
  "core_area_result",
  "density_result",
  "porosity_result",
  "particle_density_source_value",
  "clay_percent_value",
  "OM_percent_value",
  "unresolved_rows",
  
  "destination_folder",
  "new_folder_path",
  "dir_created",
  "DBD_plot",
  "Porosity_plot",
  "particle_density_value",
  "particle_density_uncertainty_value",
  "thickness_value",
  "transitions_value",
  "constants_table",
  "i",
  "t",
  "start",
  "end",
  "new_depth_table",
  "valid_section_volumes",
  "volume_columns",
  "sediment_volume",
  "sediment_volume_uncertainty",
  "water_volume",
  "water_volume_uncertainty",
  "section_volume",
  "section_volume_uncertainty",
  "section_thickness",
  "section_thickness_uncertainty",
  "boundary_depth_est",
  "boundary_depth_uncertainty",
  "midpoint_depth",
  "midpoint_depth_uncertainty"
)

dbdcalc_existing_objects <- intersect(
  dbdcalc_objects_to_reset,
  ls(envir = .GlobalEnv, all.names = TRUE)
)

if (length(dbdcalc_existing_objects) > 0L) {
  rm(
    list = dbdcalc_existing_objects,
    envir = .GlobalEnv
  )
}

rm(
  dbdcalc_objects_to_reset,
  dbdcalc_existing_objects
)
interval_thicknesses_list <- NULL
interval_transitions_list <- NULL
boundary_depths <- NULL
mass_dat <- NULL
density_dat <- NULL
clay_OM_dat <- NULL
clay_per <- NA_real_
OM_per <- NA_real_
particle_density = NULL
particle_density_uncer = NULL

#helpers
read_console_input <- function(prompt) {
  
  if (!interactive()) {
    stop(
      "This script requires an interactive R session.",
      call. = FALSE
    )
  }
  
  answer <- readline(prompt = prompt)
  
  if (length(answer) != 1L ||
      is.na(answer) ||
      !nzchar(trimws(answer))) {
    
    stop(
      "Input was interrupted or no response was provided.",
      call. = FALSE
    )
  }
  
  trimws(answer)
}
#plot helper
dynamic_scale <- function(
    table,
    column_name,
    n_breaks = 10,
    axis = "x",
    reverse = FALSE
) {
  
  if (!column_name %in% colnames(table)) {
    stop(
      paste("Column not found:", column_name),
      call. = FALSE
    )
  }
  
  if (!is.numeric(n_breaks) ||
      length(n_breaks) != 1L ||
      !is.finite(n_breaks) ||
      n_breaks < 1 ||
      n_breaks != floor(n_breaks)) {
    
    stop(
      "n_breaks must be a positive integer.",
      call. = FALSE
    )
  }
  
  if (!axis %in% c("x", "y", "base")) {
    stop(
      "axis must be 'x', 'y', or 'base'.",
      call. = FALSE
    )
  }
  
  col_data <- table[[column_name]]
  
  if (!is.numeric(col_data)) {
    stop(
      paste("Column must be numeric:", column_name),
      call. = FALSE
    )
  }
  
  # Remove NA and non-finite values.
  col_data <- col_data[is.finite(col_data)]
  
  if (length(col_data) == 0L) {
    stop(
      paste("No finite values found in column:", column_name),
      call. = FALSE
    )
  }
  
  data_range <- range(col_data)
  
  # Expand constant-valued columns so that the plot has
  # a meaningful range and readable tick labels.
  if (data_range[1L] == data_range[2L]) {
    
    constant_value <- data_range[1L]
    
    padding <- if (constant_value == 0) {
      0.1
    } else {
      abs(constant_value) * 0.05
    }
    
    data_range <- c(
      constant_value - padding,
      constant_value + padding
    )
  }
  
  # Generate readable breaks.
  brks <- scales::breaks_pretty(
    n = n_breaks
  )(data_range)
  
  brks <- sort(
    unique(
      brks[is.finite(brks)]
    )
  )
  
  # Guarantee at least two distinct breaks.
  if (length(brks) < 2L) {
    
    brks <- seq(
      from = data_range[1L],
      to = data_range[2L],
      length.out = 3L
    )
  }
  
  diffs <- diff(brks)
  diffs <- diffs[diffs > 0]
  
  if (length(diffs) == 0L) {
    stop(
      paste("Could not generate valid breaks for:", column_name),
      call. = FALSE
    )
  }
  
  # Use an accuracy fine enough to distinguish adjacent breaks.
  accuracy <- min(diffs) / 2
  
  if (axis == "base") {
    
    if (reverse) {
      brks <- rev(brks)
    }
    
    return(
      list(
        breaks = brks,
        accuracy = accuracy
      )
    )
  }
  
  if (axis == "x") {
    
    return(
      ggplot2::scale_x_continuous(
        breaks = brks,
        labels = scales::label_number(
          accuracy = accuracy
        ),
        trans = if (reverse) "reverse" else "identity"
      )
    )
  }
  
  ggplot2::scale_y_continuous(
    breaks = brks,
    labels = scales::label_number(
      accuracy = accuracy
    ),
    trans = if (reverse) "reverse" else "identity"
  )
}
# Boolean input
# read_bool() is defined above and preserved during environment clearing.

# Excel import helper
read_excel_aligned <- function(
    path,
    ...,
    na = c("", "NA")
) {
  
  readxl::read_excel(
    path = path,
    ...,
    na = na
  )
}

# Positive numeric input
read_positive_number <- function(prompt) {
  
  repeat {
    
    x <- suppressWarnings(
      as.numeric(read_console_input(prompt))
    )
    
    if (length(x) == 1L &&
        is.finite(x) &&
        x > 0) {
      
      return(x)
    }
    
    cat("Enter a finite positive number.\n")
  }
}


# Nonnegative numeric input
read_nonnegative_number <- function(prompt) {
  
  repeat {
    
    x <- suppressWarnings(
      as.numeric(read_console_input(prompt))
    )
    
    if (length(x) == 1L &&
        is.finite(x) &&
        x >= 0) {
      
      return(x)
    }
    
    cat("Enter a finite non-negative number.\n")
  }
}


# Percentage input, including valid zero values
read_percentage <- function(prompt) {
  
  repeat {
    
    x <- suppressWarnings(
      as.numeric(read_console_input(prompt))
    )
    
    if (length(x) == 1L &&
        is.finite(x) &&
        x >= 0 &&
        x <= 100) {
      
      return(x)
    }
    
    cat("Enter a percentage from 0 to 100, inclusive.\n")
  }
}
calculate_core_area <- function(diameter, diameter_uncertainty) {
  
  area <- pi * (diameter / 2)^2
  
  area_uncertainty <-
    pi * diameter * diameter_uncertainty / 2
  
  if (!is.finite(area) ||
      area <= 0 ||
      !is.finite(area_uncertainty) ||
      area_uncertainty < 0) {
    
    stop(
      "The calculated core surface area or its uncertainty is invalid.",
      call. = FALSE
    )
  }
  
  list(
    surface_area = area,
    surface_area_uncertainty = area_uncertainty
  )
}
#particle density helper
# --------------------------------------------------
# CONSTANT PARTICLE-DENSITY INPUTS
# --------------------------------------------------

get_particle_density_inputs <- function() {
  
  clay_per <- NA_real_
  OM_per <- NA_real_
  
  has_particle_density <- read_bool(
    "Do you have a measured particle density? (True or False) "
  )
  
  if (has_particle_density) {
    
    density_source <- "Measured particle density"
    
    particle_density <- read_positive_number(
      "Enter Particle Density (g/cm^3): "
    )
    
    particle_density_uncer <- read_nonnegative_number(
      "Enter Particle Density Uncertainty (g/cm^3): "
    )
    
  } else {
    
    has_clay <- read_bool(
      "Do you have a weight percent clay and organic matter? (True or False) "
    )
    
    if (has_clay) {
      
      density_source <- "Clay/OM equation"
      
      clay_per <- read_percentage(
        "Enter Clay Percentage (%): "
      )
      
      OM_per <- read_percentage(
        "Enter OM Percentage (%): "
      )
      
      if (clay_per + OM_per > 100) {
        stop(
          "Clay and organic-matter percentages cannot sum to more than 100%.",
          call. = FALSE
        )
      }
      
      particle_density <- 2.652 +
        0.216 * (clay_per / 100) -
        2.237 * (OM_per / 100)
      
      particle_density_uncer <- 0.041
      
      if (!is.finite(particle_density) ||
          particle_density <= 0) {
        
        stop(
          "The clay/OM equation produced an invalid particle density.",
          call. = FALSE
        )
      }
      
    } else {
      
      density_source <- "Default particle density"
      
      particle_density <- 2.65
      particle_density_uncer <- 0.1
      
      message(
        "Default particle density used: 2.65 g/cm^3"
      )
    }
  }
  
  list(
    constant_density = TRUE,
    particle_density = particle_density,
    particle_density_uncer = particle_density_uncer,
    density_source = density_source,
    clay_per = clay_per,
    OM_per = OM_per
  )
}
# Read a numeric Excel file containing one row per sediment interval.
# Read a numeric Excel file containing one row per sediment interval.
read_interval_numeric_file <- function(
    prompt,
    expected_rows,
    expected_columns,
    description
) {
  
  # Validate import specifications.
  
  if (length(expected_rows) != 1L ||
      !is.numeric(expected_rows) ||
      !is.finite(expected_rows) ||
      expected_rows < 1 ||
      expected_rows != floor(expected_rows)) {
    
    stop(
      "expected_rows must be a positive integer.",
      call. = FALSE
    )
  }
  
  if (length(expected_columns) != 1L ||
      !is.numeric(expected_columns) ||
      !is.finite(expected_columns) ||
      expected_columns < 1 ||
      expected_columns != floor(expected_columns)) {
    
    stop(
      "expected_columns must be a positive integer.",
      call. = FALSE
    )
  }
  
  if (!is.character(description) ||
      length(description) != 1L ||
      is.na(description) ||
      !nzchar(trimws(description))) {
    
    stop(
      "A valid file description must be provided.",
      call. = FALSE
    )
  }
  
  cat(prompt, "\n")
  
  selected_file <- tryCatch(
    file.choose(),
    error = function(e) ""
  )
  
  if (length(selected_file) != 1L ||
      is.na(selected_file) ||
      !nzchar(selected_file) ||
      !file.exists(selected_file)) {
    
    stop(
      paste0("No valid ", description, " file was selected."),
      call. = FALSE
    )
  }
  
  # Import all data cells as text.
  # This allows intentional missing values to be distinguished
  # from cells containing text that cannot be converted to numbers.
  
  dat <- tryCatch(
    read_excel_aligned(
      selected_file,
      col_names = TRUE,
      col_types = "text",
      .name_repair = "unique_quiet"
    ),
    error = function(e) {
      stop(
        paste0(
          "Could not read the ",
          description,
          " file: ",
          conditionMessage(e)
        ),
        call. = FALSE
      )
    }
  )
  
  # Validate dimensions.
  
  if (ncol(dat) != expected_columns ||
      nrow(dat) != expected_rows) {
    
    stop(
      paste0(
        description,
        " file must contain exactly ",
        expected_columns,
        " columns and ",
        expected_rows,
        " rows. Found ",
        ncol(dat),
        " columns and ",
        nrow(dat),
        " rows."
      ),
      call. = FALSE
    )
  }
  
  # Convert the imported character data into a matrix.
  
  raw_matrix <- as.matrix(dat)
  
  # Remove surrounding whitespace.
  
  raw_matrix[] <- trimws(raw_matrix)
  
  # Treat empty or whitespace-only cells as missing.
  
  empty_cells <- !is.na(raw_matrix) &
    raw_matrix == ""
  
  raw_matrix[empty_cells] <- NA_character_
  
  # Convert each column to numeric while identifying
  # cells containing invalid non-numeric text.
  
  dat_matrix <- matrix(
    NA_real_,
    nrow = nrow(raw_matrix),
    ncol = ncol(raw_matrix),
    dimnames = dimnames(raw_matrix)
  )
  
  invalid_cells <- character(0)
  
  for (j in seq_len(ncol(raw_matrix))) {
    
    original_values <- raw_matrix[, j]
    
    converted_values <- suppressWarnings(
      as.numeric(original_values)
    )
    
    # A nonmissing original value that becomes NA is invalid.
    # NaN is handled separately below.
    
    bad <- !is.na(original_values) &
      is.na(converted_values) &
      !is.nan(converted_values)
    
    if (any(bad)) {
      
      invalid_cells <- c(
        invalid_cells,
        paste0(
          "Excel row ",
          which(bad) + 1L,
          ", column ",
          j
        )
      )
    }
    
    dat_matrix[, j] <- converted_values
  }
  
  if (length(invalid_cells) > 0L) {
    
    stop(
      paste0(
        "The ",
        description,
        " file contains cells that are not valid numbers: ",
        paste(invalid_cells, collapse = "; "),
        ". Correct those cells or enter NA for intentionally missing intervals."
      ),
      call. = FALSE
    )
  }
  
  # NaN is not an acceptable substitute for an intentionally
  # missing interval. Missing intervals must be represented by NA.
  
  if (any(is.nan(dat_matrix))) {
    
    stop(
      paste0(
        "The ",
        description,
        " file contains NaN values. ",
        "Use NA for intentionally missing intervals."
      ),
      call. = FALSE
    )
  }
  
  # Reject infinite values.
  
  if (any(is.infinite(dat_matrix), na.rm = TRUE)) {
    
    stop(
      paste0(
        "The ",
        description,
        " file contains infinite values."
      ),
      call. = FALSE
    )
  }
  
  # A row must be entirely populated or entirely missing.
  
  partial_rows <- apply(
    is.na(dat_matrix),
    1L,
    function(x) any(x) && !all(x)
  )
  
  if (any(partial_rows)) {
    
    stop(
      paste0(
        "The ",
        description,
        " file contains partially missing rows. ",
        "For a missing interval, enter NA in every column of that row. ",
        "Problem rows: ",
        paste(which(partial_rows), collapse = ", "),
        "."
      ),
      call. = FALSE
    )
  }
  
  # Return a numeric data frame, preserving the original column names.
  
  dat <- as.data.frame(
    dat_matrix,
    check.names = FALSE
  )
  
  dat
}
# --------------------------------------------------
# MASS DATA IMPORT AND VALIDATION
# --------------------------------------------------

read_mass_data <- function(
    expected_rows,
    wet_weights
) {
  
  if (length(wet_weights) != 1L ||
      !is.logical(wet_weights) ||
      is.na(wet_weights)) {
    
    stop(
      "wet_weights must be a single TRUE or FALSE value.",
      call. = FALSE
    )
  }
  
  if (isTRUE(wet_weights)) {
    
    mass_dat <- read_interval_numeric_file(
      prompt = "Select wet/dry sediment mass data",
      expected_rows = expected_rows,
      expected_columns = 4L,
      description = "Wet/dry mass"
    )
    
  } else {
    
    mass_dat <- read_interval_numeric_file(
      prompt = "Select dry sediment mass data",
      expected_rows = expected_rows,
      expected_columns = 2L,
      description = "Dry mass"
    )
  }
  
  mass_matrix <- as.matrix(mass_dat)
  
  # The file-import helper has already rejected partially
  # missing rows. Therefore, each row is either complete
  # or entirely missing.
  complete_mass_rows <- rowSums(
    !is.na(mass_matrix)
  ) > 0L
  
  if (!any(complete_mass_rows)) {
    
    stop(
      paste0(
        "The selected mass file contains no measured ",
        "sediment intervals. At least one complete ",
        "measurement row is required."
      ),
      call. = FALSE
    )
  }
  
  complete_mass_data <- mass_matrix[
    complete_mass_rows,
    ,
    drop = FALSE
  ]
  
  if (isTRUE(wet_weights)) {
    
    W_input <- complete_mass_data[, 1L]
    sigma_W_input <- complete_mass_data[, 2L]
    
    D_input <- complete_mass_data[, 3L]
    sigma_D_input <- complete_mass_data[, 4L]
    
    if (any(!is.finite(W_input)) ||
        any(!is.finite(sigma_W_input)) ||
        any(!is.finite(D_input)) ||
        any(!is.finite(sigma_D_input)) ||
        any(W_input <= 0) ||
        any(D_input <= 0) ||
        any(sigma_W_input < 0) ||
        any(sigma_D_input < 0) ||
        any(W_input < D_input)) {
      
      stop(
        paste0(
          "Invalid wet/dry mass data. Complete intervals must have ",
          "finite positive wet and dry weights, finite non-negative ",
          "uncertainties, and wet weight greater than or equal to dry weight."
        ),
        call. = FALSE
      )
    }
    
  } else {
    
    dry_mass_input <- complete_mass_data[, 1L]
    dry_mass_uncertainty_input <- complete_mass_data[, 2L]
    
    if (any(!is.finite(dry_mass_input)) ||
        any(!is.finite(dry_mass_uncertainty_input)) ||
        any(dry_mass_input <= 0) ||
        any(dry_mass_uncertainty_input < 0)) {
      
      stop(
        paste0(
          "Invalid dry-mass data. Complete intervals must have ",
          "finite positive dry weights and finite non-negative uncertainties."
        ),
        call. = FALSE
      )
    }
  }
  
  # Return the complete data frame, including entirely
  # missing rows, so its interval positions remain aligned
  # with section_rows.
  mass_dat
}
# dbd and porosity validator
validate_dbd_porosity <- function(DBD_table, section_rows) {
  
  checks <- list(
    "Dry Bulk Density (g/cm^3)" = function(x) {
      x <= 0
    },
    "Dry Bulk Density Uncertainty (g/cm^3)" = function(x) {
      x < 0
    },
    "Porosity" = function(x) {
      x < 0 | x > 1
    },
    "Porosity Uncertainty" = function(x) {
      x < 0
    }
  )
  
  for (column in names(checks)) {
    
    if (!column %in% names(DBD_table)) {
      
      stop(
        paste("Missing required calculation column:", column),
        call. = FALSE
      )
    }
    
    values <- DBD_table[[column]][section_rows]
    
    invalid <- is.nan(values) |
      (!is.na(values) & !is.finite(values)) |
      checks[[column]](values)
    
    if (any(invalid, na.rm=TRUE)) {
      
      stop(
        paste0(
          "Invalid values detected in column: ",
          column
        ),
        call. = FALSE
      )
    }
  }
  
  invisible(TRUE)
}
# --------------------------------------------------
# VARIABLE PARTICLE-DENSITY IMPORT AND VALIDATION
# --------------------------------------------------

read_variable_particle_density <- function(
    DBD_table,
    section_rows,
    purpose = "porosity calculation"
) {
  
  # Start with explicitly empty import objects.
  density_dat <- NULL
  clay_OM_dat <- NULL
  
  # Ask which variable-density source is available.
  has_particle_density <- read_bool(
    "Do you have measured particle densities? (True or False) "
  )
  
  # --------------------------------------------------
  # PATHWAY 1: MEASURED PARTICLE DENSITIES
  # --------------------------------------------------
  
  if (has_particle_density) {
    
    density_dat <- read_interval_numeric_file(
      prompt = "Select particle-density data",
      expected_rows = length(section_rows),
      expected_columns = 2L,
      description = "Particle-density"
    )
    
    density_matrix <- as.matrix(density_dat)
    
    # Every interval must have both a density and an
    # associated uncertainty.
    if (anyNA(density_matrix)) {
      
      stop(
        paste0(
          "Particle density and its uncertainty must be available ",
          "for every sediment interval when using the variable ",
          "particle-density pathway for the ",
          purpose,
          "."
        ),
        call. = FALSE
      )
    }
    
    rho_input <- density_matrix[, 1L]
    sigma_rho_input <- density_matrix[, 2L]
    
    # Density must be strictly positive.
    # Density uncertainty may be zero, but not negative.
    if (any(!is.finite(rho_input)) ||
        any(!is.finite(sigma_rho_input)) ||
        any(rho_input <= 0) ||
        any(sigma_rho_input < 0)) {
      
      stop(
        paste0(
          "Particle densities must be finite and positive; ",
          "their uncertainties must be finite and non-negative."
        ),
        call. = FALSE
      )
    }
    
    # Initialize the output columns, leaving boundary rows NA.
    DBD_table[["Particle Density (g/cm^3)"]] <- NA_real_
    
    DBD_table[["Particle Density Uncertainty (g/cm^3)"]] <-
      NA_real_
    
    # Assign values to sediment-interval rows only.
    DBD_table[
      section_rows,
      "Particle Density (g/cm^3)"
    ] <- rho_input
    
    DBD_table[
      section_rows,
      "Particle Density Uncertainty (g/cm^3)"
    ] <- sigma_rho_input
    
    density_source <- "Measured particle density"
    
  } else {
    
    # --------------------------------------------------
    # PATHWAY 2: CLAY / ORGANIC-MATTER ESTIMATION
    # --------------------------------------------------
    
    clay_OM_dat <- read_interval_numeric_file(
      prompt = "Select clay and organic-matter data",
      expected_rows = length(section_rows),
      expected_columns = 2L,
      description = "Clay/organic-matter"
    )
    
    clay_OM_matrix <- as.matrix(clay_OM_dat)
    
    # Both percentages must be available for every interval.
    if (anyNA(clay_OM_matrix)) {
      
      stop(
        paste0(
          "Clay and organic-matter percentages must be available ",
          "for every sediment interval when using the variable ",
          "particle-density pathway for the ",
          purpose,
          "."
        ),
        call. = FALSE
      )
    }
    
    clay_input <- clay_OM_matrix[, 1L]
    OM_input <- clay_OM_matrix[, 2L]
    
    # Validate each percentage independently, then validate
    # their combined percentage.
    if (any(!is.finite(clay_input)) ||
        any(!is.finite(OM_input)) ||
        any(clay_input < 0 | clay_input > 100) ||
        any(OM_input < 0 | OM_input > 100) ||
        any(clay_input + OM_input > 100)) {
      
      stop(
        paste0(
          "Clay and organic-matter percentages must be finite ",
          "values between 0 and 100, inclusive, and their sum ",
          "cannot exceed 100%."
        ),
        call. = FALSE
      )
    }
    
    # Calculate particle density using the existing equation.
    rho_input <- 2.652 +
      0.216 * (clay_input / 100) -
      2.237 * (OM_input / 100)
    
    # Check the calculated densities before assigning them.
    if (any(!is.finite(rho_input)) ||
        any(rho_input <= 0)) {
      
      stop(
        paste0(
          "The clay/OM equation produced a non-positive or ",
          "non-finite particle density."
        ),
        call. = FALSE
      )
    }
    
    # Initialize the output columns, leaving boundary rows NA.
    DBD_table[["Clay Weight Percent (%)"]] <- NA_real_
    
    DBD_table[["OM Weight Percent (%)"]] <- NA_real_
    
    DBD_table[["Particle Density (g/cm^3)"]] <- NA_real_
    
    DBD_table[["Particle Density Uncertainty (g/cm^3)"]] <-
      NA_real_
    
    # Assign the input percentages.
    DBD_table[
      section_rows,
      "Clay Weight Percent (%)"
    ] <- clay_input
    
    DBD_table[
      section_rows,
      "OM Weight Percent (%)"
    ] <- OM_input
    
    # Assign calculated particle density.
    DBD_table[
      section_rows,
      "Particle Density (g/cm^3)"
    ] <- rho_input
    
    # Retain the existing equation uncertainty.
    DBD_table[
      section_rows,
      "Particle Density Uncertainty (g/cm^3)"
    ] <- 0.041
    
    density_source <- "Clay/OM equation"
  }
  
  # Return all objects needed by the remainder of the script.
  return(
    list(
      DBD_table = DBD_table,
      density_dat = density_dat,
      clay_OM_dat = clay_OM_dat,
      density_source = density_source
    )
  )
}
# --------------------------------------------------
# POROSITY CALCULATION
# --------------------------------------------------

calculate_porosity <- function(
    dbd,
    dbd_uncertainty,
    rho,
    rho_uncertainty
) {
  
  if (length(dbd) != length(dbd_uncertainty) ||
      length(dbd) != length(rho) ||
      length(dbd) != length(rho_uncertainty)) {
    
    stop(
      "DBD, uncertainty, and particle-density vectors must have identical lengths.",
      call. = FALSE
    )
  }
  
  if (any(!is.finite(rho)) ||
      any(rho <= 0) ||
      any(!is.finite(rho_uncertainty)) ||
      any(rho_uncertainty < 0)) {
    
    stop(
      "Particle densities must be finite and positive, with finite non-negative uncertainties.",
      call. = FALSE
    )
  }
  
  if (any(is.nan(dbd)) ||
      any(!is.na(dbd) & dbd < 0) ||
      any(!is.na(dbd) & !is.finite(dbd)) ||
      any(is.nan(dbd_uncertainty)) ||
      any(!is.na(dbd_uncertainty) &
          (!is.finite(dbd_uncertainty) | dbd_uncertainty < 0))) {
    
    stop(
      "DBD values and uncertainties must be finite, non-negative where applicable, or NA.",
      call. = FALSE
    )
  }
  
  porosity <- 1 - dbd / rho
  
  porosity_uncertainty <- sqrt(
    (dbd_uncertainty / rho)^2 +
      (dbd * rho_uncertainty / rho^2)^2
  )
  
  list(
    porosity = porosity,
    uncertainty = porosity_uncertainty
  )
}
# --------------------------------------------------
# PARTICLE-DENSITY VECTOR SELECTION
# --------------------------------------------------

get_particle_density_vectors <- function(
    DBD_table,
    section_rows,
    constant_density,
    particle_density,
    particle_density_uncer
) {
  
  if (length(constant_density) != 1L ||
      !is.logical(constant_density) ||
      is.na(constant_density)) {
    
    stop(
      "constant_density must be a single TRUE or FALSE value.",
      call. = FALSE
    )
  }
  
  if (length(section_rows) == 0L ||
      !is.numeric(section_rows) ||
      any(!is.finite(section_rows)) ||
      any(section_rows != floor(section_rows)) ||
      any(section_rows < 1L) ||
      anyDuplicated(section_rows) > 0L ||
      any(section_rows > nrow(DBD_table))) {
    
    stop(
      "Invalid sediment-interval row indices supplied for particle-density selection.",
      call. = FALSE
    )
  }
  
  section_rows <- as.integer(section_rows)
  
  if (isTRUE(constant_density)) {
    
    if (length(particle_density) != 1L ||
        !is.finite(particle_density) ||
        particle_density <= 0 ||
        length(particle_density_uncer) != 1L ||
        !is.finite(particle_density_uncer) ||
        particle_density_uncer < 0) {
      
      stop(
        "Constant particle density or its uncertainty is invalid.",
        call. = FALSE
      )
    }
    
    rho <- rep(
      particle_density,
      length(section_rows)
    )
    
    rho_uncertainty <- rep(
      particle_density_uncer,
      length(section_rows)
    )
    
  } else {
    
    required_columns <- c(
      "Particle Density (g/cm^3)",
      "Particle Density Uncertainty (g/cm^3)"
    )
    
    if (!all(required_columns %in% names(DBD_table))) {
      
      stop(
        "The DBD table is missing the variable particle-density columns.",
        call. = FALSE
      )
    }
    
    rho <- DBD_table[
      section_rows,
      "Particle Density (g/cm^3)"
    ]
    
    rho_uncertainty <- DBD_table[
      section_rows,
      "Particle Density Uncertainty (g/cm^3)"
    ]
  }
  
  if (length(rho) != length(section_rows) ||
      length(rho_uncertainty) != length(section_rows) ||
      any(!is.finite(rho)) ||
      any(rho <= 0) ||
      any(!is.finite(rho_uncertainty)) ||
      any(rho_uncertainty < 0)) {
    
    stop(
      "Particle-density values or uncertainties are invalid or incomplete.",
      call. = FALSE
    )
  }
  
  list(
    rho = rho,
    rho_uncertainty = rho_uncertainty
  )
}
# --------------------------------------------------
# INTERPOLATION OF MISSING DBD AND POROSITY VALUES
# --------------------------------------------------

# Interpolate missing values using the nearest original
# measured values above and below the missing depth.
#
# Uncertainties are propagated assuming independent
# endpoint measurements.

interpolate_with_uncertainty <- function(
    value,
    uncertainty,
    depth
) {
  
  if (length(value) != length(uncertainty) ||
      length(value) != length(depth)) {
    
    stop(
      "Value, uncertainty, and depth vectors must have identical lengths.",
      call. = FALSE
    )
  }
  
  if (length(value) < 2L ||
      any(!is.finite(depth)) ||
      any(diff(depth) <= 0)) {
    
    stop(
      "Interpolation depths must be finite, unique, and strictly increasing.",
      call. = FALSE
    )
  }
  
  if (any(is.nan(value)) ||
      any(!is.na(value) & !is.finite(value))) {
    
    stop(
      "Measured interpolation values must be finite or NA.",
      call. = FALSE
    )
  }
  
  if (any(is.nan(uncertainty)) ||
      any(!is.na(uncertainty) &
          (!is.finite(uncertainty) | uncertainty < 0))) {
    
    stop(
      "Measured interpolation uncertainties must be finite, non-negative, or NA.",
      call. = FALSE
    )
  }
  
  # Preserve the original measured endpoints.
  known_indices <- which(!is.na(value))
  
  if (length(known_indices) < 2L) {
    
    warning(
      "Fewer than two measured values are available; interpolation was not possible.",
      call. = FALSE
    )
    
    return(list(
      value = value,
      uncertainty = uncertainty
    ))
  }
  
  missing_indices <- which(is.na(value))
  
  for (i in missing_indices) {
    
    left_candidates <- known_indices[
      known_indices < i
    ]
    
    right_candidates <- known_indices[
      known_indices > i
    ]
    
    # Do not extrapolate.
    if (length(left_candidates) == 0L ||
        length(right_candidates) == 0L) {
      
      next
    }
    
    j <- max(left_candidates)
    k <- min(right_candidates)
    
    fraction <- (depth[i] - depth[j]) /
      (depth[k] - depth[j])
    
    if (!is.finite(fraction) ||
        fraction < 0 ||
        fraction > 1) {
      
      stop(
        "Invalid interpolation fraction encountered.",
        call. = FALSE
      )
    }
    
    value[i] <- (1 - fraction) * value[j] +
      fraction * value[k]
    
    if (is.finite(uncertainty[j]) &&
        is.finite(uncertainty[k])) {
      
      uncertainty[i] <- sqrt(
        (1 - fraction)^2 * uncertainty[j]^2 +
          fraction^2 * uncertainty[k]^2
      )
      
    } else {
      
      uncertainty[i] <- NA_real_
      
    }
  }
  
  list(
    value = value,
    uncertainty = uncertainty
  )
}
# save helper
format_constant_value <- function(x) {
  if (is.null(x) || length(x) == 0L) {
    return("Not applicable")
  }
  
  if (length(x) == 1L && is.na(x)) {
    return("Not available")
  }
  
  if (is.numeric(x)) {
    return(paste(
      format(x, digits = 10, scientific = FALSE, trim = TRUE),
      collapse = "; "
    ))
  }
  
  paste(as.character(x), collapse = "; ")
}
dbd_column <- "Dry Bulk Density (g/cm^3)"

dbd_uncertainty_column <-
  "Dry Bulk Density Uncertainty (g/cm^3)"

porosity_column <- "Porosity"

porosity_uncertainty_column <-
  "Porosity Uncertainty"
interval_constant <- read_bool(
  "Is your interval thickness constant (True or False) "
)

# Core dimensions, in cm
if (interval_constant == TRUE) {
  
  finished_dimensions <- FALSE
  
  while (!finished_dimensions) {
    
    print("Diameter 10.0 +/- 0.1 cm, Interval Thickness 1 cm")
    
    dim_defaults <- read_bool(
      "Accept Core Dimension Defaults (True or False) "
    )
    
    if (dim_defaults == TRUE) {
      
      internal_diameter <- 10.0
      internal_diameter_uncer <- 0.1
      interval_thickness <- 1
      
    } else {
        
      internal_diameter <- read_positive_number(
        "Enter Diameter (default 10.0): "
      )
      
      internal_diameter_uncer <- read_nonnegative_number(
        "Enter Diameter Uncertainty (default 0.1): "
      )
      
      interval_thickness <- read_positive_number(
        "Enter Interval Thickness (default 1): "
      )    
      }
    
    # Calculate surface area and its uncertainty.
    core_area_result <- calculate_core_area(
      diameter = internal_diameter,
      diameter_uncertainty = internal_diameter_uncer
    )
    
    surface_area <- core_area_result$surface_area
    
    surface_area_uncer <-
      core_area_result$surface_area_uncertainty
    
    rm(core_area_result)
      
      core_length <- read_positive_number( "Enter Core Length: ")
    
    n_intervals_exact <- core_length / interval_thickness
    rounded_intervals <- round(n_intervals_exact)
    
    max_intervals <- floor(
      (.Machine$integer.max - 1) / 2
    )
    
    if (!is.finite(n_intervals_exact) ||
        !is.finite(rounded_intervals) ||
        rounded_intervals < 1 ||
        rounded_intervals > max_intervals ||
        abs(n_intervals_exact - rounded_intervals) >
        1e-8 * max(1, abs(n_intervals_exact))) {
      
      print(
        "Core length must be a positive, representable exact multiple of interval thickness."
      )
      
    } else {
      
      n_intervals <- as.integer(rounded_intervals)
      
      finished_dimensions <- TRUE
      
    }
      
    }
  
  DBD_table <- array(
    data = NA,
    dim = c(2L * n_intervals + 1L, 18L),
    dimnames = list(NULL, c(
      "Mid Depth z(i) (cm)",
      "Layer Depth zi (cm)",
      "Wet Weight (g)",
      "Wet Weight Uncertainty (g)",
      "Dry Weight (g)",
      "Dry Weight Uncertainty (g)",
      "Water Weight (g)",
      "Water Weight Uncertainty (g)",
      "Water %",
      "Water % Uncertainty (%)",
      "Estimated Sediment Volume (cm^3)",
      "Estimated Sediment Volume Uncertainty (cm^3)",
      "Estimated Water Volume (cm^3)",
      "Estimated Water Volume Uncertainty (cm^3)",
      "Porosity",
      "Porosity Uncertainty",
      "Dry Bulk Density (g/cm^3)",
      "Dry Bulk Density Uncertainty (g/cm^3)"
    ))
  )
  
  # Construct interval boundaries and midpoints.
  boundary_depths <- seq(
    from = 0,
    by = interval_thickness,
    length.out = n_intervals + 1L
  )
  
  # Ensure the final boundary matches the entered core length.
  boundary_depths[length(boundary_depths)] <- core_length
  
  boundary_rows <- seq.int(
    from = 1L,
    by = 2L,
    length.out = n_intervals + 1L
  )
  
  section_rows <- seq.int(
    from = 2L,
    to = nrow(DBD_table),
    by = 2L
  )
  
  # Boundary depths go in the new layer-depth column.
  DBD_table[boundary_rows, "Layer Depth zi (cm)"] <-
    boundary_depths
  
  # True interval midpoints remain in the original column.
  DBD_table[section_rows, "Mid Depth z(i) (cm)"] <-
    (boundary_depths[-1L] +
       boundary_depths[-length(boundary_depths)]) / 2
}else { # if interval thickness is variable
  
    core_length <- read_positive_number( "Enter Core Length: ")
  
  # Get and validate number of interval thicknesses
  thick_valid <- FALSE
  
  while (!thick_valid) {
    how_many_thick <- suppressWarnings(as.numeric(
      read_console_input( "How many different interval thicknesses are used in the core? ")
    ))
    
    if (length(how_many_thick) == 1 &&
        is.finite(how_many_thick) &&
        how_many_thick == floor(how_many_thick) &&
        how_many_thick >= 1 &&
        how_many_thick < 7) {
      thick_valid <- TRUE
    } else {
      print("Invalid number of interval thicknesses! Enter an integer from 1 to 6.")
    }
  }
  
  # Get and validate transition depths.
  interval_transitions_list <- numeric(0)
  
  if (how_many_thick > 1) {
    
    for (i in seq_len(how_many_thick - 1L)) {
      
      transition_valid <- FALSE
      
      while (!transition_valid) {
        
        transition <- suppressWarnings(
          as.numeric(
            read_console_input(
              paste("Enter interval thickness transition depth", i, ": ")
            )
          )
        )
        
        previous_transition <- if (i == 1L) {
          0
        } else {
          interval_transitions_list[i - 1L]
        }
        
        if (length(transition) == 1L &&
            is.finite(transition) &&
            transition > previous_transition &&
            transition < core_length) {
          
          interval_transitions_list[i] <- transition
          transition_valid <- TRUE
          
        } else {
          
          print(
            paste(
              "Invalid transition depth. Enter a finite depth greater than",
              previous_transition,
              "and less than the core length."
            )
          )
        }
      }
    }
  }
  
  # Get and validate interval thicknesses
  interval_thicknesses_list <- numeric(how_many_thick)
  
  for (i in seq_len(how_many_thick)) {
    
    thick_valid <- FALSE
    
    while (!thick_valid) {
      
      thickness <- suppressWarnings(as.numeric(
        read_console_input( paste("Enter interval thickness ", i, ": "))
      ))
      
      if (length(thickness) == 1 &&
          is.finite(thickness) &&
          thickness > 0) {
        
        interval_thicknesses_list[i] <- thickness
        thick_valid <- TRUE
        
      } else {
        print("Interval thickness invalid! Enter a finite positive number.")
      }
    }
  }
  
  print("Diameter 10.0 +/- 0.1 cm")
  
  dim_defaults <- read_bool(
    "Accept Core Dimension Defaults (True or False) "
  )
  
  if (dim_defaults == TRUE) {
    
    internal_diameter <- 10.0
    internal_diameter_uncer <- 0.1
    
  } else {
      
    internal_diameter <- read_positive_number(
      "Enter Diameter (default 10.0): "
    )
    
    internal_diameter_uncer <- read_nonnegative_number(
      "Enter Diameter Uncertainty (default 0.1): "
    )
  }
  
  # Calculate surface area and its uncertainty.
  core_area_result <- calculate_core_area(
    diameter = internal_diameter,
    diameter_uncertainty = internal_diameter_uncer
  )
  
  surface_area <- core_area_result$surface_area
  
  surface_area_uncer <-
    core_area_result$surface_area_uncertainty
  
  rm(core_area_result)
  # Segment boundaries: from 0, through transitions, to core_length
  bounds <- c(
    0,
    interval_transitions_list,
    core_length
  )
  
  # Length of each depth segment
  segment_lengths <- diff(bounds)
  
  # Number of intervals in each segment.
  # Protect against floating-point rounding near exact integers.
  
  segment_ratios <- segment_lengths /
    interval_thicknesses_list
  if (any(!is.finite(segment_ratios)) ||
      any(segment_ratios <= 0)) {
    
    stop(
      "The requested variable-thickness geometry produces an invalid segment-to-thickness ratio.",
      call. = FALSE
    )
  }
  nearest_integer <- round(segment_ratios)
  
  ratio_tolerance <- 1e-10 *
    pmax(1, abs(segment_ratios))
  
  segment_ratios[
    abs(segment_ratios - nearest_integer) <= ratio_tolerance
  ] <- nearest_integer[
    abs(segment_ratios - nearest_integer) <= ratio_tolerance
  ]
  
  intervals_per_segment <- ceiling(segment_ratios)
  
  max_intervals <- floor(
    (.Machine$integer.max - 1) / 2
  )
  
  if (any(!is.finite(intervals_per_segment)) ||
      any(intervals_per_segment < 1) ||
      any(intervals_per_segment > max_intervals) ||
      !is.finite(sum(intervals_per_segment)) ||
      sum(intervals_per_segment) > max_intervals) {
    
    stop(
      "The requested variable-thickness geometry produces an invalid or excessively large number of intervals.",
      call. = FALSE
    )
  }
  
  n_intervals <- as.integer(sum(intervals_per_segment))
  
  DBD_table <- array(
    data = NA,
    dim = c(2L * n_intervals + 1L, 18L),
    dimnames = list(NULL, c(
      "Mid Depth z(i) (cm)",
      "Layer Depth zi (cm)",
      "Wet Weight (g)",
      "Wet Weight Uncertainty (g)",
      "Dry Weight (g)",
      "Dry Weight Uncertainty (g)",
      "Water Weight (g)",
      "Water Weight Uncertainty (g)",
      "Water %",
      "Water % Uncertainty (%)",
      "Estimated Sediment Volume (cm^3)",
      "Estimated Sediment Volume Uncertainty (cm^3)",
      "Estimated Water Volume (cm^3)",
      "Estimated Water Volume Uncertainty (cm^3)",
      "Porosity",
      "Porosity Uncertainty",
      "Dry Bulk Density (g/cm^3)",
      "Dry Bulk Density Uncertainty (g/cm^3)"
    ))
  )
  
  # Construct boundary depths.
  boundary_depths <- numeric(0)
  
  for (i in seq_along(interval_thicknesses_list)) {
    
    t <- interval_thicknesses_list[i]
    start <- bounds[i]
    end <- bounds[i + 1L]
    
    n_segment_intervals <- intervals_per_segment[i]
    
    seg_bounds <- c(
      start + (seq_len(n_segment_intervals) - 1L) * t,
      end
    )
    
    # Avoid duplicating the shared boundary between segments.
    if (length(boundary_depths) > 0L) {
      seg_bounds <- seg_bounds[-1L]
    }
    
    boundary_depths <- c(
      boundary_depths,
      seg_bounds
    )
  }
  
  # Populate boundary and section row indices.
  boundary_rows <- seq.int(
    from = 1L,
    by = 2L,
    length.out = length(boundary_depths)
  )
  
  section_rows <- seq.int(
    from = 2L,
    to = nrow(DBD_table),
    by = 2L
  )
  
  # Boundary depths go in the new layer-depth column.
  DBD_table[boundary_rows, "Layer Depth zi (cm)"] <-
    boundary_depths
  
  # True interval midpoints remain in the original column.
  DBD_table[section_rows, "Mid Depth z(i) (cm)"] <-
    (boundary_depths[-1L] +
       boundary_depths[-length(boundary_depths)]) / 2
}
  # --------------------------------------------------
  # COMMON INTERVAL AND BOUNDARY INDEX VALIDATION
  # --------------------------------------------------
expected_section_rows <- seq.int(
  from = 2L,
  to = nrow(DBD_table),
  by = 2L
)

expected_boundary_rows <- seq.int(
  from = 1L,
  to = nrow(DBD_table),
  by = 2L
)

if (!identical(
  as.integer(section_rows),
  expected_section_rows
) ||
!identical(
  as.integer(boundary_rows),
  expected_boundary_rows
)) {
  
  stop(
    paste0(
      "Internal depth-table construction error: ",
      "the interval or boundary row indices are incorrect."
    ),
    call. = FALSE
  )
}
rm(
  expected_section_rows,
  expected_boundary_rows
)
  if (length(section_rows) != n_intervals ||
      length(boundary_rows) != n_intervals + 1L ||
      length(boundary_depths) != n_intervals + 1L) {
    
    stop(
      paste0(
        "Internal depth-table construction error: ",
        "interval and boundary counts do not agree."
      ),
      call. = FALSE
    )
  }
  
  if (any(!is.finite(boundary_depths)) ||
      any(diff(boundary_depths) <= 0) ||
      abs(tail(boundary_depths, 1L) - core_length) >
      1e-8 * max(1, abs(core_length))) {
    
    stop(
      paste0(
        "Internal depth-table construction error: ",
        "boundaries must be finite, strictly increasing, ",
        "and terminate at the core length."
      ),
      call. = FALSE
    )
  }
  
  if (nrow(DBD_table) != 2L * n_intervals + 1L) {
    stop(
      "Internal depth-table construction error: unexpected table row count.",
      call. = FALSE
    )
  }
  
  wet_weights <- read_bool(
    "Do you have both wet and dry sediment weights? (True or False) "
  )
  
  mass_dat <- read_mass_data(
    expected_rows = length(section_rows),
    wet_weights = wet_weights
  )
  
  DBD_table <- as.data.frame(
    DBD_table,
    stringsAsFactors = FALSE
  )
if (wet_weights ==TRUE){
  constant_density <- read_bool(
    "Do you assume constant particle density? (True or False) "
  )
  
  if (constant_density) {
    
    density_inputs <- get_particle_density_inputs()
    
    particle_density <- density_inputs$particle_density
    
    particle_density_uncer <- density_inputs$particle_density_uncer
    particle_density_source <- density_inputs$density_source
    particle_density_clay_percent <- density_inputs$clay_per
    particle_density_OM_percent <- density_inputs$OM_per
  
  } else {
    
    density_result <- read_variable_particle_density(
      DBD_table = DBD_table,
      section_rows = section_rows,
      purpose = "wet/dry method"
    )
    
    DBD_table <- density_result$DBD_table
    
    density_dat <- density_result$density_dat
    
    clay_OM_dat <- density_result$clay_OM_dat
    
    particle_density_source <- density_result$density_source
    
    rm(density_result)
  }
  # --------------------------------------------------
  # WET/DRY WEIGHT METHOD: CALCULATIONS
  # --------------------------------------------------
  
  # Assign wet/dry mass data to sediment-interval rows only.
  DBD_table[
    section_rows,
    c(
      "Wet Weight (g)",
      "Wet Weight Uncertainty (g)",
      "Dry Weight (g)",
      "Dry Weight Uncertainty (g)"
    )
  ] <- mass_dat
  
  # Independent measured quantities.
  W <- DBD_table[["Wet Weight (g)"]]
  sigma_W <- DBD_table[["Wet Weight Uncertainty (g)"]]
  
  D <- DBD_table[["Dry Weight (g)"]]
  sigma_D <- DBD_table[["Dry Weight Uncertainty (g)"]]
  
  # Water mass.
  DBD_table[["Water Weight (g)"]] <- W - D
  
  # Water mass uncertainty.
  DBD_table[["Water Weight Uncertainty (g)"]] <-
    sqrt(sigma_W^2 + sigma_D^2)
  
  # Water percentage.
  DBD_table[["Water %"]] <- ((W - D) / W) * 100
  
  # Water percentage uncertainty.
  DBD_table[["Water % Uncertainty (%)"]] <- 100 * sqrt(
    (D / W^2 * sigma_W)^2 +
      (sigma_D / W)^2
  )
  
  # Particle density and uncertainty.
  if (constant_density == TRUE) {
    
    rho <- rep(particle_density, length(W))
    sigma_rho <- rep(particle_density_uncer, length(W))
    
  } else {
    
    rho <- DBD_table[["Particle Density (g/cm^3)"]]
    
    sigma_rho <-
      DBD_table[["Particle Density Uncertainty (g/cm^3)"]]
  }
  
  # Sediment volume.
  DBD_table[["Estimated Sediment Volume (cm^3)"]] <- D / rho
  
  # Sediment volume uncertainty.
  DBD_table[["Estimated Sediment Volume Uncertainty (cm^3)"]] <-
    DBD_table[["Estimated Sediment Volume (cm^3)"]] *
    sqrt(
      (sigma_D / D)^2 +
        (sigma_rho / rho)^2
    )
  
  # Water volume (assuming water density = 1 g/cm^3).
  DBD_table[["Estimated Water Volume (cm^3)"]] <- W - D
  
  # Water volume uncertainty.
  DBD_table[["Estimated Water Volume Uncertainty (cm^3)"]] <-
    sqrt(sigma_W^2 + sigma_D^2)
  
  # Total sediment + water volume.
  T <- D / rho + (W - D)
  
  # Porosity.
  DBD_table[["Porosity"]] <- (W - D) / T
  
  # Porosity uncertainty.
  DBD_table[["Porosity Uncertainty"]] <- sqrt(
    (D / (rho * T^2) * sigma_W)^2 +
      (W / (rho * T^2) * sigma_D)^2 +
      (D * (W - D) / (rho^2 * T^2) * sigma_rho)^2
  )
  
  # Dry bulk density.
  DBD_table[["Dry Bulk Density (g/cm^3)"]] <- D / T
  
  # Dry bulk density uncertainty.
  DBD_table[["Dry Bulk Density Uncertainty (g/cm^3)"]] <- sqrt(
    (D / T^2 * sigma_W)^2 +
      (W / T^2 * sigma_D)^2 +
      (D^2 / (rho^2 * T^2) * sigma_rho)^2
  )
  
}else{
  
  # Retain the two depth columns, dry-mass columns,
  # porosity columns, and DBD columns.
  DBD_table <- DBD_table[
    ,
    c(
      "Mid Depth z(i) (cm)",
      "Layer Depth zi (cm)",
      "Dry Weight (g)",
      "Dry Weight Uncertainty (g)",
      "Porosity",
      "Porosity Uncertainty",
      "Dry Bulk Density (g/cm^3)",
      "Dry Bulk Density Uncertainty (g/cm^3)"
    ),
    drop = FALSE
  ]
  
  # Insert interval-thickness and ideal-volume columns
  # after the dry-mass columns.
  new_names <- c(
    "Interval Thickness (cm)",
    "Ideal Volume (cm^3)",
    "Ideal Volume Uncertainty (cm^3)"
  )
  
  DBD_table <- cbind(
    DBD_table[, 1:4, drop = FALSE],
    matrix(
      NA_real_,
      nrow = nrow(DBD_table),
      ncol = 3L,
      dimnames = list(NULL, new_names)
    ),
    DBD_table[, 5:ncol(DBD_table), drop = FALSE]
  )
  
  DBD_table[
    section_rows,
    c(
      "Dry Weight (g)",
      "Dry Weight Uncertainty (g)"
    )
  ] <- mass_dat
  DBD_table[section_rows, "Interval Thickness (cm)"] <-
    diff(boundary_depths)
  
  DBD_table[section_rows, "Ideal Volume (cm^3)"] <-
    DBD_table[section_rows, "Interval Thickness (cm)"] *
    surface_area
  
  DBD_table[section_rows, "Ideal Volume Uncertainty (cm^3)"] <-
    DBD_table[section_rows, "Interval Thickness (cm)"] *
    surface_area_uncer
  
  DBD_table[section_rows, "Dry Bulk Density (g/cm^3)"] <-
    DBD_table[section_rows, "Dry Weight (g)"] /
    DBD_table[section_rows, "Ideal Volume (cm^3)"]
  
  DBD_table[section_rows, "Dry Bulk Density Uncertainty (g/cm^3)"] <-
    DBD_table[section_rows, "Dry Bulk Density (g/cm^3)"] *
    sqrt(
      (
        DBD_table[section_rows, "Ideal Volume Uncertainty (cm^3)"] /
          DBD_table[section_rows, "Ideal Volume (cm^3)"]
      )^2 +
        (
          DBD_table[section_rows, "Dry Weight Uncertainty (g)"] /
            DBD_table[section_rows, "Dry Weight (g)"]
        )^2
    )
  constant_density <- read_bool(
    "Do you assume constant particle density? (True or False) "
  )
  
  if (constant_density) {
    density_inputs <- get_particle_density_inputs()
    
    particle_density <- density_inputs$particle_density
    
    particle_density_uncer <- density_inputs$particle_density_uncer
    particle_density_source <- density_inputs$density_source
    particle_density_clay_percent <- density_inputs$clay_per
    particle_density_OM_percent <- density_inputs$OM_per
  } else {
    
    density_result <- read_variable_particle_density(
      DBD_table = DBD_table,
      section_rows = section_rows,
      purpose = "dry-only method"
    )
    
    DBD_table <- density_result$DBD_table
    
    density_dat <- density_result$density_dat
    
    clay_OM_dat <- density_result$clay_OM_dat
    
    particle_density_source <- density_result$density_source
    
    rm(density_result)
  }
  # --------------------------------------------------
  # IDEAL VOLUME METHOD: POROSITY AND UNCERTAINTY
  # --------------------------------------------------
  
  DBD_interval <- DBD_table[
    section_rows,
    dbd_column
  ]
  
  DBD_uncertainty_interval <- DBD_table[
    section_rows,
    dbd_uncertainty_column
  ]
  
  density_vectors <- get_particle_density_vectors(
    DBD_table = DBD_table,
    section_rows = section_rows,
    constant_density = constant_density,
    particle_density = particle_density,
    particle_density_uncer = particle_density_uncer
  )
  
  rho <- density_vectors$rho
  
  sigma_rho <- density_vectors$rho_uncertainty
  
  rm(density_vectors)
  
  porosity_result <- calculate_porosity(
    dbd = DBD_interval,
    dbd_uncertainty = DBD_uncertainty_interval,
    rho = rho,
    rho_uncertainty = sigma_rho
  )
  
  DBD_table[
    section_rows,
    porosity_column
  ] <- porosity_result$porosity
  
  DBD_table[
    section_rows,
    porosity_uncertainty_column
  ] <- porosity_result$uncertainty
  
  rm(porosity_result)
}
# --------------------------------------------------
# VALIDATE CALCULATED DBD AND POROSITY
# --------------------------------------------------
  validate_dbd_porosity(
    DBD_table,
    section_rows
  )
# --------------------------------------------------
# MAIN INTERPOLATION LOGIC
# --------------------------------------------------

dbd_column <- "Dry Bulk Density (g/cm^3)"
dbd_uncertainty_column <- "Dry Bulk Density Uncertainty (g/cm^3)"

dbd_interval_values <- DBD_table[[dbd_column]][section_rows]

if (anyNA(dbd_interval_values)) {
  
  interp_values <- read_bool(
    "Do you want to interpolate missing DBD and Porosity values? (True or False) "
  )
  
  if (interp_values) {
    
    depth <- DBD_table[
      section_rows,
      "Mid Depth z(i) (cm)"
    ]
    
    DBD_result <- interpolate_with_uncertainty(
      value = DBD_table[[dbd_column]][section_rows],
      uncertainty = DBD_table[[dbd_uncertainty_column]][section_rows],
      depth = depth
    )
    
    DBD_table[section_rows, dbd_column] <-
      DBD_result$value
    
    DBD_table[section_rows, dbd_uncertainty_column] <-
      DBD_result$uncertainty
    
    # Recalculate porosity from the interpolated DBD.
    
    DBD_interval <- DBD_table[
      section_rows,
      dbd_column
    ]
    
    DBD_uncertainty_interval <- DBD_table[
      section_rows,
      dbd_uncertainty_column
    ]
    
    density_vectors <- get_particle_density_vectors(
      DBD_table = DBD_table,
      section_rows = section_rows,
      constant_density = constant_density,
      particle_density = particle_density,
      particle_density_uncer = particle_density_uncer
    )
    
    rho <- density_vectors$rho
    
    sigma_rho <- density_vectors$rho_uncertainty
    
    rm(density_vectors)
    
    porosity_result <- calculate_porosity(
      dbd = DBD_interval,
      dbd_uncertainty = DBD_uncertainty_interval,
      rho = rho,
      rho_uncertainty = sigma_rho
    )
    
    DBD_table[
      section_rows,
      porosity_column
    ] <- porosity_result$porosity
    
    DBD_table[
      section_rows,
      porosity_uncertainty_column
    ] <- porosity_result$uncertainty
    
    rm(porosity_result)
    
    unresolved_rows <- section_rows[
      is.na(DBD_table[section_rows, dbd_column])
    ]
    
    if (length(unresolved_rows) > 0L) {
      
      warning(
        paste0(
          "Some DBD intervals remain unresolved because they could not ",
          "be interpolated without extrapolation. Table rows: ",
          paste(unresolved_rows, collapse = ", ")
        ),
        call. = FALSE
      )
    }
  }
}
# --------------------------------------------------
# REVALIDATE VALUES AFTER INTERPOLATION
# --------------------------------------------------
validate_dbd_porosity(
  DBD_table,
  section_rows
)

# --------------------------------------------------
# RECONSTRUCTED VERTICAL DEPTHS FROM SECTION VOLUMES
# --------------------------------------------------

if (isTRUE(wet_weights)) {
  
  new_depth_table <- data.frame(
    "Estimated Sediment Volume (cm^3)" = NA_real_,
    "Estimated Sediment Volume Uncertainty (cm^3)" = NA_real_,
    "Estimated Water Volume (cm^3)" = NA_real_,
    "Estimated Water Volume Uncertainty (cm^3)" = NA_real_,
    "Estimated Section Volume (cm^3)" = NA_real_,
    "Estimated Section Volume Uncertainty (cm^3)" = NA_real_,
    "Estimated Section Thickness (cm)" = NA_real_,
    "Estimated Section Thickness Uncertainty (cm)" = NA_real_,
    "Estimated Mid Depth z(i) (cm)" = NA_real_,
    "Estimated Mid Depth Uncertainty z(i) (cm)" = NA_real_,
    "Estimated Layer Depth z(i) (cm)" = NA_real_,
    "Estimated Layer Depth Uncertainty z(i) (cm)" = NA_real_,
    "Volume Reconstruction Method" = rep(
      NA_character_,
      nrow(DBD_table)
    ),
    check.names = FALSE
  )
  
  # Copy the available volume measurements/calculations.
  new_depth_table[[
    "Estimated Sediment Volume (cm^3)"
  ]] <- DBD_table[[
    "Estimated Sediment Volume (cm^3)"
  ]]
  
  new_depth_table[[
    "Estimated Sediment Volume Uncertainty (cm^3)"
  ]] <- DBD_table[[
    "Estimated Sediment Volume Uncertainty (cm^3)"
  ]]
  
  new_depth_table[[
    "Estimated Water Volume (cm^3)"
  ]] <- DBD_table[[
    "Estimated Water Volume (cm^3)"
  ]]
  
  new_depth_table[[
    "Estimated Water Volume Uncertainty (cm^3)"
  ]] <- DBD_table[[
    "Estimated Water Volume Uncertainty (cm^3)"
  ]]
  
  # --------------------------------------------------
  # IDENTIFY MISSING SECTION VOLUMES
  # --------------------------------------------------
  
  sediment_volume <- new_depth_table[[
    "Estimated Sediment Volume (cm^3)"
  ]]
  
  water_volume <- new_depth_table[[
    "Estimated Water Volume (cm^3)"
  ]]
  
  sediment_volume_uncertainty <- new_depth_table[[
    "Estimated Sediment Volume Uncertainty (cm^3)"
  ]]
  
  water_volume_uncertainty <- new_depth_table[[
    "Estimated Water Volume Uncertainty (cm^3)"
  ]]
  
  missing_volume_intervals <- section_rows[
    !is.finite(sediment_volume[section_rows]) |
      !is.finite(water_volume[section_rows]) |
      !is.finite(sediment_volume_uncertainty[section_rows]) |
      !is.finite(water_volume_uncertainty[section_rows])
  ]
  # Nominal interval geometry.
  # Interval thickness is treated as exact.
  
  nominal_thickness <- diff(boundary_depths)
  
  nominal_section_volume <- nominal_thickness * surface_area
  
  nominal_section_volume_uncertainty <-
    nominal_thickness * surface_area_uncer
  # --------------------------------------------------
  # RECONSTRUCT MISSING VOLUMES USING NOMINAL SECTION THICKNESS
  # --------------------------------------------------
  
  if (length(missing_volume_intervals) > 0L) {
    
    # Obtain particle density and uncertainty for each interval.
    density_vectors <- get_particle_density_vectors(
      DBD_table = DBD_table,
      section_rows = section_rows,
      constant_density = constant_density,
      particle_density = particle_density,
      particle_density_uncer = particle_density_uncer
    )
    
    rho <- density_vectors$rho
    sigma_rho <- density_vectors$rho_uncertainty
    
    rm(density_vectors)
    
    # Calculate porosity from the final DBD values.
    # This includes interpolated DBD values, where available.
    
    porosity_result <- calculate_porosity(
      dbd = DBD_table[
        section_rows,
        dbd_column
      ],
      dbd_uncertainty = DBD_table[
        section_rows,
        dbd_uncertainty_column
      ],
      rho = rho,
      rho_uncertainty = sigma_rho
    )
    
    estimated_porosity <- porosity_result$porosity
    estimated_porosity_uncertainty <- porosity_result$uncertainty
    
    rm(porosity_result)
    
    # Convert table row indices to interval indices.
    missing_interval_indices <- match(
      missing_volume_intervals,
      section_rows
    )
    
    # A missing volume can only be reconstructed where DBD,
    # particle density, and porosity are available and valid.
    reconstructable <- (
      is.finite(DBD_table[
        missing_volume_intervals,
        dbd_column
      ]) &
        is.finite(rho[missing_interval_indices]) &
        rho[missing_interval_indices] > 0 &
        is.finite(estimated_porosity[missing_interval_indices]) &
        estimated_porosity[missing_interval_indices] >= 0 &
        estimated_porosity[missing_interval_indices] <= 1 &
        is.finite(estimated_porosity_uncertainty[
          missing_interval_indices
        ]) &
        estimated_porosity_uncertainty[
          missing_interval_indices
        ] >= 0 &
        is.finite(nominal_section_volume[
          missing_interval_indices
        ]) &
        nominal_section_volume[
          missing_interval_indices
        ] > 0
    )
    
    reconstructable_rows <- missing_volume_intervals[
      reconstructable
    ]
    
    reconstructable_indices <- missing_interval_indices[
      reconstructable
    ]
    
    if (length(reconstructable_rows) > 0L) {
      
      phi <- estimated_porosity[reconstructable_indices]
      
      sigma_phi <- estimated_porosity_uncertainty[
        reconstructable_indices
      ]
      
      V_nominal <- nominal_section_volume[
        reconstructable_indices
      ]
      
      sigma_V_nominal <- nominal_section_volume_uncertainty[
        reconstructable_indices
      ]
      
      # Partition nominal section volume into sediment and water.
      #
      # Sediment volume = (1 - porosity) * nominal volume
      # Water volume = porosity * nominal volume
      
      sediment_volume_estimate <- (1 - phi) * V_nominal
      water_volume_estimate <- phi * V_nominal
      
      # First-order uncertainty propagation.
      # Porosity and nominal volume are treated as independent.
      
      sediment_volume_estimate_uncertainty <- sqrt(
        ((1 - phi) * sigma_V_nominal)^2 +
          (V_nominal * sigma_phi)^2
      )
      
      water_volume_estimate_uncertainty <- sqrt(
        (phi * sigma_V_nominal)^2 +
          (V_nominal * sigma_phi)^2
      )
      
      new_depth_table[
        reconstructable_rows,
        "Estimated Sediment Volume (cm^3)"
      ] <- sediment_volume_estimate
      
      new_depth_table[
        reconstructable_rows,
        "Estimated Sediment Volume Uncertainty (cm^3)"
      ] <- sediment_volume_estimate_uncertainty
      
      new_depth_table[
        reconstructable_rows,
        "Estimated Water Volume (cm^3)"
      ] <- water_volume_estimate
      
      new_depth_table[
        reconstructable_rows,
        "Estimated Water Volume Uncertainty (cm^3)"
      ] <- water_volume_estimate_uncertainty
      
      # The two estimated component volumes sum to the nominal
      # section volume. Therefore, the reconstructed total volume
      # is the nominal volume, not an independently measured volume.
      
      new_depth_table[
        reconstructable_rows,
        "Estimated Section Volume (cm^3)"
      ] <- V_nominal
      
      new_depth_table[
        reconstructable_rows,
        "Estimated Section Volume Uncertainty (cm^3)"
      ] <- sigma_V_nominal
      
      new_depth_table[
        reconstructable_rows,
        "Volume Reconstruction Method"
      ] <- "Interpolated DBD + nominal thickness"
      
    }
    
    # Identify intervals that could not be reconstructed.
    unresolved_volume_rows <- missing_volume_intervals[
      !reconstructable
    ]
    
    if (length(unresolved_volume_rows) > 0L) {
      
      warning(
        paste0(
          "Some missing section volumes could not be reconstructed ",
          "because interpolated DBD, particle density, or porosity ",
          "was unavailable or invalid. Table rows: ",
          paste(unresolved_volume_rows, collapse = ", ")
        ),
        call. = FALSE
      )
    }
    
    # Release temporary reconstruction objects.
    rm(
      missing_interval_indices,
      reconstructable,
      reconstructable_rows,
      reconstructable_indices,
      unresolved_volume_rows,
      phi,
      sigma_phi,
      V_nominal,
      sigma_V_nominal,
      sediment_volume_estimate,
      water_volume_estimate,
      sediment_volume_estimate_uncertainty,
      water_volume_estimate_uncertainty
    )
  }
  
  # --------------------------------------------------
  # CALCULATE TOTAL SECTION VOLUMES
  # --------------------------------------------------
  
  sediment_volume <- new_depth_table[[
    "Estimated Sediment Volume (cm^3)"
  ]]
  
  water_volume <- new_depth_table[[
    "Estimated Water Volume (cm^3)"
  ]]
  
  sediment_volume_uncertainty <- new_depth_table[[
    "Estimated Sediment Volume Uncertainty (cm^3)"
  ]]
  
  water_volume_uncertainty <- new_depth_table[[
    "Estimated Water Volume Uncertainty (cm^3)"
  ]]
  
  section_volume <- sediment_volume + water_volume
  
  section_volume_uncertainty <- sqrt(
    sediment_volume_uncertainty^2 +
      water_volume_uncertainty^2
  )
  
  # For fallback intervals, retain the nominal total-volume
  # uncertainty rather than combining the component uncertainties.
  # The sediment and water components are complementary partitions
  # of the same nominal volume.
  
  volume_reconstruction_method <- new_depth_table[
    section_rows,
    "Volume Reconstruction Method"
  ]
  
  fallback_indices <- which(
    !is.na(volume_reconstruction_method) &
      volume_reconstruction_method ==
      "nominal thickness"
  )
  
  fallback_rows <- section_rows[fallback_indices]
  
  if (length(fallback_rows) > 0L) {
    
    section_volume_uncertainty[fallback_rows] <-
      nominal_thickness[fallback_indices] * surface_area_uncer
    
  }
  
  new_depth_table[[
    "Estimated Section Volume (cm^3)"
  ]] <- section_volume
  
  new_depth_table[[
    "Estimated Section Volume Uncertainty (cm^3)"
  ]] <- section_volume_uncertainty
  
  # --------------------------------------------------
  # CALCULATE SECTION THICKNESS
  # --------------------------------------------------
  
  valid_section_volumes <- (
    is.finite(section_volume[section_rows]) &
      section_volume[section_rows] > 0 &
      is.finite(section_volume_uncertainty[section_rows]) &
      section_volume_uncertainty[section_rows] >= 0
  )
  
  valid_section_rows <- section_rows[
    valid_section_volumes
  ]
  
  if (length(valid_section_rows) > 0L) {
    
    # Ordinary measured-volume intervals:
    # thickness = volume / surface area.
    
    valid_method <- new_depth_table[
      valid_section_rows,
      "Volume Reconstruction Method"
    ]
    
    measured_volume_rows <- valid_section_rows[
      is.na(valid_method) |
        valid_method != "Interpolated DBD + nominal thickness"
    ]
    
    if (length(measured_volume_rows) > 0L) {
      
      V <- section_volume[measured_volume_rows]
      sigma_V <- section_volume_uncertainty[measured_volume_rows]
      
      new_depth_table[
        measured_volume_rows,
        "Estimated Section Thickness (cm)"
      ] <- V / surface_area
      
      new_depth_table[
        measured_volume_rows,
        "Estimated Section Thickness Uncertainty (cm)"
      ] <- sqrt(
        (sigma_V / surface_area)^2 +
          (V * surface_area_uncer / surface_area^2)^2
      )
      
      new_depth_table[
        measured_volume_rows,
        "Volume Reconstruction Method"
      ] <- "Calculated from measured volumes"
    }
    
    # Fallback intervals retain their nominal thickness.
    # The nominal interval thickness is treated as exact.
    
    if (length(fallback_rows) > 0L) {
      
      fallback_indices <- match(
        fallback_rows,
        section_rows
      )
      
      new_depth_table[
        fallback_rows,
        "Estimated Section Thickness (cm)"
      ] <- nominal_thickness[fallback_indices]
      
      new_depth_table[
        fallback_rows,
        "Estimated Section Thickness Uncertainty (cm)"
      ] <- 0
    }
  }
  
  # --------------------------------------------------
  # RECONSTRUCT MIDPOINT AND BOUNDARY DEPTHS
  # --------------------------------------------------
  
  section_thickness <- new_depth_table[
    section_rows,
    "Estimated Section Thickness (cm)"
  ]
  
  section_thickness_uncertainty <- new_depth_table[
    section_rows,
    "Estimated Section Thickness Uncertainty (cm)"
  ]
  
  # Cumulative boundary depths.
  boundary_depth_est <- c(
    0,
    cumsum(section_thickness)
  )
  
  # Cumulative boundary-depth uncertainty.
  boundary_depth_uncertainty <- c(
    0,
    sqrt(cumsum(section_thickness_uncertainty^2))
  )
  
  # Midpoint depths.
  midpoint_depth <- (
    boundary_depth_est[-1L] +
      boundary_depth_est[-length(boundary_depth_est)]
  ) / 2
  
  # Midpoint uncertainty uses the uncertainty of the upper
  # boundary plus half the uncertainty of the current interval.
  midpoint_depth_uncertainty <- sqrt(
    boundary_depth_uncertainty[-length(
      boundary_depth_uncertainty
    )]^2 +
      (section_thickness_uncertainty / 2)^2
  )
  
  # Assign boundary depths to odd rows.
  new_depth_table[
    boundary_rows,
    "Estimated Layer Depth z(i) (cm)"
  ] <- boundary_depth_est
  
  new_depth_table[
    boundary_rows,
    "Estimated Layer Depth Uncertainty z(i) (cm)"
  ] <- boundary_depth_uncertainty
  
  # Assign midpoint depths to even rows.
  new_depth_table[
    section_rows,
    "Estimated Mid Depth z(i) (cm)"
  ] <- midpoint_depth
  
  new_depth_table[
    section_rows,
    "Estimated Mid Depth Uncertainty z(i) (cm)"
  ] <- midpoint_depth_uncertainty
  
  # Release temporary objects.
  rm(
    sediment_volume,
    water_volume,
    sediment_volume_uncertainty,
    water_volume_uncertainty,
    section_volume,
    section_volume_uncertainty,
    valid_section_volumes,
    valid_section_rows,
    measured_volume_rows,
    fallback_rows,
    fallback_indices,
    section_thickness,
    section_thickness_uncertainty,
    boundary_depth_est,
    boundary_depth_uncertainty,
    midpoint_depth,
    midpoint_depth_uncertainty
  )
  
} else {
  
  # Dry-only calculations use ideal geometric volume and do not
  # independently measure the total section volume. Consequently,
  # this volume-based depth reconstruction is not performed.
  
  new_depth_table <- NULL
  
  message(
    paste0(
      "Volume-based depth reconstruction was not performed: ",
      "the dry-only method does not independently measure ",
      "total section volume."
    )
  )
}
# --------------------------------------------------
# OUTPUT DIRECTORY
# --------------------------------------------------
if (!rstudioapi::isAvailable()) {
  stop(
    paste0(
      "DBDCalc requires an active RStudio session to select the output directory. ",
      "Please open RStudio and run the script again."
    ),
    call. = FALSE
  )
}

print("Select destination folder")

destination_folder <- rstudioapi::selectDirectory("Select Destination Folder")

if (length(destination_folder) != 1L ||
    is.na(destination_folder) ||
    !nzchar(destination_folder)) {
  
  stop(
    "No destination directory was selected. Analysis cancelled.",
    call. = FALSE
  )
}

if (!dir.exists(destination_folder)) {
  
  stop(
    "The selected destination directory does not exist.",
    call. = FALSE
  )
}

destination_folder <- normalizePath(
  destination_folder,
  winslash = "/",
  mustWork = TRUE
)

new_folder_path <- file.path(
  destination_folder,
  "DBD results"
)

if (!dir.exists(new_folder_path)) {
  
  dir_created <- dir.create(
    new_folder_path,
    recursive = TRUE,
    showWarnings = FALSE
  )
  
  if (!dir_created && !dir.exists(new_folder_path)) {
    
    stop(
      "Could not create the DBD results directory.",
      call. = FALSE
    )
  }
}

# --------------------------------------------------
# SAVE DBD TABLE
# --------------------------------------------------

writexl::write_xlsx(
  DBD_table,
  file.path(new_folder_path, "dbd_results.xlsx")
)
# --------------------------------------------------
# SAVE RECONSTRUCTED DEPTH TABLE
# --------------------------------------------------

if (isTRUE(wet_weights) &&
    !is.null(new_depth_table)) {
  
  writexl::write_xlsx(
    new_depth_table,
    file.path(
      new_folder_path,
      "reconstructed_depths.xlsx"
    )
  )
  
}
# --------------------------------------------------
# DBD PLOT
# --------------------------------------------------

DBD_plot <- ggplot(
  DBD_table,
  aes(
    x = `Dry Bulk Density (g/cm^3)`,
    y = `Mid Depth z(i) (cm)`
  )
) +
  geom_segment(
    aes(
      x = `Dry Bulk Density (g/cm^3)` -
        `Dry Bulk Density Uncertainty (g/cm^3)`,
      xend = `Dry Bulk Density (g/cm^3)` +
        `Dry Bulk Density Uncertainty (g/cm^3)`,
      y = `Mid Depth z(i) (cm)`,
      yend = `Mid Depth z(i) (cm)`
    ),
    na.rm = TRUE
  ) +
  geom_point(na.rm = TRUE) +
  labs(
    title = "Dry Bulk Density versus Depth",
    x = "DBD (g/cm^3)",
    y = "Mid-Depth (cm)"
  ) +
  dynamic_scale(
    DBD_table,
    "Dry Bulk Density (g/cm^3)"
  ) +
  dynamic_scale(
    DBD_table,
    "Mid Depth z(i) (cm)",
    axis = "y",
    reverse = TRUE
  ) +
  theme_minimal()

ggplot2::ggsave(
  filename = file.path(new_folder_path, "DBD_plot.pdf"),
  plot = DBD_plot,
  width = 8,
  height = 6
)

# --------------------------------------------------
# POROSITY PLOT
# --------------------------------------------------

if ("Porosity" %in% names(DBD_table)) {
  
  Porosity_plot <- ggplot(
    DBD_table,
    aes(
      x = Porosity,
      y = `Mid Depth z(i) (cm)`
    )
  ) +
    geom_segment(
      aes(
        x = Porosity - `Porosity Uncertainty`,
        xend = Porosity + `Porosity Uncertainty`,
        y = `Mid Depth z(i) (cm)`,
        yend = `Mid Depth z(i) (cm)`
      ),
      na.rm = TRUE
    ) +
    geom_point(na.rm = TRUE) +
    labs(
      title = "Porosity versus Depth",
      x = "Porosity",
      y = "Mid-Depth (cm)"
    ) +
    dynamic_scale(
      DBD_table,
      "Porosity"
    ) +
    dynamic_scale(
      DBD_table,
      "Mid Depth z(i) (cm)",
      axis = "y",
      reverse = TRUE
    ) +
    theme_minimal()
  
  ggplot2::ggsave(
    filename = file.path(new_folder_path, "Porosity_plot.pdf"),
    plot = Porosity_plot,
    width = 8,
    height = 6
  )
}
# --------------------------------------------------
# SAVE CONSTANTS AND PROJECT DATA
# --------------------------------------------------

if (constant_density) {
  
  particle_density_value <- particle_density
  particle_density_uncertainty_value <- particle_density_uncer
  
  particle_density_source_value <- particle_density_source
  
  clay_percent_value <- particle_density_clay_percent
  OM_percent_value <- particle_density_OM_percent
  
} else {
  
  particle_density_value <- "Variable by interval"
  
  particle_density_uncertainty_value <- "Variable by interval"
  
  particle_density_source_value <- particle_density_source
  
  if (!is.null(clay_OM_dat)) {
    
    clay_percent_value <- "Stored by interval in DBD table"
    
    OM_percent_value <- "Stored by interval in DBD table"
    
  } else {
    
    clay_percent_value <- "Not applicable"
    
    OM_percent_value <- "Not applicable"
  }
}

if (interval_constant) {
  
  thickness_value <- interval_thickness
  transitions_value <- "Not applicable"
  
} else {
  
  thickness_value <- interval_thicknesses_list
  transitions_value <- interval_transitions_list
}

constants_table <- data.frame(
  
  constant = c(
    "Core diameter (cm)",
    "Core diameter uncertainty (cm)",
    "Surface area (cm^2)",
    "Surface area uncertainty (cm^2)",
    "Interval thickness (cm)",
    "Interval transition depths (cm)",
    "Full core length (cm)",
    "Particle density assumption",
    "Particle density source",
    "Particle density (g/cm^3)",
    "Particle density uncertainty (g/cm^3)",
    "Clay percentage used for particle density (%)",
    "Organic matter percentage used for particle density (%)",
    "Mass calculation method"
  ),
  
  value = vapply(
    list(
      internal_diameter,
      internal_diameter_uncer,
      surface_area,
      surface_area_uncer,
      thickness_value,
      transitions_value,
      core_length,
      if (constant_density) "Constant" else "Variable",
      particle_density_source_value,
      particle_density_value,
      particle_density_uncertainty_value,
      clay_percent_value,
      OM_percent_value,
      if (wet_weights) "Wet/dry weight" else "Dry weight only"
    ),
    format_constant_value,
    character(1)
  ),
  
  stringsAsFactors = FALSE
)

writexl::write_xlsx(
  constants_table,
  file.path(new_folder_path, "constants_table.xlsx")
)

# Save the data needed to reproduce and inspect this DBD calculation.
save.image(
  file = file.path(
    new_folder_path,
    "DBD_analysis_environment.RData"
  )
)

# --------------------------------------------------
# OPTIONAL ENVIRONMENT CLEANUP
# --------------------------------------------------

to_clear <- read_bool(
  "Do you wish to clear the R environment? (True or False) "
)

if (to_clear) {
  rm(list = ls(all.names = TRUE))
}