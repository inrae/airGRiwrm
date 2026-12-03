# Increment dev version in DESCRIPTION file
# This script reads the VERSION from DESCRIPTION and
#  - increments the dev number by 1 when the version already belongs to a dev
#    series (x.y.z.9nnn);
#  - opens the first dev version of a new series (x.y.z.9000) when the version
#    is a release version, i.e. just after a release has been merged back into
#    the dev branch (#214);
#  - leaves any other version unchanged.

increment_dev_version <- function() {
  desc_path <- "DESCRIPTION"

  # Read DESCRIPTION file
  desc_lines <- readLines(desc_path, warn = FALSE)

  # Find the Version line
  version_line_idx <- grep("^Version:", desc_lines)

  if (length(version_line_idx) == 0) {
    stop("No 'Version:' field found in DESCRIPTION file.")
  }

  # Extract current version
  old_version <- trimws(sub("^Version:\\s*", "", desc_lines[version_line_idx]))

  cat(sprintf("[dev-version] Current version: %s\n", old_version))

  # Version patterns: the script must stay aligned with the version numbers
  # handled in CONTRIBUTING.md (release x.y.z, dev x.y.z.9nnn).
  dev_pattern <- "^([0-9]+\\.[0-9]+\\.[0-9]+)\\.9([0-9]{3})$"
  release_pattern <- "^([0-9]+\\.[0-9]+\\.[0-9]+)$"

  if (grepl(dev_pattern, old_version)) {
    # Parse base version and dev number, then increment the dev number
    base_version <- sub("\\.9[0-9]{3}$", "", old_version)
    dev_number <- as.integer(sub("^.*\\.9", "", old_version))
    # Format new version (maintaining 3-digit zero-padded format)
    new_version <- sprintf("%s.9%03d", base_version, dev_number + 1L)
  } else if (grepl(release_pattern, old_version)) {
    # A release version on the dev branch means a release was just merged back
    # into it: start the matching dev series.
    new_version <- sub(release_pattern, "\\1.9000", old_version)
  } else {
    warning(
      "[dev-version] Version '",
      old_version,
      "' is neither a dev version (x.y.z.9nnn) nor a release version (x.y.z). ",
      "Leaving unchanged."
    )
    return(invisible(NULL))
  }

  cat(sprintf("[dev-version] New version:     %s\n", new_version))

  # Update the Version line in DESCRIPTION
  desc_lines[version_line_idx] <- sprintf("Version: %s", new_version)

  # Write back to DESCRIPTION
  writeLines(desc_lines, desc_path)

  cat(
    "[dev-version] Successfully incremented dev version from",
    old_version,
    "to",
    new_version,
    "\n"
  )

  invisible(new_version)
}

# Run the function
increment_dev_version()
