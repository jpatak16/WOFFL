# VPS configuration
VPS_DATA_MOUNT <- "/srv/data"
VPS_ID_PATH <- "/srv/data/host_id.txt"
EXPECTED_VPS_ID <- "a0669c7b-29f0-485d-8904-c8563e1c78fc"

VPS_SECRET_ROOT <- "/srv/data/secrets"
SSH_HOST <- "ubuntu@jp-vps-01"
SSH_TIMEOUT <- 180


running_on_vps <- function() {
  
  if (.Platform$OS.type == "windows" || !dir.exists(VPS_DATA_MOUNT)) {
    return(FALSE)
  }
  
  mounted <- tryCatch(
    processx::run(
      "mountpoint",
      c("-q", VPS_DATA_MOUNT),
      error_on_status = FALSE
    )$status == 0L,
    error = function(e) FALSE
  )
  
  if (!mounted) {
    stop(
      "vps_data_mount_unavailable", 
      call. = FALSE
    )
  }
  
  host_id <- tryCatch(
    trimws(
      readLines(
        VPS_ID_PATH,
        warn = FALSE
      )
    ),
    error = function(e) {
      stop(
        "vps_identity_unavailable", 
        call. = FALSE
      )
    }
  )
  
  if (!identical(host_id, EXPECTED_VPS_ID)) {
    stop(
      "vps_identity_mismatch", 
      call. = FALSE
    )
  }
  
  TRUE
}

read_local_secret <- function(path) {
  
  regular_file <- tryCatch(
    processx::run(
      "test",
      c("-f", path),
      error_on_status = FALSE
    )$status == 0L,
    error = function(e) FALSE
  )
  
  if (!regular_file) {
    stop(
      "invalid_secret_file",
      call. = FALSE
    )
  }
  
  info <- file.info(path)
  
  if (is.na(info$mode)) {
    stop(
      "local_secret_unavailable",
      call. = FALSE
    )
  }
  
  if (bitwAnd(as.integer(info$mode), 63L) != 0L) {
    stop(
      "unsafe_secret_permissions",
      call. = FALSE
    )
  }
  
  tryCatch(
    paste(
      readLines(
        path, 
        warn = FALSE, 
        encoding = "UTF-8"
      ),
      collapse = "\n"
    ),
    error = function(e) {
      stop(
        "local_secret_unavailable",
        call. = FALSE
      )
    }
  )
}


read_remote_secret <- function(path, linux_user) {
  
  remote_command <- paste(
    "sudo -n -u",
    shQuote(linux_user, type = "sh"),
    "cat --",
    shQuote(path, type = "sh")
  )
  
  result <- tryCatch(
    processx::run(
      "ssh",
      c(
        "-T",
        "-o", 
        "StrictHostKeyChecking=yes",
        SSH_HOST,
        remote_command
      ),
      timeout = SSH_TIMEOUT,
      error_on_status = FALSE
    ),
    error = function(e) {
      stop(
        "remote_secret_unavailable", 
        call. = FALSE
      )
    }
  )
  
  if (result$status != 0L || isTRUE(result$timeout)) {
    stop(
      "remote_secret_unavailable",
      call. = FALSE
    )
  }
  
  result$stdout
}


read_secret <- function(relative_path, linux_user) {
  
  if (
    !grepl("^[A-Za-z0-9_.-]+(/[A-Za-z0-9_.-]+)*$", relative_path) ||
    any(strsplit(relative_path, "/", fixed = TRUE)[[1]] %in% c(".", ".."))
  ) {
    stop(
      "invalid_secret_path", 
      call. = FALSE
    )
  }
  
  if (!grepl("^[a-z_][a-z0-9_-]*$", linux_user)) {
    stop(
      "invalid_linux_user",
      call. = FALSE
    )
  }
  
  secret_path <- paste(
    VPS_SECRET_ROOT, 
    relative_path, 
    sep = "/"
  )
  
  if (running_on_vps()) {
    return(read_local_secret(secret_path))
  }
  
  read_remote_secret(
    secret_path, 
    linux_user
  )
}