source("scripts/credential_retrieval.R")

# Database configuration
DATABASE <- "woffl"
SCHEMA <- "public"
DATABASE_USER <- "woffl"
DATABASE_PORT <- 5432L
LOCAL_TUNNEL_PORT <- 15433L

parse_pgpass_line <- function(line) {
  
  fields <- character()
  field <- ""
  escaped <- FALSE
  
  for (char in strsplit(line, "", fixed = TRUE)[[1]]) {
    if (escaped) {
      field <- paste0(field, char)
      escaped <- FALSE
    } else if (char == "\\") {
      escaped <- TRUE
    } else if (char == ":") {
      fields <- c(fields, field)
      field <- ""
    } else {
      field <- paste0(field, char)
    }
  }
  
  if (escaped) {
    stop(
      "invalid_pgpass_format",
      call. = FALSE
    )
  }
  
  c(fields, field)
}


get_database_password <- function() {
  
  pgpass <- read_secret("woffl/pgpass", "woffl")
  lines <- strsplit(pgpass, "\n", fixed = TRUE)[[1]]
  
  for (line in lines) {
    line <- sub("\r$", "", line)
    
    if (!nzchar(line) || startsWith(line, "#")) {
      next
    }
    
    fields <- parse_pgpass_line(line)
    
    if (length(fields) != 5L) {
      stop(
        "invalid_pgpass_format",
        call. = FALSE
      )
    }
    
    if (
      fields[1] %in% c("localhost", "127.0.0.1", "jp-vps-01", "*") &&
      fields[2] %in% c(as.character(DATABASE_PORT), "*") &&
      fields[3] %in% c(DATABASE, "*") &&
      fields[4] %in% c(DATABASE_USER, "*")
    ) {
      if (!nzchar(fields[5])) {
        stop(
          "empty_database_password",
          call. = FALSE
        )
      }
      
      return(fields[5])
    }
  }
  
  stop(
    "database_credentials_missing",
    call. = FALSE
  )
}

with_ssh_tunnel <- function(fun) {
  
  if (running_on_vps()) {
    return(fun())
  }
  
  probe <- tryCatch(
    suppressWarnings(serverSocket(LOCAL_TUNNEL_PORT)),
    error = function(e) {
      stop(
        "tunnel_port_unavailable",
        call. = FALSE
      )
    }
  )
  
  close(probe)
  
  tunnel <- tryCatch(
    processx::process$new(
      "ssh",
      c(
        "-N",
        "-T",
        "-o", "BatchMode=yes",
        "-o", "StrictHostKeyChecking=yes",
        "-o", "ExitOnForwardFailure=yes",
        "-o", "ConnectTimeout=10",
        "-L",
        sprintf(
          "127.0.0.1:%d:127.0.0.1:%d",
          LOCAL_TUNNEL_PORT,
          DATABASE_PORT
        ),
        SSH_HOST
      ),
      stdin = NULL,
      stdout = NULL,
      stderr = NULL,
      cleanup = TRUE,
      cleanup_tree = TRUE
    ),
    error = function(e) {
      stop(
        "tunnel_start_failed",
        call. = FALSE
      )
    }
  )
  
  on.exit({
    tunnel$kill_tree()
    tunnel$wait(timeout = 3000L)
  }, add = TRUE)
  
  deadline <- proc.time()[["elapsed"]] + 15
  ready <- FALSE
  
  while (proc.time()[["elapsed"]] < deadline) {
    if (!tunnel$is_alive()) {
      stop(
        "tunnel_start_failed",
        call. = FALSE
      )
    }
    
    probe <- tryCatch(
      suppressWarnings(
        socketConnection(
          host = "127.0.0.1",
          port = LOCAL_TUNNEL_PORT,
          open = "a+b",
          timeout = 1
        )
      ),
      error = function(e) NULL
    )
    
    if (!is.null(probe)) {
      close(probe)
      ready <- TRUE
      break
    }
    
    Sys.sleep(0.1)
  }
  
  if (!ready) {
    stop(
      "tunnel_start_timeout",
      call. = FALSE
    )
  }
  
  if (!tunnel$is_alive()) {
    stop(
      "tunnel_start_failed",
      call. = FALSE
    )
  }
  
  fun()
}

with_database <- function(fun) {
  
  on_vps <- running_on_vps()
  password <- get_database_password()
  
  with_ssh_tunnel(function() {
    connection <- tryCatch(
      DBI::dbConnect(
        RPostgres::Postgres(),
        dbname = DATABASE,
        host = "127.0.0.1",
        port = if (on_vps) DATABASE_PORT else LOCAL_TUNNEL_PORT,
        user = DATABASE_USER,
        password = password,
        connect_timeout = 10L,
        sslmode = "require",
        options = paste0("-c search_path=", SCHEMA)
      ),
      error = function(e) {
        stop(
          "database_connection_failed",
          call. = FALSE
        )
      }
    )
    
    on.exit(
      DBI::dbDisconnect(connection),
      add = TRUE
    )
    
    fun(connection)
  })
}