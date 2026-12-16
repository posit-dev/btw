#!/usr/bin/env Rapp
#| name: btw
#| description: >
#|   Describe R objects, documentation, and workspace state in LLM-friendly
#|   text. Wraps btw package tools for docs, pkg, info, and cran operations.
#| launcher:
#|   default-packages: [base, datasets, utils, stats, methods]
suppressPackageStartupMessages({
  suppressMessages({
    library(utils)
    library(datasets)
    library(btw)
  })
})

# Global options --------------------------------------------------------------

#| description: Print btw version and exit.
#| negative_alias: false
version <- FALSE

if (version) {
  cat(format(utils::packageVersion("btw")), "\n")
  quit(status = 0)
}

# Helpers ---------------------------------------------------------------------

has_value <- function(x) !is.na(x) && nzchar(x)

btw_dev_package_candidate_dirs <- c(".", "pkg-r", "R")

btw_find_dev_package_dir <- function(package) {
  for (dir in btw_dev_package_candidate_dirs) {
    desc_path <- file.path(dir, "DESCRIPTION")
    if (!file.exists(desc_path)) {
      next
    }
    found <- tryCatch(
      unname(read.dcf(desc_path, fields = "Package")[1, "Package"]),
      error = function(e) NA_character_
    )
    if (!is.na(found) && identical(found, package)) {
      return(dir)
    }
  }
  NULL
}

btw_maybe_load_dev_package <- function(package, no_dev = FALSE) {
  if (no_dev || !has_value(package)) {
    return(invisible(NULL))
  }
  if (!requireNamespace("pkgload", quietly = TRUE)) {
    return(invisible(NULL))
  }

  dev_dir <- btw_find_dev_package_dir(package)
  if (is.null(dev_dir)) {
    return(invisible(NULL))
  }

  dev_dir_display <- if (identical(dev_dir, ".")) {
    ""
  } else {
    cli::format_inline(" from {.path {dev_dir}}")
  }

  cli::cli_progress_step(
    "Loaded in-development package {.pkg {package}}{dev_dir_display} (pass {.field --no-dev} to disable)."
  )
  pkgload::load_all(dev_dir, quiet = TRUE)
  invisible(NULL)
}

btw_json_output <- function(x) {
  cat(
    jsonlite::toJSON(
      x,
      auto_unbox = TRUE,
      pretty = TRUE,
      na = "null",
      null = "null"
    ),
    "\n"
  )
}

btw_output <- function(x) {
  if (is.character(x)) {
    # pass through
  } else if (S7::S7_inherits(x)) {
    x <- S7::prop(x, "value")
  } else {
    stop("Unexpected output type: ", class(x)[[1]], call. = FALSE)
  }
  cat(paste(x, collapse = "\n"), "\n")
}

btw_error <- function(e) {
  msg <- conditionMessage(e)
  msg <- cli::ansi_strip(msg)
  cat(msg, "\n", file = stderr())
  quit(status = 1)
}

btw_self_help <- function(...) {
  script_path <- commandArgs(TRUE)[1]
  Rapp:::print_app_help(script_path, yaml = FALSE, command_path = c(...))
  quit(status = 1)
}

# Command implementations -----------------------------------------------------

btw_docs_help <- function(topic, package, no_dev = FALSE) {
  if (grepl("::", topic, fixed = TRUE)) {
    parts <- strsplit(topic, "::", fixed = TRUE)[[1]]
    if (has_value(package)) {
      warning(
        "Ignoring --package flag; using package from ",
        topic,
        " syntax",
        call. = FALSE
      )
    }
    btw_maybe_load_dev_package(parts[1], no_dev)
    btw_output(btw_this(btw:::as_btw_docs_topic(parts[1], parts[2])))
  } else if (has_value(package)) {
    btw_maybe_load_dev_package(package, no_dev)
    btw_output(btw_this(btw:::as_btw_docs_topic(package, topic)))
  } else {
    result <- tryCatch(
      btw_this(btw:::as_btw_docs_topic(NULL, topic)),
      error = function(e) NULL
    )
    if (is.null(result)) {
      btw_maybe_load_dev_package(topic, no_dev)
      btw_output(btw_this(btw:::as_btw_docs_package(topic)))
    } else {
      btw_output(result)
    }
  }
}

btw_docs_topics <- function(package, only, json = FALSE, no_dev = FALSE) {
  btw_maybe_load_dev_package(package, no_dev)
  if (!only %in% c("", "help", "vignettes")) {
    stop("--only must be \"help\" or \"vignettes\"", call. = FALSE)
  }

  include_help <- only == "" || only == "help"
  include_vignettes <- only == "" || only == "vignettes"

  if (json) {
    out <- list()

    if (include_help) {
      result <- btw:::btw_tool_docs_package_help_topics_impl(package)
      df <- S7::prop(result, "extra")$data
      out$help <- lapply(seq_len(nrow(df)), function(i) {
        list(
          topic_id = df$topic_id[[i]],
          title = df$title[[i]],
          aliases = df$aliases[[i]]
        )
      })
    }

    if (include_vignettes) {
      out$vignettes <- tryCatch(
        {
          result <- btw:::btw_tool_docs_available_vignettes_impl(package)
          df <- S7::prop(result, "extra")$data
          lapply(seq_len(nrow(df)), function(i) {
            list(vignette = df$vignette[[i]], title = df$title[[i]])
          })
        },
        error = function(e) list()
      )
    }

    btw_json_output(out)
    return(invisible(NULL))
  }

  if (include_help) {
    result <- btw:::btw_tool_docs_package_help_topics_impl(package)
    df <- S7::prop(result, "extra")$data
    lines <- mapply(
      function(topic_id, title, aliases) {
        sprintf("* `%s` - %s", topic_id, title)
      },
      df$topic_id,
      df$title,
      df$aliases
    )
    cat(
      "## Help topics\n\n",
      lines,
      sprintf(
        "\nUse `btw docs help %s::<topic>` to read a help page.\n",
        package
      ),
      sep = "\n"
    )
  }

  if (include_vignettes) {
    if (include_help) {
      cat("\n")
    }
    cat("## Vignettes\n\n")
    tryCatch(
      {
        result <- btw:::btw_tool_docs_available_vignettes_impl(package)
        df <- S7::prop(result, "extra")$data
        lines <- sprintf("* `%s` - %s", df$vignette, df$title)
        cat(
          lines,
          sprintf(
            "\nUse `btw docs vignette %s --name <name>` to read a vignette.\n",
            package
          ),
          sep = "\n"
        )
      },
      error = function(e) {
        msg <- cli::ansi_strip(conditionMessage(e))
        cat(msg, "\n")
      }
    )
  }
}

btw_docs_vignette <- function(package, name, list, no_dev = FALSE) {
  btw_maybe_load_dev_package(package, no_dev)
  if (list) {
    btw_output(btw_this(utils::vignette(package = package)))
  } else if (has_value(name)) {
    btw_output(btw_this(utils::vignette(name, package = package)))
  } else {
    result <- tryCatch(
      btw_this(utils::vignette(package, package = package)),
      warning = function(w) NULL,
      error = function(e) NULL
    )
    if (is.null(result)) {
      cat(
        "No introductory vignette found for",
        package,
        "-- available vignettes:\n\n",
        file = stderr()
      )
      btw_output(btw_this(utils::vignette(package = package)))
    } else {
      btw_output(result)
    }
  }
}

btw_docs_news <- function(package, version, search, no_dev = FALSE) {
  btw_maybe_load_dev_package(package, no_dev)
  search_term <- if (has_value(search)) search else ""
  if (!is.null(version)) {
    supplied_version <- version
    version <- sub("^v", "", version)
    if (!grepl("^\\d+(?:[.-]\\d+)*$", version, perl = TRUE)) {
      command <- paste(
        "btw docs news",
        package,
        "--search",
        shQuote(supplied_version)
      )
      cli::cli_abort(c(
        "The optional positional argument to {.code btw docs news} must be a package version.",
        "i" = "To search NEWS, run {.run {command}}."
      ))
    }
  }
  btw_output(
    btw:::btw_tool_docs_package_news_impl(
      package,
      search_term = search_term,
      version = version
    )
  )
}

btw_pkg_document <- function(path) {
  btw_output(btw:::btw_tool_pkg_document_impl(path))
}

btw_pkg_check <- function(path, no_tests = FALSE) {
  btw_output(btw:::btw_tool_pkg_check_impl(path, no_tests))
}

btw_pkg_test <- function(path, filter, reporter) {
  # Run directly rather than via the capturing tool, so file starts are visible
  # to tail -f while tests are still running.
  btw:::btw_pkg_test_run(
    path,
    if (has_value(filter)) filter else NULL,
    reporter
  )
}

btw_pkg_load <- function(path) {
  btw_output(btw:::btw_tool_pkg_load_all_impl(path))
}

btw_pkg_desc <- function(packages, fields = "", json = FALSE) {
  rlang::check_installed("desc", reason = "to read package DESCRIPTION files.")

  always_fields <- c(
    "Package",
    "Version",
    "Title",
    "Description",
    "Date",
    "Date/Publication"
  )
  default_fields <- c(
    always_fields,
    "Authors@R",
    "Author",
    "Maintainer",
    "License",
    "URL",
    "BugReports",
    desc::dep_types,
    "Remotes",
    "Additional_repositories",
    "SystemRequirements",
    "NeedsCompilation"
  )
  description_paths <- vapply(
    packages,
    function(package) system.file("DESCRIPTION", package = package),
    character(1)
  )
  missing <- !nzchar(description_paths)
  if (any(missing)) {
    stop(
      "Package '",
      packages[[which(missing)[[1]]]],
      "' is not installed.",
      call. = FALSE
    )
  }
  descriptions <- lapply(description_paths, function(path) {
    desc::desc(file = path)
  })

  requested_fields <- trimws(strsplit(fields, ",", fixed = TRUE)[[1]])
  requested_fields <- requested_fields[nzchar(requested_fields)]
  include_all <- any(tolower(requested_fields) == "all")

  if (include_all && length(requested_fields) > 1) {
    stop("`all` cannot be combined with other --fields values.", call. = FALSE)
  }

  if (!include_all && length(requested_fields)) {
    available_fields <- unique(unlist(lapply(descriptions, function(x) {
      x$fields()
    })))
    matches <- match(tolower(requested_fields), tolower(available_fields))
    if (anyNA(matches)) {
      stop(
        "Unknown DESCRIPTION field: ",
        paste(requested_fields[is.na(matches)], collapse = ", "),
        call. = FALSE
      )
    }
    selected_fields <- unique(c(always_fields, available_fields[matches]))
  } else {
    selected_fields <- default_fields
  }

  select_fields <- function(description) {
    available <- description$fields()
    if (include_all) {
      return(available)
    }
    matches <- match(tolower(selected_fields), tolower(available))
    available[matches[!is.na(matches)]]
  }

  if (json) {
    output <- lapply(descriptions, function(description) {
      as.list(description$get(select_fields(description)))
    })
    names(output) <- vapply(output, `[[`, character(1), "Package")
    btw_json_output(output)
    return(invisible(NULL))
  }

  output <- Map(
    function(description, path) {
      if (include_all) {
        return(paste(readLines(path, warn = FALSE), collapse = "\n"))
      }

      description$del(setdiff(description$fields(), select_fields(description)))
      description$str(normalize = FALSE, mode = "file")
    },
    descriptions,
    description_paths
  )
  cat(paste(output, collapse = "\n\n---\n\n"), "\n", sep = "")
}

btw_pkg_coverage <- function(path, file, json = FALSE) {
  result <- btw:::btw_tool_pkg_coverage_impl(
    path,
    if (has_value(file)) file else NULL
  )
  if (json) {
    data <- S7::prop(result, "extra")$data
    btw_json_output(if (!is.null(data)) data else list())
  } else {
    btw_output(result)
  }
}

btw_pkg_src_list <- function(
  package,
  all = FALSE,
  json = FALSE,
  no_dev = FALSE
) {
  btw_maybe_load_dev_package(package, no_dev)
  result <- btw:::btw_tool_pkg_src_list_impl(package, all = all)
  if (json) {
    data <- S7::prop(result, "extra")$data
    btw_json_output(if (!is.null(data)) data else list())
  } else {
    btw_output(result)
  }
}

btw_pkg_src_path <- function(packages, json = FALSE) {
  result <- btw:::btw_tool_pkg_src_path_impl(packages)
  if (json) {
    data <- S7::prop(result, "extra")$data
    btw_json_output(if (!is.null(data)) data else list())
  } else {
    btw_output(result)
  }
}

btw_pkg_src_get <- function(package, objects, json = FALSE, no_dev = FALSE) {
  btw_maybe_load_dev_package(package, no_dev)
  result <- btw:::btw_tool_pkg_src_get_impl(package, objects)
  if (json) {
    data <- S7::prop(result, "extra")$data
    btw_json_output(if (!is.null(data)) data else list())
  } else {
    btw_output(result)
  }
}

btw_pkg_src_methods <- function(
  package,
  generics,
  source = FALSE,
  json = FALSE,
  no_dev = FALSE
) {
  btw_maybe_load_dev_package(package, no_dev)
  result <- btw:::btw_tool_pkg_src_methods_impl(
    package,
    generics,
    source = source
  )
  if (json) {
    data <- S7::prop(result, "extra")$data
    btw_json_output(if (!is.null(data)) data else list())
  } else {
    btw_output(result)
  }
}

btw_pkg_src_search <- function(package, terms, json = FALSE, no_dev = FALSE) {
  btw_maybe_load_dev_package(package, no_dev)
  result <- btw:::btw_tool_pkg_src_search_impl(package, terms)
  if (json) {
    data <- S7::prop(result, "extra")$data
    btw_json_output(if (!is.null(data)) data else list())
  } else {
    btw_output(result)
  }
}

btw_system_info <- function(json = FALSE) {
  result <- btw:::btw_tool_sessioninfo_platform_impl()
  if (json) {
    btw_json_output(S7::prop(result, "extra"))
  } else {
    btw_output(result)
  }
}

btw_check_installed <- function(packages, fail = FALSE, json = FALSE) {
  results <- lapply(packages, function(pkg) {
    tryCatch(
      btw:::btw_tool_sessioninfo_is_package_installed_impl(pkg),
      error = function(e) e
    )
  })

  errors <- vapply(results, inherits, logical(1), "error")

  if (json) {
    data <- unname(Map(
      function(pkg, r) {
        if (inherits(r, "error")) {
          list(package = pkg, version = NULL, installed = FALSE)
        } else {
          extra <- S7::prop(r, "extra")
          extra[["installed"]] <- TRUE
          extra
        }
      },
      packages,
      results
    ))
    btw_json_output(data)
  } else {
    for (r in results) {
      if (inherits(r, "error")) {
        cat(cli::ansi_strip(conditionMessage(r)), "\n", file = stderr())
      } else {
        btw_output(r)
      }
    }
  }

  if (fail && any(errors)) quit(status = 1)
}

btw_installed_packages <- function(packages, deps, json = FALSE) {
  deps_val <- if (has_value(deps)) deps else ""
  result <- btw:::btw_tool_sessioninfo_package_impl(packages, deps_val)
  if (json) {
    btw_json_output(S7::prop(result, "extra")$data)
  } else {
    btw_output(result)
  }
}

btw_cran_search <- function(query, format, n, json = FALSE) {
  size <- if (!is.na(n)) {
    n
  } else if (format == "long") {
    5L
  } else {
    20L
  }
  result <- pkgsearch::pkg_search(query, format = format, size = size)
  if (json) {
    df <- as.data.frame(result)
    df[] <- lapply(df, function(col) {
      if (inherits(col, "numeric_version")) as.character(col) else col
    })
    btw_json_output(df)
  } else {
    btw_output(btw_this(result, for_tool_use = TRUE))
  }
}

btw_cran_versions <- function(
  package,
  after = NULL,
  before = NULL,
  json = FALSE
) {
  result <- btw:::btw_tool_cran_versions_impl(
    package,
    after = if (has_value(after)) after else NULL,
    before = if (has_value(before)) before else NULL
  )
  if (json) {
    btw_json_output(S7::prop(result, "extra")$data)
  } else {
    btw_output(result)
  }
}

btw_skills_get <- function(source, skills, all, json = FALSE) {
  is_github <- grepl("/", source, fixed = TRUE)
  skill_dirs <- if (is_github) {
    btw_skills_get_dirs_from_github(source)
  } else {
    btw_skills_get_dirs_from_package(source)
  }

  if (all) {
    btw_skills_get_content_output(skill_dirs, is_github = is_github)
  } else if (length(skills) > 0) {
    dir_names <- basename(skill_dirs)
    missing_skills <- setdiff(skills, dir_names)
    if (length(missing_skills) > 0) {
      stop(
        "Skills not found: ",
        paste(missing_skills, collapse = ", "),
        ". Available: ",
        paste(dir_names, collapse = ", "),
        call. = FALSE
      )
    }
    btw_skills_get_content_output(
      skill_dirs[dir_names %in% skills],
      is_github = is_github
    )
  } else {
    btw_skills_get_list_output(skill_dirs, json = json, is_github = is_github)
  }
}

btw_skills_get_dirs_from_package <- function(package) {
  rlang::check_installed(package, reason = "to list skills from it.")
  skills_dir <- system.file("skills", package = package)
  if (!nzchar(skills_dir) || !dir.exists(skills_dir)) {
    stop("Package '", package, "' does not bundle any skills.", call. = FALSE)
  }
  subdirs <- list.dirs(skills_dir, full.names = TRUE, recursive = FALSE)
  skill_dirs <- subdirs[file.exists(file.path(subdirs, "SKILL.md"))]
  if (length(skill_dirs) == 0) {
    stop("Package '", package, "' does not bundle any skills.", call. = FALSE)
  }
  skill_dirs
}

btw_skills_get_dirs_from_github <- function(repo) {
  rlang::check_installed("gh", reason = "to fetch skills from GitHub.")
  repo_og <- repo
  repo <- btw:::parse_github_repo(repo)

  tmp_zip <- tempfile(fileext = ".zip")
  tryCatch(
    gh::gh(
      "/repos/{owner}/{repo}/zipball/{ref}",
      owner = repo$owner,
      repo = repo$repo,
      ref = repo$ref,
      .destfile = tmp_zip
    ),
    error = function(e) {
      stop(
        "Failed to download from GitHub repository '",
        repo_og,
        "': ",
        conditionMessage(e),
        call. = FALSE
      )
    }
  )

  tmp_dir <- tempfile("btw_gh_skill_")
  utils::unzip(tmp_zip, exdir = tmp_dir)

  skill_files <- list.files(
    tmp_dir,
    pattern = "^SKILL\\.md$",
    recursive = TRUE,
    full.names = TRUE
  )
  if (length(skill_files) == 0) {
    stop(
      "No skills found in GitHub repository '",
      repo_og,
      "'.",
      call. = FALSE
    )
  }
  dirname(skill_files)
}

btw_skills_get_list_output <- function(
  skill_dirs,
  json = FALSE,
  is_github = FALSE
) {
  skills <- lapply(skill_dirs, function(skill_dir) {
    skill_md_path <- file.path(skill_dir, "SKILL.md")
    metadata <- btw:::extract_skill_metadata(skill_md_path)
    name <- if (!is.null(metadata$name) && nzchar(metadata$name)) {
      metadata$name
    } else {
      basename(skill_dir)
    }
    description <- if (!is.null(metadata$description)) {
      metadata$description
    } else {
      ""
    }
    entry <- list(name = name, description = description)
    if (!is_github) {
      entry$location <- skill_md_path
    }
    entry
  })

  if (json) {
    btw_json_output(skills)
    return(invisible(NULL))
  }

  for (skill in skills) {
    location_xml <- if (!is_github) {
      sprintf("<location>%s</location>\n", btw:::xml_escape(skill$location))
    } else {
      ""
    }
    cat(sprintf(
      "<skill>\n<name>%s</name>\n<description>%s</description>\n%s</skill>\n",
      btw:::xml_escape(skill$name),
      btw:::xml_escape(skill$description),
      location_xml
    ))
  }
}

btw_skills_get_content_output <- function(skill_dirs, is_github = FALSE) {
  outputs <- character(length(skill_dirs))
  for (i in seq_along(skill_dirs)) {
    skill_dir <- skill_dirs[[i]]
    skill_md_path <- file.path(skill_dir, "SKILL.md")
    fm <- frontmatter::read_front_matter(skill_md_path)
    skill_text <- if (!is.null(fm$body)) fm$body else ""
    metadata <- if (!is.null(fm$data)) fm$data else list()
    name <- if (!is.null(metadata$name) && nzchar(metadata$name)) {
      metadata$name
    } else {
      basename(skill_dir)
    }
    resources <- btw:::list_skill_resources(skill_dir)
    resources_listing <- format_resources_listing_relative(resources)
    full_content <- paste0(skill_text, resources_listing)
    tag_open <- if (!is_github) {
      sprintf(
        '<skill name="%s" path="%s">',
        btw:::xml_escape(name),
        btw:::xml_escape(skill_dir)
      )
    } else {
      sprintf('<skill name="%s">', btw:::xml_escape(name))
    }
    outputs[[i]] <- sprintf("%s\n%s\n</skill>", tag_open, full_content)
  }
  cat(paste(outputs, collapse = "\n\n"), "\n")
}

format_resources_listing_relative <- function(resources) {
  if (!btw:::has_skill_resources(resources)) {
    return("")
  }
  parts <- "\n\n---\n\n## Bundled Resources\n"
  if (length(resources$scripts) > 0) {
    parts <- c(
      parts,
      "\n\n**Scripts:**\n",
      paste0("- ", file.path("scripts", resources$scripts), collapse = "\n")
    )
  }
  if (length(resources$references) > 0) {
    parts <- c(
      parts,
      "\n\n**References:**\n",
      paste0(
        "- ",
        file.path("references", resources$references),
        collapse = "\n"
      )
    )
  }
  if (length(resources$assets) > 0) {
    parts <- c(
      parts,
      "\n\n**Assets:**\n",
      paste0("- ", file.path("assets", resources$assets), collapse = "\n")
    )
  }
  paste(parts, collapse = "")
}

btw_skills_get_resource <- function(source, skill_name, resources) {
  if (length(resources) == 0) {
    stop("At least one resource path is required", call. = FALSE)
  }

  skill_dirs <- if (grepl("/", source, fixed = TRUE)) {
    btw_skills_get_dirs_from_github(source)
  } else {
    btw_skills_get_dirs_from_package(source)
  }

  skill_dir <- NULL
  for (d in skill_dirs) {
    md <- btw:::extract_skill_metadata(file.path(d, "SKILL.md"))
    if (identical(md$name, skill_name) || identical(basename(d), skill_name)) {
      skill_dir <- d
      break
    }
  }
  if (is.null(skill_dir)) {
    stop(
      "Skill '",
      skill_name,
      "' not found. Available: ",
      paste(basename(skill_dirs), collapse = ", "),
      call. = FALSE
    )
  }

  for (resource_path in resources) {
    full_path <- file.path(skill_dir, resource_path)
    if (!file.exists(full_path)) {
      stop("Resource not found: ", resource_path, call. = FALSE)
    }
    cat(readLines(full_path, warn = FALSE), sep = "\n")
    cat("\n")
  }
}

btw_skills_install <- function(source, skills, scope, overwrite) {
  skills_val <- if (length(skills)) skills else list(NULL)
  scope_val <- if (has_value(scope)) scope else "project"
  overwrite_val <- if (is.na(overwrite)) NULL else overwrite

  if (source == ".") {
    btw_skill_install_project(scope = scope_val, overwrite = overwrite_val)
  } else {
    install_one <- if (grepl("/", source, fixed = TRUE)) {
      btw_skill_install_github
    } else {
      btw_skill_install_package
    }
    for (skill_val in skills_val) {
      install_one(
        source,
        skill = skill_val,
        scope = scope_val,
        overwrite = overwrite_val
      )
    }
  }
}

btw_cran_info <- function(package, json = FALSE) {
  result <- pkgsearch::cran_package(package)
  if (json) {
    btw_json_output(unclass(result))
  } else {
    btw_output(btw_this(result))
  }
}

# Subcommand dispatch ---------------------------------------------------------

#| required: false
switch(
  group <- "",

  #| title: Access R documentation
  docs = {
    #| description: Don't automatically load an in-development package found in the current directory (or its pkg-r/, r/, R/ subfolder).
    no_dev <- FALSE

    switch(
      docs_cmd <- "",

      #| title: List help topics and vignettes for a package
      topics = {
        #| description: Package name.
        package <- NULL
        #| description: Limit output to "help" topics or "vignettes".
        #| short: 'o'
        only <- ""
        #| description: Output as JSON with top-level keys "help" (array of {topic_id, title, aliases[]}) and "vignettes" (array of {vignette, title}).
        json <- FALSE

        tryCatch(
          btw_docs_topics(package, only, json, no_dev),
          error = btw_error
        )
      },

      #| title: Show help for a topic or package
      help = {
        #| description: Help topic, or pkg::topic to scope to a specific package.
        topic <- NULL
        #| description: Package name to scope the help topic.
        #| short: 'p'
        package <- ""

        tryCatch(btw_docs_help(topic, package, no_dev), error = btw_error)
      },

      #| title: Read a package vignette
      vignette = {
        #| description: Package name.
        package <- NULL
        #| description: Vignette name.
        #| short: 'n'
        name <- ""
        #| description: List available vignettes.
        #| short: 'l'
        list <- FALSE

        tryCatch(
          btw_docs_vignette(package, name, list, no_dev),
          error = btw_error
        )
      },

      #| title: Show package NEWS
      news = {
        #| description: Package name.
        package <- NULL
        #| description: Package version whose NEWS entries to show. A leading "v" is accepted.
        #| required: false
        version <- NULL
        #| description: Search term to filter NEWS entries.
        #| short: 's'
        search <- ""

        tryCatch(
          btw_docs_news(package, version, search, no_dev),
          error = btw_error
        )
      }
    )
    if (docs_cmd == "") btw_self_help("docs")
  },

  #| title: Work with an R package under development
  pkg = {
    #| description: Path to package directory.
    path <- "."

    switch(
      pkg_cmd <- "",

      #| title: Generate package documentation
      document = {
        tryCatch(btw_pkg_document(path), error = btw_error)
      },

      #| title: Run R CMD check
      check = {
        #| description: Skip tests during the check (R CMD check --no-tests).
        no_tests <- FALSE
        tryCatch(btw_pkg_check(path, no_tests), error = btw_error)
      },

      #| title: Run package tests
      #| description: >
      #|   Run testthat tests. compact (default) streams file starts and results
      #|   with timing; minimal is a good choice for short, non-streaming output.
      test = {
        #| description: Regex to filter test files.
        #| short: 'f'
        filter <- ""
        #| description: >
        #|   compact (default) shows per-file progress and timing. minimal shows
        #|   failures and a final summary. Other testthat reporter names work too.
        reporter <- "compact"
        tryCatch(btw_pkg_test(path, filter, reporter), error = btw_error)
      },

      #| title: Load package with pkgload
      load = {
        tryCatch(btw_pkg_load(path), error = btw_error)
      },

      #| title: Show package DESCRIPTION files
      desc = {
        #| description: Installed package names.
        #| required: true
        `packages...` <- c()
        #| description: Comma-separated fields to include, or "all". Package identity fields are always included.
        #| short: 'f'
        fields <- ""
        #| description: Output parsed DESCRIPTION fields as a JSON object keyed by package name.
        json <- FALSE
        tryCatch(btw_pkg_desc(`packages...`, fields, json), error = btw_error)
      },

      #| title: Measure package test coverage
      coverage = {
        #| description: Filename for line-level coverage details.
        file <- ""
        #| description: Output as JSON.
        json <- FALSE
        tryCatch(btw_pkg_coverage(path, file, json), error = btw_error)
      },

      #| title: Inspect package source code
      src = {
        #| description: Don't automatically load an in-development package found in the current directory (or its pkg-r/, r/, R/ subfolder).
        no_dev <- FALSE

        switch(
          src_cmd <- "",

          #| title: List objects in a package namespace
          list = {
            #| description: Package name.
            #| required: true
            package <- NULL
            #| description: Include internal (non-exported) objects.
            #| short: 'a'
            all <- FALSE
            #| description: Output as JSON.
            json <- FALSE
            tryCatch(
              btw_pkg_src_list(package, all, json, no_dev),
              error = btw_error
            )
          },

          #| title: Show install paths for packages
          path = {
            #| description: Package names.
            #| required: true
            `packages...` <- c()
            #| description: Output as JSON.
            json <- FALSE
            tryCatch(
              btw_pkg_src_path(`packages...`, json),
              error = btw_error
            )
          },

          #| title: Get source for objects in a package
          get = {
            #| description: Package name.
            #| required: true
            package <- NULL
            #| description: Object names to fetch.
            #| required: true
            `objects...` <- c()
            #| description: Output as JSON.
            json <- FALSE
            tryCatch(
              btw_pkg_src_get(package, `objects...`, json, no_dev),
              error = btw_error
            )
          },

          #| title: List methods of generics in a package
          methods = {
            #| description: Package name.
            #| required: true
            package <- NULL
            #| description: Generic names.
            #| required: true
            `generics...` <- c()
            #| description: Include rendered source for each method.
            #| short: 's'
            source <- FALSE
            #| description: Output as JSON.
            json <- FALSE
            tryCatch(
              btw_pkg_src_methods(package, `generics...`, source, json, no_dev),
              error = btw_error
            )
          },

          #| title: Search package source code
          search = {
            #| description: Package name.
            #| required: true
            package <- NULL
            #| description: Search terms.
            #| required: true
            `terms...` <- c()
            #| description: Output as JSON.
            json <- FALSE
            tryCatch(
              btw_pkg_src_search(package, `terms...`, json, no_dev),
              error = btw_error
            )
          }
        )
        if (src_cmd == "") btw_self_help("pkg", "src")
      }
    )
    if (pkg_cmd == "") btw_self_help("pkg")
  },

  #| title: "[Deprecated] Inspect the R session and environment"
  info = {
    switch(
      info_cmd <- "",
      platform = {},
      packages = {
        `packages...` <- c()
        deps <- ""
        check <- FALSE
      }
    )
    cat(
      "btw info is deprecated. Use:\n",
      "  btw system-info        (was: btw info platform)\n",
      "  btw check-installed    (was: btw info packages --check)\n",
      "  btw installed-packages (was: btw info packages)\n",
      file = stderr()
    )
    quit(status = 1)
  },

  #| title: Show platform and R session info
  system_info = {
    #| description: "Output as JSON object with fields: r_version, os, system, ui, language, locale, encoding, timezone, date."
    json <- FALSE

    tryCatch(btw_system_info(json), error = btw_error)
  },

  #| title: Check if packages are installed
  check_installed = {
    #| description: Package names to check.
    #| required: true
    `packages...` <- c()
    #| description: Exit with a non-zero status if any package is not installed.
    fail <- FALSE
    #| description: "Output as JSON array of objects with fields: package (string), version (string or null if not installed), installed (bool)."
    json <- FALSE

    tryCatch(btw_check_installed(`packages...`, fail, json), error = btw_error)
  },

  #| title: Show installed package versions
  installed_packages = {
    #| description: Package names to query.
    #| required: true
    `packages...` <- c()
    #| description: "Dependency types to include. Use TRUE for all types, FALSE for none, or a comma-separated list of types: Depends, Imports, Suggests, LinkingTo, Enhances."
    deps <- ""
    #| description: "Output as JSON array of objects with fields: package, ondiskversion, loadedversion, path, loadedpath, attached, is_base, date, source, md5ok, library."
    json <- FALSE

    tryCatch(
      btw_installed_packages(`packages...`, deps, json),
      error = btw_error
    )
  },

  #| title: Query CRAN package metadata
  cran = {
    #| description: Output as JSON.
    json <- FALSE

    switch(
      cran_cmd <- "",

      #| title: Search CRAN for packages
      search = {
        #| description: Search query.
        query <- NULL
        #| description: Result format (short or long).
        format <- "short"
        #| description: Number of results.
        #| short: 'n'
        n <- NA_integer_

        tryCatch(btw_cran_search(query, format, n, json), error = btw_error)
      },

      #| title: Show CRAN metadata for a package
      info = {
        #| description: Package name.
        package <- NULL
        tryCatch(btw_cran_info(package, json), error = btw_error)
      },

      #| title: List CRAN package releases
      #| examples:
      #|   - "# List v1.1.4 and every newer release"
      #|   - "btw cran versions dplyr --json | jq --arg version '1.1.4' 'first(.[] | select(.version == $version)) as $release | map(select(.released_at >= $release.released_at))'"
      versions = {
        #| description: Package name.
        package <- NULL
        #| description: Only return releases on or after this ISO date (YYYY-MM-DD).
        after <- ""
        #| description: Only return releases on or before this ISO date (YYYY-MM-DD).
        before <- ""
        tryCatch(
          btw_cran_versions(package, after, before, json),
          error = btw_error
        )
      }
    )
    if (cran_cmd == "") btw_self_help("cran")
  },

  #| title: Manage btw skills
  skills = {
    switch(
      skills_cmd <- "",

      #| title: List available skills from a package or GitHub repository
      #| examples:
      #|   - btw skills list btw
      #|   - btw skills list posit-dev/btw
      list = {
        #| description: Package name (e.g. "btw") or GitHub repo spec (e.g. "posit-dev/btw").
        source <- NULL
        #| description: "Output as JSON array of objects with fields: name, description, location."
        json <- FALSE

        tryCatch(btw_skills_get(source, c(), FALSE, json), error = btw_error)
      },

      #| title: Fetch skills from a package or GitHub repository
      #| examples:
      #|   - btw skills get btw
      #|   - btw skills get btw r-btw-cli
      #|   - btw skills get btw --all
      #|   - btw skills get posit-dev/btw my-skill
      get = {
        #| description: Package name (e.g. "btw") or GitHub repo spec (e.g. "posit-dev/btw").
        source <- NULL
        #| description: "Skill names to fetch. If omitted, lists available skills."
        `skills...` <- c()
        #| description: Fetch all skills from the source.
        all <- FALSE

        tryCatch(btw_skills_get(source, `skills...`, all), error = btw_error)
      },

      #| title: Fetch a resource file from a skill
      #| examples:
      #|   - btw skills resource posit-dev/skills shiny-bslib references/accordions.md
      #|   - btw skills resource posit-dev/skills shiny-bslib references/accordions.md references/best-practices.md
      resource = {
        #| description: Package name (e.g. "btw") or GitHub repo spec (e.g. "posit-dev/btw").
        source <- NULL
        #| description: Skill name.
        skill <- NULL
        #| description: Resource paths relative to the skill directory.
        `resources...` <- c()

        tryCatch(
          btw_skills_get_resource(source, skill, `resources...`),
          error = btw_error
        )
      },

      #| title: Install a skill from a package or GitHub repository
      install = {
        #| description: Package name (e.g. "btw"), GitHub repo spec (e.g. "posit-dev/btw"), or "." to install skills from all project dependencies (requires renv).
        source <- NULL
        #| description: Skill name to install (if the source has multiple skills).
        #| short: 's'
        #| action: append
        skill <- c()
        #| description: Scope for installation ("project" or "user").
        scope <- "project"
        #| description: Overwrite an existing skill if it is already installed.
        overwrite <- FALSE

        tryCatch(
          btw_skills_install(source, skill, scope, overwrite),
          error = btw_error
        )
      }
    )
    if (skills_cmd == "") btw_self_help("skills")
  },

  #| title: Show btw CLI usage guide for AI agents
  help = {
    skill_path <- system.file(
      "cli-skill",
      "r-btw-cli",
      "SKILL.md",
      package = "btw"
    )
    if (!nzchar(skill_path)) {
      cat("btw CLI skill not found.\n", file = stderr())
      quit(status = 1)
    }
    cat(frontmatter::read_front_matter(skill_path)$body, "\n")
  },

  #| title: Run btw_app() in the current directory
  app = {
    #| description: The client (provider/model string) to use
    client <- ""

    #| description: Comma-separated list of btw tools to enable in the app (by name or group).
    tools <- ""

    #| description: Path to a `btw.md` file.
    path_btw <- ""

    tools <- if (has_value(tools)) {
      strsplit(tools, ",", fixed = TRUE)[[1]]
    }

    btw::btw_app(
      client = if (has_value(client)) client,
      tools = tools,
      path_btw = if (has_value(path_btw)) path_btw
    )
  }
)

if (group == "") {
  btw_self_help()
}
