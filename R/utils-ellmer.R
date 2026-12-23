client_get_models <- function(client) {
  models_list <- asNamespace("ellmer")[["models_list"]]

  tryCatch(
    models_list(client),
    error = function(e) {
      cli::cli_warn(
        "Failed to fetch models for provider {client$get_provider()@name}",
        parent = e
      )
      NULL
    }
  )
}

btw_client_config_name <- function(cfg) {
  if (is_string(cfg)) {
    return(cfg)
  }
  if (is.list(cfg) && !inherits(cfg, "Chat") && !is.null(cfg$provider)) {
    if (!is.null(cfg$model)) {
      return(paste0(cfg$provider, "/", cfg$model))
    }
    return(cfg$provider)
  }
  if (inherits(cfg, "Chat")) {
    provider <- tryCatch(cfg$get_provider()@name, error = function(e) NULL)
    model <- tryCatch(cfg$get_model(), error = function(e) NULL)
    if (!is.null(provider) && !is.null(model)) {
      return(paste0(provider, "/", model))
    }
    return(model %||% provider %||% "unknown")
  }
  "unknown"
}

deduplicate_names <- function(nms) {
  result <- nms
  for (nm in unique(nms[duplicated(nms)])) {
    idx <- which(nms == nm)
    result[idx] <- paste0(nm, " (", seq_along(idx), ")")
  }
  result
}

# Returns NULL (no selector), "provider" (lazy fetch), or list of btw.md client configs
app_resolve_model_choices <- function(
  model_choices,
  path_btw,
  client_name = NULL,
  client_is_object = FALSE
) {
  if (model_choices == "none") {
    return(NULL)
  }
  if (model_choices == "provider") {
    return("provider")
  }

  config <- read_btw_file(path_btw)
  btw_models <- config$client

  if (is.null(btw_models)) {
    return(if (model_choices == "btw_md") NULL else "provider")
  }

  # A YAML string array parses to a character vector; convert to a list first.
  if (is.character(btw_models) && length(btw_models) > 1) {
    btw_models <- as.list(btw_models)
  }

  if (is_list(btw_models)) {
    # A single-client config (e.g. `client: {provider: openai, model: ...}`) is a
    # flat named list with a top-level `provider` key — not a switchable client array.
    if (!is.null(btw_models$provider)) {
      return(if (model_choices == "btw_md") NULL else "provider")
    }

    # Auto-name unnamed lists (e.g. YAML arrays) from their provider/model fields.
    if (!all(nzchar(names2(btw_models)))) {
      nms <- vapply(btw_models, btw_client_config_name, character(1))
      btw_models <- stats::setNames(btw_models, deduplicate_names(nms))
    }

    if (all(nzchar(names2(btw_models)))) {
      # A directly-passed Chat object is not a btw.md alias; use its own provider.
      if (model_choices == "auto" && client_is_object) {
        return("provider")
      }
      if (
        model_choices == "auto" &&
          !is.null(client_name) &&
          is.null(resolve_model_choice_name(client_name, names(btw_models)))
      ) {
        return("provider")
      }
      # A single btw.md client gives a pointless one-item selector; show all
      # provider models instead so the user can actually switch models.
      if (model_choices == "auto" && length(btw_models) == 1) {
        return("provider")
      }
      return(btw_models)
    }
  }

  if (model_choices == "btw_md") NULL else "provider"
}

resolve_model_choice_name <- function(name, choices) {
  idx <- match(tolower(name), tolower(choices))
  if (is.na(idx)) NULL else choices[[idx]]
}

client_models_from_config <- function(client_config) {
  aliases <- client_aliases(client_config)
  if (is.null(aliases)) {
    return(NULL)
  }

  model_ids <- vapply(
    client_config,
    function(cfg) {
      if (is_string(cfg)) {
        parts <- strsplit(cfg, "/", fixed = TRUE)[[1]]
        if (length(parts) > 1) paste(parts[-1], collapse = "/") else ""
      } else if (is.list(cfg) && !inherits(cfg, "Chat")) {
        cfg$model %||% ""
      } else if (inherits(cfg, "Chat")) {
        cfg$get_model()
      } else {
        ""
      }
    },
    character(1)
  )

  valid <- nzchar(model_ids)
  if (!any(valid)) {
    return(NULL)
  }

  model_ids[valid]
}

turns_replace_thinking <- function(turns) {
  lapply(turns, function(turn) {
    turn@contents <- lapply(turn@contents, function(content) {
      if (S7::S7_inherits(content, ellmer::ContentThinking)) {
        ellmer::ContentText(format(content))
      } else {
        content
      }
    })
    turn
  })
}

btw_prompt <- function(path, ..., .envir = parent.frame()) {
  path <- system.file("prompts", path, package = "btw")
  ellmer::interpolate_file(path, ..., .envir = .envir)
}

chat_get_tokens <- function(client) {
  tokens <- tryCatch(
    client$get_tokens(),
    error = function(e) NULL
  )
  if (is.null(tokens)) {
    return(NULL)
  }

  input_tokens <- 0
  output_tokens <- 0
  cached_tokens <- 0

  if (!is.null(tokens) && nrow(tokens) > 0) {
    # output tokens are by turn, so we sum them all
    if ("output" %in% colnames(tokens)) {
      output_tokens <- sum(tokens$output)
    }
    # input and cached tokens are accumulated in the last API call
    if ("input" %in% colnames(tokens)) {
      input_tokens <-
        tokens$input[[length(tokens$input)]]
    }
    if ("cached_input" %in% colnames(tokens)) {
      cached_tokens <- tokens$cached_input[[
        length(tokens$cached_input)
      ]]
    }
  }

  list(
    input = input_tokens,
    output = output_tokens,
    cached = cached_tokens
  )
}

chat_get_cost <- function(client) {
  tryCatch(
    client$get_cost(),
    error = function(e) NA
  )
}

# Built-in tool wrapping ---------------------------------------------------

ellmer_ToolBuiltIn <- function() {
  asNamespace("ellmer")[["ToolBuiltIn"]]
}

built_in_tool_info <- function(name) {
  switch(
    name,
    web_search = list(
      title = "Web Search",
      description = "Search the web for up-to-date information.",
      read_only_hint = TRUE,
      open_world_hint = TRUE
    ),
    web_fetch = list(
      title = "Web Fetch",
      description = "Fetch and read content from web URLs.",
      read_only_hint = TRUE,
      open_world_hint = FALSE
    ),
    list(
      title = to_title_case(gsub("_", " ", name)),
      description = sprintf("A provider built-in %s tool.", name)
    )
  )
}

# Give provider built-in tools (web_search, web_fetch, ...) the display
# metadata btw's tool UI expects. ellmer's ToolBuiltIn class is not exported,
# and S7 >= 1.0.0 refuses to create subclasses of unexported classes from
# other packages, so we annotate the built-in tools in place instead of
# subclassing them.
wrap_built_in_tools <- function(client) {
  ToolBuiltIn <- ellmer_ToolBuiltIn()
  if (is.null(ToolBuiltIn)) {
    return(invisible(client))
  }

  tools <- client$get_tools()
  tools <- map(tools, function(tool) {
    if (!S7::S7_inherits(tool, ToolBuiltIn)) {
      return(tool)
    }
    if (identical(tool@annotations$btw_group, "built-in")) {
      return(tool)
    }
    info <- built_in_tool_info(tool@name)
    tool@description <- info$description
    tool@annotations <- compact(list(
      title = info$title,
      btw_group = "built-in",
      icon = tool_group_icon("built-in"),
      read_only_hint = info$read_only_hint,
      open_world_hint = info$open_world_hint
    ))
    tool
  })
  client$set_tools(tools)
  invisible(client)
}

wrap_tools_with_options <- function(client, options) {
  if (length(options) == 0) {
    return(invisible(client))
  }

  tools <- client$get_tools()
  if (length(tools) == 0) {
    return(invisible(client))
  }

  tools <- map(tools, wrap_tool_with_options, options = options)
  client$set_tools(tools)
  invisible(client)
}

wrap_tool_with_options <- function(tool, options) {
  if (!inherits(tool, "ellmer::ToolDef") || length(options) == 0) {
    return(tool)
  }

  tool_fun <- S7::S7_data(tool)
  tool_env <- fn_env(tool_fun)
  if (
    env_has(tool_env, ".btw_tool_fun") &&
      env_has(tool_env, ".btw_tool_options")
  ) {
    options <- utils::modifyList(
      tool_env$.btw_tool_options,
      options,
      keep.null = TRUE
    )
    tool_fun <- tool_env$.btw_tool_fun
  }

  env <- new_environment(
    list(.btw_tool_fun = tool_fun, .btw_tool_options = options),
    parent = ns_env("btw")
  )
  wrapped_tool <- new_function(
    fn_fmls(tool_fun),
    expr({
      withr::local_options(
        base::environment(base::sys.function())$.btw_tool_options
      )
      base::do.call(
        base::environment(base::sys.function())$.btw_tool_fun,
        base::as.list(base::match.call())[-1L],
        envir = base::parent.frame()
      )
    }),
    env = env
  )
  S7::S7_data(tool) <- wrapped_tool
  tool
}
