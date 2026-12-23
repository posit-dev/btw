local_enable_tools()
local_mocked_bindings(
  btw_skills_system_prompt = function(...) "",
  any_skills_exist = function(...) TRUE
)
local_sessioninfo_quarto_version()
withr::local_options(btw.client.quiet = TRUE)

describe("btw_client() chat client", {
  withr::local_envvar(list(ANTHROPIC_API_KEY = "beep"))

  it("works with `btw.client` option", {
    local_options(
      btw.client = ellmer::chat_anthropic(
        system_prompt = "I like to have my own system prompt."
      )
    )

    with_mocked_platform(ide = "rstudio", {
      chat <- btw_client(path_btw = FALSE)
    })

    expect_match(
      chat$get_system_prompt(),
      "I like to have my own system prompt"
    )
    expect_match(chat$get_system_prompt(), "You have access to tools")
    expect_no_match(
      getOption("btw.client")$get_system_prompt(),
      "You have access to tools"
    )

    skip_if_not_snapshot_env()
    expect_snapshot(print(chat), transform = scrub_system_info)
  })

  it("works in the basic case", {
    data_foo <- mtcars

    expect_error(btw_client(data_foo), class = "rlib_error_dots_nonempty")

    chat <- btw_client(path_btw = FALSE)
    expect_s3_class(chat, "Chat")
  })

  it("modifies `client` argument in place", {
    client <- ellmer::chat_anthropic(
      system_prompt = "I like to make my own chat client.",
    )

    chat <- btw_client(client = client, path_btw = FALSE)
    # Modifies in place
    expect_identical(chat, client)
  })

  it("accepts a provider string", {
    expected_client <- ellmer::chat_anthropic()
    chat <- btw_client(client = "anthropic", path_btw = FALSE)
    expect_equal(chat$get_provider(), expected_client$get_provider())
  })

  it("accepts a provider/model string", {
    expected_client <- ellmer::chat_anthropic(
      model = "claude-3-7-sonnet-20250219"
    )
    # Suppress deprecation warnings from internal tool validation
    withr::local_options(lifecycle_verbosity = "quiet")
    chat <- btw_client(client = "anthropic/claude-3-7-sonnet-20250219")
    expect_equal(chat$get_provider(), expected_client$get_provider())
  })
})

test_that("btw_client() adds `btw.md` context file to system prompt", {
  withr::local_envvar(list(ANTHROPIC_API_KEY = "beep"))

  wd <- withr::local_tempdir(
    tmpdir = file.path(tempdir(), "btw-proj", "subtask")
  )
  withr::local_dir(wd)

  writeLines(
    con = file.path(wd, "..", "btw.md"),
    c(
      "* Prefer solutions that use {tidyverse}",
      "* Always use `=` for assignment",
      "* Always use the native base-R pipe `|>` for piped expressions"
    )
  )

  with_mocked_platform(ide = "rstudio", {
    chat <- btw_client(
      client = ellmer::chat_anthropic(
        system_prompt = "I like to have my own system prompt."
      )
    )
  })

  expect_match(chat$get_system_prompt(), "# Project Context", fixed = TRUE)
  expect_match(
    chat$get_system_prompt(),
    "Always use `=` for assignment",
    fixed = TRUE
  )

  skip_if_not_snapshot_env()
  expect_snapshot(print(chat), transform = scrub_system_info)
})

describe("btw_client() with context files", {
  withr::local_envvar(list(OPENAI_API_KEY = "beep"))

  wd <- withr::local_tempdir(
    tmpdir = file.path(tempdir(), "btw-proj", "subtask")
  )
  withr::local_dir(wd)

  writeLines(
    con = file.path(wd, "..", "btw.md"),
    c(
      "---",
      "client:",
      "  provider: openai",
      "  model: gpt-4o",
      "  system_prompt: I like to have my own system prompt",
      "tools: docs",
      "---",
      "",
      "* Prefer solutions that use {tidyverse}",
      "* Always use `=` for assignment",
      "* Always use the native base-R pipe `|>` for piped expressions"
    )
  )

  it("uses `btw.md` for client settings and system prompt", {
    with_mocked_platform(ide = "rstudio", {
      chat <- btw_client()
    })

    expect_equal(chat$get_model(), "gpt-4o")
    expect_true(inherits(
      chat$.__enclos_env__$private$provider,
      "ellmer::ProviderOpenAI"
    ))

    expect_match(chat$get_system_prompt(), "# Project Context", fixed = TRUE)
    expect_match(
      chat$get_system_prompt(),
      "Always use `=` for assignment",
      fixed = TRUE
    )
  })

  it("uses AGENTS.md as an alias of btw.md", {
    with_mocked_platform(ide = "rstudio", {
      chat_btw <- btw_client()
    })

    fs::file_move(fs::path(wd, "../btw.md"), fs::path(wd, "../AGENTS.md"))
    withr::defer(
      fs::file_move(fs::path(wd, "../AGENTS.md"), fs::path(wd, "../btw.md"))
    )

    with_mocked_platform(ide = "rstudio", {
      chat_agents <- btw_client()
    })

    expect_equal(chat_agents, chat_btw)
  })

  it("uses CLAUDE.md but ignores its YAML frontmatter", {
    # Move btw.md out of the way so CLAUDE.md is found
    fs::file_move(fs::path(wd, "../btw.md"), fs::path(wd, "../btw-backup.md"))
    withr::defer(
      fs::file_move(fs::path(wd, "../btw-backup.md"), fs::path(wd, "../btw.md"))
    )

    # Create CLAUDE.md with YAML frontmatter that has client config
    writeLines(
      con = file.path(wd, "..", "CLAUDE.md"),
      c(
        "---",
        "client:",
        "  provider: openai",
        "  model: gpt-5",
        "tools: btw_tool_docs_vignette",
        "---",
        "",
        "* Use CLAUDE.md style guidelines",
        "* YAML config should be ignored"
      )
    )
    withr::defer(unlink(file.path(wd, "..", "CLAUDE.md")))

    with_mocked_platform(ide = "rstudio", {
      chat_claude <- btw_client()
    })

    # Body content should be in system prompt
    expect_match(
      chat_claude$get_system_prompt(),
      "Use CLAUDE.md style guidelines",
      fixed = TRUE
    )
    expect_match(
      chat_claude$get_system_prompt(),
      "YAML config should be ignored",
      fixed = TRUE
    )

    # YAML config should be ignored
    client_default <- btw_default_chat_client()
    expect_equal(chat_claude$get_model(), client_default$get_model())
    expect_equal(
      chat_claude$get_provider()@name,
      client_default$get_provider()@name
    )
    expect_gt(length(chat_claude$get_tools()), 1)
  })

  it("includes llms.txt content in system prompt", {
    writeLines(
      con = file.path(wd, "llms.txt"),
      "EXTRA CONTEXT FROM llms.txt"
    )

    with_mocked_platform(ide = "rstudio", {
      chat <- btw_client()
    })

    expect_match(chat$get_system_prompt(), "# Project Context", fixed = TRUE)
    expect_match(
      chat$get_system_prompt(),
      "Always use `=` for assignment",
      fixed = TRUE
    )
    expect_match(
      chat$get_system_prompt(),
      "EXTRA CONTEXT FROM llms.txt",
      fixed = TRUE
    )
  })

  it("finds `btw.md` in parent directories", {
    with_mocked_platform(ide = "rstudio", {
      chat <- btw_client(path_llms_txt = FALSE)
    })

    fs::file_move("../btw.md", "../btw-context.md")
    with_mocked_platform(ide = "rstudio", {
      chat_parent <-
        btw_client(path_btw = "../btw-context.md", path_llms_txt = FALSE)
    })

    expect_equal(
      chat_parent$get_system_prompt(),
      chat$get_system_prompt()
    )

    skip_if_not_snapshot_env()
    expect_snapshot(print(chat), transform = scrub_system_info)
  })

  it("uses `llms.txt` in wd and `btw.md` from parent", {
    fs::file_move("../btw-context.md", "../btw.md")

    with_mocked_platform(ide = "rstudio", {
      chat_parent_llms <- btw_client()
    })

    skip_if_not_snapshot_env()
    expect_snapshot(print(chat_parent_llms), transform = scrub_system_info)
  })

  it("accepts a string for `client`", {
    btw_md <- withr::local_tempfile(fileext = ".md")

    writeLines(
      con = btw_md,
      c(
        "---",
        "client: openai/gpt-4.1-nano",
        "tools: docs",
        "---",
        "",
        "* Prefer solutions that use {tidyverse}",
        "* Always use `=` for assignment",
        "* Always use the native base-R pipe `|>` for piped expressions"
      )
    )

    expected_client <- ellmer::chat_openai(model = "gpt-4.1-nano")
    chat <- btw_client(path_btw = btw_md)
    expect_equal(chat$get_provider(), expected_client$get_provider())
  })

  it("throws if `path_btw` is provided but doesn't exist", {
    expect_error(
      btw_client(path_btw = tempfile())
    )
  })
})

describe("btw_client() project vs user settings", {
  withr::local_envvar(list(OPENAI_API_KEY = "beep", ANTHROPIC_API_KEY = "boop"))

  project_dir <- withr::local_tempdir("btw-test-project-")
  withr::local_dir(project_dir)

  path_user_btw <- withr::local_tempfile(fileext = ".md")
  local_mocked_bindings(
    path_find_user = function(filename, ...) {
      if (filename == "btw.md") path_user_btw else NULL
    }
  )

  it("falls through to use client settings from user-level btw.md", {
    writeLines(
      con = path_user_btw,
      c(
        "---",
        "client:",
        "  provider: openai",
        "  model: gpt-4o",
        "---",
        "User level context"
      )
    )
    withr::defer(unlink(path_user_btw))

    # Create project-level btw.md with different client settings
    writeLines(
      con = "btw.md",
      c(
        "---",
        "client:",
        "  provider: anthropic",
        "  model: claude-3-5-sonnet-20241022",
        "---",
        "Project level context"
      )
    )
    withr::defer(unlink("btw.md"))

    with_mocked_platform(ide = "rstudio", {
      chat <- btw_client(path_llms_txt = FALSE)
    })

    # Should use project's client settings
    expect_equal(chat$get_model(), "claude-3-5-sonnet-20241022")
    expect_s3_class(chat$get_provider(), "ellmer::ProviderAnthropic")

    skip_if_not_snapshot_env()
    expect_snapshot(print(chat), transform = scrub_system_info)
  })

  it("falls back to user client settings when project has no client", {
    # User-level btw.md with client settings
    writeLines(
      c(
        "---",
        "client:",
        "  provider: openai",
        "  model: gpt-4o",
        "---",
        "User level context"
      ),
      path_user_btw
    )
    withr::defer(unlink(path_user_btw))

    # Project-level btw.md WITHOUT client field
    writeLines(
      con = "btw.md",
      c(
        "---",
        "tools: docs",
        "---",
        "Project level context only"
      )
    )
    withr::defer(unlink("btw.md"))

    with_mocked_platform(ide = "rstudio", {
      chat <- btw_client(path_llms_txt = FALSE)
    })

    # Should fall back to user's client settings
    expect_equal(chat$get_model(), "gpt-4o")
    expect_s3_class(chat$get_provider(), "ellmer::ProviderOpenAI")

    skip_if_not_snapshot_env()
    expect_snapshot(print(chat), transform = scrub_system_info)
  })

  it("concatenates user and project prompts with separator", {
    # User-level btw.md with prompt
    writeLines(
      c(
        "---",
        "client:",
        "  provider: openai",
        "---",
        "USER_GLOBAL_RULES"
      ),
      path_user_btw
    )
    withr::defer(unlink(path_user_btw))

    # Project-level AGENTS.md with prompt
    writeLines(
      con = "AGENTS.md",
      c(
        "PROJECT_SPECIFIC_RULES"
      )
    )
    withr::defer(unlink("AGENTS.md"))

    with_mocked_platform(ide = "rstudio", {
      chat <- btw_client(path_llms_txt = FALSE)
    })

    system_prompt <- chat$get_system_prompt()

    # Should contain both prompts
    expect_match(system_prompt, "USER_GLOBAL_RULES", fixed = TRUE)
    expect_match(system_prompt, "PROJECT_SPECIFIC_RULES", fixed = TRUE)

    # Should have separator between them
    expect_match(system_prompt, "\n\n---\n\n", fixed = TRUE)

    # User prompt should come first
    user_pos <- gregexpr("USER_GLOBAL_RULES", system_prompt)[[1]][1]
    project_pos <- gregexpr("PROJECT_SPECIFIC_RULES", system_prompt)[[1]][1]
    expect_true(user_pos < project_pos)
  })

  it("deep merges options from user and project", {
    writeLines(
      c(
        "---",
        "client:",
        "  provider: openai",
        "options:",
        "  cache_size: 100",
        "  timeout: 30",
        "---",
        "User level"
      ),
      path_user_btw
    )
    withr::defer(unlink(path_user_btw))

    writeLines(
      con = "btw.md",
      c(
        "---",
        "client:",
        "  provider: openai",
        "options:",
        "  timeout: 60",
        "  feature_x: true",
        "---",
        "Project level"
      )
    )
    withr::defer(unlink("btw.md"))

    config <- read_btw_file()

    # Should have all options, with project overriding user
    expect_equal(config$options$btw.cache_size, 100) # From user
    expect_equal(config$options$btw.timeout, 60) # From project (overrides user)
    expect_equal(config$options$btw.feature_x, TRUE) # From project
  })

  it("doesn't read the user-level file twice when path_btw points at it", {
    writeLines(
      c("home btw instructions"),
      path_user_btw
    )
    withr::defer(unlink(path_user_btw))

    config <- read_btw_file(list(project = path_user_btw))
    expect_equal(config$btw_system_prompt, "home btw instructions")
  })

  it("uses only project tools when defined", {
    writeLines(
      c(
        "---",
        "client:",
        "  provider: openai",
        "tools: [env, files]",
        "---",
        "User level"
      ),
      path_user_btw
    )
    withr::defer(unlink(path_user_btw))

    writeLines(
      con = "btw.md",
      c(
        "---",
        "client:",
        "  provider: openai",
        "tools: docs",
        "---",
        "Project level"
      )
    )
    withr::defer(unlink("btw.md"))

    with_mocked_platform(ide = "rstudio", {
      chat <- btw_client(path_llms_txt = FALSE)
    })

    tool_names <- names(chat$get_tools())
    # Should have docs tools from project
    expect_true(any(grepl("btw_tool_docs", tool_names)))
    # Should NOT have env/files tools from user
    expect_false(any(grepl("btw_tool_env", tool_names)))
    expect_false(any(grepl("btw_tool_files", tool_names)))
  })

  it("uses user tools when project has no tools", {
    writeLines(
      c(
        "---",
        "client:",
        "  provider: openai",
        "tools: docs",
        "---",
        "User level"
      ),
      path_user_btw
    )
    withr::defer(unlink(path_user_btw))

    writeLines(
      con = "btw.md",
      c(
        "---",
        "client:",
        "  provider: openai",
        "---",
        "Project level"
      )
    )
    withr::defer(unlink("btw.md"))

    with_mocked_platform(ide = "rstudio", {
      chat <- btw_client(path_llms_txt = FALSE)
    })

    tool_names <- names(chat$get_tools())
    # Should have docs tools from user
    expect_true(any(grepl("btw_tool_docs", tool_names)))
  })
})

describe("normalize_path_btw()", {
  it("keeps the meaning of scalar values", {
    expect_equal(normalize_path_btw(NULL), list(project = TRUE, user = TRUE))
    expect_equal(normalize_path_btw(TRUE), list(project = TRUE, user = TRUE))
    expect_equal(normalize_path_btw(FALSE), list(project = FALSE, user = FALSE))
    # A scalar path sets the project file and keeps the user-level default
    expect_equal(normalize_path_btw("x.md"), list(project = "x.md", user = TRUE))
  })

  it("controls each scope via a named list", {
    expect_equal(
      normalize_path_btw(list(project = "x.md")),
      list(project = "x.md", user = TRUE)
    )
    expect_equal(
      normalize_path_btw(list(user = "u.md")),
      list(project = TRUE, user = "u.md")
    )
    expect_equal(
      normalize_path_btw(list(project = FALSE, user = TRUE)),
      list(project = FALSE, user = TRUE)
    )
  })

  it("reads the btw.client.path_btw_user option as the user default", {
    withr::local_options(btw.client.path_btw_user = FALSE)
    expect_equal(normalize_path_btw(NULL), list(project = TRUE, user = FALSE))
    expect_equal(
      normalize_path_btw(list(project = "x.md")),
      list(project = "x.md", user = FALSE)
    )
    # A scalar path follows the option for the user scope
    expect_equal(normalize_path_btw("x.md"), list(project = "x.md", user = FALSE))

    withr::local_options(btw.client.path_btw_user = "u.md")
    expect_equal(normalize_path_btw(NULL), list(project = TRUE, user = "u.md"))
    expect_equal(
      normalize_path_btw(list(project = "x.md")),
      list(project = "x.md", user = "u.md")
    )
    expect_equal(normalize_path_btw("x.md"), list(project = "x.md", user = "u.md"))

    # An explicit user field wins over the option
    expect_equal(
      normalize_path_btw(list(user = TRUE)),
      list(project = TRUE, user = TRUE)
    )
  })

  it("reads the btw.client.path_btw_project option as the project default", {
    withr::local_options(btw.client.path_btw_project = FALSE)
    expect_equal(normalize_path_btw(NULL), list(project = FALSE, user = TRUE))
    expect_equal(
      normalize_path_btw(list(user = FALSE)),
      list(project = FALSE, user = FALSE)
    )

    withr::local_options(btw.client.path_btw_project = "p.md")
    expect_equal(normalize_path_btw(NULL), list(project = "p.md", user = TRUE))
    expect_equal(
      normalize_path_btw(list(user = FALSE)),
      list(project = "p.md", user = FALSE)
    )

    # An explicit project field wins over the option
    expect_equal(
      normalize_path_btw(list(project = TRUE)),
      list(project = TRUE, user = TRUE)
    )
  })

  it("rejects malformed values", {
    expect_snapshot(error = TRUE, normalize_path_btw(list()))
    expect_snapshot(error = TRUE, normalize_path_btw(list("x.md")))
    expect_snapshot(error = TRUE, normalize_path_btw(list(other = TRUE)))
    expect_snapshot(
      error = TRUE,
      normalize_path_btw(list(project = "a.md", project = "b.md"))
    )
    expect_snapshot(error = TRUE, normalize_path_btw(list(project = 1)))
    expect_snapshot(error = TRUE, normalize_path_btw(list(project = "")))
    expect_snapshot(error = TRUE, normalize_path_btw(1))
    expect_snapshot(error = TRUE, normalize_path_btw(""))
    expect_snapshot(
      error = TRUE,
      withr::with_options(list(btw.client.path_btw_user = 1), normalize_path_btw(NULL))
    )
    expect_snapshot(
      error = TRUE,
      withr::with_options(list(btw.client.path_btw_user = ""), normalize_path_btw(NULL))
    )
    expect_snapshot(
      error = TRUE,
      withr::with_options(list(btw.client.path_btw_project = 1), normalize_path_btw(NULL))
    )
  })
})

describe("read_btw_file() with scoped path_btw", {
  project_dir <- withr::local_tempdir("btw-test-project-")
  path_project <- withr::local_tempfile(
    lines = c("---", "client: openai", "---", "PROJECT CONTEXT")
  )
  path_user <- withr::local_tempfile(
    lines = c("---", "tools: docs", "---", "USER CONTEXT")
  )
  path_agents <- withr::local_tempfile(
    lines = c("---", "client: anthropic", "---", "USER AGENTS CONTEXT")
  )

  it("combines project and user files by default", {
    local_btw_md(project = path_project, user = path_user)

    config <- read_btw_file()
    expect_equal(config$btw_system_prompt, "USER CONTEXT\n\n---\n\nPROJECT CONTEXT")
    expect_equal(config$client, "openai")
    expect_equal(config$tools, "docs")
  })

  it("skips user context with list(user = FALSE)", {
    local_btw_md(project = path_project, user = path_user)

    config <- read_btw_file(list(user = FALSE))
    expect_equal(config$btw_system_prompt, "PROJECT CONTEXT")
    expect_equal(config$client, "openai")
    expect_null(config$tools)
  })

  it("keeps user context when the list names only project", {
    local_btw_md(project = path_project, user = path_user)

    config <- read_btw_file(list(project = path_project))
    expect_equal(config$btw_system_prompt, "USER CONTEXT\n\n---\n\nPROJECT CONTEXT")
    expect_equal(config$client, "openai")
    expect_equal(config$tools, "docs")
  })

  it("uses only an explicit user file with list(project = FALSE, user = path)", {
    config <- read_btw_file(list(project = FALSE, user = path_user))
    expect_equal(config$btw_system_prompt, "USER CONTEXT")
    expect_equal(config$tools, "docs")
  })

  it("falls back to a user-level AGENTS.md when no user-level btw.md exists", {
    local_mocked_bindings(
      find_btw_context_file = function(...) NULL,
      path_find_user = function(filename, ...) {
        if (filename == "btw.md") NULL else path_agents
      }
    )

    config <- read_btw_file(list(project = FALSE, user = TRUE))
    expect_equal(config$btw_system_prompt, "USER AGENTS CONTEXT")
    expect_equal(config$client, "anthropic")
  })

  it("a scalar path still combines the user-level context", {
    local_btw_md(project = path_project, user = path_user)

    config <- read_btw_file(path_project)
    expect_equal(config$btw_system_prompt, "USER CONTEXT\n\n---\n\nPROJECT CONTEXT")
    expect_equal(config$client, "openai")
    expect_equal(config$tools, "docs")
  })

  it("throws for a project path that does not exist, naming the field", {
    expect_error(
      read_btw_file(list(project = "missing-btw.md", user = FALSE)),
      "path_btw\\$project"
    )
    expect_error(
      read_btw_file("missing-btw.md"),
      "Invalid `path_btw`"
    )
  })

  it("throws for a user path that is not an existing file", {
    expect_error(
      read_btw_file(list(project = FALSE, user = "missing-user.md")),
      "does not exist"
    )
    # An empty path must not fall through to a directory read
    expect_error(
      read_btw_file(list(project = FALSE, user = "")),
      "empty string"
    )
    # A directory is not a context file
    expect_error(
      read_btw_file(list(project = FALSE, user = withr::local_tempdir())),
      "does not exist"
    )
  })

  it("returns an empty config when both scopes are skipped", {
    local_btw_md(project = path_project, user = path_user)
    config <- read_btw_file(list(project = FALSE, user = FALSE))
    expect_equal(config, list())
  })

  it("btw_client() puts a user-level AGENTS.md in the system prompt", {
    home <- withr::local_tempdir()
    local_user_home(home)

    fs::dir_create(fs::path(home, ".agents"))
    writeLines(
      "USER LEVEL AGENTS INSTRUCTIONS",
      fs::path(home, ".agents", "AGENTS.md")
    )

    # path_find_user() deliberately ignores the home directory under testthat,
    # so unset TESTTHAT for the client construction only, and keep every
    # testthat call outside that scope: testthat's own package detection keys
    # off TESTTHAT and fails when the package isn't loaded by pkgload.
    chat <- withr::with_envvar(c(TESTTHAT = NA), {
      btw_client(path_btw = list(project = FALSE), tools = FALSE)
    })

    expect_match(chat$get_system_prompt(), "USER LEVEL AGENTS INSTRUCTIONS")

    # ... and skipping the user scope keeps it out
    chat <- btw_client(path_btw = FALSE, tools = FALSE)
    expect_no_match(chat$get_system_prompt(), "USER LEVEL AGENTS INSTRUCTIONS")
  })
})

test_that("btw_client() throws for deprecated `model` and `provider` fields in btw.md", {
  withr::local_envvar(list(OPENAI_API_KEY = "beep"))

  wd <- withr::local_tempdir(
    tmpdir = file.path(tempdir(), "btw-test-client-deprecated")
  )
  withr::local_dir(wd)

  writeLines(
    con = "btw.md",
    c(
      "---",
      "provider: openai",
      "---",
      "",
      "* Prefer solutions that use {tidyverse}",
      "* Always use `=` for assignment",
      "* Always use the native base-R pipe `|>` for piped expressions"
    )
  )

  expect_error(
    btw_client(),
    "provider"
  )

  writeLines(
    con = "btw.md",
    c(
      "---",
      "model: gpt-4.1-mini",
      "---",
      "",
      "* Prefer solutions that use {tidyverse}",
      "* Always use `=` for assignment",
      "* Always use the native base-R pipe `|>` for piped expressions"
    )
  )

  expect_error(
    btw_client(),
    "model"
  )
})

describe("remove_hidden_content()", {
  it("removes content after single HIDE comment", {
    expect_equal(
      remove_hidden_content("one\n<!-- HIDE -->\ntwo"),
      "one"
    )
  })

  it("removes content after multiple HIDE comments", {
    expect_equal(
      remove_hidden_content("one\n<!-- HIDE -->\ntwo\n<!-- HIDE -->\nthree"),
      "one"
    )
  })

  it("removes content between HIDE and /HIDE with no closing", {
    expect_equal(
      remove_hidden_content(
        "one\n<!-- HIDE -->\ntwo\n<!-- HIDE -->\nthree\n<!-- /HIDE -->"
      ),
      "one"
    )
  })

  it("removes content with nested HIDE comments and single /HIDE", {
    expect_equal(
      remove_hidden_content(
        "one\n<!-- HIDE -->\ntwo\n<!-- HIDE -->\nthree\n<!-- /HIDE -->\nfour"
      ),
      "one"
    )
  })

  it("handles properly nested HIDE/HIDE blocks", {
    expect_equal(
      remove_hidden_content(paste(
        "one",
        "<!-- HIDE -->",
        "two",
        "<!-- HIDE -->",
        "three",
        "<!-- /HIDE -->",
        "four",
        "<!-- /HIDE -->",
        "five",
        sep = "\n"
      )),
      "one\nfive"
    )
  })

  it("removes all content when HIDE blocks are not properly closed", {
    expect_equal(
      remove_hidden_content(paste(
        "one",
        "<!-- HIDE -->",
        "two",
        "<!-- HIDE -->",
        "three",
        "<!-- /HIDE -->",
        "four",
        "<!-- /HIDE -->",
        sep = "\n"
      )),
      "one"
    )
  })

  it("returns empty string when input is empty", {
    expect_equal(
      remove_hidden_content(""),
      ""
    )
  })

  it("returns original content when no HIDE comments present", {
    expect_equal(
      remove_hidden_content("one\ntwo\nthree\nfour"),
      "one\ntwo\nthree\nfour"
    )
  })

  it("handles single /HIDE without opening HIDE", {
    expect_equal(
      remove_hidden_content("one\ntwo\n<!-- /HIDE -->\nthree"),
      "one\ntwo\n<!-- /HIDE -->\nthree"
    )
  })

  it("removes everything when HIDE is at the beginning", {
    expect_equal(
      remove_hidden_content("<!-- HIDE -->\none\ntwo\nthree"),
      ""
    )
  })

  it("handles multiple separate HIDE/HIDE blocks", {
    expect_equal(
      remove_hidden_content(paste(
        "one",
        "<!-- HIDE -->",
        "hidden1",
        "<!-- /HIDE -->",
        "two",
        "<!-- HIDE -->",
        "hidden2",
        "<!-- /HIDE -->",
        "three",
        sep = "\n"
      )),
      "one\ntwo\nthree"
    )
  })

  it("handles HIDE comment as last element", {
    expect_equal(
      remove_hidden_content("one\ntwo\n<!-- HIDE -->"),
      "one\ntwo"
    )
  })

  it("handles /HIDE comment as first element", {
    expect_equal(
      remove_hidden_content("<!-- /HIDE -->\none\ntwo"),
      "<!-- /HIDE -->\none\ntwo"
    )
  })

  it("handles unmatched /HIDE comment", {
    expect_equal(
      remove_hidden_content("one\n<!-- /HIDE -->\ntwo\n<!-- HIDE -->\nthree"),
      "one\n<!-- /HIDE -->\ntwo"
    )
  })

  it("preserves content between multiple closed HIDE blocks", {
    expect_equal(
      remove_hidden_content(paste(
        "start",
        "<!-- HIDE -->",
        "hidden1",
        "<!-- /HIDE -->",
        "middle",
        "<!-- HIDE -->",
        "hidden2",
        "<!-- /HIDE -->",
        "end",
        sep = "\n"
      )),
      "start\nmiddle\nend"
    )
  })
})

test_that("btw_client() accepts a list of tools in `tools` argument", {
  withr::local_dir(withr::local_tempdir()) # avoid any user/global btw.md files
  withr::local_envvar(list(ANTHROPIC_API_KEY = "beep"))

  chat <- btw_client(tools = btw_tools("docs"))

  expect_true(
    all(vapply(
      chat$get_tools(),
      inherits,
      logical(1),
      "ellmer::ToolDef"
    ))
  )

  expect_true(
    all(grepl("btw_tool_docs", names(chat$get_tools())))
  )

  tool <- ellmer::tool(
    function(x) x + 1,
    name = "add_one",
    description = "Add one",
    arguments = list(
      x = ellmer::type_number("A number")
    )
  )
  expect_error(
    btw_client(tools = tool)
  )

  chat <- btw_client(tools = list(tool))
  expect_identical(chat$get_tools()[[1]], tool)

  chat_combo <- btw_client(tools = list("docs_vignette", tool))
  expect_identical(chat_combo$get_tools()[[1]], btw_tools("docs_vignette")[[1]])
  expect_identical(chat_combo$get_tools()[[2]], tool)

  chat_no_tools <- btw_client(tools = FALSE)
  expect_identical(chat_no_tools$get_tools(), list())

  chat_btw_tools <- btw_client(tools = "docs")
  expect_identical(chat_btw_tools$get_tools(), btw_tools("docs"))
})

test_that("btw_client() throws for invalid `tools` argument", {
  withr::local_envvar(list(ANTHROPIC_API_KEY = "beep"))
  # Suppress deprecation warnings from internal tool validation
  withr::local_options(lifecycle_verbosity = "quiet")

  expect_error(
    btw_client(tools = "not_a_tool")
  )

  expect_error(
    btw_client(tools = 42)
  )

  expect_error(
    btw_client(tools = c(btw_tools()[[1]], list(42))),
    "tools\\[\\[2\\]\\]"
  )
})

# --- Multiple Providers and Models ---

describe("client_aliases()", {
  it("returns NULL for non-list inputs", {
    expect_null(client_aliases("anthropic/claude"))
    expect_null(client_aliases(c("a", "b")))
    expect_null(client_aliases(42))
  })

  it("returns NULL for empty list", {
    expect_null(client_aliases(list()))
  })

  it("returns NULL for unnamed list", {
    expect_null(client_aliases(list("anthropic/claude", "openai/gpt-4")))
  })

  it("returns NULL for list with 'provider' key (single config)", {
    expect_null(client_aliases(list(provider = "anthropic", model = "claude")))
  })

  it("returns NULL for list with 'model' key (single config)", {
    expect_null(client_aliases(list(model = "claude")))
  })

  it("returns alias names for valid alias map", {
    aliases <- client_aliases(list(
      haiku = "anthropic/claude-haiku",
      sonnet = "anthropic/claude-sonnet"
    ))
    expect_equal(aliases, c("haiku", "sonnet"))
  })

  it("returns alias names for mixed format alias map", {
    aliases <- client_aliases(list(
      fast = "openai/gpt-4o-mini",
      smart = list(provider = "anthropic", model = "claude-sonnet-4")
    ))
    expect_equal(aliases, c("fast", "smart"))
  })
})

describe("is_client_array()", {
  it("returns FALSE for single string", {
    expect_false(is_client_array("anthropic/claude"))
  })

  it("returns TRUE for character vector with multiple elements", {
    expect_true(is_client_array(c("anthropic/claude", "openai/gpt-4")))
  })

  it("returns FALSE for Chat object", {
    withr::local_envvar(ANTHROPIC_API_KEY = "test")
    chat <- ellmer::chat_anthropic()
    expect_false(is_client_array(chat))
  })

  it("returns FALSE for single config list with provider", {
    expect_false(is_client_array(list(provider = "anthropic")))
  })

  it("returns TRUE for unnamed list of configs", {
    expect_true(is_client_array(list("anthropic/claude", "openai/gpt-4")))
  })

  it("returns TRUE for alias map", {
    expect_true(is_client_array(list(
      haiku = "anthropic/claude-haiku",
      sonnet = "anthropic/claude-sonnet"
    )))
  })
})

describe("resolve_client_alias()", {
  it("returns NULL for non-string input", {
    clients <- list(haiku = "anthropic/haiku")
    expect_null(resolve_client_alias(123, clients))
    expect_null(resolve_client_alias(list(), clients))
  })

  it("returns NULL when clients is not an alias map", {
    expect_null(resolve_client_alias("haiku", "anthropic/claude"))
    expect_null(resolve_client_alias("haiku", list("a", "b")))
  })

  it("returns NULL for non-matching alias", {
    clients <- list(haiku = "anthropic/haiku", sonnet = "anthropic/sonnet")
    expect_null(resolve_client_alias("opus", clients))
  })

  it("resolves matching alias (case-insensitive)", {
    clients <- list(
      Haiku = "anthropic/claude-haiku",
      Sonnet = list(provider = "anthropic", model = "claude-sonnet-4")
    )
    expect_equal(
      resolve_client_alias("haiku", clients),
      "anthropic/claude-haiku"
    )
    expect_equal(resolve_client_alias("SONNET", clients)$provider, "anthropic")
  })
})

describe("format_client_label()", {
  it("formats string provider/model", {
    label <- format_client_label("anthropic/claude-sonnet-4")
    expect_match(label, "anthropic")
    expect_match(label, "claude-sonnet-4")
  })

  it("formats string provider only", {
    label <- format_client_label("anthropic")
    expect_match(label, "anthropic")
  })

  it("formats list config with provider and model", {
    label <- format_client_label(list(provider = "openai", model = "gpt-4"))
    expect_match(label, "openai")
    expect_match(label, "gpt-4")
  })

  it("formats list config with provider only", {
    label <- format_client_label(list(provider = "openai"))
    expect_match(label, "openai")
  })

  it("includes alias when provided", {
    label <- format_client_label("anthropic/claude", alias = "fast")
    expect_match(label, "fast")
    expect_match(label, "anthropic")
  })

  it("returns <unknown> for unrecognized format", {
    expect_equal(format_client_label(list(foo = "bar")), "<unknown>")
  })
})

describe("choose_client_from_array()", {
  it("throws error for empty array", {
    expect_error(choose_client_from_array(list()), "No client")
  })

  it("returns single element without prompting", {
    result <- choose_client_from_array(list("anthropic/claude"))
    expect_equal(result, "anthropic/claude")
  })

  it("returns first element in non-interactive mode", {
    clients <- list("first", "second", "third")
    result <- choose_client_from_array(clients, is_user_interactive = FALSE)
    expect_equal(result, "first")
  })

  it("returns first element when is_user_interactive is FALSE", {
    clients <- list(
      haiku = "anthropic/haiku",
      sonnet = "anthropic/sonnet"
    )
    result <- choose_client_from_array(clients, is_user_interactive = FALSE)
    expect_equal(result, "anthropic/haiku")
  })
})

describe("btw_client() with multiple clients", {
  withr::local_envvar(list(OPENAI_API_KEY = "test", ANTHROPIC_API_KEY = "test"))

  it("uses first client from array in non-interactive mode", {
    btw_md <- withr::local_tempfile(fileext = ".md")
    writeLines(
      con = btw_md,
      c(
        "---",
        "client:",
        "  - openai/gpt-4.1-mini",
        "  - anthropic/claude-sonnet-4",
        "---"
      )
    )

    chat <- btw_client(path_btw = btw_md)
    expect_equal(chat$get_model(), "gpt-4.1-mini")
  })

  it("uses first client from alias map in non-interactive mode", {
    btw_md <- withr::local_tempfile(fileext = ".md")
    writeLines(
      con = btw_md,
      c(
        "---",
        "client:",
        "  fast: openai/gpt-4.1-mini",
        "  smart: anthropic/claude-sonnet-4",
        "---"
      )
    )

    chat <- btw_client(path_btw = btw_md)
    expect_equal(chat$get_model(), "gpt-4.1-mini")
  })

  it("resolves alias passed as client argument", {
    btw_md <- withr::local_tempfile(fileext = ".md")
    writeLines(
      con = btw_md,
      c(
        "---",
        "client:",
        "  fast: openai/gpt-4.1-mini",
        "  smart: anthropic/claude-sonnet-4",
        "---"
      )
    )

    chat <- btw_client(client = "smart", path_btw = btw_md)
    expect_equal(chat$get_model(), "claude-sonnet-4")
    expect_s3_class(chat$get_provider(), "ellmer::ProviderAnthropic")
  })

  it("resolves alias case-insensitively", {
    btw_md <- withr::local_tempfile(fileext = ".md")
    writeLines(
      con = btw_md,
      c(
        "---",
        "client:",
        "  Fast: openai/gpt-4.1-mini",
        "  Smart: anthropic/claude-sonnet-4",
        "---"
      )
    )

    chat <- btw_client(client = "SMART", path_btw = btw_md)
    expect_equal(chat$get_model(), "claude-sonnet-4")
  })

  it("uses client argument directly if not an alias", {
    btw_md <- withr::local_tempfile(fileext = ".md")
    writeLines(
      con = btw_md,
      c(
        "---",
        "client:",
        "  fast: openai/gpt-4.1-mini",
        "---"
      )
    )

    # "anthropic" is not an alias, so use it directly
    chat <- btw_client(client = "anthropic", path_btw = btw_md)
    expect_s3_class(chat$get_provider(), "ellmer::ProviderAnthropic")
  })

  it("handles mixed format alias map", {
    btw_md <- withr::local_tempfile(fileext = ".md")
    writeLines(
      con = btw_md,
      c(
        "---",
        "client:",
        "  fast: openai/gpt-4.1-mini",
        "  smart:",
        "    provider: anthropic",
        "    model: claude-sonnet-4",
        "---"
      )
    )

    chat <- btw_client(client = "smart", path_btw = btw_md)
    expect_equal(chat$get_model(), "claude-sonnet-4")
    expect_s3_class(chat$get_provider(), "ellmer::ProviderAnthropic")
  })
})

# skills system prompt gating ------------------------------------------------

describe("btw_client() skills system prompt gating", {
  withr::local_envvar(list(ANTHROPIC_API_KEY = "beep"))

  it("injects skills prompt when btw_tool_skill is in tools", {
    local_mocked_bindings(
      btw_skills_system_prompt = function(...) "SKILLS_PROMPT_CONTENT"
    )

    # suppress expected warning: skills tool without files read tool
    chat <- suppressWarnings(btw_client(tools = "skills", path_btw = FALSE))
    expect_match(
      chat$get_system_prompt(),
      "SKILLS_PROMPT_CONTENT",
      fixed = TRUE
    )
  })

  it("does not inject skills prompt when btw_tool_skill is not in tools", {
    local_mocked_bindings(
      btw_skills_system_prompt = function(...) "SKILLS_PROMPT_CONTENT"
    )

    chat <- btw_client(tools = "docs", path_btw = FALSE)
    expect_no_match(chat$get_system_prompt(), "SKILLS_PROMPT_CONTENT")
  })

  it("does not call btw_skills_system_prompt when tools = FALSE", {
    called <- FALSE
    local_mocked_bindings(
      btw_skills_system_prompt = function(...) {
        called <<- TRUE
        "SKILLS_PROMPT_CONTENT"
      }
    )

    chat <- btw_client(tools = FALSE, path_btw = FALSE)
    expect_false(called)
    expect_no_match(chat$get_system_prompt(), "SKILLS_PROMPT_CONTENT")
  })
})

# warn_skills_without_read_file() -----------------------------------------

test_that("warn_skills_without_read_file() warns when skills present without read file", {
  tools <- list(
    btw_tool_skill = "placeholder",
    btw_tool_docs_help_page = "placeholder"
  )
  expect_warning(
    warn_skills_without_read_file(tools),
    "btw_tool_files_read"
  )
})

test_that("warn_skills_without_read_file() is silent when both skills and read file present", {
  tools <- list(
    btw_tool_skill = "placeholder",
    btw_tool_files_read = "placeholder"
  )
  expect_no_warning(warn_skills_without_read_file(tools))
})

test_that("warn_skills_without_read_file() is silent when skills not present", {
  tools <- list(
    btw_tool_docs_help_page = "placeholder",
    btw_tool_files_read = "placeholder"
  )
  expect_no_warning(warn_skills_without_read_file(tools))
})

test_that("warn_skills_without_read_file() is silent when no tools", {
  expect_no_warning(warn_skills_without_read_file(list()))
})

# app_resolve_model_choices() --------------------------------------------------

describe("app_resolve_model_choices()", {
  it("returns 'provider' for model_choices = 'provider'", {
    expect_equal(
      app_resolve_model_choices("provider", path_btw = FALSE),
      "provider"
    )
  })

  it("returns NULL for model_choices = 'none'", {
    expect_null(app_resolve_model_choices("none", path_btw = FALSE))
  })

  it("resolves the project field of a list path_btw", {
    btw_md <- withr::local_tempfile(fileext = ".md")
    writeLines(
      con = btw_md,
      c(
        "---",
        "client:",
        "  fast: openai/gpt-4.1-mini",
        "  smart: anthropic/claude-sonnet-4",
        "---"
      )
    )

    result <- app_resolve_model_choices(
      "auto",
      path_btw = list(project = btw_md, user = FALSE)
    )
    expect_named(result, c("fast", "smart"))

    # Skipping the project scope means there is nothing to resolve
    expect_equal(
      app_resolve_model_choices("auto", path_btw = list(project = FALSE)),
      "provider"
    )
  })

  it("returns 'provider' when no btw.md is found", {
    expect_equal(
      app_resolve_model_choices("auto", path_btw = FALSE),
      "provider"
    )
  })

  it("returns btw.md client list when multiple clients are defined", {
    btw_md <- withr::local_tempfile(fileext = ".md")
    writeLines(
      con = btw_md,
      c(
        "---",
        "client:",
        "  fast: openai/gpt-4.1-mini",
        "  smart: anthropic/claude-sonnet-4",
        "---"
      )
    )

    result <- app_resolve_model_choices("auto", path_btw = btw_md)
    expect_type(result, "list")
    expect_named(result, c("fast", "smart"))
  })

  it("returns 'provider' when btw.md has only one client", {
    btw_md <- withr::local_tempfile(fileext = ".md")
    writeLines(
      con = btw_md,
      c(
        "---",
        "client:",
        "  smart: anthropic/claude-sonnet-4",
        "---"
      )
    )

    expect_equal(
      app_resolve_model_choices("auto", path_btw = btw_md),
      "provider"
    )
  })

  it("returns 'provider' when client is a Chat object", {
    btw_md <- withr::local_tempfile(fileext = ".md")
    writeLines(
      con = btw_md,
      c(
        "---",
        "client:",
        "  fast: openai/gpt-4.1-mini",
        "  smart: anthropic/claude-sonnet-4",
        "---"
      )
    )

    expect_equal(
      app_resolve_model_choices("auto", path_btw = btw_md, client_is_object = TRUE),
      "provider"
    )
  })

  it("returns 'provider' when client_name is not found in btw.md clients", {
    btw_md <- withr::local_tempfile(fileext = ".md")
    writeLines(
      con = btw_md,
      c(
        "---",
        "client:",
        "  fast: openai/gpt-4.1-mini",
        "  smart: anthropic/claude-sonnet-4",
        "---"
      )
    )

    result <- app_resolve_model_choices(
      "auto",
      path_btw = btw_md,
      client_name = "unknown"
    )
    expect_equal(result, "provider")
  })

  it("auto-names an unnamed string array from btw.md", {
    btw_md <- withr::local_tempfile(fileext = ".md")
    writeLines(
      con = btw_md,
      c(
        "---",
        "client:",
        "  - openai/gpt-4.1-mini",
        "  - anthropic/claude-sonnet-4",
        "---"
      )
    )

    result <- app_resolve_model_choices("auto", path_btw = btw_md)
    expect_type(result, "list")
    expect_named(result, c("openai/gpt-4.1-mini", "anthropic/claude-sonnet-4"))
  })

  it("auto-names an unnamed config-list array from btw.md", {
    btw_md <- withr::local_tempfile(fileext = ".md")
    writeLines(
      con = btw_md,
      c(
        "---",
        "client:",
        "  - provider: openai",
        "    model: gpt-4.1-mini",
        "  - provider: anthropic",
        "    model: claude-sonnet-4",
        "---"
      )
    )

    result <- app_resolve_model_choices("auto", path_btw = btw_md)
    expect_type(result, "list")
    expect_named(result, c("openai/gpt-4.1-mini", "anthropic/claude-sonnet-4"))
  })

  it("returns 'provider' for a single-client config (not an array)", {
    btw_md <- withr::local_tempfile(fileext = ".md")
    writeLines(
      con = btw_md,
      c(
        "---",
        "client:",
        "  provider: openai",
        "  model: gpt-4.1-mini",
        "---"
      )
    )

    expect_equal(
      app_resolve_model_choices("auto", path_btw = btw_md),
      "provider"
    )
  })

  it("returns NULL for model_choices = 'btw_md' when no multi-client config exists", {
    btw_md <- withr::local_tempfile(fileext = ".md")
    writeLines(
      con = btw_md,
      c(
        "---",
        "client:",
        "  provider: openai",
        "  model: gpt-4.1-mini",
        "---"
      )
    )

    expect_null(app_resolve_model_choices("btw_md", path_btw = btw_md))
    expect_null(app_resolve_model_choices("btw_md", path_btw = FALSE))
  })
})

# btw_client_config_name() / deduplicate_names() --------------------------------

describe("btw_client_config_name()", {
  it("returns a string entry unchanged", {
    expect_equal(btw_client_config_name("openai/gpt-4.1-mini"), "openai/gpt-4.1-mini")
  })

  it("combines provider and model from a list", {
    expect_equal(
      btw_client_config_name(list(provider = "openai", model = "gpt-4.1-mini")),
      "openai/gpt-4.1-mini"
    )
  })

  it("returns just provider when model is absent", {
    expect_equal(
      btw_client_config_name(list(provider = "openai")),
      "openai"
    )
  })
})

describe("deduplicate_names()", {
  it("leaves unique names unchanged", {
    expect_equal(
      deduplicate_names(c("a", "b", "c")),
      c("a", "b", "c")
    )
  })

  it("appends (N) to duplicate names", {
    expect_equal(
      deduplicate_names(c("a", "b", "a")),
      c("a (1)", "b", "a (2)")
    )
  })

  it("handles all-duplicate names", {
    expect_equal(
      deduplicate_names(c("x", "x", "x")),
      c("x (1)", "x (2)", "x (3)")
    )
  })
})

# btw.md options at tool execution time ---------------------------------------

describe("btw_client() applies btw.md options when tools run", {
  withr::local_envvar(list(ANTHROPIC_API_KEY = "beep"))

  it("applies run_r plot_size and plot_aspect_ratio from btw.md", {
    skip_if_not_installed("evaluate")

    btw_md <- withr::local_tempfile(fileext = ".md")
    writeLines(
      con = btw_md,
      c(
        "---",
        "tools: [run_r]",
        "options:",
        "  run_r:",
        "    enabled: true",
        "    plot_size: 512",
        '    plot_aspect_ratio: "1:1"',
        "---"
      )
    )

    withr::local_options(
      btw.run_r.plot_size = NULL,
      btw.run_r.plot_aspect_ratio = NULL
    )
    chat <- btw_client(
      path_btw = list(project = btw_md, user = FALSE),
      path_llms_txt = FALSE
    )

    expect_null(getOption("btw.run_r.plot_size"))

    tool_run_r <- chat$get_tools()[["btw_tool_run_r"]]
    res <- tool_run_r(code = "plot(1:10)", `_intent` = "test")
    is_inline_img <- function(x) {
      S7::S7_inherits(x, ellmer::ContentImageInline)
    }
    img <- Filter(is_inline_img, res@value)[[1]]
    raw_bytes <- jsonlite::base64_dec(img@data)
    width <- sum(as.integer(raw_bytes[17:20]) * 256^(3:0))
    height <- sum(as.integer(raw_bytes[21:24]) * 256^(3:0))

    expect_equal(width, 512)
    expect_equal(height, 512)
    expect_null(getOption("btw.run_r.plot_size"))
  })

  it("applies btw.md options to passed tools and restores on error", {
    btw_md <- withr::local_tempfile(fileext = ".md")
    writeLines(
      con = btw_md,
      c(
        "---",
        "options:",
        "  custom:",
        '    value: "from-btw-md"',
        "---"
      )
    )

    probe_tool <- ellmer::tool(
      function(fail = FALSE) {
        if (fail) {
          stop("tool failed")
        }
        getOption("btw.custom.value")
      },
      name = "probe_tool",
      description = "Probe option value",
      arguments = list(
        fail = ellmer::type_boolean("Whether to fail", required = FALSE)
      )
    )

    withr::local_options(btw.custom.value = "outside")
    chat <- btw_client(
      tools = list(probe_tool),
      path_btw = list(project = btw_md, user = FALSE),
      path_llms_txt = FALSE
    )

    expect_equal(getOption("btw.custom.value"), "outside")
    wrapped_tool <- chat$get_tools()[["probe_tool"]]
    expect_equal(wrapped_tool(), "from-btw-md")
    expect_equal(getOption("btw.custom.value"), "outside")

    expect_error(wrapped_tool(fail = TRUE), "tool failed")
    expect_equal(getOption("btw.custom.value"), "outside")
  })

  it("applies github.allow from btw.md when btw_tool_github runs", {
    skip_if_not_installed("gh")
    local_enable_tools()
    local_mocked_bindings(
      gh = function(endpoint, ...) list(endpoint = endpoint),
      .package = "gh"
    )
    local_mocked_bindings(
      get_github_repo = function(...) {
        new_environment(list(owner = "posit-dev", repo = "btw"))
      }
    )

    fictional_endpoint <- "GET /repos/owner/repo/xyz-btw-md-endpoint"
    btw_md <- withr::local_tempfile(fileext = ".md")
    writeLines(
      con = btw_md,
      c(
        "---",
        "tools: [github]",
        "options:",
        "  github:",
        "    allow:",
        sprintf('      - "%s"', fictional_endpoint),
        "---"
      )
    )

    withr::local_options(btw.github.allow = NULL)
    chat <- btw_client(
      path_btw = list(project = btw_md, user = FALSE),
      path_llms_txt = FALSE
    )

    expect_null(getOption("btw.github.allow"))
    gh_tool <- chat$get_tools()[["btw_tool_github"]]
    res <- gh_tool(
      code = sprintf('gh("%s")', fictional_endpoint),
      `_intent` = "test"
    )
    expect_equal(res@extra$data$endpoint, fictional_endpoint)
    expect_null(getOption("btw.github.allow"))
  })

  it("applies max_wait_for_page_load_s from btw.md", {
    local_enable_tools()
    timeout_captured <- NULL
    local_mocked_bindings(
      check_installed = function(...) NULL,
      .package = "rlang"
    )
    local_mocked_bindings(
      read_url_main_content = function(url, timeout = 10) {
        timeout_captured <<- timeout
        "<html><body>Test</body></html>"
      },
      pandoc_html_simplify = function(html) "Test"
    )

    btw_md <- withr::local_tempfile(fileext = ".md")
    writeLines(
      con = btw_md,
      c(
        "---",
        "tools: [web]",
        "options:",
        "  max_wait_for_page_load_s: 42",
        "---"
      )
    )

    withr::local_options(btw.max_wait_for_page_load_s = NULL)
    chat <- btw_client(
      path_btw = list(project = btw_md, user = FALSE),
      path_llms_txt = FALSE
    )

    expect_null(getOption("btw.max_wait_for_page_load_s"))
    web_tool <- chat$get_tools()[["btw_tool_web_read_url"]]
    web_tool(url = "https://example.com", `_intent` = "test")
    expect_equal(timeout_captured, 42)
    expect_null(getOption("btw.max_wait_for_page_load_s"))
  })

  it("merges options when btw_client() wraps an existing client", {
    btw_md_1 <- withr::local_tempfile(fileext = ".md")
    writeLines(
      con = btw_md_1,
      c(
        "---",
        "options:",
        "  custom:",
        '    first: "one"',
        '    shared: "from-first"',
        "---"
      )
    )

    btw_md_2 <- withr::local_tempfile(fileext = ".md")
    writeLines(
      con = btw_md_2,
      c(
        "---",
        "options:",
        "  custom:",
        '    shared: "from-second"',
        "---"
      )
    )

    probe_tool <- ellmer::tool(
      function() {
        list(
          first = getOption("btw.custom.first"),
          shared = getOption("btw.custom.shared")
        )
      },
      name = "probe_tool",
      description = "Probe merged options"
    )

    chat <- btw_client(
      tools = list(probe_tool),
      path_btw = list(project = btw_md_1, user = FALSE),
      path_llms_txt = FALSE
    )
    chat <- btw_client(
      client = chat,
      tools = FALSE,
      path_btw = list(project = btw_md_2, user = FALSE),
      path_llms_txt = FALSE
    )

    res <- chat$get_tools()[["probe_tool"]]()
    expect_equal(res, list(first = "one", shared = "from-second"))
  })

  it("does not shadow formal params named .btw_tool_fun or .btw_tool_options", {
    btw_md <- withr::local_tempfile(fileext = ".md")
    writeLines(
      con = btw_md,
      c(
        "---",
        "options:",
        "  custom:",
        '    value: "from-btw-md"',
        "---"
      )
    )

    shadow_tool <- ellmer::tool(
      function(.btw_tool_fun, .btw_tool_options) {
        list(
          fun = .btw_tool_fun,
          options = .btw_tool_options,
          opt = getOption("btw.custom.value")
        )
      },
      name = "shadow_tool",
      description = "Tool with colliding param names",
      arguments = list(
        .btw_tool_fun = ellmer::type_string("First"),
        .btw_tool_options = ellmer::type_string("Second")
      )
    )

    chat <- btw_client(
      tools = list(shadow_tool),
      path_btw = list(project = btw_md, user = FALSE),
      path_llms_txt = FALSE
    )

    res <- chat$get_tools()[["shadow_tool"]](
      .btw_tool_fun = "arg1",
      .btw_tool_options = "arg2"
    )
    expect_equal(
      res,
      list(fun = "arg1", options = "arg2", opt = "from-btw-md")
    )
  })

  it("leaves ToolBuiltIn objects unchanged in wrap_tools_with_options()", {
    skip_if(is.null(ellmer_ToolBuiltIn()), "ellmer ToolBuiltIn not available")

    ch <- ellmer::chat_anthropic()
    ToolBuiltIn <- ellmer_ToolBuiltIn()
    mock_tool <- ToolBuiltIn(name = "web_search", json = list(type = "test"))
    ch$set_tools(list(mock_tool))

    expect_no_error(wrap_tools_with_options(ch, list(btw.test = TRUE)))
    expect_s3_class(ch$get_tools()[[1]], "ellmer::ToolBuiltIn")
  })
})
