new_run_r_test_result <- function(code, copy_code = NULL) {
  result <- btw_tool_run_r_impl(code)
  result@request <- ellmer::ContentToolRequest(
    id = "test-run-r",
    name = "btw_tool_run_r",
    arguments = list(code = code, `_intent` = ""),
    tool = ellmer::tool(
      function(code) NULL,
      name = "btw_tool_run_r",
      description = "Run R code",
      arguments = list(code = ellmer::type_string("The R code to run"))
    )
  )

  if (!is.null(copy_code)) {
    result@extra$copy_code <- copy_code
  }

  result
}

test_that("btw_tool_run_r() returns simple calculations", {
  skip_if_not_installed("evaluate")

  res <- btw_tool_run_r_impl("2 + 2")
  expect_s7_class(res, BtwRunToolResult)

  # The actual value is stored in extra$data
  expect_equal(res@extra$data, 4)

  # value is now flattened to a string for text-only output
  expect_type(res@value, "character")
  expect_equal(res@value, "[1] 4")

  # The full contents in extra should have the structured output
  contents <- btw:::run_r_extra_contents(res@extra$contents)
  output_contents <- keep(contents, Negate(S7::S7_inherits), ContentSource)
  expect_length(output_contents, 1)
  expect_s7_class(output_contents[[1]], ContentOutput)
  expect_match(output_contents[[1]]@text, "4")
  expect_true(res@extra$display$full_screen)

  rendered <- shinychat::contents_shinychat(
    new_run_r_test_result("2 + 2")
  )
  expect_s3_class(rendered, "shinychat_tool_result")
  expect_s3_class(rendered, "shinychat_tool_card")
  expect_identical(
    rendered$type,
    if (shinychat_wire_blocks()) "tool_result" else "result"
  )
  expect_identical(rendered$value_type, "html")
  rendered_value <- as.character(rendered$value)
  expect_match(rendered_value, 'class="btw-output-source"', fixed = TRUE)
  expect_match(rendered_value, 'class="language-r"', fixed = TRUE)
  expect_match(rendered_value, 'class="btw-output-output"', fixed = TRUE)
  expect_match(rendered_value, ">[1] 4<", fixed = TRUE)
  if (shinychat_wire_blocks()) {
    expect_true(rendered$full_screen)
  } else {
    expect_true(is.na(rendered$full_screen))
  }

  rendered_tags <- format(rendered)
  expect_match(
    rendered_tags,
    "<shiny-tool-result",
    fixed = TRUE
  )
  expect_no_match(rendered_tags, "btw-run-r-result")
})

test_that("R result cards expose copy-reprex in the footer when enabled", {
  skip_if_not_installed("evaluate")

  rendered <- shinychat::contents_shinychat(
    new_run_r_test_result("2 + 2")
  )

  expect_false(is.null(rendered$footer))
  footer <- as.character(rendered$footer)
  expect_match(footer, "<a", fixed = TRUE)
  expect_match(footer, "action-button action-link", fixed = TRUE)
  expect_match(footer, 'aria-label="Copy as reprex"', fixed = TRUE)
  expect_match(footer, ">Copy as reprex</span>", fixed = TRUE)
})

test_that("R result cards omit copy-reprex when copying is disabled", {
  skip_if_not_installed("evaluate")

  rendered <- shinychat::contents_shinychat(
    new_run_r_test_result("2 + 2", copy_code = FALSE)
  )

  expect_null(rendered$footer)
})

test_that("R result cards preserve failed evaluation status", {
  skip_if_not_installed("evaluate")

  result <- new_run_r_test_result('stop("boom")')
  expect_null(result@error)
  expect_identical(result@extra$status, "error")

  rendered <- shinychat::contents_shinychat(result)
  expect_identical(rendered$status, "error")
})

test_that("btw_tool_run_r() captures messages", {
  skip_if_not_installed("evaluate")

  res <- btw_tool_run_r_impl('message("hello")')
  expect_s7_class(res, BtwRunToolResult)

  # value is flattened to a string for text-only output
  expect_type(res@value, "character")
  expect_equal(res@value, "hello")

  # Check the structured content in extra$contents
  contents <- btw:::run_r_extra_contents(res@extra$contents)
  output_contents <- keep(contents, Negate(S7::S7_inherits), ContentSource)
  expect_length(output_contents, 1)
  expect_s7_class(output_contents[[1]], ContentMessage)
  expect_equal(output_contents[[1]]@text, "hello")
})

test_that("btw_tool_run_r() captures warnings", {
  skip_if_not_installed("evaluate")

  res <- btw_tool_run_r_impl('warning("beware")')
  expect_s7_class(res, BtwRunToolResult)

  # value is flattened to a string for text-only output
  expect_type(res@value, "character")
  expect_match(res@value, "beware")

  # Check the structured content in extra$contents
  contents <- btw:::run_r_extra_contents(res@extra$contents)
  output_contents <- keep(contents, Negate(S7::S7_inherits), ContentSource)
  expect_length(output_contents, 1)
  expect_s7_class(output_contents[[1]], ContentWarning)
  expect_match(output_contents[[1]]@text, "beware")
})

test_that("btw_tool_run_r() captures errors and stops", {
  skip_if_not_installed("evaluate")

  res <- btw_tool_run_r_impl('x <- 1; stop("error"); y <- 2')
  expect_s7_class(res, BtwRunToolResult)

  # value is flattened to a string for text-only output
  expect_type(res@value, "character")
  expect_match(res@value, "error")

  # Check the structured content in extra$contents
  contents <- btw:::run_r_extra_contents(res@extra$contents)
  output_contents <- keep(contents, Negate(S7::S7_inherits), ContentSource)
  has_error <- any(vapply(
    output_contents,
    function(x) S7::S7_inherits(x, ContentError),
    logical(1)
  ))
  expect_true(has_error)

  # y should not be assigned (code stopped at error)
  expect_false(exists("y", envir = globalenv()))
  # Error should be set on result
  expect_equal(res@extra$status, "error")
})

test_that("btw_tool_run_r() captures plots", {
  skip_if_not_installed("evaluate")

  res <- btw_tool_run_r_impl('plot(1:10)')
  expect_s7_class(res, BtwRunToolResult)

  # value should contain the plot (not text-only)
  expect_type(res@value, "list")
  has_plot <- any(vapply(
    res@value,
    function(x) S7::S7_inherits(x, ellmer::ContentImage),
    logical(1)
  ))
  expect_true(has_plot)

  # Also check in extra$contents
  has_plot_contents <- any(vapply(
    btw:::run_r_extra_contents(res@extra$contents),
    function(x) S7::S7_inherits(x, ellmer::ContentImage),
    logical(1)
  ))
  expect_true(has_plot_contents)
})

test_that("btw_tool_run_r() handles multiple outputs", {
  skip_if_not_installed("evaluate")

  code <- '
    message("starting")
    x <- 1:10
    mean(x)
    warning("careful")
  '
  res <- btw_tool_run_r_impl(code)
  expect_s7_class(res, BtwRunToolResult)

  # value is flattened to a string for text-only output
  expect_true(is_string(res@value))
  expect_snapshot(cat(res@value))

  # Check the structured content in extra$contents for specific types
  contents <- btw:::run_r_extra_contents(res@extra$contents)
  output_contents <- keep(contents, Negate(S7::S7_inherits), ContentSource)
  expect_gte(length(output_contents), 3)

  # Check we have message, code output, and warning
  has_message <- any(vapply(
    output_contents,
    function(x) S7::S7_inherits(x, ContentMessage),
    logical(1)
  ))
  has_code <- any(vapply(
    output_contents,
    function(x) S7::S7_inherits(x, ContentOutput),
    logical(1)
  ))
  has_warning <- any(vapply(
    output_contents,
    function(x) S7::S7_inherits(x, ContentWarning),
    logical(1)
  ))

  expect_true(has_message)
  expect_true(has_code)
  expect_true(has_warning)
})

test_that("btw_tool_run_r() requires string input", {
  skip_if_not_installed("evaluate")

  expect_error(btw_tool_run_r_impl(123), class = "rlang_error")
  expect_error(btw_tool_run_r_impl(NULL), class = "rlang_error")
})

test_that("ContentOutput, ContentMessage, ContentWarning, ContentError inherit from ContentText", {
  code <- ContentOutput(text = "output")
  msg <- ContentMessage(text = "hello")
  warn <- ContentWarning(text = "warning")
  err <- ContentError(text = "error")

  expect_s7_class(code, ellmer::ContentText)
  expect_s7_class(msg, ellmer::ContentText)
  expect_s7_class(warn, ellmer::ContentText)
  expect_s7_class(err, ellmer::ContentText)

  expect_equal(code@text, "output")
  expect_equal(msg@text, "hello")
  expect_equal(warn@text, "warning")
  expect_equal(err@text, "error")
})

test_that("contents_html() renders Content types correctly", {
  code <- ContentOutput(text = "[1] 42")
  msg <- ContentMessage(text = "info message")
  warn <- ContentWarning(text = "warning message")
  err <- ContentError(text = "error message")

  code_html <- ellmer::contents_html(code)
  msg_html <- ellmer::contents_html(msg)
  warn_html <- ellmer::contents_html(warn)
  err_html <- ellmer::contents_html(err)

  expect_match(code_html, 'code class="nohighlight"')
  expect_match(code_html, 'pre class="btw-output-output"')
  expect_match(msg_html, 'class="btw-output-message"')
  expect_match(warn_html, 'class="btw-output-warning"')
  expect_match(err_html, 'class="btw-output-error"')
})

test_that("adjacent content of same type is merged", {
  skip_if_not_installed("evaluate")

  # Multiple messages should be merged
  res <- btw_tool_run_r_impl('message("a"); message("b")')

  # value is flattened to a string
  expect_type(res@value, "character")
  expect_equal(res@value, "a\nb")

  # Check the structured content in extra$contents
  contents <- btw:::run_r_extra_contents(res@extra$contents)
  output_contents <- keep(contents, Negate(S7::S7_inherits), ContentSource)
  expect_length(output_contents, 1)
  expect_s7_class(output_contents[[1]], ContentMessage)
  expect_match(output_contents[[1]]@text, "a\nb")

  # Multiple code outputs should be merged
  res <- btw_tool_run_r_impl('1 + 1; 2 + 2')

  # value is flattened to a string
  expect_type(res@value, "character")

  # Check the structured content in extra$contents
  contents <- btw:::run_r_extra_contents(res@extra$contents)
  output_contents <- keep(contents, Negate(S7::S7_inherits), ContentSource)
  expect_length(output_contents, 1)
  expect_s7_class(output_contents[[1]], ContentOutput)

  # Different types should not be merged
  res <- btw_tool_run_r_impl('message("a"); 1 + 1; warning("b")')

  # value is flattened to a string
  expect_type(res@value, "character")

  # Check the structured content in extra$contents
  contents <- btw:::run_r_extra_contents(res@extra$contents)
  output_contents <- keep(contents, Negate(S7::S7_inherits), ContentSource)
  expect_length(output_contents, 3)
  expect_s7_class(output_contents[[1]], ContentMessage)
  expect_s7_class(output_contents[[2]], ContentOutput)
  expect_s7_class(output_contents[[3]], ContentWarning)
})

test_that("intermediate plots are dropped", {
  skip_if_not_installed("evaluate")

  code <- "
plot(1:3)
text(1, 1, 'x')
text(1, 1, 'y')"

  res <- btw_tool_run_r_impl(code)
  expect_s7_class(res, BtwRunToolResult)

  # value should contain the plot
  expect_type(res@value, "list")
  plot_contents <- keep(res@value, S7::S7_inherits, ellmer::ContentImage)
  expect_length(plot_contents, 1)

  # extra$contents should also have exactly one plot
  expect_type(res@extra$contents, "list")
  plot_contents_all <- keep(
    btw:::run_r_extra_contents(res@extra$contents),
    S7::S7_inherits,
    ellmer::ContentImage
  )
  expect_length(plot_contents_all, 1)
})

test_that("btw_tool_run_r() is not included in btw_tools() by default", {
  local_mocked_bindings(
    is_installed = function(...) TRUE,
    btw_can_register_gh_tool = function() FALSE
  )
  withr::local_envvar(BTW_RUN_R_ENABLED = NULL)
  withr::local_options(btw.run_r.enabled = NULL)

  tools <- btw_tools()
  tool_names <- map_chr(tools, function(x) x@name)
  expect_false("btw_tool_run_r" %in% tool_names)
})

test_that("btw_tool_run_r() is included in btw_tools() when requested", {
  local_mocked_bindings(is_installed = function(...) TRUE)
  withr::local_envvar(BTW_RUN_R_ENABLED = NULL)
  withr::local_options(btw.run_r.enabled = NULL)

  tools <- btw_tools("run")
  tool_names <- map_chr(tools, function(x) x@name)
  expect_true("btw_tool_run_r" %in% tool_names)

  tools <- btw_tools("btw_tool_run_r")
  tool_names <- map_chr(tools, function(x) x@name)
  expect_true("btw_tool_run_r" %in% tool_names)
})

test_that("btw_tool_run_r() runs code without a dynamic tty", {
  withr::local_options(cli.dynamic = TRUE)
  withr::local_envvar(R_CLI_DYNAMIC = "TRUE")

  expect_true(cli::is_dynamic_tty())
  expect_equal(
    btw:::run_r_extra_contents(
      btw_tool_run_r_impl("cli::is_dynamic_tty()")@extra$contents
    )[[2]]@text,
    "[1] FALSE"
  )
})

describe("btw_tool_run_r() in btw_tools()", {
  local_mocked_bindings(is_installed = function(...) TRUE)

  it("can be enabled via option", {
    local_mocked_bindings(btw_can_register_gh_tool = function() TRUE)
    withr::local_options(btw.run_r.enabled = TRUE)
    tools <- btw_tools()
    tool_names <- map_chr(tools, function(x) x@name)
    expect_true("btw_tool_run_r" %in% tool_names)
  })

  it("can be enabled via environment variable", {
    withr::local_envvar(BTW_RUN_R_ENABLED = "TRUE")
    local_enable_tools(btw_can_register_run_r_tool = NULL)
    tools <- btw_tools()
    expect_true("btw_tool_run_r" %in% names(tools))
  })

  it("can be enabled via btw.md", {
    path_btw <- withr::local_tempfile(
      lines = c(
        "---",
        "options:",
        "  run_r:",
        "    enabled: true",
        "---"
      )
    )

    withr::local_envvar(ANTHROPIC_API_KEY = "boop")
    client <- btw_client(path_btw = path_btw)

    tools <- client$get_tools()
    expect_true("btw_tool_run_r" %in% names(tools))
  })

  it("is not included if explicitly disabled", {
    path_btw <- withr::local_tempfile(
      lines = c(
        "---",
        "tools: ['run']",
        "options:",
        "  run_r:",
        "    enabled: false",
        "---"
      )
    )

    withr::local_envvar(ANTHROPIC_API_KEY = "boop")
    client <- btw_client(path_btw = path_btw)

    tools <- client$get_tools()
    expect_false("btw_tool_run_r" %in% names(tools))
  })

  it("is included if explicitly mentioned", {
    path_btw <- withr::local_tempfile(
      lines = c(
        "---",
        "tools: ['run']",
        "---"
      )
    )

    withr::local_envvar(ANTHROPIC_API_KEY = "boop")
    client <- btw_client(path_btw = path_btw)

    tools <- client$get_tools()
    expect_true("btw_tool_run_r" %in% names(tools))
  })

  it("is not included if explicitly mentioned but disabled", {
    path_btw <- withr::local_tempfile(
      lines = c(
        "---",
        "tools: ['run']",
        "---"
      )
    )

    withr::local_envvar(BTW_RUN_R_ENABLED = "false")
    withr::local_envvar(ANTHROPIC_API_KEY = "boop")
    client <- btw_client(path_btw = path_btw)

    tools <- client$get_tools()
    expect_false("btw_tool_run_r" %in% names(tools))
  })

  it("is included if mentioned and enabled, even if globally disabled", {
    path_btw <- withr::local_tempfile(
      lines = c(
        "---",
        "tools: ['run']",
        "options:",
        "  run_r:",
        "    enabled: true",
        "---"
      )
    )

    withr::local_options(btw.run_r.enabled = FALSE)
    withr::local_envvar(ANTHROPIC_API_KEY = "boop")
    client <- btw_client(path_btw = path_btw)

    expect_equal(getOption("btw.run_r.enabled"), FALSE)

    tools <- client$get_tools()
    expect_true("btw_tool_run_r" %in% names(tools))
  })
})


test_that("parse_ratio correctly parses 'w:h' strings", {
  expect_equal(parse_ratio("16:9"), 16 / 9)
  expect_equal(parse_ratio("5:9"), 5 / 9)
})

test_that("parse_ratio accepts numeric ratios", {
  expect_equal(parse_ratio(16 / 9), 16 / 9)
})

test_that("btw_run_r_plot_dimensions computes correct dimensions for landscape ratio", {
  dims <- btw_run_r_plot_dimensions("16:9")
  exp_width <- 768L
  exp_height <- as.integer(round(768 / (16 / 9)))

  expect_equal(dims$width, !!exp_width)
  expect_equal(dims$height, !!exp_height)
  expect_equal(max(unlist(dims)), 768L)
})

test_that("btw_run_r_plot_dimensions computes correct dimensions for portrait ratio", {
  dims <- btw_run_r_plot_dimensions("5:9")
  expect_equal(dims$height, 768L)
  expect_equal(dims$width, as.integer(round(768 * (5 / 9))))
  expect_equal(max(unlist(dims)), 768L)
})

test_that("btw_run_r_plot_dimensions works with numeric ratio input", {
  dims <- btw_run_r_plot_dimensions(16 / 9)
  expect_equal(dims$width, 768L)
  expect_equal(dims$height, as.integer(round(768 / (16 / 9))))
})

test_that("btw_tool_run_r() restores working directory, options, and envvars", {
  skip_if_not_installed("evaluate")

  # Save original state
  orig_wd <- withr::local_tempdir()
  orig_opt <- "original_option"
  orig_env <- "original_env"

  withr::local_dir(orig_wd)
  withr::local_options(".test_option" = orig_opt)
  withr::local_envvar("_TEST_ENV_VAR" = orig_env)

  # Set test values
  options(test_option = "original_value")
  Sys.setenv(TEST_ENV_VAR = "original_env")

  # Create a temporary directory for testing
  temp_dir <- withr::local_tempdir()

  # Code that modifies working directory, options, and envvars
  code <- sprintf(
    '
    setwd("%s")
    options(.test_option = "modified_value")
    Sys.setenv("_TEST_ENV_VAR" = "modified_env")
    getwd()
  ',
    temp_dir
  )

  res <- btw_tool_run_r_impl(code)
  expect_s7_class(res, BtwRunToolResult)

  # Verify the state was restored
  expect_equal(fs::path_real(getwd()), fs::path_real(orig_wd))
  expect_equal(getOption(".test_option"), orig_opt)
  expect_equal(Sys.getenv("_TEST_ENV_VAR"), orig_env)
})

test_that("btw_tool_run_r() extras survive shinychat history serialization", {
  skip_if_not_installed("evaluate")

  res <- btw_tool_run_r_impl('x <- sample(1:100, 10); x')

  # shinychat (>= 0.4.0) serializes recorded turns with jsonlite::serializeJSON()
  # when saving history and bookmarks; `extra` is passed through as-is, so it
  # must not contain raw S7 objects or other non-JSON-safe values.
  recorded <- ellmer::contents_record(ellmer::Turn(
    role = "assistant",
    contents = list(res)
  ))
  expect_error(jsonlite::serializeJSON(recorded), NA)

  replayed <- ellmer::contents_replay(recorded$props$contents[[1]])
  contents <- run_r_extra_contents(replayed@extra$contents)
  expect_s7_class(contents[[1]], ContentSource)
  expect_s7_class(contents[[2]], ContentOutput)
  expect_equal(contents[[1]]@text, "x <- sample(1:100, 10); x")
})

test_that("btw_tool_run_r() drops non-serializable extra$data", {
  skip_if_not_installed("evaluate")

  # Functions, environments, and formulas never serialize to JSON, so
  # run_r_extra_data() drops them on every platform. This test previously
  # used ellmer::ContentText(), whose serializability depends on the R and
  # jsonlite versions in play (S7 objects serialize on newer R builds).
  res <- btw_tool_run_r_impl("function(x) x + 1")
  expect_null(res@extra$data)

  res <- btw_tool_run_r_impl("environment()")
  expect_null(res@extra$data)

  # Serializable values are kept and survive the history round-trip
  res <- btw_tool_run_r_impl("head(mtcars, 2)")
  expect_s3_class(res@extra$data, "data.frame")

  recorded <- ellmer::contents_record(ellmer::Turn(
    role = "assistant",
    contents = list(res)
  ))
  expect_error(jsonlite::serializeJSON(recorded), NA)
})

test_that("run_r_extra_data() drops values that can't be saved to history", {
  expect_identical(btw:::run_r_extra_data(NULL), NULL)
  expect_identical(btw:::run_r_extra_data(4), 4)
  expect_identical(btw:::run_r_extra_data("done"), "done")
  expect_identical(
    btw:::run_r_extra_data(data.frame(x = 1)),
    data.frame(x = 1)
  )

  expect_null(btw:::run_r_extra_data(new.env()))
  expect_null(btw:::run_r_extra_data(function() NULL))
  expect_null(btw:::run_r_extra_data(~x))

  # values too large to embed in every history save are dropped
  expect_null(btw:::run_r_extra_data(strrep("a", 2 * 1024^2)))
})
