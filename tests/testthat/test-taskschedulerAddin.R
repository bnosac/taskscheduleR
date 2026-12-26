context("taskschedulerAddin")

test_that("clicking Delete requires confirmation before deleting task and script", {
  skip_if_not_installed("shiny")

  tmp_repo <- tempfile("addin_repo_")
  dir.create(tmp_repo)
  on.exit(unlink(tmp_repo, recursive = TRUE), add = TRUE)

  script_name <- "my_script.R"
  script_path <- file.path(tmp_repo, script_name)
  writeLines("cat('hello\\n')", script_path)

  server <- taskscheduleR:::taskscheduler_addin_server(
    RscriptRepository = tmp_repo,
    current_repo = tempfile(fileext = ".rds"),
    local_dateformat = tempfile(fileext = ".rds"),
    datefmt = "%d/%m/%Y",
    debug = FALSE
  )

  deleted_tasks <- character()
  shown_modals <- list()
  remove_modal_calls <- 0L

  testthat::with_mocked_bindings(
    taskscheduler_delete = function(taskname) {
      deleted_tasks <<- c(deleted_tasks, taskname)
      0L
    },
    .package = "taskscheduleR",
    {
      testthat::with_mocked_bindings(
        showModal = function(ui, session = shiny::getDefaultReactiveDomain()) {
          shown_modals[[length(shown_modals) + 1L]] <<- ui
          NULL
        },
        removeModal = function(session = shiny::getDefaultReactiveDomain()) {
          remove_modal_calls <<- remove_modal_calls + 1L
          NULL
        },
        .package = "shiny",
        {
          shiny::testServer(server, {
            # Empty selection should not prompt or delete
            session$setInputs(getFiles = "", Delete = 1)
            expect_length(shown_modals, 0L)
            expect_length(deleted_tasks, 0L)
            expect_true(file.exists(script_path))

            # Initial Delete click opens confirmation modal without deleting
            session$setInputs(getFiles = script_name, Delete = 2)
            expect_length(shown_modals, 1L)
            modal_html <- as.character(shown_modals[[1L]])
            expect_match(modal_html, script_name, fixed = TRUE)
            expect_match(modal_html, script_path, fixed = TRUE)
            expect_match(modal_html, "permanently delete", ignore.case = TRUE)
            expect_match(modal_html, "confirm_delete", fixed = TRUE)
            expect_length(deleted_tasks, 0L)
            expect_true(file.exists(script_path))
            expect_equal(remove_modal_calls, 0L)

            # Confirming deletion removes modal, scheduled task, and script file
            session$setInputs(confirm_delete = 1)
            expect_equal(remove_modal_calls, 1L)
            expect_equal(deleted_tasks, script_name)
            expect_false(file.exists(script_path))

            # Repeated confirm event without re-opening modal does not re-delete
            session$setInputs(confirm_delete = 2)
            expect_equal(deleted_tasks, script_name)
            expect_equal(remove_modal_calls, 1L)
          })
        }
      )
    }
  )
})
