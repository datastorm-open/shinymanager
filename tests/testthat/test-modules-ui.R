context("test-modules-ui")

test_that("auth UI works", {

  auth_ui_tags <- auth_ui(id = "auth")

  expect_is(auth_ui_tags, "shiny.tag.list")
})


test_that("pwd UI works", {

  pwd_ui_tags <- pwd_ui(id = "pwd")

  expect_is(pwd_ui_tags, "shiny.tag.list")
})


test_that("admin UI works", {

  admin_ui_tags <- admin_ui(id = "admin")

  expect_is(admin_ui_tags, "shiny.tag.list")
})


test_that("edit_user UI works", {

  credentials <- data.frame(
    user = c("fanny", "victor", "benoit"),
    password = c("azerty", "12345", "azerty"),
    comment = c("alsace", "auvergne", "bretagne"),
    expire = Sys.Date() + c(10, -10, 10),
    stringsAsFactors = FALSE
  )

  edit_user_ui_tags <- edit_user_ui(id = "edit", credentials = credentials)

  edit_user_ui_tags <- edit_user_ui(id = "edit", 
                                    credentials = credentials, 
                                    username = "fanny")
  
  expect_is(edit_user_ui_tags, "shiny.tag.list")
})


test_that("edit_user UI works with selectizeInput in inputs_list (#230)", {

  # `fun` is found by name, as in an app (shiny attached)
  library(shiny)

  credentials <- data.frame(
    user = c("fanny", "victor"),
    password = c("azerty", "12345"),
    groups = c("Analyst;Manager", "Analyst"),
    stringsAsFactors = FALSE
  )
  inputs_list <- list(groups = list(
    fun = "selectizeInput",
    args = list(
      label = "Assign User Groups:",
      choices = c("Analyst", "Manager", "HR"),
      multiple = TRUE,
      options = list(plugins = list("remove_button"), create = TRUE)
    )
  ))

  # no fallback to textInput (warning)
  expect_warning(
    edit_user_ui(id = "edit", credentials = credentials,
                 username = "fanny", inputs_list = inputs_list),
    NA
  )
  ui <- edit_user_ui(id = "edit", credentials = credentials,
                     username = "fanny", inputs_list = inputs_list)
  html <- as.character(ui)
  expect_true(grepl("Assign User Groups:", html, fixed = TRUE))
  expect_true(grepl('id="edit-groups" multiple="multiple"', html, fixed = TRUE))
  expect_true(grepl('<option value="Analyst" selected>', html, fixed = TRUE))
  expect_true(grepl('<option value="Manager" selected>', html, fixed = TRUE))
  expect_false(grepl('<option value="HR" selected>', html, fixed = TRUE))
  expect_true(grepl('"create":true', html, fixed = TRUE))

  # default label without `label`, new user (no selection)
  inputs_list$groups$args$label <- NULL
  expect_warning(
    edit_user_ui(id = "edit", credentials = credentials, inputs_list = inputs_list),
    NA
  )
  ui <- edit_user_ui(id = "edit", credentials = credentials, inputs_list = inputs_list)
  html <- as.character(ui)
  expect_true(grepl(">Groups</label>", html, fixed = TRUE))
  expect_false(grepl("selected>", html, fixed = TRUE))
})


test_that("logs UI works", {

  logs_ui_tags <- logs_ui(id = "logs")

  expect_is(logs_ui_tags, "shiny.tag.list")
})


test_that("fab_button works", {
  
  fab_button_tags <- fab_button()
  
  expect_is(fab_button_tags, "shiny.tag.list")
})

test_that("secure_app works", {
  
  sa <- secure_app(fluidPage())
  
  expect_is(sa, "function")
})
