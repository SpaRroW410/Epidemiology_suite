# The guide's type-of-task step, Edit, the option cards and the classification panel (R/design_wizard_steps.R;
# docs/ui_teal_plan.md, phase 4). The decision tree is unchanged; these check that nothing became unreachable.

test_that("the type of task offers 'plan a study' and every root option that is not a study design", {
  opts <- .wizard_task_options()
  expect_length(opts, 7)
  expect_true(is.na(opts[[1]]$root))
  root <- design_nodes$root$options
  expect_equal(vapply(opts[-1], `[[`, 0L, "root"), 10:15)
  expect_equal(vapply(opts[-1], `[[`, "", "label"), vapply(root[10:15], `[[`, "", "label"))
  # root's design options and the task step together cover all of root's options
  expect_setequal(c(.wizard_design_root_options, vapply(opts[-1], `[[`, 0L, "root")), seq_along(root))
})

test_that("replaying a trace reaches the same question (Edit), from the free-text reader or from the type of task", {
  for (txt in c("Cohort study, difference in mean blood pressure between exposed and unexposed",
                "Case-control study comparing mean serum lead level between cases and controls, unmatched",
                "estimate the prevalence of anemia in a cluster survey",
                "An interrupted time series of hospital admissions before and after the smoking ban was introduced")) {
    w <- walk_free_text(txt)
    r <- .wizard_replay(w$trace)
    expect_false(is.null(r), info = txt)
    expect_equal(r$node_id, w$node_id, info = txt)
  }
  # a trace that starts with the type of task
  task <- list(question = .wizard_task_question, answer = .wizard_task_options()[[1]]$label)
  root2 <- list(question = design_nodes$root$question, answer = design_nodes$root$options[[2]]$label)
  expect_equal(.wizard_replay(list(task))$node_id, "root")
  expect_equal(.wizard_replay(list(task, root2))$node_id, "allocation")
  analyze <- list(question = .wizard_task_question, answer = .wizard_task_options()[[2]]$label)
  expect_equal(.wizard_replay(list(analyze))$node_id, design_nodes$root$options[[10]]$next_id)
  expect_equal(.wizard_replay(list())$node_id, "task")
  # an answer that does not belong to its question is refused, not guessed
  expect_null(.wizard_replay(list(task, list(question = design_nodes$root$question, answer = "no such answer"))))
})

test_that("the classification panel marks the path of Grimes & Schulz (2002)", {
  q <- function(id, i) list(question = design_nodes[[id]]$question, answer = design_nodes[[id]]$options[[i]]$label)
  expect_equal(.wizard_tree_path(list(q("root", 2), q("allocation", 1))), c("experimental", "rct"))
  expect_equal(.wizard_tree_path(list(q("root", 2), q("allocation", 3))), c("experimental", "nonrandom"))
  expect_equal(.wizard_tree_path(list(q("root", 2), q("allocation", 2), q("selection_basis", 1))), c("observational", "analytical", "cohort"))
  expect_equal(.wizard_tree_path(list(q("root", 2), q("allocation", 2), q("selection_basis", 2))), c("observational", "analytical", "case_control"))
  expect_equal(.wizard_tree_path(list(q("root", 2), q("allocation", 2), q("selection_basis", 3))), c("observational", "analytical", "cross_sectional"))
  expect_equal(.wizard_tree_path(list(q("root", 1))), c("observational", "descriptive"))
  expect_equal(.wizard_tree_path(list(q("root", 4))), character())   # diagnostic accuracy: outside the classification
  html <- as.character(.render_wizard_tree(list(q("root", 2), q("allocation", 1))))
  expect_match(html, "wz-tree-current", fixed = TRUE)
  expect_match(html, "Grimes DA, Schulz KF", fixed = TRUE)
})

test_that("option cards keep the radio input and show the example and the design", {
  html <- as.character(.render_wizard_task())
  expect_match(html, 'name="design_wizard_choice"', fixed = TRUE)
  expect_equal(lengths(regmatches(html, gregexpr('type="radio"', html, fixed = TRUE))), 7)
  expect_match(html, "Example: ", fixed = TRUE)
  html <- as.character(.render_design_question(design_nodes$root))
  expect_equal(lengths(regmatches(html, gregexpr('type="radio"', html, fixed = TRUE))), length(.wizard_design_root_options))
  expect_match(html, "design_wizard_to_task", fixed = TRUE)
  # every example has an example text and a design name, and points at an existing option
  for (id in names(.wizard_examples)) for (k in names(.wizard_examples[[id]])) {
    ex <- .wizard_examples[[id]][[k]]
    expect_length(ex, 2); expect_true(all(nzchar(ex)))
    n <- if (id == "task") length(.wizard_task_options()) else length(design_nodes[[id]]$options)
    expect_lte(as.integer(k), n)
  }
  # the answers row has an Edit link per answer
  tr <- list(list(question = "Q one?", answer = "A"), list(question = "Q two", answer = "B"))
  html <- as.character(.render_wizard_answers(tr))
  expect_match(html, "design_wizard_edit_2", fixed = TRUE)
  expect_match(html, "Q one? ", fixed = TRUE)
  expect_match(html, "Q two: ", fixed = TRUE)
})
