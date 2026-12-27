context("labels")

# Categorical default

test_that("can add a row labels to single horizontal heatmap",{
  test_plot <- main_heatmap(a) %>% add_row_labels()
  expect_iheatmap(test_plot, "row_labels_horizontal")
})

test_that("can add a row labels to single vertical heatmap",{
  test_plot <- main_heatmap(a, orientation = "vertical") %>% 
    add_row_labels()
  expect_iheatmap(test_plot, "row_labels_vertical", "vertical")
})

test_that("can add a column labels to single horizontal heatmap",{
  test_plot <- main_heatmap(a) %>% add_col_labels()
  expect_iheatmap(test_plot, "col_labels_horizontal")
})

test_that("can add a column labels to single vertical heatmap",{
  test_plot <- main_heatmap(a, orientation = "vertical") %>% 
    add_col_labels()
  expect_iheatmap(test_plot, "col_labels_vertical","vertical")
})

# Categorical non-default

test_that("can add a row labels with custom ticktext of same length",{
  test_plot <- main_heatmap(a) %>% 
    add_row_labels(ticktext = as.character(1:20 - 5))
  expect_iheatmap(test_plot, "row_labels_custom_ticktext1_horizontal")
})

test_that("can add a row labels with custom ticktext selection",{
  test_plot <- main_heatmap(a) %>% 
    add_row_labels(ticktext = c("1","5"))
  expect_iheatmap(test_plot, "row_labels_custom_ticktext2_horizontal")
})

test_that("get errors on invalid ticktext for row labels",{
  expect_error(main_heatmap(a) %>% 
                 add_row_labels(ticktext = c("-1","5")))
  expect_error(main_heatmap(a) %>% 
                 add_row_labels(ticktext = 1:21))
})


test_that("can add a row labels with custom tickvals selection",{
  test_plot <- main_heatmap(a) %>% 
    add_row_labels(ticktext = c(1,5))
  expect_iheatmap(test_plot, "row_labels_custom_tickvals_horizontal")
})

test_that("get errors on invalid tickvals for row labels",{
  expect_error(main_heatmap(a) %>% 
                 add_row_labels(tickvals = c(-1,5)))
  expect_error(main_heatmap(a) %>% 
                 add_row_labels(tickvals = 1:21))
})

test_that("can add a row labels with custom tickvals and ticktext selection",{
  test_plot <- main_heatmap(a) %>% 
    add_row_labels(tickvals = c(1,5), ticktext = c("A","B"))
  expect_iheatmap(test_plot, "row_labels_custom_ticktext_tickvals_horizontal")
})

test_that("get errors on invalid tickvals and ticktext for row labels",{
  expect_error(main_heatmap(a) %>% 
                 add_row_labels(tickvals = c(1,5), ticktext = letters[1:3]))
})

# continuous labels defaults

test_that("can add a row labels to single horizontal heatmap",{
  test_plot <- main_heatmap(a, y_categorical = TRUE) %>% add_row_labels()
  expect_iheatmap(test_plot, "row_labels_continuous_horizontal")
})

test_that("can add a row labels to single vertical heatmap",{
  test_plot <- main_heatmap(a, orientation = "vertical", 
                        y_categorical = TRUE) %>% 
    add_row_labels()
  expect_iheatmap(test_plot, "row_labels_continuous_vertical", "vertical")
})

test_that("can add a column labels to single horizontal heatmap",{
  test_plot <- main_heatmap(a, x_categorical = TRUE) %>% add_col_labels()
  expect_iheatmap(test_plot, "col_labels_continuous_horizontal")
})

test_that("can add a column labels to single vertical heatmap",{
  test_plot <- main_heatmap(a, orientation = "vertical", 
                        x_categorical = TRUE) %>% 
    add_col_labels()
  expect_iheatmap(test_plot, "col_labels_continuous_vertical","vertical")
})

# continuous non-default

test_that("can add continuous row labels with custom ticktext of same length",{
  test_plot <- main_heatmap(a, y_categorical = TRUE) %>% 
    add_row_labels(ticktext = as.character(1:20 - 5))
  expect_iheatmap(test_plot, "row_labels_custom_ticktext1_horizontal")
})

test_that("can add continuous row labels with custom ticktext selection",{
  test_plot <- main_heatmap(a, y_categorical = TRUE) %>% 
    add_row_labels(ticktext = c("1","5"))
  expect_iheatmap(test_plot, "row_labels_custom_ticktext2_horizontal")
})

test_that("get errors on invalid ticktext for continuous row labels",{
  expect_error(main_heatmap(a, y_categorical = TRUE) %>% 
                 add_row_labels(ticktext = c("-1","5")))
  expect_error(main_heatmap(a) %>% 
                 add_row_labels(ticktext = 1:21))
})


test_that("can add continuous row labels with custom tickvals selection",{
  test_plot <- main_heatmap(a, y_categorical = TRUE) %>% 
    add_row_labels(ticktext = c(1,5))
  expect_iheatmap(test_plot, "row_labels_custom_tickvals_horizontal")
})

test_that("get errors on invalid tickvals for continuous row labels",{
  expect_error(main_heatmap(a, y_categorical = TRUE) %>% 
                 add_row_labels(tickvals = c(-1,5)))
  expect_error(main_heatmap(a, y_categorical = TRUE) %>% 
                 add_row_labels(tickvals = 1:21))
})

test_that("can add continuous row labels with custom tickvals and ticktext",{
  test_plot <- main_heatmap(a, y_categorical = TRUE) %>% 
    add_row_labels(tickvals = c(1,5), ticktext = c("A","B"))
  expect_iheatmap(test_plot, "row_labels_custom_ticktext_tickvals_horizontal")
})

test_that("get errors on bad tickvals and ticktext for continuous row labels",{
  expect_error(main_heatmap(a, y_categorical = TRUE) %>% 
                 add_row_labels(tickvals = c(1,5), ticktext = letters[1:3]))
})

# Anchors and rotated labels

test_that("rotated row labels set default yanchor based on side and textangle",{
  p_left_pos <- main_heatmap(a) %>%
    add_row_labels(side = "left", textangle = 20)
  ann_left_pos <- to_plotly_list(p_left_pos)$layout$annotations[[1]]
  expect_equal(ann_left_pos$xanchor, "right")
  expect_equal(ann_left_pos$yanchor, "bottom")

  p_left_neg <- main_heatmap(a) %>%
    add_row_labels(side = "left", textangle = -20)
  ann_left_neg <- to_plotly_list(p_left_neg)$layout$annotations[[1]]
  expect_equal(ann_left_neg$xanchor, "right")
  expect_equal(ann_left_neg$yanchor, "top")

  p_right_pos <- main_heatmap(a) %>%
    add_row_labels(side = "right", textangle = 20)
  ann_right_pos <- to_plotly_list(p_right_pos)$layout$annotations[[1]]
  expect_equal(ann_right_pos$xanchor, "left")
  expect_equal(ann_right_pos$yanchor, "top")

  p_right_neg <- main_heatmap(a) %>%
    add_row_labels(side = "right", textangle = -20)
  ann_right_neg <- to_plotly_list(p_right_neg)$layout$annotations[[1]]
  expect_equal(ann_right_neg$xanchor, "left")
  expect_equal(ann_right_neg$yanchor, "bottom")

  p_vert <- main_heatmap(a) %>%
    add_row_labels(textangle = 90)
  ann_vert <- to_plotly_list(p_vert)$layout$annotations[[1]]
  expect_null(ann_vert$yanchor)

  # many full turns are no rotation
  p_turns <- main_heatmap(a) %>%
    add_row_labels(textangle = 3600000)
  ann_turns <- to_plotly_list(p_turns)$layout$annotations[[1]]
  expect_null(ann_turns$yanchor)
})

test_that("rotated col labels set default xanchor based on side and textangle",{
  p_bot_neg <- main_heatmap(a) %>%
    add_col_labels(side = "bottom", textangle = -45)
  ann_bot_neg <- to_plotly_list(p_bot_neg)$layout$annotations[[1]]
  expect_equal(ann_bot_neg$yanchor, "top")
  expect_equal(ann_bot_neg$xanchor, "right")

  p_bot_pos <- main_heatmap(a) %>%
    add_col_labels(side = "bottom", textangle = 45)
  ann_bot_pos <- to_plotly_list(p_bot_pos)$layout$annotations[[1]]
  expect_equal(ann_bot_pos$yanchor, "top")
  expect_equal(ann_bot_pos$xanchor, "left")

  p_top_neg <- main_heatmap(a) %>%
    add_col_labels(side = "top", textangle = -45)
  ann_top_neg <- to_plotly_list(p_top_neg)$layout$annotations[[1]]
  expect_equal(ann_top_neg$yanchor, "bottom")
  expect_equal(ann_top_neg$xanchor, "left")

  p_top_pos <- main_heatmap(a) %>%
    add_col_labels(side = "top", textangle = 45)
  ann_top_pos <- to_plotly_list(p_top_pos)$layout$annotations[[1]]
  expect_equal(ann_top_pos$yanchor, "bottom")
  expect_equal(ann_top_pos$xanchor, "right")

  p_horiz <- main_heatmap(a) %>%
    add_col_labels(textangle = 0)
  ann_horiz <- to_plotly_list(p_horiz)$layout$annotations[[1]]
  expect_null(ann_horiz$xanchor)
})

test_that("row and col labels allow explicit hjust and vjust overrides",{
  p_row <- main_heatmap(a) %>%
    add_row_labels(textangle = 20, hjust = "center", vjust = "middle")
  ann_row <- to_plotly_list(p_row)$layout$annotations[[1]]
  expect_equal(ann_row$xanchor, "center")
  expect_equal(ann_row$yanchor, "middle")

  p_row_num <- main_heatmap(a) %>%
    add_row_labels(textangle = 20, hjust = 0, vjust = 1)
  ann_row_num <- to_plotly_list(p_row_num)$layout$annotations[[1]]
  expect_equal(ann_row_num$xanchor, "left")
  expect_equal(ann_row_num$yanchor, "top")

  p_col <- main_heatmap(a) %>%
    add_col_labels(textangle = -45, hjust = 0.5, vjust = 0)
  ann_col <- to_plotly_list(p_col)$layout$annotations[[1]]
  expect_equal(ann_col$xanchor, "center")
  expect_equal(ann_col$yanchor, "bottom")

  expect_error(main_heatmap(a) %>% add_row_labels(hjust = "invalid"))
  expect_error(main_heatmap(a) %>% add_row_labels(vjust = 2))
  expect_error(main_heatmap(a) %>% add_col_labels(hjust = 2))
  expect_error(main_heatmap(a) %>% add_col_labels(vjust = "invalid"))
})

test_that("non-finite or non-scalar textangle falls back to default anchors",{
  for (bad_angle in list(NA_real_, Inf, -Inf, c(20, 40))){
    p_row <- main_heatmap(a) %>% add_row_labels(textangle = bad_angle)
    ann_row <- expect_warning(to_plotly_list(p_row), regexp = NA)$layout$annotations[[1]]
    expect_equal(ann_row$xanchor, "right")
    expect_null(ann_row$yanchor)

    p_col <- main_heatmap(a) %>% add_col_labels(textangle = bad_angle)
    ann_col <- expect_warning(to_plotly_list(p_col), regexp = NA)$layout$annotations[[1]]
    expect_equal(ann_col$yanchor, "top")
    expect_null(ann_col$xanchor)
  }
})
