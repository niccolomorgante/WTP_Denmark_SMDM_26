calculate_optimal_threshold <- function(model, data, icer_col, decision_col,
                                        threshold_method = 0.5,
                                        max_x = NULL, min_x = NULL) {
  # If max_x is null, then take the max_x from the data
  if (is.null(max_x)) {
    max_x <- max(data[[icer_col]], na.rm = TRUE) * 1.1 # Extend x-axis by 10%
  }
  
  if (is.null(min_x)) {
    min_x <- min(data[[icer_col]], na.rm = TRUE) * 0.9 # Extend x-axis by 10%
  }
  
  #Use the provided model directly (no log transformation)
  #Predict probabilities using the model
  probs <- predict(model, type = "response")
  
  #Generate ROC curve
  roc_curve <- roc(data[[decision_col]], probs)
  
  #Determine the probability cut-off:
  #   numeric (e.g. 0.5) -> use it directly as the cut-off
  #   "youden" / "closest.topleft" -> derive from the ROC curve
  if (is.numeric(threshold_method)) {
    optimal_threshold <- threshold_method
  } else {
    coords_optimal <- coords(roc_curve, "best", best.method = threshold_method)
    optimal_threshold <- coords_optimal$threshold[1]
  }
  
  # Create classifications based on optimal threshold
  predicted_class <- ifelse(probs >= optimal_threshold, 1, 0)
  actual_class <- data[[decision_col]]
  
  # Create classification categories
  classification_type <- case_when(
    actual_class == 1 & predicted_class == 1 ~ "True Positive",
    actual_class == 0 & predicted_class == 0 ~ "True Negative", 
    actual_class == 1 & predicted_class == 0 ~ "False Negative",
    actual_class == 0 & predicted_class == 1 ~ "False Positive"
  )
  
  # Create prediction data for smooth curve (on original ICER scale)
  icer_range <- range(data[[icer_col]], na.rm = TRUE)
  pred_data <- data.frame(
    icer_original = seq(icer_range[1], icer_range[2], length.out = 10000)
  )
  names(pred_data)[1] <- icer_col
  
  # Add predictions with confidence intervals
  pred_data$fit <- predict(model, newdata = pred_data, type = "response")
  pred_data$se <- predict(model, newdata = pred_data, type = "link", se.fit = TRUE)$se.fit
  pred_data$lower <- plogis(predict(model, newdata = pred_data, type = "link") - 1.96 * pred_data$se)
  pred_data$upper <- plogis(predict(model, newdata = pred_data, type = "link") + 1.96 * pred_data$se)
  
  
  # Prepare data for plotting
  plot_data <- data.frame(
    icer = data[[icer_col]],
    predicted_prob = probs,
    classification = classification_type
  )
  
  # Logistic regression plot with classification colors and shapes
  colors <- c("True Positive" = "#004D40", 
              "True Negative" = "#D81B60",
              "False Positive" = "#289aff",
              "False Negative" = "#FFC107")
  
  # Define shapes for each classification type - all distinct
  shapes <- c("True Positive" = 16,    # filled circle
              "True Negative" = 15,    # filled square
              "False Positive" = 1,    # filled diamond
              "False Negative" = 0)    # open circle
  
  # Reorder the classification factor to put "False Negative" last (on top)
  plot_data$classification <- factor(plot_data$classification, 
                                     levels = c("True Positive", "True Negative", "False Positive", "False Negative"))
  
  # Sort the data so False Negative rows come last (plotted on top)
  plot_data <- plot_data[order(plot_data$classification), ]
  
  
  logistic_plot <- ggplot() +
    # Add fitted curve
    geom_line(data = pred_data, 
              aes(x = .data[[icer_col]], y = fit),
              color = "deepskyblue4", size = 1) +
    # Add data points with classification colors and shapes
    geom_point(data = plot_data, 
               aes(x = icer, y = predicted_prob, color = classification, shape = classification),
               size = 3.8) +
    # Add threshold line
    geom_hline(yintercept = optimal_threshold, 
               linetype = "dashed", color = "darkgrey", size = 1) +
    # Add threshold text
    annotate("text",
             x = max(data[[icer_col]]) * 0.5,
             y = ifelse(optimal_threshold + 0.05 > 1, optimal_threshold - 0.05, optimal_threshold + 0.05),
             label = paste("Cut-off =", round(optimal_threshold, 3)),
             hjust = 1, size = 3.5) +
    scale_color_manual(values = colors, name = "") +
    scale_shape_manual(values = shapes, name = "") +
    #scale_x_log10(limits = c(min_x, max_x),labels = scales::comma_format()) +
    scale_y_continuous(limits = c(0, 1)) +
    labs(
      x = "ICER (in €10,000)",
      y = "Predicted Probability"
    ) +
    theme_classic() +
    theme(
      legend.position = "bottom",)
  
  # Calculate ICER threshold value
  diff_func <- function(icer_value) {
    new_data <- data.frame(x = icer_value)
    names(new_data)[1] <- icer_col
    predicted_prob <- predict(model, newdata = new_data, type = "response")
    return(predicted_prob - optimal_threshold)
  }
  
  
  threshold_value <- uniroot(diff_func,
                             interval = range(data[[icer_col]], na.rm = TRUE))$root
  # find_threshold_precise <- find_threshold_precise(model, data, icer_col, optimal_threshold, precision = 0.0001)
  # threshold_value <- find_threshold_precise$threshold_value
  
  # Format threshold value for readability
  str_TS <- format(round(threshold_value * 10000, 0), big.mark = ",")
  
  # Create summary statistics
  confusion_matrix <- table(Actual = actual_class, Predicted = predicted_class)
  accuracy <- sum(diag(confusion_matrix)) / sum(confusion_matrix)
  
  # Return results
  return(list(
    logistic_plot = logistic_plot,
    optimal_threshold = optimal_threshold,
    threshold_value = threshold_value,
    formatted_TS = str_TS,
    predictions = probs,
    classifications = classification_type,
    confusion_matrix = confusion_matrix,
    accuracy = accuracy,
    pred_data = pred_data,
    roc_curve = roc_curve
  ))
}

calculate_optimal_threshold_log <- function(model, data, icer_col, decision_col, max_x = NULL, min_x = NULL) {
  # If max_x is null, then take the max_x from the data
  if (is.null(max_x)) {
    max_x <- max(data[[icer_col]], na.rm = TRUE) * 1.1 # Extend x-axis by 10%
  }
  
  if (is.null(min_x)) {
    min_x <- min(data[[icer_col]], na.rm = TRUE) * 0.9 # Extend x-axis by 10%
  }
  
  # Use the provided model directly (no log transformation)
  # Predict probabilities using the model
  probs <- predict(model, type = "response")
  
  # Generate ROC curve
  roc_curve <- roc(data[[decision_col]], probs)
  
  # Find optimal threshold using Youden's Index
  coords_optimal <- coords(roc_curve, "best", best.method = "youden")
  optimal_threshold <- coords_optimal$threshold[1]
  
  # Create classifications based on optimal threshold
  predicted_class <- ifelse(probs >= optimal_threshold, 1, 0)
  actual_class <- data[[decision_col]]
  
  # Create classification categories
  classification_type <- case_when(
    actual_class == 1 & predicted_class == 1 ~ "True Positive",
    actual_class == 0 & predicted_class == 0 ~ "True Negative", 
    actual_class == 1 & predicted_class == 0 ~ "False Negative",
    actual_class == 0 & predicted_class == 1 ~ "False Positive"
  )
  
  # Create prediction data for smooth curve (on original ICER scale)
  icer_range <- range(data[[icer_col]], na.rm = TRUE)
  pred_data <- data.frame(
    icer_original = seq(icer_range[1], icer_range[2], length.out = 10000)
  )
  names(pred_data)[1] <- icer_col
  
  # Add predictions with confidence intervals
  pred_data$fit <- predict(model, newdata = pred_data, type = "response")
  pred_data$se <- predict(model, newdata = pred_data, type = "link", se.fit = TRUE)$se.fit
  pred_data$lower <- plogis(predict(model, newdata = pred_data, type = "link") - 1.96 * pred_data$se)
  pred_data$upper <- plogis(predict(model, newdata = pred_data, type = "link") + 1.96 * pred_data$se)
  
  
  # Prepare data for plotting
  plot_data <- data.frame(
    icer = data[[icer_col]],
    predicted_prob = probs,
    classification = classification_type
  )
  
  # Logistic regression plot with classification colors and shapes
  colors <- c("True Positive" = "#004D40", 
              "True Negative" = "#D81B60",
              "False Positive" = "#289aff",
              "False Negative" = "#FFC107")
  
  # Define shapes for each classification type - all distinct
  shapes <- c("True Positive" = 16,    # filled circle
              "True Negative" = 15,    # filled square
              "False Positive" = 1,    # filled diamond
              "False Negative" = 0)    # open circle
  
  # Reorder the classification factor to put "False Negative" last (on top)
  plot_data$classification <- factor(plot_data$classification, 
                                     levels = c("True Positive", "True Negative", "False Positive", "False Negative"))
  
  # Sort the data so False Negative rows come last (plotted on top)
  plot_data <- plot_data[order(plot_data$classification), ]
  
  
  logistic_plot <- ggplot() +
    # Add fitted curve
    geom_line(data = pred_data, 
              aes(x = .data[[icer_col]], y = fit),
              color = "deepskyblue4", size = 1) +
    # Add data points with classification colors and shapes
    geom_point(data = plot_data, 
               aes(x = icer, y = predicted_prob, color = classification, shape = classification),
               size = 3.8) +
    # Add threshold line
    geom_hline(yintercept = optimal_threshold, 
               linetype = "dashed", color = "darkgrey", size = 1) +
    # Add threshold text
    annotate("text",
             x = max(data[[icer_col]]) * 0.5,
             y = ifelse(optimal_threshold + 0.05 > 1, optimal_threshold - 0.05, optimal_threshold + 0.05),
             label = paste("Cut-off =", round(optimal_threshold, 3)),
             hjust = 1, size = 3.5) +
    scale_color_manual(values = colors, name = "") +
    scale_shape_manual(values = shapes, name = "") +
    #scale_x_log10(limits = c(min_x, max_x),labels = scales::comma_format()) +
    scale_y_continuous(limits = c(0, 1)) +
    labs(
      x = "ICER (in €10,000)",
      y = "Predicted Probability"
    ) +
    theme_classic() +
    theme(
      legend.position = "bottom",)

  # Calculate ICER threshold value
  diff_func <- function(icer_value) {
    new_data <- data.frame(x = icer_value)
    names(new_data)[1] <- icer_col
    predicted_prob <- predict(model, newdata = new_data, type = "response")
    return(predicted_prob - optimal_threshold)
  }
  
  
  threshold_value <- uniroot(diff_func,
                             interval = range(data[[icer_col]], na.rm = TRUE))$root
  # find_threshold_precise <- find_threshold_precise(model, data, icer_col, optimal_threshold, precision = 0.0001)
  # threshold_value <- find_threshold_precise$threshold_value
  
  # Format threshold value for readability
  str_TS <- format(round(threshold_value * 10000, 0), big.mark = ",")
  
  # Create summary statistics
  confusion_matrix <- table(Actual = actual_class, Predicted = predicted_class)
  accuracy <- sum(diag(confusion_matrix)) / sum(confusion_matrix)
  
  # Return results
  return(list(
    logistic_plot = logistic_plot,
    optimal_threshold = optimal_threshold,
    threshold_value = threshold_value,
    formatted_TS = str_TS,
    predictions = probs,
    classifications = classification_type,
    confusion_matrix = confusion_matrix,
    accuracy = accuracy,
    pred_data = pred_data,
    roc_curve = roc_curve
  ))
}


#Old version of "Calculate optimal threshold" function
calculate_optimal_threshold_old <- function(model, data, icer_col, decision_col) {
  # Predict probabilities using the model
  probs <- predict(model, type = "response")
  
  # Generate ROC curve
  roc_curve <- roc(data[[decision_col]], probs)
  
  # Plot ROC curve
  roc_plot <- plot(roc_curve,
       main        = "ROC Curve",
       xlab        = "False Positive Rate",
       ylab        = "True Positive Rate",
       print.auc   = TRUE,
       legacy.axes = TRUE)
  
  # Find optimal threshold using Youden's Index
  coords_optimal <- coords(roc_curve, "best", best.method = "youden")
  optimal_threshold <- coords_optimal$threshold[1]
  
  # Define function to compute the difference between predicted probability and optimal threshold
  diff_func <- function(value) {
    predicted_prob <- predict(model, newdata = data.frame(ICER_10k = value), type = "response")
    return(predicted_prob - optimal_threshold)
  }
  
  # Use uniroot to find the ICER_ value that corresponds to the optimal threshold
  threshold_value <- uniroot(diff_func,
                             interval = c(min(data[[icer_col]]), max(data[[icer_col]])))$root
  
  # Convert threshold to ICER value in standard units
  TS <- threshold_value*10000
  
  # Format threshold value for readability
  str_TS <- format(round(TS,0), big.mark = ",")
  
  # Return results as a list
  return(list(
    roc_plot = roc_curve,
    optimal_threshold = optimal_threshold,
    threshold_value = threshold_value,
    TS = TS,
    formatted_TS = str_TS
  ))
}


#Calculate modified Z-scores for the icer variable
calculate_modified_z_scores <- function(x) {
  # Calculate median
  median_x <- median(x, na.rm = TRUE)
  
  # Calculate MAD (Median Absolute Deviation)
  mad_x <- mad(x, constant = 1.4826, na.rm = TRUE)
  
  # Handle case where MAD is zero
  if (mad_x == 0) {
    return(rep(0, length(x)))
  }
  
  # Calculate modified Z-scores
  modified_z <- 0.6745 * (x - median_x) / mad_x
  return(modified_z)
}

#Function to create summary statistics
create_summary <- function(data, group_name, total_n) {
  metrics_config %>%
    mutate(
      stats = map(var_name, ~{
        values <- data[[.x]]
        n_count <- sum(!is.na(values))
        percentage <- round((n_count / total_n) * 100, 1)
        
        # Check if this is patient_numbers to skip euro formatting
        is_patient_numbers <- .x == "patient_numbers"
        
        tibble(
          n = paste0(format(n_count, big.mark = ","), " (", percentage, "%)"),
          min = if(is_patient_numbers) {
            format(round(min(values, na.rm = TRUE), 0), big.mark = ",")
          } else {
            paste0("€", format(round(min(values, na.rm = TRUE), 0), big.mark = ","))
          },
          max = if(is_patient_numbers) {
            format(round(max(values, na.rm = TRUE), 0), big.mark = ",")
          } else {
            paste0("€", format(round(max(values, na.rm = TRUE), 0), big.mark = ","))
          },
          median = if(is_patient_numbers) {
            format(round(median(values, na.rm = TRUE), 0), big.mark = ",")
          } else {
            paste0("€", format(round(median(values, na.rm = TRUE), 0), big.mark = ","))
          },
          mean = if(is_patient_numbers) {
            format(round(mean(values, na.rm = TRUE), 0), big.mark = ",")
          } else {
            paste0("€", format(round(mean(values, na.rm = TRUE), 0), big.mark = ","))
          }
        )
      })
    ) %>%
    unnest(stats) %>%
    mutate(group = group_name) %>%
    select(group, display_name, everything(), -var_name)
}

#Updated function
gg_outlier_bin_grouped <- function(x,
                                   var_name,
                                   group_var,
                                   cut_off_floor,
                                   cut_off_ceiling,
                                   col = "black",
                                   fill_regular_0 = "red",
                                   fill_regular_1 = "green", 
                                   fill_outliers = "grey",
                                   binwidth = NULL) {
  
  #Create a new grouping variable that includes outliers
  x_plot <- x %>%
    mutate(plot_group = case_when(
      !is.na(cut_off_ceiling) & !!sym(var_name) >= cut_off_ceiling ~ "Outliers",
      !is.na(cut_off_floor) & !!sym(var_name) <= cut_off_floor ~ "Outliers",
      TRUE ~ as.character(!!sym(group_var))
    ))
  
  # Adjust values for outliers
  if (!is.na(cut_off_ceiling)) {
    x_plot <- x_plot %>%
      mutate(!!var_name := ifelse(!!sym(var_name) >= cut_off_ceiling, 
                                  cut_off_ceiling, 
                                  !!sym(var_name)))
  }
  
  if (!is.na(cut_off_floor)) {
    x_plot <- x_plot %>%
      mutate(!!var_name := ifelse(!!sym(var_name) <= cut_off_floor, 
                                  cut_off_floor, 
                                  !!sym(var_name)))
  }
  
  # Create plot with unified grouping
  plot_obj <- ggplot(x_plot, aes(x = !!sym(var_name), fill = plot_group)) +
    geom_histogram(col = col, binwidth = binwidth, position = "dodge") +
    scale_fill_manual(
      values = c("0" = fill_regular_0, "1" = fill_regular_1, "Outliers" = fill_outliers),
      name = "Decision"
    )
  
  return(plot_obj)
}



ggcoeftable2 <- function(
    model,
    tidy_fun = broom.helpers::tidy_with_broom_or_parameters,
    tidy_args = NULL,
    conf.int = TRUE,
    conf.level = .95,
    exponentiate = FALSE,
    variable_labels = NULL,
    term_labels = NULL,
    interaction_sep = " * ",
    categorical_terms_pattern = "{level}",
    add_reference_rows = TRUE,
    no_reference_row = NULL,
    intercept = FALSE,
    include = dplyr::everything(),
    group_by = broom.helpers::auto_group_by(),
    group_labels = NULL,
    add_pairwise_contrasts = FALSE,
    pairwise_variables = broom.helpers::all_categorical(),
    keep_model_terms = FALSE,
    pairwise_reverse = TRUE,
    emmeans_args = list(),
    significance = 1 - conf.level,
    significance_labels = NULL,
    show_p_values = FALSE,
    signif_stars = FALSE,
    point_size = 2,          # <- new explicit arg
    point_stroke = 2,        # <- new explicit arg
    table_stat = c("estimate", "ci", "p.value"),
    table_header = NULL,
    table_text_size = 3,
    table_stat_label = NULL,
    ci_pattern = "{conf.low}, {conf.high}",
    table_widths = c(3, 2),
    ...) {
  
  args <- list(...)
  
  # inject the point aesthetics into the args passed to ggcoef_plot
  args$point_size <- point_size
  args$point_stroke <- point_stroke
  
  if (is.null(args$data)) {
    data <- ggstats:::ggcoef_data(
      model = model,
      tidy_fun = tidy_fun,
      tidy_args = tidy_args,
      conf.int = conf.int,
      conf.level = conf.level,
      exponentiate = exponentiate,
      variable_labels = variable_labels,
      term_labels = term_labels,
      interaction_sep = interaction_sep,
      categorical_terms_pattern = categorical_terms_pattern,
      add_reference_rows = add_reference_rows,
      no_reference_row = {{ no_reference_row }},
      intercept = intercept,
      include = {{ include }},
      group_by = {{ group_by }},
      group_labels = group_labels,
      add_pairwise_contrasts = add_pairwise_contrasts,
      pairwise_variables = {{ pairwise_variables }},
      keep_model_terms = keep_model_terms,
      pairwise_reverse = pairwise_reverse,
      emmeans_args = emmeans_args,
      significance = significance,
      significance_labels = significance_labels
    )
  } else {
    data <- args$data
  }
  
  if (show_p_values && signif_stars) {
    data$add_to_label <- paste0(data$p_value_label, data$signif_stars)
  }
  if (show_p_values && !signif_stars) {
    data$add_to_label <- data$p_value_label
  }
  if (!show_p_values && signif_stars) {
    data$add_to_label <- data$signif_stars
  }
  
  if (show_p_values || signif_stars) {
    data$label <- forcats::fct_inorder(factor(paste0(
      data$label,
      ifelse(data$add_to_label == "", "", paste0(" (", data$add_to_label, ")"))
    )))
    data$label_light <- forcats::fct_inorder(factor(paste0(
      data$label_light,
      ifelse(data$add_to_label == "", "", paste0(" (", data$add_to_label, ")"))
    )))
  }
  
  args$data <- data
  args$exponentiate <- exponentiate
  
  if (!"y" %in% names(args) && !"facet_row" %in% names(args)) {
    args$y <- "label_light"
  }
  if (!"colour" %in% names(args) && !all(is.na(data$var_label))) {
    args$colour <- "var_label"
    if (!"colour_guide" %in% names(args)) args$colour_guide <- FALSE
  }
  if (!"y" %in% names(args)) args$y <- "label"
  if (!"facet_row" %in% names(args)) args$facet_row <- "var_label"
  if (!"stripped_rows" %in% names(args)) args$stripped_rows <- TRUE
  if (!"strips_odd" %in% names(args)) args$strips_odd <- "#11111111"
  if (!"strips_even" %in% names(args)) args$strips_even <- "#00000000"
  
  if (!"term" %in% names(data)) data$term <- data[[args$y]]
  data$term <- ggstats:::.in_order(data$term)
  
  coef_plot <- do.call(ggstats::ggcoef_plot, args)
  
  if (args$stripped_rows) {
    data <- data |>
      dplyr::mutate(.fill = dplyr::if_else(
        as.integer(.data$term) %% 2L == 1, args$strips_even, args$strips_odd
      ))
  }
  
  # ---- coefficient table ----
  tbl_data <- data
  if (!"estimate" %in% names(table_stat_label))
    table_stat_label$estimate <- scales::label_number(accuracy = .1)
  if (!"conf.low" %in% names(table_stat_label))
    table_stat_label$conf.low <- scales::label_number(accuracy = .1)
  if (!"conf.high" %in% names(table_stat_label))
    table_stat_label$conf.high <- scales::label_number(accuracy = .1)
  if (!"p.value" %in% names(table_stat_label))
    table_stat_label$p.value <- scales::label_pvalue(add_p = FALSE)
  
  for (v in names(table_stat_label)) {
    tbl_data[[v]] <- table_stat_label[[v]](tbl_data[[v]])
    tbl_data[[v]][is.na(tbl_data[[v]])] <- ""
  }
  
  tbl_data$ci <- stringr::str_glue_data(tbl_data, ci_pattern)
  tbl_data$ci[is.na(data$conf.low) & is.na(data$conf.high)] <- " "
  tbl_data <- tbl_data |>
    tidyr::pivot_longer(dplyr::any_of(table_stat),
                        names_to = "stat", values_to = "value",
                        values_transform = as.character)
  tbl_data$stat <- factor(tbl_data$stat, levels = table_stat)
  
  if (!is.null(table_header) && length(table_header) != length(table_stat)) {
    cli::cli_abort("{.arg table_header} should have the same length as {.arg table_stat}.")
  }
  if (is.null(table_header)) {
    table_header <- table_stat
    if ("estimate" %in% table_header)
      table_header[table_header == "estimate"] <- attr(data, "coefficients_label")
    if ("ci" %in% table_header)
      table_header[table_header == "ci"] <- paste(scales::percent(conf.level), "CI")
    if ("p.value" %in% table_header)
      table_header[table_header == "p.value"] <- "p"
  }
  
  table_plot <- ggplot2::ggplot(tbl_data) +
    ggplot2::aes(x = .data$stat, y = .data$term, label = .data$value) +
    ggplot2::geom_text(hjust = .5, vjust = .5, size = table_text_size) +
    ggplot2::scale_x_discrete(position = "top", labels = table_header) +
    ggplot2::scale_y_discrete(limits = rev,
                              expand = ggplot2::expansion(mult = 0, add = .5)) +
    ggplot2::facet_grid(rows = args$facet_row,
                        scales = "free_y", space = "free_y", switch = "y") +
    ggplot2::theme_light() +
    ggplot2::theme(
      axis.text.x = ggplot2::element_text(face = "bold", hjust = .5),
      axis.text.y = ggplot2::element_blank(),
      axis.title = ggplot2::element_blank(),
      strip.text = ggplot2::element_blank(),
      panel.grid = ggplot2::element_blank(),
      axis.ticks = ggplot2::element_blank()
    )
  
  if (args$stripped_rows) {
    table_plot <- table_plot +
      ggstats::geom_stripped_rows(
        mapping = ggplot2::aes(odd = .data[[".fill"]], even = .data[[".fill"]],
                               colour = NULL, linetype = NULL)
      )
  }
  
  patchwork::wrap_plots(coef_plot, table_plot, nrow = 1, widths = table_widths)
}
