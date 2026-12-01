#Conversion Functions
nfl_height_to_inches <- function(x) {
  if (is.na(x) || x == "") return(NA_real_)
  x <- as.character(x)
  feet <- as.numeric(substr(x, 1, 1))
  inches <- as.numeric(substr(x, 2, 3))
  eighths <- as.numeric(substr(x, 4, 4))
  feet * 12 + inches + eighths / 8
}

fraction_to_decimal <- function(x) {
  if (is.na(x) || x == "") return(NA_real_)
  
  x <- as.character(x)
  x <- stringr::str_replace_all(x, '"', "")
  x <- stringr::str_squish(x)
  
  # Already numeric, like 9.5
  if (stringr::str_detect(x, "^\\d+(\\.\\d+)?$")) {
    return(as.numeric(x))
  }
  
  # Fraction form, like 9 1/2
  parts <- stringr::str_split(x, "\\s+", simplify = TRUE)
  
  whole <- as.numeric(parts[1])
  frac <- parts[2]
  
  if (is.na(frac) || frac == "") return(whole)
  
  nums <- stringr::str_split(frac, "/", simplify = TRUE)
  
  whole + as.numeric(nums[1]) / as.numeric(nums[2])
}

broad_to_inches <- function(x) {
  if (is.na(x) || x == "") return(NA_real_)
  x <- gsub('"', "", x)
  parts <- strsplit(x, "'")[[1]]
  as.numeric(parts[1]) * 12 + as.numeric(parts[2])
}


# Player Percentile Graph 

player_athletic_profile <- function(data,
                                    player_name_pick,
                                    position_group_pick,
                                    height = NA,
                                    weight = NA,
                                    hand = NA,
                                    arm = NA,
                                    wingspan = NA,
                                    forty = NA,
                                    shuttle = NA,
                                    vertical = NA,
                                    broad = NA,
                                    cone = NA) {
  
  # -----------------------------
  # Helper functions
  # -----------------------------
  
  nfl_height_to_inches <- function(x) {
    if (is.na(x) || x == "") return(NA_real_)
    
    x <- as.character(x)
    
    feet <- as.numeric(substr(x, 1, 1))
    inches <- as.numeric(substr(x, 2, 3))
    eighths <- as.numeric(substr(x, 4, 4))
    
    feet * 12 + inches + eighths / 8
  }
  
  
  broad_to_inches <- function(x) {
    if (is.na(x) || x == "") return(NA_real_)
    
    x <- gsub('"', "", x)
    
    parts <- strsplit(x, "'")[[1]]
    
    as.numeric(parts[1]) * 12 + as.numeric(parts[2])
  }
  
  
  fraction_to_decimal <- function(x) {
    if (is.na(x) || x == "") return(NA_real_)
    
    x <- as.character(x)
    x <- stringr::str_replace_all(x, '"', "")
    x <- stringr::str_squish(x)
    
    # Already numeric, such as 9.5
    if (stringr::str_detect(x, "^\\d+(\\.\\d+)?$")) {
      return(as.numeric(x))
    }
    
    # Fraction form, such as 9 1/2
    parts <- stringr::str_split(
      x,
      "\\s+",
      simplify = TRUE
    )
    
    whole <- as.numeric(parts[1])
    frac <- parts[2]
    
    if (is.na(frac) || frac == "") {
      return(whole)
    }
    
    nums <- stringr::str_split(
      frac,
      "/",
      simplify = TRUE
    )
    
    whole + as.numeric(nums[1]) / as.numeric(nums[2])
  }
  
  
  # -----------------------------
  # Position comparison group
  # -----------------------------
  
  position_data <- data %>%
    dplyr::filter(Position == position_group_pick)
  
  
  # -----------------------------
  # Create input player row
  # -----------------------------
  
  player_row <- tibble::tibble(
    player = player_name_pick,
    position_group = position_group_pick,
    
    height_inches = nfl_height_to_inches(height),
    weight = weight,
    hand_size_decimal = fraction_to_decimal(hand),
    arm_length_decimal = fraction_to_decimal(arm),
    wingspan_decimal = fraction_to_decimal(wingspan),
    
    X40_yard_dash = forty,
    X20_yard_shuttle = shuttle,
    vertical_jump = vertical,
    broad_jump = broad_to_inches(broad),
    X3_cone_drill = cone
  )
  
  
  # -----------------------------
  # Add player to historical data
  # -----------------------------
  
  combined_data <- dplyr::bind_rows(
    position_data,
    player_row
  )
  
  
  # -----------------------------
  # Desired plot orders
  # -----------------------------
  
  measurement_order <- c(
    "Height",
    "Weight",
    "Hand",
    "Arm",
    "Wingspan"
  )
  
  test_order <- c(
    "40-Yard",
    "Shuttle",
    "Vertical",
    "Broad",
    "3-Cone"
  )
  
  
  # =========================================================
  # MEASUREMENT PROFILE
  # =========================================================
  
  measurement_df <- combined_data %>%
    dplyr::mutate(
      
      Height =
        dplyr::percent_rank(height_inches) * 100,
      
      Weight =
        dplyr::percent_rank(weight) * 100,
      
      Hand =
        dplyr::percent_rank(hand_size_decimal) * 100,
      
      Arm =
        dplyr::percent_rank(arm_length_decimal) * 100,
      
      Wingspan =
        dplyr::percent_rank(wingspan_decimal) * 100
    ) %>%
    
    dplyr::filter(
      player == player_name_pick
    ) %>%
    
    dplyr::select(
      player,
      Height,
      Weight,
      Hand,
      Arm,
      Wingspan
    ) %>%
    
    tidyr::pivot_longer(
      cols = -player,
      names_to = "measurable",
      values_to = "percentile"
    ) %>%
    
    dplyr::filter(
      !is.na(percentile)
    ) %>%
    
    dplyr::mutate(
      percentile = round(percentile),
      
      measurable = factor(
        measurable,
        levels = rev(measurement_order)
      )
    )
  
  
  # -----------------------------
  # Measurement plot
  # -----------------------------
  
  measurement_plot <- ggplot2::ggplot(
    measurement_df,
    ggplot2::aes(
      x = percentile,
      y = measurable
    )
  ) +
    
    ggplot2::geom_segment(
      ggplot2::aes(
        x = 0,
        xend = percentile,
        y = measurable,
        yend = measurable
      ),
      linewidth = 1.4,
      color = "gray75"
    ) +
    
    ggplot2::geom_point(
      size = 5,
      color = "#008C8C"
    ) +
    
    ggplot2::geom_text(
      ggplot2::aes(
        label = percentile
      ),
      hjust = -0.6,
      size = 4,
      fontface = "bold"
    ) +
    
    # Keep every measurement on the y-axis
    ggplot2::scale_y_discrete(
      limits = rev(measurement_order),
      drop = FALSE
    ) +
    
    ggplot2::scale_x_continuous(
      limits = c(0, 105),
      breaks = c(
        0,
        25,
        50,
        75,
        100
      )
    ) +
    
    ggplot2::labs(
      title = "Measurement Profile",
      
      subtitle = paste0(
        player_name_pick,
        " percentiles vs. ",
        position_group_pick
      ),
      
      x = "Percentile",
      y = NULL
    ) +
    
    ggplot2::theme_minimal(
      base_size = 13
    ) +
    
    ggplot2::theme(
      
      plot.title =
        ggplot2::element_text(
          face = "bold",
          size = 18
        ),
      
      plot.subtitle =
        ggplot2::element_text(
          color = "gray40"
        ),
      
      axis.text.y =
        ggplot2::element_text(
          color = "black",
          size = 11
        ),
      
      panel.grid.major.y =
        ggplot2::element_blank(),
      
      panel.grid.minor =
        ggplot2::element_blank()
    )
  
  
  # =========================================================
  # COMBINE TEST PROFILE
  # =========================================================
  
  test_df <- combined_data %>%
    dplyr::mutate(
      
      # Lower time = better
      `40-Yard` =
        100 -
        dplyr::percent_rank(
          X40_yard_dash
        ) * 100,
      
      # Lower time = better
      Shuttle =
        100 -
        dplyr::percent_rank(
          X20_yard_shuttle
        ) * 100,
      
      # Higher = better
      Vertical =
        dplyr::percent_rank(
          vertical_jump
        ) * 100,
      
      # Higher = better
      Broad =
        dplyr::percent_rank(
          broad_jump
        ) * 100,
      
      # Lower time = better
      `3-Cone` =
        100 -
        dplyr::percent_rank(
          X3_cone_drill
        ) * 100
    ) %>%
    
    dplyr::filter(
      player == player_name_pick
    ) %>%
    
    dplyr::select(
      player,
      `40-Yard`,
      Shuttle,
      Vertical,
      Broad,
      `3-Cone`
    ) %>%
    
    tidyr::pivot_longer(
      cols = -player,
      names_to = "test",
      values_to = "percentile"
    ) %>%
    
    dplyr::filter(
      !is.na(percentile)
    ) %>%
    
    dplyr::mutate(
      percentile = round(percentile),
      
      test = factor(
        test,
        levels = rev(test_order)
      )
    )
  
  
  # -----------------------------
  # Combine testing plot
  # -----------------------------
  
  test_plot <- ggplot2::ggplot(
    test_df,
    ggplot2::aes(
      x = percentile,
      y = test
    )
  ) +
    
    ggplot2::geom_segment(
      ggplot2::aes(
        x = 0,
        xend = percentile,
        y = test,
        yend = test
      ),
      linewidth = 1.4,
      color = "gray75"
    ) +
    
    ggplot2::geom_point(
      size = 5,
      color = "#008C8C"
    ) +
    
    ggplot2::geom_text(
      ggplot2::aes(
        label = percentile
      ),
      hjust = -0.6,
      size = 4,
      fontface = "bold"
    ) +
    
    # Keep every combine test on the y-axis
    ggplot2::scale_y_discrete(
      limits = rev(test_order),
      drop = FALSE
    ) +
    
    ggplot2::scale_x_continuous(
      limits = c(0, 105),
      breaks = c(
        0,
        25,
        50,
        75,
        100
      )
    ) +
    
    ggplot2::labs(
      title = "Combine Test Profile",
      
      subtitle = paste0(
        player_name_pick,
        " percentiles vs. ",
        position_group_pick
      ),
      
      x = "Percentile",
      y = NULL
    ) +
    
    ggplot2::theme_minimal(
      base_size = 13
    ) +
    
    ggplot2::theme(
      
      plot.title =
        ggplot2::element_text(
          face = "bold",
          size = 18
        ),
      
      plot.subtitle =
        ggplot2::element_text(
          color = "gray40"
        ),
      
      axis.text.y =
        ggplot2::element_text(
          color = "black",
          size = 11
        ),
      
      panel.grid.major.y =
        ggplot2::element_blank(),
      
      panel.grid.minor =
        ggplot2::element_blank()
    )
  
  
  # =========================================================
  # RETURN PLOTS
  # =========================================================
  
  list(
    measurements = measurement_plot,
    tests = test_plot
  )
}

#Player Comps 
player_comps <- function(data,
                         position_group_pick,
                         height = NA,
                         weight = NA,
                         hand = NA,
                         arm = NA,
                         wingspan = NA,
                         n_comps = 5) {
  
  # =====================================================
  # INPUT CONVERSION FUNCTIONS
  # =====================================================
  
  # NFL height format -> total inches
  # Example: 6023 -> 74.375 inches
  nfl_height_to_inches <- function(x) {
    
    if (is.na(x) || x == "") {
      return(NA_real_)
    }
    
    x <- as.character(x)
    
    feet <- as.numeric(substr(x, 1, 1))
    inches <- as.numeric(substr(x, 2, 3))
    eighths <- as.numeric(substr(x, 4, 4))
    
    feet * 12 + inches + eighths / 8
  }
  
  
  # Mixed fraction -> decimal
  # Example: 9 1/2 -> 9.5
  fraction_to_decimal <- function(x) {
    
    if (is.na(x) || x == "") {
      return(NA_real_)
    }
    
    x <- as.character(x)
    
    x <- stringr::str_replace_all(
      x,
      '"',
      ""
    )
    
    x <- stringr::str_squish(x)
    
    # Already numeric / decimal
    if (
      stringr::str_detect(
        x,
        "^\\d+(\\.\\d+)?$"
      )
    ) {
      return(as.numeric(x))
    }
    
    # Mixed fraction
    parts <- stringr::str_split(
      x,
      "\\s+",
      simplify = TRUE
    )
    
    whole <- as.numeric(parts[1])
    frac <- parts[2]
    
    if (is.na(frac) || frac == "") {
      return(whole)
    }
    
    nums <- stringr::str_split(
      frac,
      "/",
      simplify = TRUE
    )
    
    whole +
      as.numeric(nums[1]) /
      as.numeric(nums[2])
  }
  
  
  # =====================================================
  # OUTPUT FORMATTING FUNCTIONS
  # =====================================================
  
  # Total inches -> NFL height format
  inches_to_nfl_height <- function(x) {
    
    if (is.na(x)) {
      return(NA_character_)
    }
    
    total_eighths <- round(x * 8)
    
    feet <- total_eighths %/% 96
    remaining_eighths <- total_eighths %% 96
    
    inches <- remaining_eighths %/% 8
    eighths <- remaining_eighths %% 8
    
    sprintf(
      "%d%02d%d",
      feet,
      inches,
      eighths
    )
  }
  
  
  # Decimal inches -> mixed fraction
  decimal_to_fraction <- function(x) {
    
    if (is.na(x)) {
      return(NA_character_)
    }
    
    whole <- floor(x)
    
    eighths <- round((x - whole) * 8)
    
    if (eighths == 8) {
      whole <- whole + 1
      eighths <- 0
    }
    
    if (eighths == 0) {
      return(as.character(whole))
    }
    
    frac <- dplyr::case_when(
      eighths == 1 ~ "1/8",
      eighths == 2 ~ "1/4",
      eighths == 3 ~ "3/8",
      eighths == 4 ~ "1/2",
      eighths == 5 ~ "5/8",
      eighths == 6 ~ "3/4",
      eighths == 7 ~ "7/8"
    )
    
    paste(
      whole,
      frac
    )
  }
  
  
  # =====================================================
  # VARIABLES USED IN SIMILARITY
  # =====================================================
  
  variables <- c(
    "height_inches",
    "weight",
    "hand_size_decimal",
    "arm_length_decimal",
    "wingspan_decimal"
  )
  
  
  # =====================================================
  # FILTER HISTORICAL DATA TO POSITION
  # =====================================================
  
  position_data <- data %>%
    dplyr::filter(
      Position == position_group_pick
    )
  
  
  # =====================================================
  # CREATE INPUT PLAYER
  # =====================================================
  
  input_player <- tibble::tibble(
    
    NAME = "Input Player",
    
    Position = position_group_pick,
    
    YEAR = NA_real_,
    
    TEAM = NA_character_,
    
    height_inches =
      nfl_height_to_inches(height),
    
    weight =
      as.numeric(weight),
    
    hand_size_decimal =
      fraction_to_decimal(hand),
    
    arm_length_decimal =
      fraction_to_decimal(arm),
    
    wingspan_decimal =
      fraction_to_decimal(wingspan)
  )
  
  
  # =====================================================
  # REQUIRE ALL 5 MEASUREMENTS
  # =====================================================
  
  input_vals <- input_player %>%
    dplyr::select(
      dplyr::all_of(variables)
    ) %>%
    unlist(
      use.names = FALSE
    )
  
  if (any(is.na(input_vals))) {
    stop(
      "Height, weight, hand size, arm length, and wingspan must all be entered before calculating player comparisons."
    )
  }
  
  
  # =====================================================
  # KEEP HISTORICAL PLAYERS WITH COMPLETE MEASUREMENTS
  # =====================================================
  
  position_data <- position_data %>%
    dplyr::filter(
      dplyr::if_all(
        dplyr::all_of(variables),
        ~ !is.na(.)
      )
    )
  
  
  # =====================================================
  # COMBINE HISTORICAL DATA + INPUT PLAYER
  # =====================================================
  
  combined_data <- dplyr::bind_rows(
    position_data,
    input_player
  )
  
  
  # =====================================================
  # STANDARDIZE MEASUREMENTS WITHIN POSITION
  # =====================================================
  
  combined_scaled <- combined_data %>%
    dplyr::mutate(
      dplyr::across(
        dplyr::all_of(variables),
        ~ as.numeric(scale(.)),
        .names = "{.col}_z"
      )
    )
  
  
  z_vars <- paste0(
    variables,
    "_z"
  )
  
  
  # =====================================================
  # GET INPUT PLAYER Z-SCORES
  # =====================================================
  
  target <- combined_scaled %>%
    dplyr::filter(
      NAME == "Input Player"
    ) %>%
    dplyr::slice(1)
  
  
  target_vals <- target %>%
    dplyr::select(
      dplyr::all_of(z_vars)
    ) %>%
    unlist(
      use.names = FALSE
    )
  
  
  # =====================================================
  # CALCULATE EUCLIDEAN DISTANCE
  # =====================================================
  
  comparisons <- combined_scaled %>%
    
    dplyr::filter(
      NAME != "Input Player"
    ) %>%
    
    dplyr::rowwise() %>%
    
    dplyr::mutate(
      
      distance = sqrt(
        sum(
          (
            dplyr::c_across(
              dplyr::all_of(z_vars)
            ) -
              target_vals
          )^2
        )
      )
      
    ) %>%
    
    dplyr::ungroup() %>%
    
    dplyr::arrange(
      distance
    ) %>%
    
    dplyr::slice_head(
      n = n_comps
    )
  
  
  # =====================================================
  # FORMAT OUTPUT
  # =====================================================
  
  comparisons <- comparisons %>%
    
    dplyr::mutate(
      
      distance =
        round(distance, 3),
      
      height_inches =
        vapply(
          height_inches,
          inches_to_nfl_height,
          character(1)
        ),
      
      hand_size_decimal =
        vapply(
          hand_size_decimal,
          decimal_to_fraction,
          character(1)
        ),
      
      arm_length_decimal =
        vapply(
          arm_length_decimal,
          decimal_to_fraction,
          character(1)
        ),
      
      wingspan_decimal =
        vapply(
          wingspan_decimal,
          decimal_to_fraction,
          character(1)
        )
    ) %>%
    
    dplyr::select(
      NAME,
      Position,
      YEAR,
      TEAM,
      height_inches,
      weight,
      hand_size_decimal,
      arm_length_decimal,
      wingspan_decimal
    ) %>%
    
    dplyr::rename(
      "Player" = NAME,
      "Position" = Position,
      "Year" = YEAR,
      "Team" = TEAM,
      "HT" = height_inches,
      "WT" = weight,
      "Hand" = hand_size_decimal,
      "Arm" = arm_length_decimal,
      "Wing" = wingspan_decimal
    )
  
  
  return(comparisons)
}

# Ras Score

calculate_player_ras <- function(data,
                                 position_group_pick,
                                 height = NA,
                                 weight = NA,
                                 forty = NA,
                                 shuttle = NA,
                                 broad = NA,
                                 vertical = NA,
                                 cone = NA) {
  
  nfl_height_to_inches <- function(x) {
    if (is.na(x) || x == "") return(NA_real_)
    
    x <- as.character(x)
    feet <- as.numeric(substr(x, 1, 1))
    inches <- as.numeric(substr(x, 2, 3))
    eighths <- as.numeric(substr(x, 4, 4))
    
    feet * 12 + inches + eighths / 8
  }
  
  broad_to_inches <- function(x) {
    if (is.na(x) || x == "") return(NA_real_)
    
    x <- gsub('"', "", x)
    parts <- strsplit(x, "'")[[1]]
    
    feet <- as.numeric(parts[1])
    inches <- as.numeric(parts[2])
    
    feet * 12 + inches
  }
  
  position_data <- data |>
    dplyr::filter(position_group == position_group_pick)
  
  player_row <- tibble::tibble(
    position_group = position_group_pick,
    height_inches = nfl_height_to_inches(height),
    weight = weight,
    X40_yard_dash = forty,
    X20_yard_shuttle = shuttle,
    broad_jump = broad_to_inches(broad),
    vertical_jump = vertical,
    X3_cone_drill = cone
  )
  
  combined_data <- dplyr::bind_rows(position_data, player_row)
  
  ras_row <- combined_data |>
    dplyr::mutate(
      height_score = 10 * dplyr::percent_rank(height_inches),
      weight_score = 10 * dplyr::percent_rank(weight),
      forty_score = 10 * (1 - dplyr::percent_rank(X40_yard_dash)),
      shuttle_score = 10 * (1 - dplyr::percent_rank(X20_yard_shuttle)),
      broad_score = 10 * dplyr::percent_rank(broad_jump),
      vertical_score = 10 * dplyr::percent_rank(vertical_jump),
      cone_score = 10 * (1 - dplyr::percent_rank(X3_cone_drill))
    ) |>
    dplyr::slice_tail(n = 1)
  
  ras_values <- ras_row |>
    dplyr::select(
      height_score,
      weight_score,
      forty_score,
      shuttle_score,
      broad_score,
      vertical_score,
      cone_score
    )
  
  ras_row |>
    dplyr::mutate(
      tests_completed = sum(!is.na(unlist(ras_values))),
      RAS = mean(unlist(ras_values), na.rm = TRUE)
    ) 
  ras_score <- mean(unlist(ras_values), na.rm = TRUE)
  
  round(ras_score, 2)
}

