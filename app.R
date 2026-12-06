library(shiny)

# ============================================================
# Macro-Analysis Scan Planner
# ============================================================

# ============================================================
# HELPER FUNCTION:
# Slider with accompanying numeric input
# ============================================================

slider_with_numeric <- function(
                inputId,
                label,
                min,
                max,
                value,
                step
) {
        
        div(
                tags$label(
                        label,
                        `for` = paste0(inputId, "_num")
                ),
                
                div(
                        style = paste0(
                                "display: flex;",
                                "align-items: center;",
                                "gap: 10px;",
                                "margin-bottom: 15px;"
                        ),
                        
                        div(
                                style = "flex: 1; min-width: 0;",
                                
                                sliderInput(
                                        inputId = inputId,
                                        label = NULL,
                                        min = min,
                                        max = max,
                                        value = value,
                                        step = step,
                                        width = "100%"
                                )
                        ),
                        
                        div(
                                style = "flex: 0 0 85px;",
                                
                                numericInput(
                                        inputId = paste0(inputId, "_num"),
                                        label = NULL,
                                        value = value,
                                        min = min,
                                        max = max,
                                        step = step,
                                        width = "100%"
                                )
                        )
                )
        )
}


# ============================================================
# USER INTERFACE
# ============================================================

ui <- fluidPage(
        
        titlePanel(
                h1("Macro-Analysis Scan Planner")
        ),
        
        fluidRow(
                column(
                        12,
                        
                        h5(
                                "Calculate scan points, number of scans, recommended painting orientation ",
                                "and estimated scan time based on painting dimensions, scanner dimensions, ",
                                "resolution, acquisition time and overlap."
                        ),
                        
                        h5(
                                "Use the sliders below to set the parameters of your analysis; ",
                                "for parameter fine-tuning, use the numeric input boxes next to the sliders."
                        )
                )
        ),
        
        sidebarLayout(
                
                # ========================================================
                # SIDEBAR
                # ========================================================
                
                sidebarPanel(
                        
                        h2("Painting dimensions"),
                        
                        slider_with_numeric(
                                "Select_x",
                                "Height (mm)",
                                min = 0,
                                max = 3000,
                                step = 1,
                                value = 1
                        ),
                        
                        slider_with_numeric(
                                "Select_y",
                                "Width (mm)",
                                min = 0,
                                max = 3000,
                                step = 1,
                                value = 1
                        ),
                        
                        hr(),
                        
                        h2("Scanner dimensions"),
                        
                        slider_with_numeric(
                                "Scanner_y",
                                "Height (mm)",
                                min = 0,
                                max = 2000,
                                step = 1,
                                value = 450
                        ),
                        
                        slider_with_numeric(
                                "Scanner_x",
                                "Width (mm)",
                                min = 0,
                                max = 2000,
                                step = 1,
                                value = 600
                        ),
                        
                        hr(),
                        
                        h2("Acquisition"),
                        
                        slider_with_numeric(
                                "Select_r",
                                "Resolution (mm)",
                                min = 0,
                                max = 5,
                                step = 0.01,
                                value = 0.1
                        ),
                        
                        slider_with_numeric(
                                "Select_t",
                                "Acquisition time per point (s)",
                                min = 0,
                                max = 10,
                                step = 0.01,
                                value = 0.04
                        ),
                        
                        slider_with_numeric(
                                "Select_o",
                                "Overhead per point (s)",
                                min = 0,
                                max = 5,
                                step = 0.01,
                                value = 0
                        ),
                        
                        slider_with_numeric(
                                "Overlap",
                                "Overlap between scans (mm)",
                                min = 0,
                                max = 500,
                                step = 1,
                                value = 0
                        )
                ),
                
                # ========================================================
                # MAIN PANEL
                # ========================================================
                
                mainPanel(
                        
                        h1("Recommended orientation"),
                        
                        uiOutput("orientation_box"),
                        
                        h1("Total acquisition time (hh:mm:ss)"),
                        
                        div(
                                style = paste0(
                                        "background-color: #f5f5f5;",
                                        "border-radius: 10px;",
                                        "padding: 25px;",
                                        "margin-bottom: 20px;",
                                        "text-align: center;"
                                ),
                                
                                h2(
                                        textOutput("total_time"),
                                        style = paste0(
                                                "font-size: 42px;",
                                                "font-weight: bold;",
                                                "color: #337ab7;"
                                        )
                                )
                        ),
                        
                        textOutput("time_explanation"),
                        
                        hr(),
                        
                        h1("Scan layout"),
                        
                        tableOutput("scan_table"),
                        
                        hr(),
                        
                        h1("Acquisition"),
                        
                        tableOutput("acquisition_table")
                )
        )
)


# ============================================================
# SERVER
# ============================================================

server <- function(input, output, session) {
        
        # ==========================================================
        # SYNCHRONISED PARAMETER VALUES
        # ==========================================================
        
        values <- reactiveValues(
                Select_x = 1,
                Select_y = 1,
                Scanner_y = 450,
                Scanner_x = 600,
                Select_r = 0.1,
                Select_t = 0.04,
                Select_o = 0,
                Overlap = 0
        )
        
        
        # ==========================================================
        # FUNCTION:
        # Check whether a numeric input is valid
        # ==========================================================
        
        valid_number <- function(x) {
                
                is.numeric(x) &&
                        length(x) == 1 &&
                        !is.na(x) &&
                        is.finite(x)
        }
        
        
        # ==========================================================
        # FUNCTION:
        # Compare two numeric values
        # ==========================================================
        
        same_value <- function(x, y) {
                
                valid_number(x) &&
                        valid_number(y) &&
                        abs(x - y) < 1e-10
        }
        
        
        # ==========================================================
        # FUNCTION:
        # Synchronise slider and numeric input
        # ==========================================================
        
        synchronise_inputs <- function(id, min, max, step) {
                
                force(id)
                force(min)
                force(max)
                force(step)
                
                numeric_id <- paste0(id, "_num")
                
                # --------------------------------------------------
                # Validate and apply a new parameter value
                # --------------------------------------------------
                
                apply_value <- function(new_value) {
                        
                        # Retain the last valid value while the
                        # numeric input box is empty or invalid.
                        
                        if (!valid_number(new_value)) {
                                return(invisible(NULL))
                        }
                        
                        # Determine the permitted maximum.
                        
                        upper_limit <- max
                        
                        if (id == "Overlap") {
                                
                                upper_limit <- base::min(
                                        max,
                                        isolate(values$Scanner_x) - 1,
                                        isolate(values$Scanner_y) - 1
                                )
                        }
                        
                        # Constrain the value to its valid range.
                        
                        new_value <- base::max(
                                min,
                                base::min(
                                        upper_limit,
                                        new_value
                                )
                        )
                        
                        # Round to the permitted step size.
                        
                        new_value <- round(
                                min +
                                        round(
                                                (new_value - min) / step
                                        ) * step,
                                10
                        )
                        
                        new_value <- base::max(
                                min,
                                base::min(
                                        upper_limit,
                                        new_value
                                )
                        )
                        
                        # Update the shared parameter value.
                        
                        if (!same_value(
                                isolate(values[[id]]),
                                new_value
                        )) {
                                
                                values[[id]] <- new_value
                        }
                        
                        # Update the slider if necessary.
                        
                        if (!same_value(
                                isolate(input[[id]]),
                                new_value
                        )) {
                                
                                updateSliderInput(
                                        session,
                                        inputId = id,
                                        value = new_value
                                )
                        }
                        
                        # Update the numeric input if necessary.
                        
                        if (!same_value(
                                isolate(input[[numeric_id]]),
                                new_value
                        )) {
                                
                                updateNumericInput(
                                        session,
                                        inputId = numeric_id,
                                        value = new_value
                                )
                        }
                        
                        invisible(NULL)
                }
                
                # --------------------------------------------------
                # Slider -> numeric input
                # --------------------------------------------------
                
                observeEvent(
                        input[[id]],
                        {
                                apply_value(input[[id]])
                        },
                        ignoreInit = TRUE,
                        priority = 100
                )
                
                # --------------------------------------------------
                # Numeric input -> slider
                # --------------------------------------------------
                
                observeEvent(
                        input[[numeric_id]],
                        {
                                apply_value(input[[numeric_id]])
                        },
                        ignoreInit = TRUE,
                        priority = 100
                )
        }
        
        
        # ==========================================================
        # SYNCHRONISE ALL EIGHT INPUT PAIRS
        # ==========================================================
        
        synchronise_inputs(
                "Select_x", 1, 3000, 1
        )
        
        synchronise_inputs(
                "Select_y", 1, 3000, 1
        )
        
        synchronise_inputs(
                "Scanner_y", 1, 2000, 1
        )
        
        synchronise_inputs(
                "Scanner_x", 1, 2000, 1
        )
        
        synchronise_inputs(
                "Select_r", 0.01, 5, 0.01
        )
        
        synchronise_inputs(
                "Select_t", 0, 10, 0.01
        )
        
        synchronise_inputs(
                "Select_o", 0, 5, 0.01
        )
        
        synchronise_inputs(
                "Overlap", 0, 500, 1
        )
        
        
        # ==========================================================
        # PREVENT INVALID OVERLAP
        # ==========================================================
        
        observeEvent(
                list(
                        values$Scanner_x,
                        values$Scanner_y
                ),
                {
                        maximum_overlap <- min(
                                500,
                                values$Scanner_x - 1,
                                values$Scanner_y - 1
                        )
                        
                        if (values$Overlap > maximum_overlap) {
                                
                                values$Overlap <- maximum_overlap
                                
                                updateSliderInput(
                                        session,
                                        "Overlap",
                                        value = maximum_overlap
                                )
                                
                                updateNumericInput(
                                        session,
                                        "Overlap_num",
                                        value = maximum_overlap
                                )
                        }
                },
                priority = 200
        )
        
        
        # ==========================================================
        # FUNCTION:
        # Format seconds as hh:mm:ss
        # ==========================================================
        
        format_time <- function(total_seconds) {
                
                if (!is.finite(total_seconds) ||
                    total_seconds < 0) {
                        
                        return("Invalid estimate")
                }
                
                hours <- floor(total_seconds / 3600)
                
                minutes <- floor(
                        (total_seconds %% 3600) / 60
                )
                
                seconds <- round(
                        total_seconds %% 60
                )
                
                # Deal with rounding to 60 seconds
                
                if (seconds == 60) {
                        seconds <- 0
                        minutes <- minutes + 1
                }
                
                if (minutes == 60) {
                        minutes <- 0
                        hours <- hours + 1
                }
                
                # Floating-point formatting prevents integer
                # overflow for very long acquisition times.
                
                sprintf(
                        "%02.0f:%02.0f:%02.0f",
                        hours,
                        minutes,
                        seconds
                )
        }
        
        
        # ==========================================================
        # FUNCTION:
        # Calculate scan positions for one orientation
        # ==========================================================
        
        calculate_orientation <- function(
                painting_x,
                painting_y,
                scanner_x,
                scanner_y,
                overlap
        ) {
                
                # Effective movement between scans
                
                step_x <- scanner_x - overlap
                step_y <- scanner_y - overlap
                
                # Number of scans in each direction
                # At least one scan is required.
                
                n_x <- max(
                        1,
                        ceiling(
                                (painting_x - overlap) / step_x
                        )
                )
                
                n_y <- max(
                        1,
                        ceiling(
                                (painting_y - overlap) / step_y
                        )
                )
                
                n_scans <- n_x * n_y
                
                # --------------------------------------------------------
                # Area of the painting
                # --------------------------------------------------------
                
                painting_area <- painting_x * painting_y
                
                # --------------------------------------------------------
                # Calculate the additional area caused by overlap
                #
                # Horizontal overlap:
                # each additional column overlaps the previous column
                #
                # Vertical overlap:
                # each additional row overlaps the previous row
                # --------------------------------------------------------
                
                horizontal_overlap_area <-
                        max(n_x - 1, 0) *
                        overlap *
                        painting_y
                
                vertical_overlap_area <-
                        max(n_y - 1, 0) *
                        overlap *
                        painting_x
                
                # --------------------------------------------------------
                # Areas where horizontal AND vertical overlap intersect
                #
                # Original intersection calculation retained.
                # --------------------------------------------------------
                
                double_overlap_area <-
                        max(n_x - 1, 0) *
                        max(n_y - 1, 0) *
                        overlap^2
                
                # --------------------------------------------------------
                # Total additional area acquired
                # --------------------------------------------------------
                
                additional_area <-
                        horizontal_overlap_area +
                        vertical_overlap_area -
                        double_overlap_area
                
                # --------------------------------------------------------
                # Total area actually acquired
                #
                # IMPORTANT:
                # At overlap = 0:
                #
                # acquired_area = painting_area
                #
                # which exactly reproduces the old calculator.
                # --------------------------------------------------------
                
                acquired_area <-
                        painting_area + additional_area
                
                list(
                        n_x = n_x,
                        n_y = n_y,
                        n_scans = n_scans,
                        
                        painting_area = painting_area,
                        
                        additional_area = additional_area,
                        
                        area = acquired_area
                )
        }
        
        
        # ==========================================================
        # SCAN LAYOUT
        # ==========================================================
        
        scan_layout <- reactive({
                
                painting_height <- values$Select_x
                painting_width <- values$Select_y
                
                scanner_x <- values$Scanner_x
                scanner_y <- values$Scanner_y
                
                overlap <- values$Overlap
                
                validate(
                        need(
                                overlap < scanner_x,
                                "Overlap must be smaller than the scanner width."
                        ),
                        need(
                                overlap < scanner_y,
                                "Overlap must be smaller than the scanner height."
                        ),
                        need(
                                scanner_x > 0 && scanner_y > 0,
                                "Scanner dimensions must be greater than zero."
                        )
                )
                
                # --------------------------------------------------------
                # Orientation 1
                #
                # Long side -> scanner width
                # Short side -> scanner height
                # --------------------------------------------------------
                
                long_side <- max(
                        painting_height,
                        painting_width
                )
                
                short_side <- min(
                        painting_height,
                        painting_width
                )
                
                orientation1 <- calculate_orientation(
                        painting_x = long_side,
                        painting_y = short_side,
                        scanner_x = scanner_x,
                        scanner_y = scanner_y,
                        overlap = overlap
                )
                
                
                # --------------------------------------------------------
                # Orientation 2
                #
                # Short side -> scanner width
                # Long side -> scanner height
                # --------------------------------------------------------
                
                orientation2 <- calculate_orientation(
                        painting_x = short_side,
                        painting_y = long_side,
                        scanner_x = scanner_x,
                        scanner_y = scanner_y,
                        overlap = overlap
                )
                
                
                # --------------------------------------------------------
                # Prevent physically invalid acquisition estimates
                # without changing the original overlap formula.
                # --------------------------------------------------------
                
                validate(
                        need(
                                orientation1$additional_area >= 0 &&
                                        orientation2$additional_area >= 0,
                                paste(
                                        "The original overlap formula produces",
                                        "an invalid acquired area.",
                                        "Please reduce the overlap."
                                )
                        )
                )
                
                
                # --------------------------------------------------------
                # Determine recommended orientation
                # --------------------------------------------------------
                
                if (orientation1$n_scans < orientation2$n_scans) {
                        
                        best <- orientation1
                        best_orientation <- paste0(
                                "Long side \u2192 ",
                                scanner_x,
                                " mm scanner side"
                        )
                        
                        best_number <- 1
                        
                } else if (orientation2$n_scans < orientation1$n_scans) {
                        
                        best <- orientation2
                        best_orientation <- paste0(
                                "Short side \u2192 ",
                                scanner_x,
                                " mm scanner side"
                        )
                        
                        best_number <- 2
                        
                } else {
                        
                        # Same number of scans.
                        # Choose the orientation with the smaller
                        # acquired area.
                        
                        if (orientation1$area <= orientation2$area) {
                                
                                best <- orientation1
                                best_orientation <- paste0(
                                        "Both orientations require ",
                                        orientation1$n_scans,
                                        " scans; long side \u2192 ",
                                        scanner_x,
                                        " mm is preferred"
                                )
                                
                                best_number <- 1
                                
                        } else {
                                
                                best <- orientation2
                                best_orientation <- paste0(
                                        "Both orientations require ",
                                        orientation2$n_scans,
                                        " scans; short side \u2192 ",
                                        scanner_x,
                                        " mm is preferred"
                                )
                                
                                best_number <- 2
                        }
                }
                
                
                list(
                        
                        painting_height = painting_height,
                        painting_width = painting_width,
                        
                        long_side = long_side,
                        short_side = short_side,
                        
                        scanner_x = scanner_x,
                        scanner_y = scanner_y,
                        
                        overlap = overlap,
                        
                        orientation1 = orientation1,
                        orientation2 = orientation2,
                        
                        best = best,
                        best_orientation = best_orientation,
                        best_number = best_number
                )
        })
        
        
        # ==========================================================
        # ACQUISITION CALCULATION
        # ==========================================================
        
        acquisition <- reactive({
                
                layout <- scan_layout()
                
                resolution <- values$Select_r
                
                validate(
                        need(
                                resolution > 0,
                                "Resolution must be greater than zero."
                        )
                )
                
                # Points per square mm
                
                points_per_mm2 <-
                        1 / resolution^2
                
                # Original painting area
                
                painting_area <-
                        layout$painting_height *
                        layout$painting_width
                
                # Original number of points
                
                painting_points <-
                        painting_area *
                        points_per_mm2
                
                # Additional area caused by overlap
                
                additional_area <-
                        layout$best$additional_area
                
                # Total area actually acquired
                
                acquired_area <-
                        painting_area +
                        additional_area
                
                # Total acquired points
                
                acquired_points <-
                        acquired_area *
                        points_per_mm2
                
                # Acquisition + overhead per point
                
                time_per_point <-
                        values$Select_t +
                        values$Select_o
                
                # Total time
                
                total_seconds <-
                        acquired_points *
                        time_per_point
                
                list(
                        
                        points_per_mm2 = points_per_mm2,
                        
                        painting_area = painting_area,
                        
                        painting_points = painting_points,
                        
                        additional_area = additional_area,
                        
                        acquired_area = acquired_area,
                        
                        acquired_points = acquired_points,
                        
                        time_per_point = time_per_point,
                        
                        total_seconds = total_seconds
                )
        })
        
        
        # ==========================================================
        # ORIENTATION RECOMMENDATION
        # ==========================================================
        
        output$orientation_box <- renderUI({
                
                layout <- scan_layout()
                
                div(
                        
                        style = paste0(
                                "background-color: #dff0d8;",
                                "border-radius: 10px;",
                                "padding: 20px;",
                                "margin-bottom: 20px;"
                        ),
                        
                        h3(
                                layout$best_orientation,
                                style = "font-weight: bold;"
                        ),
                        
                        p(
                                paste0(
                                        "Required scans: ",
                                        layout$best$n_scans
                                )
                        )
                )
        })
        
        
        # ==========================================================
        # SCAN LAYOUT TABLE
        # ==========================================================
        
        output$scan_table <- renderTable({
                
                layout <- scan_layout()
                
                data.frame(
                        
                        Orientation = c(
                                paste0(
                                        "Long side \u2192 ",
                                        layout$scanner_x,
                                        " mm"
                                ),
                                paste0(
                                        "Short side \u2192 ",
                                        layout$scanner_x,
                                        " mm"
                                )
                        ),
                        
                        `Scans X` = c(
                                layout$orientation1$n_x,
                                layout$orientation2$n_x
                        ),
                        
                        `Scans Y` = c(
                                layout$orientation1$n_y,
                                layout$orientation2$n_y
                        ),
                        
                        `Total scans` = c(
                                layout$orientation1$n_scans,
                                layout$orientation2$n_scans
                        ),
                        
                        "Acquired area (mm\u00b2)" = c(
                                round(layout$orientation1$area),
                                round(layout$orientation2$area)
                        ),
                        
                        `Acquired points` = c(
                                round(
                                        layout$orientation1$area *
                                                (1 / values$Select_r^2)
                                ),
                                round(
                                        layout$orientation2$area *
                                                (1 / values$Select_r^2)
                                )
                        ),
                        
                        `Total acquisition time` = c(
                                format_time(
                                        layout$orientation1$area *
                                                (1 / values$Select_r^2) *
                                                (values$Select_t + values$Select_o)
                                ),
                                
                                format_time(
                                        layout$orientation2$area *
                                                (1 / values$Select_r^2) *
                                                (values$Select_t + values$Select_o)
                                )
                        ),
                        
                        check.names = FALSE
                )
                
        },
        striped = TRUE,
        bordered = TRUE,
        hover = TRUE,
        digits = 0
        )
        
        
        # ==========================================================
        # ACQUISITION TABLE
        # ==========================================================
        
        output$acquisition_table <- renderTable({
                
                layout <- scan_layout()
                acq <- acquisition()
                
                data.frame(
                        
                        Parameter = c(
                                "Painting area",
                                "Scanner area",
                                "Resolution",
                                "Points per mm\u00b2",
                                "Time per point",
                                "Overlap"
                        ),
                        
                        Value = c(
                                
                                paste0(
                                        format(
                                                round(acq$painting_area),
                                                big.mark = ",",
                                                scientific = FALSE
                                        ),
                                        " mm\u00b2"
                                ),
                                
                                paste0(
                                        format(
                                                round(
                                                        layout$scanner_x *
                                                                layout$scanner_y
                                                ),
                                                big.mark = ",",
                                                scientific = FALSE
                                        ),
                                        " mm\u00b2"
                                ),
                                
                                paste0(
                                        values$Select_r,
                                        " mm"
                                ),
                                
                                format(
                                        acq$points_per_mm2,
                                        scientific = FALSE
                                ),
                                
                                paste0(
                                        round(
                                                acq$time_per_point,
                                                3
                                        ),
                                        " s"
                                ),
                                
                                paste0(
                                        layout$overlap,
                                        " mm"
                                )
                        ),
                        
                        check.names = FALSE
                )
                
        },
        striped = TRUE,
        bordered = TRUE,
        hover = TRUE
        )
        
        
        # ==========================================================
        # TOTAL TIME
        # ==========================================================
        
        output$total_time <- renderText({
                
                acq <- acquisition()
                
                format_time(
                        acq$total_seconds
                )
        })
        
        
        # ==========================================================
        # TIME EXPLANATION
        # ==========================================================
        
        output$time_explanation <- renderText({
                
                acq <- acquisition()
                
                paste0(
                        "Estimated time = ",
                        format(
                                round(acq$acquired_points),
                                big.mark = ",",
                                scientific = FALSE
                        ),
                        " points \u00d7 (",
                        values$Select_t,
                        " s acquisition + ",
                        values$Select_o,
                        " s overhead) per point."
                )
        })
}


# ============================================================
# RUN APP
# ============================================================

shinyApp(ui = ui, server = server)