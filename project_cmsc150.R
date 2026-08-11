#Rubian, Jane Clyde D.
#2022-00751
#CMSC 150 - B1L

#Load shiny library
library(shiny)

# ==============================================================================
# PART 1: THE SIMPLEX FUNCTION
# ==============================================================================

get_basic_solution <- function(tableau) {
  #get number of rows (m) and columns (n)
  m <- nrow(tableau)
  n <- ncol(tableau)
  basic_vals <- rep(0, n-1) #placeholder vector for variable values, initialized to 0
  
  #for loop through every column except RHS column
  for (j in 1:(n-1)) {
    col_j <- tableau[, j] #extract the column j
    is_basic <- sum(abs(col_j - 1) < 1e-9) == 1 && sum(abs(col_j) < 1e-9) == (m - 1) #Check if this column j is a unit vector
    if (is_basic) { #if column forms a basic var, find which row contains the 1
      row_idx <- which(abs(col_j - 1) < 1e-9) 
      basic_vals[j] <- tableau[row_idx, n] #the RHS value will become the variable value
    }
  }
  #return the list of variable labels and their computed values
  return(data.frame(Variable = paste0("x", 1:(n-1)), Value = basic_vals))
}

#FUNCTION: Simplex
#This function implements the simplex method
Simplex <- function(tableau, isMax = TRUE) {
  #initialization
  m <- nrow(tableau) 
  n <- ncol(tableau)
  history <- list() #list to store each iteration's tableau
  iter_count <- 0 #iteration counter
  
  # Capture Initial State
  current_sol <- get_basic_solution(tableau) #extract basic solution
  
  #savi iteration 0
  history[[1]] <- list(
    iteration = 0,
    tableau = tableau, #store current tableau
    solution = current_sol, #store current basic solution
    z_val = tableau[m, n] #objective value is last row, last column
  )
  iter_count <- 1
  
  #simplex iteration loop
  repeat {
    #choose pivot column
    if (isMax) { #for maximization, optimal if all coefficients >= 0
      if (all(tableau[m, 1:(n-1)] >= -1e-9)) break
      pivot_col <- which.min(tableau[m, 1:(n-1)])
    } else { #for minimization
      if (all(tableau[m, 1:(n-1)] <= 1e-9)) break
      pivot_col <- which.max(tableau[m, 1:(n-1)])
    }
    
    ratios <- rep(Inf, m-1) #initialize ratios for all contraint rows
    #loop over all constraint rows
    for (i in 1:(m-1)) {
      if (tableau[i, pivot_col] > 1e-9) {
        ratios[i] <- tableau[i, n] / tableau[i, pivot_col]
      }
    }
    
    if (all(is.infinite(ratios))) stop("Unbounded solution.") #no valid pivot
    
    pivot_row <- which.min(ratios) 
    
    #pivot operation
    pivot_element <- tableau[pivot_row, pivot_col] #extract pivot element
    #normalize pivot row
    tableau[pivot_row, ] <- tableau[pivot_row, ] / pivot_element
    for (i in 1:m) {
      if (i != pivot_row) {
        tableau[i, ] <- tableau[i, ] - tableau[i, pivot_col] * tableau[pivot_row, ]
      }
    }
    
    # Record Step
    iter_count <- iter_count + 1
    current_sol <- get_basic_solution(tableau)
    history[[iter_count]] <- list(
      iteration = iter_count - 1,
      tableau = tableau,
      solution = current_sol,
      z_val = tableau[m, n]
    )
  }
  
  final_sol <- get_basic_solution(tableau) #extract final variable values
  #return the final simpelx tableau, list of basic variables, the objectivevalue (z), and all iteration history
  return(list(finalTableau = tableau, basicSolution = final_sol, Z = tableau[m, n], history = history))
}

# ==============================================================================
# PART 2: DATA LOADING & PARAMETER DEFINITION
# ==============================================================================

#checks if reductions.csv exists
if (!file.exists("reductions.csv")) {
  stop("Error: 'reductions.csv' not found. Please ensure the file is in the same folder.")
}

data <- read.csv("reductions.csv")

# --- RENAMED PARAMETERS TO MATCH MATH MODEL ---
cost <- data$Cost                                  # cost_i
project_names <- data$Mitigation_Project
pollutant <- t(as.matrix(data[, 4:13]))            # pollutant_ji (Transposed)
minPollutant <- c(1000, 35, 25, 20, 60, 45, 80, 12, 6, 10) # minPollutant_j
maxProject <- 20                                   # maxProject_i
minProject <- 0                                    # minProject_i

#project label vector used for the UI Checkboxes
PROJECTS <- c(
  "Large Solar Park", "Small Solar Installations", "Wind Farm", "Gas-to-renewables conversion",
  "Boiler Retrofit", "Catalytic Converters for Buses", "Diesel Bus Replacement", "Traffic Signal/Flow Upgrade",
  "Low-Emission Stove Program", "Residential Insulation/Efficiency", "Industrial Scrubbers",
  "Waste Methane Capture System", "Landfill Gas-to-energy", "Reforestation (acre-package)",
  "Urban Tree Canopy Program", "Industrial Energy Efficiency Retrofit", "Natural Gas Leak Repair",
  "Agricultural Methane Reduction", "Clean Cookstove & Fuel Switching", "Rail Electrification",
  "EV Charging Infrastructure", "Biochar for soils", "Industrial VOC", "Heavy-Duty Truck Retrofit",
  "Port/Harbor Electrification", "Black Carbon reduction", "Wetlands restoration",
  "Household LPG conversion program", "Industrial process change", "Behavioral demand-reduction program"
)

# ==============================================================================
# PART 3: SOLVER WRAPPER
# ==============================================================================
## This function builds the entire Simplex tableau, solves it,
#and returns the final answer. It uses the user’s selected projects.
run_pollution_solver <- function(selected_ids) {
  #initialization
  num_projects <- 30
  num_pollutants <- 10
  M <- 1000000
  
  #if user selected nothing == no solution for it
  if (length(selected_ids) == 0) {
    return(list(status = "infeasible", total_cost = NA, solution = NULL))
  }
  
  #number of rows in the tableau, 1 for each pollutant, projecma nd objective row
  total_rows <- num_pollutants + num_projects + 1
  total_cols <- num_projects + num_pollutants + num_pollutants + num_projects + 1
  tableau <- matrix(0, nrow = total_rows, ncol = total_cols)
  
  # --- CONSTRAINT 1: POLLUTANT TARGETS ---
  # Subject to: minPollutant_j <= Sum(pollutant_ji * x_i)
  for (i in 1:num_pollutants) {
    tableau[i, 1:num_projects] <- pollutant[i, ]          # pollutant_ji
    tableau[i, num_projects + i] <- -1                    # Surplus variable
    tableau[i, num_projects + num_pollutants + i] <- 1    # Artificial variable
    tableau[i, total_cols] <- minPollutant[i]             # minPollutant_j
  }
  
  # --- CONSTRAINT 2: PROJECT LIMITS ---
  # Subject to: minProject_i <= x_i <= maxProject_i
  for (i in 1:num_projects) {
    row_idx <- num_pollutants + i
    tableau[row_idx, i] <- 1
    tableau[row_idx, num_projects + num_pollutants + num_pollutants + i] <- 1 # Slack variable
    
    # Check if project 'i' is allowed (selected by user)
    if (i %in% selected_ids) {
      tableau[row_idx, total_cols] <- maxProject  # maxProject_i
    } else {
      tableau[row_idx, total_cols] <- minProject  # Effectively 0 if not selected
    }
  }
  
  # --- OBJECTIVE FUNCTION ---
  # Minimize TotalCost = Sum(cost_i * x_i)
  #Simplex implemetation here uses MAXIMIZATION
  
  # Insert project costs into objective row
  tableau[total_rows, 1:num_projects] <- cost             # cost_i
  
  #determine where the artificial variables begin and end
  art_start <- num_projects + num_pollutants + 1
  art_end <- art_start + num_pollutants - 1
  
  # Give artificial variables a huge penalty (Big M)
  tableau[total_rows, art_start:art_end] <- M
  
  # Subtract M times each pollutant row
  # This makes artificial variables "start" correctly in the basis
  for (i in 1:num_pollutants) {
    tableau[total_rows, ] <- tableau[total_rows, ] - (M * tableau[i, ])
  }
  
  #Run simplex on he built tableau
  result <- Simplex(tableau, isMax = TRUE)
  
  #check if the solutions are feasible 
  # Get the values of artificial variables from the final basic solution
  artificial_vals <- result$basicSolution$Value[art_start:art_end]
  is_infeasible_math <- any(artificial_vals > 1e-4)
  final_cost <- -result$Z
  is_infeasible_cost <- final_cost > (M / 2)
  
  if (is_infeasible_math || is_infeasible_cost) {
    return(list(status = "infeasible", history = result$history))
  }
  
  #BULD THE FINAL TABLE
  x_vals <- result$basicSolution$Value[1:num_projects]
  use_idx <- which(x_vals > 1e-4)
  
  # Create a clean table of selected projects
  solution_df <- data.frame(
    Project = project_names[use_idx],
    Units = round(x_vals[use_idx], 4),
    Cost = round(x_vals[use_idx] * cost[use_idx], 2), # Uses cost_i
    row.names = NULL
  )
  
  #Return everything
  list(status = "feasible", total_cost = final_cost, solution = solution_df, finalTableau = result$finalTableau, basicSolution = result$basicSolution, history = result$history)
}

# ==============================================================================
# PART 4: SHINY UI
# ==============================================================================

ui <- fluidPage(
  tags$head(
    tags$style(HTML("
      @import url('https://fonts.googleapis.com/css2?family=Inter:wght@300;400;500;600;700;800&display=swap');
      
      html, body { height: 100%; width: 100%; margin: 0; padding: 0; }
      body {
        font-family: 'Inter', sans-serif;
        background-color: #0f172a;
        background-size: cover;
        background-attachment: fixed;
        color: #f9fafb;
      }

      /* HIDE TABS */
      .nav-tabs { display: none !important; }

      /* LANDING PAGE */
      .landing-container {
        min-height: 100vh;
        display: flex;
        justify-content: center;
        align-items: center;
        padding: 2rem;
        position: relative;
        overflow: hidden;
      }
      
      .landing-card {
        width: 100%;
        max-width: 1500px;
        background: rgba(2, 44, 34, 0.65);
        backdrop-filter: blur(12px);
        border: 1px solid rgba(4, 120, 87, 0.4);
        border-radius: 2rem;
        padding: 5rem 3rem;
        text-align: center;
        box-shadow: 0 25px 50px -12px rgba(0, 0, 0, 0.5);
        z-index: 10;
        position: relative;
      }

      .landing-subtitle {
        font-family: 'Courier New', monospace;
        text-transform: uppercase;
        letter-spacing: 0.2em;
        color: #a3e635;
        margin-bottom: 1rem;
        font-size: 2rem;
      }
      
      .landing-title {
        font-size: 9rem;
        font-weight: 800;
        color: #ecfccb;
        line-height: 1.1;
        margin-bottom: 1.5rem;
        text-shadow: 0 4px 6px rgba(0,0,0,0.3);
      }
      
      .landing-desc {
        font-size: 3rem;
        font-weight: 300;
        color: #d9f99d;
        opacity: 0.9;
        margin-bottom: 4rem;
      }
      
      .metrics-grid {
        display: grid;
        grid-template-columns: repeat(3, 1fr);
        gap: 2rem;
        border-top: 1px solid rgba(163, 230, 53, 0.3);
        border-bottom: 1px solid rgba(163, 230, 53, 0.3);
        padding: 3rem 0;
        margin-bottom: 4rem;
      }
      
      .metric-number { font-size: 8rem; font-weight: 800; color: #a3e635; line-height: 1; }
      .metric-label { font-size: 2rem; text-transform: uppercase; letter-spacing: 0.1em; color: #ecfccb; margin-top: 0.5rem; }
      
      .vision-section { max-width: 800px; margin: 0 auto 4rem auto; }
      .vision-title { font-size: 3rem; font-weight: 700; color: #bef264; border-bottom: 1px solid rgba(190, 242, 100, 0.5); padding-bottom: 0.5rem; margin-bottom: 1.5rem; display: inline-block; }
      .vision-text { font-size: 1.5rem; line-height: 1.6; color: #f7fee7; opacity: 0.9; }
      
      .btn-start-wrapper { margin-top: 2rem; }
      
      .btn-landing-cta {
        background-color: #bef264 !important;
        color: #022c22 !important;
        font-size: 3rem !important;
        font-weight: 700 !important;
        padding: 1.2rem 4rem !important;
        border-radius: 9999px !important;
        border: none !important;
        box-shadow: 0 10px 15px -3px rgba(0, 0, 0, 0.1);
        transition: all 0.3s ease;
        display: inline-flex;
        align-items: center;
        gap: 1rem;
      }
      .btn-landing-cta:hover {
        background-color: #d9f99d !important;
        transform: scale(1.05);
        box-shadow: 0 20px 25px -5px rgba(0, 0, 0, 0.2);
      }

      /* SOLVER STYLES */
      .full-screen-center { min-height: 100vh; width: 100%; display: flex; justify-content: center; padding: 2rem; }
      .card-main { width: 95%; max-width: 2200px !important; background: rgba(4, 47, 46, 0.92); border-radius: 2rem; padding: 5rem; border: 3px solid rgba(16, 185, 129, 0.4); backdrop-filter: blur(20px); }
      .title-main { font-size: 6rem !important; text-align: center; margin-bottom: 4rem; font-weight: 800; color: #ecfccb; }
      .section-title { font-size: 3rem; font-weight: 700; color: #bef264; margin-bottom: 2.5rem; text-align: center; }
      
      .shiny-input-checkboxgroup .checkbox label { display: flex !important; align-items: flex-start !important; font-size: 1.8rem !important; line-height: 1.3 !important; color: #f0fdf4 !important; margin-bottom: 1.5rem; white-space: normal; }
      .shiny-input-checkboxgroup input[type='checkbox'] { transform: scale(2); margin-right: 35px; margin-top: 7px; margin-left: -25px; flex-shrink: 0; cursor: pointer; }
      .checkbox-split-container { display: flex; gap: 6rem; justify-content: center; }
      .checkbox-column { flex: 1; display: flex; flex-direction: column; }
      .buttons-row-center { display: flex; justify-content: center; gap: 3rem; margin: 4rem 0; }
      
      .btn-primary { padding: 2rem 5rem !important; font-size: 2.2rem !important; border-radius: 1.5rem !important; background-color: #10b981 !important; color: white !important; font-weight: 800 !important; }
      .btn-secondary { padding: 1.5rem 3rem !important; font-size: 1.6rem !important; background-color: #3f6212 !important; color: #ecfccb !important; border-radius: 1rem !important; border: 3px solid #6b7280 !important; }
      .btn-secondary:hover { transform: scale(1.05); background-color: #bef264 !important; color: #042f2e !important; }
      .btn-ghost { padding: 1.5rem 3rem !important; font-size: 1.6rem !important; background-color: transparent !important; border: 3px solid #6b7280 !important; color: #e5e7eb !important; border-radius: 1rem !important; }
      .btn-ghost:hover { transform: scale(1.05); background-color: #bef264 !important; color: #042f2e !important; }
      
      .result-feasible { background: rgba(6, 95, 70, 0.7); border: 4px solid #34d399; border-radius: 2rem; padding: 4rem; margin-top: 4rem; text-align: center; }
      .result-title { font-size: 3.5rem; font-weight: 800; margin-bottom: 1.5rem; }
      .result-text { font-size: 2.2rem; opacity: 1; font-weight: 500;}
      .table-box { margin-top: 4rem; background: rgba(17, 24, 39, 0.85); border-radius: 1.5rem; padding: 3rem; border: 2px solid rgba(55, 65, 81, 0.6); }
      table { width: 100% !important; border-collapse: collapse; }
      thead th { font-size: 1.8rem !important; padding: 1.5rem !important; color: #bef264 !important; border-bottom: 3px solid #4b5563 !important; }
      tbody td { font-size: 1.6rem !important; padding: 1.5rem !important; color: #e2e8f0 !important; border-bottom: 1px solid #374151 !important; }
      
      .iteration-card { background: rgba(2, 6, 23, 0.8); border: 2px solid #334155; border-radius: 1.5rem; padding: 2.5rem; margin-bottom: 3rem; min-height: 500px; }
      .iteration-header { font-size: 2.5rem; color: #6ee7b7; margin-bottom: 2rem; font-weight: 700; border-bottom: 1px solid #1e293b; padding-bottom: 1rem; text-align: center; }
      .pagination-controls { display: flex; justify-content: center; gap: 2rem; margin-bottom: 2rem; align-items: center; }
      .page-indicator { font-size: 1.8rem; color: #bef264; font-weight: 600; }
      .tableau-pre { background: #0f172a; color: #86efac; padding: 2rem; font-size: 1.4rem; line-height: 1.6; border: 1px solid #1e293b; border-radius: 1rem; overflow-x: auto; font-family: 'Courier New', monospace; }
      h5 { font-size: 1.6rem; color: #94a3b8; margin-bottom: 1rem; }
    "))
  ),
  
  tabsetPanel(
    id = "main_nav",
    type = "hidden", 
    
    # --- PAGE 1: LANDING PAGE ---
    tabPanel("Landing",
             div(
               class = "landing-container",
               div(style="position:absolute; top:0; left:0; width:30rem; height:30rem; background:rgba(52,211,153,0.1); border-radius:50%; filter:blur(80px);"),
               div(style="position:absolute; bottom:0; right:0; width:30rem; height:30rem; background:rgba(190,242,100,0.1); border-radius:50%; filter:blur(80px);"),
               
               div(
                 class = "landing-card",
                 div(class = "landing-subtitle", "CMSC 150 Final Project"),
                 h1(class = "landing-title", "Greenvale Optimization Engine"),
                 p(class = "landing-desc", "Innovating sustainable systems through computational intelligence"),
                 div(
                   class = "metrics-grid",
                   div(class = "metric-item", p(class="metric-number", "10"), p(class="metric-label", "Priority Pollutants")),
                   div(class = "metric-item", p(class="metric-number", "30"), p(class="metric-label", "Mitigation Options")),
                   div(class = "metric-item", p(class="metric-number", "LP"), p(class="metric-label", "Optimization Model"))
                 ),
                 div(
                   class = "vision-section",
                   h2(class = "vision-title", "The Optimization Mandate"),
                   p(class = "vision-text", 
                     "This project applies Linear Programming (LP) to design a smarter, greener solution for resource allocation. Our goal: reduce pollutant footprints like CO2, NOx, and PM2.5 — while optimizing cost efficiency and sustainability impact."
                   )
                 ),
                 div(
                   class = "btn-start-wrapper",
                   actionButton("go_to_solver", "Access the Optimization Solver", icon = icon("arrow-right"), class = "btn-landing-cta")
                 ),
                 p(style="margin-top: 1.5rem; color: #bef264; opacity: 0.6; font-size: 2rem;", "Start making sustainable decisions today 🌱")
               )
             )
    ),
    
    # --- PAGE 2: SOLVER INTERFACE ---
    tabPanel("Solver",
             div(
               class = "full-screen-center",
               div(
                 class = "card-main",
                 actionLink("back_to_home", "← Back to Home", style="color: #bef264; font-size: 1.2rem; text-decoration: none; margin-bottom: 1rem; display: inline-block;"),
                 
                 h1("Optimization Solver", class = "title-main"),
                 
                 div(
                   class = "box-section", style="background: rgba(6, 78, 59, 0.5); padding: 4rem; border-radius: 2rem; border: 2px solid rgba(16, 185, 129, 0.3);",
                   div(class = "section-title", "Select Mitigation Projects"),
                   div(
                     class = "checkbox-split-container",
                     div(class = "checkbox-column", checkboxGroupInput("projects_left", label = NULL, choices = PROJECTS[1:15])),
                     div(class = "checkbox-column", checkboxGroupInput("projects_right", label = NULL, choices = PROJECTS[16:30]))
                   ),
                   div(
                     class = "buttons-row-center",
                     actionButton("select_all", "Select All", class = "btn-secondary"),
                     actionButton("reset", "Reset", class = "btn-ghost")
                   )
                 ),
                 
                 div(
                   class = "buttons-row-center",
                   actionButton("solve", "Run Optimization Analysis", class = "btn-primary")
                 ),
                 
                 uiOutput("solver_result_ui")
               )
             )
    )
  )
)

# ==============================================================================
# PART 5: SERVER LOGIC
# ==============================================================================

server <- function(input, output, session) {
  # When the user clicks "Access the Optimization Solver",
  # switch from Landing page → Solver page
  observeEvent(input$go_to_solver, {
    updateTabsetPanel(session, "main_nav", selected = "Solver")
  })
  # When user clicks "Back to Home",
  # switch back to Landing page
  observeEvent(input$back_to_home, {
    updateTabsetPanel(session, "main_nav", selected = "Landing")
  })
  
  solver_result <- reactiveVal(NULL)  # Store solver output
  current_page <- reactiveVal(1) # Keep track of which iteration page we are viewing
  
  # When "Select All" button is pressed,
  # tick all checkboxes
  observeEvent(input$select_all, {
    updateCheckboxGroupInput(session, "projects_left", selected = PROJECTS[1:15])
    updateCheckboxGroupInput(session, "projects_right", selected = PROJECTS[16:30])
  })
  # When "Reset" button is pressed,
  # untick all checkboxes and clear results
  observeEvent(input$reset, {
    updateCheckboxGroupInput(session, "projects_left", selected = character(0))
    updateCheckboxGroupInput(session, "projects_right", selected = character(0))
    solver_result(NULL)
    current_page(1)
  })
  # When "Run Optimization Analysis" is pressed:
  observeEvent(input$solve, {
    sel <- c(input$projects_left, input$projects_right)
    if (length(sel) == 0) {  # If nothing selected, show error
      showNotification("Please select at least one project.", type = "error")
      return()
    }
    # Convert project names → dataset index numbers
    ids <- match(sel, PROJECTS)
    ids <- ids[!is.na(ids)]
    
    # Run the solver with a progress bar
    withProgress(message = 'Calculating...', value = 0, {
      res <- run_pollution_solver(ids)
      solver_result(res)
      current_page(1)
    })
  })
  
  # Handle "Previous" button in iteration history
  observeEvent(input$prev_page, {
    new_page <- max(1, current_page() - 1)
    current_page(new_page)
  })
  
  # Handle "Next" button in iteration history
  observeEvent(input$next_page, {
    res <- solver_result()
    if (!is.null(res) && !is.null(res$history)) {
      max_page <- length(res$history)
      new_page <- min(max_page, current_page() + 1)
      current_page(new_page)
    }
  })
  
  # Render the solver results (feasible or infeasible box, tables, iteration steps)
  output$solver_result_ui <- renderUI({
    res <- solver_result()
    if (is.null(res)) return(NULL)
    
    # Helper to generate text for Initial and Final states
    initial_tab_txt <- paste(capture.output(print(round(res$history[[1]]$tableau, 2))), collapse="\n")
    final_tab_txt <- if(!is.null(res$finalTableau)) paste(capture.output(print(round(res$finalTableau, 2))), collapse="\n") else "N/A"
    final_sol_txt <- if(!is.null(res$basicSolution)) paste(capture.output(print(res$basicSolution, row.names=FALSE)), collapse="\n") else "N/A"
    
    # Helper to show the iteration card UI (tableau + basic solution)
    render_pagination <- function() {
      max_page <- length(res$history)
      curr <- current_page()
      step <- res$history[[curr]]
      
      bs_text <- paste(capture.output(print(step$solution, row.names=FALSE)), collapse="\n")
      
      div(
        class="iteration-card",
        div(class="iteration-header", "Algorithm Steps"),
        div(class="pagination-controls",
            actionButton("prev_page", "Previous", class="btn-secondary", disabled = if(curr==1) TRUE else NULL),
            span(class="page-indicator", paste("Iteration", curr, "of", max_page)),
            actionButton("next_page", "Next", class="btn-secondary", disabled = if(curr==max_page) TRUE else NULL)
        ),
        
        # Tableau + Basic Solution
        div(style="display:flex; gap: 3rem;",
            div(style="flex:2", 
                tags$h5("Tableau:", style="color:#94a3b8; font-size:1.5rem;"),
                pre(class="tableau-pre", paste(capture.output(print(round(step$tableau, 2))), collapse="\n"))
            ),
            div(style="flex:1",
                tags$h5("Basic Solution:", style="color:#94a3b8; font-size:1.5rem;"),
                pre(class="tableau-pre", bs_text)
            )
        )
      )
    }
    
    # Common Section: Initial vs Final Comparison View
    initial_final_view <- div(
      style="margin: 6rem 0; border-top: 1px solid rgba(148, 163, 184, 0.2); padding-top: 4rem;",
      h3("Initial vs. Final State Overview", style="color:#bef264; font-size:3rem; text-align:center; margin-bottom: 3rem; font-weight: 700;"),
      div(style="display: flex; gap: 4rem; justify-content: center;",
          div(style="flex: 1;", #Intiial
              h4("Initial Tableau (Start)", style="color:#6ee7b7; font-size: 2rem; margin-bottom:1.5rem; text-align:center;"),
              pre(class="tableau-pre", initial_tab_txt)
          ),
          div(style="flex: 1;", #Final
              h4("Final Tableau (End)", style="color:#6ee7b7; font-size: 2rem; margin-bottom:1.5rem; text-align:center;"),
              pre(class="tableau-pre", final_tab_txt),
              h4("Final Basic Variables", style="color:#6ee7b7; font-size: 2rem; margin-top:2rem; margin-bottom:1.5rem; text-align:center;"),
              pre(class="tableau-pre", final_sol_txt)
          )
      )
    )
    # Check if infeasible
    if (res$status == "infeasible") {
      tagList(
        div(class = "result-feasible", style="background: rgba(127, 29, 29, 0.6); border-color: #f87171;",
            div(class = "result-title", "❌ Infeasible"),
            div(class = "result-text", "Constraints could not be met.")
        ),
        initial_final_view,
        tags$h3("Processing History:", style="color:#bef264; margin-top:4rem; font-size:3rem; text-align:center;"),
        render_pagination()
      )
    } else {# If feasible
      cost_text <- sprintf("$%s", format(round(res$total_cost, 2), big.mark = ","))
      tagList(
        div(
          class = "result-feasible",
          div(class = "result-title", "✅ Final Solution Identified"),
          div(class = "result-text", 
              "Objective Function Value (Z): ", 
              tags$strong(style = "color:#bef264;", cost_text)
          )
        ),
        div(
          class = "table-box",
          div(class = "section-title", "Optimal Project Selection"),
          tableOutput("solution_table")
        ),
        initial_final_view,
        tags$h3("Algorithm Iterations & Tableaus", style="color:#bef264; margin-top:6rem; margin-bottom:3rem; font-size:3.5rem; text-align:center; font-weight:800;"),
        render_pagination()
      )
    }
  })
  # Render the final solution table
  output$solution_table <- renderTable({
    res <- solver_result()
    if (is.null(res) || is.null(res$solution)) return(NULL)
    res$solution
  }, bordered = TRUE, striped = FALSE, hover = FALSE, width = "100%")
}

shinyApp(ui, server)


#References:
#https://www.columbia.edu/~cs2035/courses/ieor3608.F05/david-bigM.pdf