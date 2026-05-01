library(shiny)
library(shinythemes)
library(DT)

ui <- fluidPage(
  theme = shinytheme("flatly"),
  
  # Custom CSS for better styling
  tags$head(
    tags$style(HTML("
      .matrix-grid table {
        border-collapse: collapse;
      }
      .matrix-grid td {
        padding: 0 !important;
      }
      .matrix-grid input {
        width: 70px;
        height: 35px;
        text-align: center;
        border: 1px solid #ddd;
        font-size: 14px;
      }
      .matrix-grid input:focus {
        border: 2px solid #2c3e50;
        outline: none;
        background-color: #f7f9fc;
      }
      .resize-buttons {
        margin: 10px 0;
      }
      .resize-buttons .btn {
        margin: 2px;
        min-width: 40px;
      }
      .matrix-label {
        font-size: 16px;
        font-weight: bold;
        margin-bottom: 5px;
      }
      .matrix-container {
        padding: 15px;
        background-color: #f8f9fa;
        border-radius: 8px;
        margin-bottom: 15px;
      }
    "))
  ),
  
  titlePanel("Matrix Operation Calculator"),
  
  sidebarLayout(
    sidebarPanel(
      selectInput("operation", "Select Operation",
                  choices = c("Addition", "Subtraction", "Multiplication",
                              "Scalar Multiplication", "Transpose",
                              "Determinant", "Inverse", "Eigenvalues",
                              "Eigenvectors", "Rank", "Trace",
                              "LU Decomposition")),
      
      # Shown only for scalar multiplication
      conditionalPanel(
        condition = "input.operation == 'Scalar Multiplication'",
        numericInput("scalar", "Scalar value:", value = 1, step = 0.1)
      ),
      
      br(),
      actionButton("calculate", "Calculate",
                   icon = icon("calculator"), class = "btn-primary btn-lg"),
      br(), br(),
      helpText("Click '+/-' buttons to resize matrices.",
               "Edit values directly in the cells.")
    ),
    
    mainPanel(
      fluidRow(
        column(6,
               div(class = "matrix-container",
                   div(class = "matrix-label", "Matrix A"),
                   div(class = "resize-buttons",
                       actionButton("addRowA", "+ Row", class = "btn-sm btn-info"),
                       actionButton("remRowA", "- Row", class = "btn-sm btn-warning"),
                       actionButton("addColA", "+ Col", class = "btn-sm btn-info"),
                       actionButton("remColA", "- Col", class = "btn-sm btn-warning")
                   ),
                   div(class = "matrix-grid",
                       uiOutput("matrixA_ui")
                   )
               )
        ),
        column(6,
               conditionalPanel(
                 condition = "['Addition','Subtraction','Multiplication'].indexOf(input.operation) !== -1",
                 div(class = "matrix-container",
                     div(class = "matrix-label", "Matrix B"),
                     div(class = "resize-buttons",
                         actionButton("addRowB", "+ Row", class = "btn-sm btn-info"),
                         actionButton("remRowB", "- Row", class = "btn-sm btn-warning"),
                         actionButton("addColB", "+ Col", class = "btn-sm btn-info"),
                         actionButton("remColB", "- Col", class = "btn-sm btn-warning")
                     ),
                     div(class = "matrix-grid",
                         uiOutput("matrixB_ui")
                     )
                 )
               )
        )
      ),
      br(),
      h4("Result:"),
      verbatimTextOutput("result")
    )
  )
)

server <- function(input, output, session) {
  
  # Initialize matrix dimensions and values
  matrixA <- reactiveVal(matrix(0, 3, 3))
  matrixB <- reactiveVal(matrix(0, 3, 3))
  
  # Matrix A reactive values for editing
  observe({
    # Update matrix when dimensions change
    mat <- matrixA()
    if (!is.null(input$matA_inputs)) {
      # This will be updated after render
    }
  })
  
  # Render Matrix A
  output$matrixA_ui <- renderUI({
    mat <- matrixA()
    nr <- nrow(mat)
    nc <- ncol(mat)
    
    input_fields <- lapply(1:nr, function(i) {
      lapply(1:nc, function(j) {
        tagList(
          numericInput(
            inputId = paste0("matA_", i, "_", j),
            label = NULL,
            value = mat[i, j],
            width = "70px"
          )
        )
      })
    })
    
    # Convert to table structure
    do.call(tagList, lapply(1:nr, function(i) {
      div(style = "display: flex; gap: 0px;",
          do.call(tagList, lapply(1:nc, function(j) {
            numericInput(
              inputId = paste0("matA_", i, "_", j),
              label = NULL,
              value = mat[i, j],
              width = "80px"
            )
          }))
      )
    }))
  })
  
  # Render Matrix B
  output$matrixB_ui <- renderUI({
    mat <- matrixB()
    nr <- nrow(mat)
    nc <- ncol(mat)
    
    do.call(tagList, lapply(1:nr, function(i) {
      div(style = "display: flex; gap: 0px;",
          do.call(tagList, lapply(1:nc, function(j) {
            numericInput(
              inputId = paste0("matB_", i, "_", j),
              label = NULL,
              value = mat[i, j],
              width = "80px"
            )
          }))
      )
    }))
  })
  
  # Resize handlers for Matrix A
  observeEvent(input$addRowA, {
    mat <- matrixA()
    new_row <- rep(0, ncol(mat))
    matrixA(rbind(mat, new_row))
  })
  
  observeEvent(input$remRowA, {
    mat <- matrixA()
    if (nrow(mat) > 1) {
      matrixA(mat[-nrow(mat), , drop = FALSE])
    }
  })
  
  observeEvent(input$addColA, {
    mat <- matrixA()
    new_col <- rep(0, nrow(mat))
    matrixA(cbind(mat, new_col))
  })
  
  observeEvent(input$remColA, {
    mat <- matrixA()
    if (ncol(mat) > 1) {
      matrixA(mat[, -ncol(mat), drop = FALSE])
    }
  })
  
  # Resize handlers for Matrix B
  observeEvent(input$addRowB, {
    mat <- matrixB()
    new_row <- rep(0, ncol(mat))
    matrixB(rbind(mat, new_row))
  })
  
  observeEvent(input$remRowB, {
    mat <- matrixB()
    if (nrow(mat) > 1) {
      matrixB(mat[-nrow(mat), , drop = FALSE])
    }
  })
  
  observeEvent(input$addColB, {
    mat <- matrixB()
    new_col <- rep(0, nrow(mat))
    matrixB(cbind(mat, new_col))
  })
  
  observeEvent(input$remColB, {
    mat <- matrixB()
    if (ncol(mat) > 1) {
      matrixB(mat[, -ncol(mat), drop = FALSE])
    }
  })
  
  # Update matrix A values when inputs change
  updateMatrixA <- reactive({
    mat <- matrixA()
    nr <- nrow(mat)
    nc <- ncol(mat)
    
    for (i in 1:nr) {
      for (j in 1:nc) {
        input_id <- paste0("matA_", i, "_", j)
        if (!is.null(input[[input_id]])) {
          mat[i, j] <- input[[input_id]]
        }
      }
    }
    mat
  })
  
  # Update matrix B values when inputs change
  updateMatrixB <- reactive({
    mat <- matrixB()
    nr <- nrow(mat)
    nc <- ncol(mat)
    
    for (i in 1:nr) {
      for (j in 1:nc) {
        input_id <- paste0("matB_", i, "_", j)
        if (!is.null(input[[input_id]])) {
          mat[i, j] <- input[[input_id]]
        }
      }
    }
    mat
  })
  
  # Calculate result
  observeEvent(input$calculate, {
    matA <- updateMatrixA()
    op <- input$operation
    
    # For binary operations, get matrix B
    if (op %in% c("Addition", "Subtraction", "Multiplication")) {
      matB <- updateMatrixB()
    }
    
    # Safe computation with error handling
    safeCompute <- function(expr) {
      tryCatch(expr, error = function(e) paste("Error:", e$message))
    }
    
    res <- safeCompute({
      switch(op,
             "Addition" = {
               if (!all(dim(matA) == dim(matB)))
                 stop("Matrices must have the same dimensions.")
               matA + matB
             },
             "Subtraction" = {
               if (!all(dim(matA) == dim(matB)))
                 stop("Matrices must have the same dimensions.")
               matA - matB
             },
             "Multiplication" = {
               if (ncol(matA) != nrow(matB))
                 stop("Number of columns of A must equal number of rows of B.")
               matA %*% matB
             },
             "Scalar Multiplication" = {
               input$scalar * matA
             },
             "Transpose" = {
               t(matA)
             },
             "Determinant" = {
               if (nrow(matA) != ncol(matA))
                 stop("Matrix must be square.")
               det(matA)
             },
             "Inverse" = {
               if (nrow(matA) != ncol(matA))
                 stop("Matrix must be square.")
               solve(matA)
             },
             "Eigenvalues" = {
               if (nrow(matA) != ncol(matA))
                 stop("Matrix must be square.")
               eigen(matA)$values
             },
             "Eigenvectors" = {
               if (nrow(matA) != ncol(matA))
                 stop("Matrix must be square.")
               eigen(matA)$vectors
             },
             "Rank" = {
               qr(matA)$rank
             },
             "Trace" = {
               if (nrow(matA) != ncol(matA))
                 stop("Matrix must be square.")
               sum(diag(matA))
             },
             "LU Decomposition" = {
               if (nrow(matA) != ncol(matA))
                 stop("Matrix must be square.")
               lu_obj <- Matrix::lu(matA)
               exp_lu <- expand(lu_obj)
               list(L = as.matrix(exp_lu$L), 
                    U = as.matrix(exp_lu$U), 
                    P = as.matrix(exp_lu$P))
             }
      )
    })
    
    # Render result
    output$result <- renderPrint({
      if (is.character(res) && grepl("^Error:", res)) {
        cat(res, "\n")
      } else if (op == "LU Decomposition" && is.list(res)) {
        cat("L (lower triangular):\n")
        print(res$L)
        cat("\nU (upper triangular):\n")
        print(res$U)
        cat("\nPermutation matrix P:\n")
        print(res$P)
      } else {
        print(res)
      }
    })
  })
}

shinyApp(ui = ui, server = server)