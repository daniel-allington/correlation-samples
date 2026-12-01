library(shiny)
library(dplyr)
library(ggplot2)
library(glue)
library(stringr)

format.decimal <- function(x, digits = 2) {
  x %>%
    round(digits = digits) %>%
    format(nsmall = digits) %>%
    str_remove('0(?=\\.)') %>%
    str_trim
}

apa.pval <- function(p) {
  ifelse(
    p < .001, '< .001',
    glue ('= {format.decimal(p, digits = 3)}')
  )
}

apa.report <- function(x) {
  glue(
    'r({x$parameter}) = {format.decimal(x$estimate)}, p {apa.pval(x$p.value)}, 95% CI [{x$conf.int[1] %>% format.decimal}, {x$conf.int[2] %>% format.decimal}]'
  )
}

standardise <- function(x) {
  x <- x - mean(x)
  x / sd(x)
}

correlated.variables <- function(r, n) {

  desired.correlations <- matrix(
    c(
      1.00, r,
      r, 1.00
    ), nrow = 2, byrow = TRUE
  )
  
  d <- matrix(
    rnorm(n = n * 2), ncol = 2
  ) %*% chol(             # Multiply by Cholesky
    desired.correlations  # decomposition of desired r
  ) %>%
    as.data.frame %>%
    setNames(c('x', 'y')) %>%
    mutate(
      across(
        .cols = c(x,y),
        .fns = standardise
      )
    )
}

cor.plot <- function(
    r, n,
    include.population.r,
    include.sample.r,
    include.sample.ci
    ) {

  d <- correlated.variables(r, n)

  results <- d %>%
    cor.test(~ x + y, .)
  
  xrange <- c(min(d$x), max(d$x))
  
  population.theoretical <- tibble(
    x = xrange
  ) %>%
    mutate(
      y = x * r
    )
  
  sample.estimate <- tibble(
    x = xrange) %>%
    mutate(
      y = x * results$estimate,
      ymin = x * results$conf.int[1],
      ymax = x * results$conf.int[2]
      )
  
  p <- d %>%
    ggplot(
      aes(x = x, y = y)
    ) +
    geom_point()
  
  
  
  if(include.population.r) {
    p <- p + geom_line(data = population.theoretical, colour = 'red')
  }
  
  if (include.sample.r) {
    p <- p + geom_line(data = sample.estimate)
  }
  
  if (include.sample.ci) {
    p <- p + geom_ribbon(
      alpha = 0.25,
      aes(ymin = ymin, ymax = ymax),
      data = sample.estimate)
  }
  
  p +
    theme_bw() +
    ggtitle(results %>% apa.report)
}

ui <- fluidPage(

    titlePanel('Samples of correlated random variables'),

    sidebarLayout(
        sidebarPanel(
            sliderInput('population.r',
                        'Population r:',
                        min = -.90,
                        max = .90,
                        step = .05,
                        value = 0),
            sliderInput('sample.n',
                        'Sample N:',
                        min = 0,
                        max = 2000,
                        step = 5,
                        value = 5),
            checkboxInput('include.population.r', 'Plot population r', FALSE),
            checkboxInput('include.sample.r', 'Plot sample r', FALSE),
            checkboxInput('include.sample.ci', 'Plot sample 95% CI', FALSE)
        ),

        mainPanel(
           plotOutput('corPlot')
        )
    )
)

server <- function(input, output) {

    output$corPlot <- renderPlot({
      cor.plot(
        input$population.r, input$sample.n,
        input$include.population.r,
        input$include.sample.r,
        input$include.sample.ci)
    })
}

shinyApp(ui = ui, server = server)
