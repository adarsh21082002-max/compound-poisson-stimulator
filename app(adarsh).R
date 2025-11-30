# app.R – Compound Poisson Simulator (Dark-Mode + Neon)
library(shiny)
library(ggplot2)
library(fontawesome)

# =========================================================
# DARK MODE CSS — Neon Blue + Pink Accent
# =========================================================
app_css <- "
html, body {
  height:100%; margin:0; padding:0; overflow:hidden;
  background-color:#1A1B1E!important;
  font-family:'Inter',system-ui,-apple-system,'Segoe UI',Roboto;
  color:#E8E8E8;
}

#app-container {
  background:#1A1B1E; height:100vh; width:100vw;
  padding:18px; box-sizing:border-box;
}

.card {
  background:#2B2D31; border-radius:12px;
  box-shadow:0 6px 24px rgba(0,0,0,0.55);
  padding:14px; color:#E8E8E8;
}

#controls-panel {
  position:absolute; width:320px; top:18px; left:18px; z-index:200;
}

#main-area {
  position:absolute; top:18px; right:18px; left:360px; bottom:18px;
}

#plot-area { height: calc(100% - 140px); }
#summary-box { height:120px; overflow:auto; }

/* Neon draggable icon */
#drag-icon {
  position:absolute; width:58px; height:58px; border-radius:29px;
  background:#2B2D31; color:#7DF9FF;
  display:flex; align-items:center; justify-content:center;
  box-shadow:0 0 18px #7DF9FF55;
  cursor:pointer; z-index:300; 
  left:18px; top:18px;
}
#drag-icon:hover { background:#34363A; box-shadow:0 0 22px #7DF9FFAA; }

.btn-small { padding:6px 12px; border-radius:8px; }

.downloads { display:flex; gap:10px; }

"

# =========================================================
# JS — click to toggle panel + draggable icon WITHOUT shinyjqui
# =========================================================
js_code <- "
document.addEventListener('DOMContentLoaded', function(){

  const icon = document.getElementById('drag-icon');
  const panel = document.getElementById('controls-panel');

  // Toggle panel on click
  icon.addEventListener('click', function(){
    panel.style.display = (panel.style.display === 'none') ? 'block' : 'none';
  });

  // Draggable
  let drag = false, offsetX = 0, offsetY = 0;

  icon.addEventListener('mousedown', function(e){
    drag = true;
    offsetX = e.clientX - icon.offsetLeft;
    offsetY = e.clientY - icon.offsetTop;
  });

  document.addEventListener('mouseup', ()=> drag = false);

  document.addEventListener('mousemove', function(e){
    if (!drag) return;

    const parent = icon.parentElement.getBoundingClientRect();
    let x = e.clientX - offsetX;
    let y = e.clientY - offsetY;

    x = Math.max(0, Math.min(parent.width - icon.offsetWidth, x));
    y = Math.max(0, Math.min(parent.height - icon.offsetHeight, y));

    icon.style.left = x + 'px';
    icon.style.top = y + 'px';
  });

});
"

# =========================================================
# UI
# =========================================================
ui <- fluidPage(
  tags$head(
    tags$style(HTML(app_css)),
    tags$script(HTML(js_code))
  ),
  
  div(id="app-container",
      
      # -------------------------- DRAG ICON --------------------------
      div(id="drag-icon", class="card",
          title="Drag me — Click to toggle controls",
          fa_i("sliders")
      ),
      
      # --------------------------- CONTROLS ---------------------------
      div(id="controls-panel", class="card",
          h4("Parameters", style="color:#7DF9FF;"),
          
          numericInput("lambda", "λ (arrival rate)", 0.5, 0.01, 5, 0.01),
          numericInput("mu", "μ (jump Exponential rate)", 1, 0.01, 5, 0.01),
          numericInput("t", "t (time horizon)", 100, 1, 10000, 1),
          numericInput("nsim", "Simulations", 2000, 1, 200000, 1),
          numericInput("seed", "Random seed", NA),
          
          actionButton("run", "Run", class="btn-small btn-primary"),
          actionButton("reset", "Reset", class="btn-small"),
          
          tags$hr(),
          span("Tip: drag the neon ⚙ icon.", style="font-size:12px; color:#AAAAAA;")
      ),
      
      # --------------------------- MAIN AREA --------------------------
      div(id="main-area",
          
          div(id="context-card", class="card",
              h3("Compound Poisson – Gamma Explorer", style="color:#7DF9FF;"),
              p("S(t) = Σ Xᵢ, where N(t) ~ Poisson(λt), Xᵢ ~ Exp(μ).")
          ),
          
          div(id="plot-area", class="card",
              plotOutput("histPlot", height="100%"),
              div(style="display:flex; justify-content:space-between; padding-top:8px;",
                  div(class="downloads",
                      downloadButton("download_data","Download CSV",class="btn-small"),
                      downloadButton("download_plot","Export PNG",class="btn-small")
                  ),
                  textOutput("runInfo")
              )
          ),
          
          div(id="summary-box", class="card", style="display:flex; gap:16px;",
              div(style="flex:1;",
                  h4("Summary stats", style="color:#7DF9FF;"),
                  tableOutput("summaryTable")
              ),
              div(style="width:320px;",
                  h4("Interpretation", style="color:#7DF9FF;"),
                  uiOutput("interpretation")
              )
          )
      )
  )
)

# =========================================================
# SERVER
# (cleaned, simplified, optimized)
# =========================================================
server <- function(input, output, session){
  
  sim_data <- reactiveVal(NULL)
  last_run <- reactiveVal(NULL)
  
  observeEvent(input$reset,{
    updateNumericInput(session,"lambda",value=0.5)
    updateNumericInput(session,"mu",value=1)
    updateNumericInput(session,"t",value=100)
    updateNumericInput(session,"nsim",value=2000)
    updateNumericInput(session,"seed",value=NA)
  })
  
  observeEvent(input$run,{
    if (!is.na(input$seed)) set.seed(input$seed)
    
    λ <- input$lambda
    μ <- input$mu
    t <- input$t
    nsim <- input$nsim
    
    N <- rpois(nsim, λ*t)
    S <- numeric(nsim)
    pos <- which(N > 0)
    if (length(pos)>0) S[pos] <- rgamma(length(pos), shape=N[pos], rate=μ)
    
    sim_data(data.frame(S=S))
    last_run(list(lambda=λ, mu=μ, t=t, nsim=nsim))
  })
  
  output$histPlot <- renderPlot({
    df <- sim_data()
    if (is.null(df)) return(NULL)
    
    ggplot(df, aes(S))+
      geom_histogram(aes(y=..density..), bins=60,
                     fill="#7DF9FF33", color="#7DF9FF")+
      geom_density(color="#FF61C0", size=1.2)+
      theme_minimal(base_size=14)+
      theme(
        panel.background = element_rect(fill="#2B2D31", color=NA),
        plot.background = element_rect(fill="#2B2D31", color=NA),
        text=element_text(color="#E8E8E8"),
        axis.text=element_text(color="#CCCCCC")
      )+
      labs(x="S(t)", y="Density")
  })
  
  output$summaryTable <- renderTable({
    df <- sim_data()
    if (is.null(df)) return(NULL)
    
    data.frame(
      Mean = mean(df$S),
      Variance = var(df$S),
      Median = median(df$S),
      `2.5%` = quantile(df$S, 0.025),
      `97.5%` = quantile(df$S, 0.975)
    )
  })
  
  output$interpretation <- renderUI({
    df <- sim_data()
    if (is.null(df)) return(tags$p("Run a simulation."))
    
    λ <- input$lambda; μ <- input$mu; t <- input$t
    
    tags$ul(
      tags$li(paste("E[N(t)] =", λ*t)),
      tags$li(paste("E[X] =", 1/μ)),
      tags$li(paste("E[S(t)] =", (λ*t)/μ)),
      tags$li(if (λ*t > 40) "Distribution is approx. Gaussian." else "Distribution is skewed with many zeros.")
    )
  })
  
  output$runInfo <- renderText({
    m <- last_run()
    if (is.null(m)) return("")
    paste("λ=",m$lambda," μ=",m$mu," t=",m$t)
  })
  
  output$download_data <- downloadHandler(
    filename=function() "sim_data.csv",
    content=function(file) write.csv(sim_data(),file,row.names=FALSE)
  )
  
  output$download_plot <- downloadHandler(
    filename=function() "hist_plot.png",
    content=function(file){
      png(file, width=1400, height=900)
      print(
        ggplot(sim_data(), aes(S))+
          geom_histogram(aes(y=..density..), bins=60,
                         fill="#7DF9FF33", color="#7DF9FF")+
          geom_density(color="#FF61C0", size=1.2)
      )
      dev.off()
    }
  )
}

shinyApp(ui, server)
