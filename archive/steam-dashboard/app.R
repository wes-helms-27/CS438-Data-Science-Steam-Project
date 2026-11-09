# Install once: install.packages(c("shiny", "ggplot2"))
# Run: shiny::runApp("path/to/steam-dashboard")
library(shiny)
library(ggplot2)

metrics <- c("Price"="price", "Estimated owners (range midpoint)"="owner_mid",
             "Positive review share (%)"="positive_pct", "Average playtime (minutes)"="average_playtime",
             "Median playtime (minutes)"="median_playtime", "Achievements"="achievements")
ui <- fluidPage(
  titlePanel("Steam Games Explorer"),
  p("Explore the historical Steam dataset described in the proposal (May 2019 snapshot)."),
  sidebarLayout(sidebarPanel(
    p("Loads data/steam.csv by default."),
    fileInput("csv", "Upload a different CSV (optional)", accept=".csv"),
    uiOutput("filters"),
    selectInput("x", "Horizontal axis", metrics, selected="price"),
    selectInput("y", "Vertical axis", metrics, selected="owner_mid"),
    checkboxInput("log", "Use log1p axes for nonnegative metrics", TRUE),
    downloadButton("download", "Download filtered games")
  ), mainPanel(tabsetPanel(
    tabPanel("Overview", verbatimTextOutput("overview"), tableOutput("stats")),
    tabPanel("Relationships", plotOutput("scatter"),
             p("Use the axes to explore questions 1, 2, and 6. Associations do not establish causation.")),
    tabPanel("Genre comparisons", plotOutput("genres"),
             p("Games can have several genres and appear in more than one group.")),
    tabPanel("Platforms and releases", plotOutput("platforms"), plotOutput("releases")),
    tabPanel("Data quality", verbatimTextOutput("quality")),
    tabPanel("Models: planned", p("Add trained models after exploratory analysis. Suggested first task: predict log1p estimated owners from metadata and compare with a baseline on held-out data."),
             p("Display model metrics, actual-versus-predicted values, and limitations here. No model has been trained in this starter."))
  )))
)
server <- function(input, output, session) {
  raw <- reactive({
    csv_path <- if (is.null(input$csv)) file.path("data", "steam.csv") else input$csv$datapath
    validate(need(file.exists(csv_path),
                  "Place steam.csv in the data folder beside app.R, then restart the app, or upload a CSV."))
    d <- tryCatch(
      read.csv(csv_path, stringsAsFactors=FALSE, check.names=FALSE),
      error=function(e) NULL
    )
    validate(need(!is.null(d), "Could not read the CSV. Check that it is a readable CSV file."))
    required <- c("appid","name","price","owners","positive_ratings","negative_ratings",
                  "average_playtime","median_playtime","achievements","genres","platforms","release_date")
    validate(need(all(required %in% names(d)), paste("Missing columns:", paste(setdiff(required,names(d)), collapse=", "))))
    d
  })
  data <- reactive({
    d <- raw()
    nums <- c("price","positive_ratings","negative_ratings","average_playtime","median_playtime","achievements")
    for (n in nums) { d[[n]] <- suppressWarnings(as.numeric(d[[n]])); d[[n]][!is.finite(d[[n]]) | d[[n]] < 0] <- NA_real_ }
    bounds <- strsplit(gsub(",", "", as.character(d$owners)), "-", fixed=TRUE)
    d$owner_mid <- vapply(bounds, function(b) {
      v <- suppressWarnings(as.numeric(trimws(b)))
      if (length(v)!=2 || any(!is.finite(v)) || v[1]<0 || v[2]<v[1]) return(NA_real_)
      mean(v)
    }, numeric(1))
    total <- d$positive_ratings + d$negative_ratings
    d$positive_pct <- ifelse(total>0, 100*d$positive_ratings/total, NA_real_)
    d$release_year <- suppressWarnings(as.integer(format(as.Date(d$release_date, format="%Y-%m-%d"), "%Y")))
    d$platform_group <- vapply(strsplit(ifelse(is.na(d$platforms), "", d$platforms), ";", fixed=TRUE), function(p) {
      p <- unique(trimws(p[nzchar(p)]))
      if (!length(p)) "Unknown" else if (length(p)>1) "Multi-platform" else p[1]
    }, character(1))
    d
  })
  output$filters <- renderUI({
    d <- data()
    genres <- sort(unique(trimws(unlist(strsplit(d$genres[!is.na(d$genres)], ";", fixed=TRUE)))))
    tagList(selectInput("genre", "Genre", c("All", genres[nzchar(genres)])),
            selectInput("platform", "Platform support", c("All", sort(unique(d$platform_group)))),
            selectInput("paid", "Price category", c("All", "Free", "Paid")))
  })
  filtered <- reactive({
    d <- data()
    if (!is.null(input$genre) && input$genre!="All") {
      matches <- vapply(strsplit(ifelse(is.na(d$genres), "", d$genres), ";", fixed=TRUE), function(g) input$genre %in% trimws(g), logical(1))
      d <- d[matches, , drop=FALSE]
    }
    if (!is.null(input$platform) && input$platform!="All") d <- d[d$platform_group==input$platform, , drop=FALSE]
    if (!is.null(input$paid) && input$paid!="All") d <- d[!is.na(d$price) & if(input$paid=="Free") d$price==0 else d$price>0, , drop=FALSE]
    d
  })
  checked <- reactive({ d <- filtered(); validate(need(nrow(d)>0,"No games match the current filters.")); d })
  output$overview <- renderPrint({
    d <- checked()
    cat("Games in selected subset:", nrow(d), "\n")
    cat("Ownership values use the midpoint of reported estimate ranges; they are not exact sales.\n")
    cat("Review share is positive ratings divided by total ratings; unrated games are missing.\n")
    cat("Price uses the source dataset's units/currency. Playtime is in minutes.\n")
  })
  output$stats <- renderTable({
    d <- checked()
    do.call(rbind, lapply(names(metrics), function(label) {
      v <- d[[metrics[[label]]]]; v <- v[is.finite(v)]
      q <- if(length(v)) quantile(v,c(.25,.5,.75),names=FALSE) else rep(NA_real_,3)
      data.frame(Metric=label, N=length(v), Mean=if(length(v)) mean(v) else NA_real_, Median=q[2], SD=sd(v), Q1=q[1], Q3=q[3], check.names=FALSE)
    }))
  }, digits=2)
  output$scatter <- renderPlot({
    d <- checked(); req(input$x,input$y)
    x <- d[[input$x]]; y <- d[[input$y]]
    good <- is.finite(x)&is.finite(y)
    validate(need(any(good),"No valid values for this comparison."))
    log_axes <- isTRUE(input$log)
    p <- data.frame(x=if(log_axes) log1p(x[good]) else x[good], y=if(log_axes) log1p(y[good]) else y[good])
    label <- function(v) paste0(names(metrics)[match(v,metrics)], if(log_axes) " [log1p]" else "")
    ggplot(p,aes(x,y))+geom_point(alpha=.25,color="#167d9a")+theme_minimal()+labs(x=label(input$x),y=label(input$y))
  })
  output$genres <- renderPlot({
    d <- checked(); req(input$y)
    pieces <- lapply(seq_len(nrow(d)),function(i) {
      g <- trimws(strsplit(ifelse(is.na(d$genres[i]),"",d$genres[i]),";",fixed=TRUE)[[1]])
      g <- unique(g[nzchar(g)])
      if(!length(g)) return(NULL)
      data.frame(genre=g,value=rep(d[[input$y]][i],length(g)))
    })
    long <- do.call(rbind,pieces)
    validate(need(!is.null(long),"No genre data."))
    long <- long[is.finite(long$value), ,drop=FALSE]
    validate(need(nrow(long)>0,"No valid metric values."))
    top <- names(sort(table(long$genre),decreasing=TRUE))[seq_len(min(12,length(unique(long$genre))))]
    long <- long[long$genre %in% top, ,drop=FALSE]
    ggplot(long,aes(reorder(genre,value,FUN=median),value))+geom_boxplot(outlier.shape=NA,fill="#b8dde7")+coord_flip()+theme_minimal()+labs(x="Genre (12 most represented in selection)",y=names(metrics)[match(input$y,metrics)])
  })
  output$platforms <- renderPlot({
    d <- checked(); req(input$y)
    ggplot(d,aes(platform_group,.data[[input$y]]))+geom_boxplot(outlier.shape=NA,fill="#b8dde7",na.rm=TRUE)+theme_minimal()+labs(x="Platform support",y=names(metrics)[match(input$y,metrics)])
  })
  output$releases <- renderPlot({
    d <- checked(); req(input$y)
    d <- d[is.finite(d$release_year)&is.finite(d[[input$y]]), ,drop=FALSE]
    validate(need(nrow(d)>0,"No valid release-year observations."))
    s <- aggregate(d[[input$y]],list(year=d$release_year),median)
    ggplot(s,aes(year,x))+geom_line(color="#167d9a")+geom_point()+theme_minimal()+labs(x="Release year",y=paste("Median",names(metrics)[match(input$y,metrics)]),caption="Earlier releases have had more time to accumulate owners and reviews.")
  })
  output$quality <- renderPrint({
    d <- data()
    cat("Imported rows:", nrow(d), "\nDuplicate app IDs:",sum(duplicated(d$appid)),"\n")
    cat("Missing or invalid numeric values after cleaning:\n")
    print(sapply(d[,c(unname(metrics),"release_year"),drop=FALSE],function(v)sum(is.na(v))))
    cat("\nNegative/nonfinite numeric values are excluded. Duplicates are reported, not silently removed.\nZero playtime is retained; confirm its meaning before modeling.\n")
  })
  output$download <- downloadHandler(filename=function() "steam_filtered.csv",content=function(file)write.csv(filtered(),file,row.names=FALSE))
}
shinyApp(ui,server)
