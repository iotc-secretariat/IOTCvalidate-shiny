library(shiny)
source("speed_card.R", local=TRUE)
options(shiny.maxRequestSize = 64 * 1024^2)
# Keep the report and its relative links inside the originating Shiny session.
report_response <- function(path, request) {
  if (!file.exists(path)) return(shiny::httpResponse(404L))
  headers <- list("Cache-Control"="private, no-store",
                  "Referrer-Policy"="no-referrer",
                  "Content-Security-Policy"="sandbox allow-scripts allow-downloads")
  csv <- endsWith(path, ".csv")
  if (csv) headers[["Content-Disposition"]] <- paste0("attachment; filename=", basename(path))
  shiny::httpResponse(200L, if(csv) "text/csv; charset=UTF-8" else "text/html; charset=UTF-8",
                      readBin(path,"raw",file.size(path)), headers)
}

publish_report <- function(session, dir) {
  pages <- c("index.html","speed.html","speed.csv","corrections.csv")
  urls <- vapply(pages, function(page) {
    session$registerDataObj(page, file.path(dir,page), report_response)
  }, character(1))
  # Shiny resolves dataobj/<name>/index.html using <name> as the key.
  # Register only generated evidence pages, never a request-supplied path.
  folders <- list.dirs(dir, full.names=FALSE, recursive=FALSE)
  for (folder in folders) {
    index <- file.path(dir, folder, "index.html")
    if (file.exists(index))
      session$registerDataObj(folder, index, report_response)
  }
  unname(urls[1])
}

extract_data <- function(path, cols) {
  w <- form.validation::read_workbook_cells(path)$Data
  stopifnot(nrow(w) >= 8)
  fixed <- setdiff(seq_len(ncol(w)), c(1, cols))
  fixed <- fixed[!is.na(w[7,fixed,drop=TRUE] |> unlist())]
  label <- function(j) paste(na.omit(unlist(w[4:7,j])), collapse="_")
  ids <- c(fixed,cols)
  d <- as.data.frame(lapply(w[ids],function(x) as.character(x)[-(1:7)]))
  names(d) <- make.unique(c(unlist(w[7,fixed]),vapply(cols,label,"")))
  d <- data.frame(Excel_row=seq_len(nrow(d))+7,d,check.names=FALSE)
  d <- d[rowSums(!is.na(d[-1]) & d[-1]!="")>0,,drop=FALSE]
  long <- lapply(seq_along(cols),function(i) {
    j <- cols[i]
    q <- d[[1+length(fixed)+i]]
    keep <- !is.na(q) & !q %in% c("", "NA")
    h <- as.character(unlist(w[4:7,j]))
    data.frame(d[keep,seq_len(1+length(fixed)),drop=FALSE],
      Species=rep(h[1],sum(keep)), Fate=rep(h[2],sum(keep)),
      Raising=rep(h[3],sum(keep)), Unit=rep(h[4],sum(keep)), Quantity=q[keep],
      check.names=FALSE)
  })
  list(Wide=d,Catch=if(length(long)) do.call(rbind,long) else data.frame(Quantity=character()))
}

ui <- fluidPage(title="IOTC data validators",
  tags$head(tags$link(rel="stylesheet",href="style.css")),
  tags$header(img(src="iotc-logo.png",height=72),div(strong("Indian Ocean Tuna Commission"),br(),"IOTC data validators")),
  tags$main(
    conditionalPanel("!input.mode || input.mode == 'home'",
      h1("Data validators"),p("Form 3DA - Activities on drifting floating objects"),
      div(class="choices",
        actionButton("validate","VALIDATE",icon=icon("check"),class="btn-primary"),
        actionButton("extract","EXTRACT",icon=icon("table"),class="btn-primary"))),

    conditionalPanel("input.mode && input.mode != 'home'",
      actionLink("home","Back to home",icon=icon("arrow-left")),
      h2(textOutput("heading",inline=TRUE)),
      fluidRow(column(4,wellPanel(
        selectInput("form","IOTC form type",c("3DA - Drifting floating objects"="3DA")),
        fileInput("book","Completed workbook",accept=".xlsx",placeholder="Select an Excel file"),
        helpText("Excel (.xlsx) - Up to 64 MB"),
        actionButton("run","Run",class="btn-primary",icon=icon("play")))),
        column(8,uiOutput("summary"),conditionalPanel("output.ready",
          uiOutput("openReport")," ",downloadButton("bundle","Full report (.zip)")," ",
          downloadButton("fixes","Corrections (.csv)")))),
      conditionalPanel("output.ready",
        conditionalPanel("input.mode == 'extract'",
          selectInput("view","Show",choices=NULL),downloadButton("csv","Current table (.csv)"),
          DT::DTOutput("table"),h3("Validation report")),
        uiOutput("reportFrame"))),
    tags$script(HTML("$(document).on('shiny:connected',function(){Shiny.setInputValue('mode','home')}); $(document).on('click','#validate,#extract,#home',function(){Shiny.setInputValue('mode',this.id)})"))),
  tags$footer("IOTCvalidate - Form 3DA - Local development version"))

server <- function(input,output,session) {
  root <- tempfile("iotc-")
  dir.create(root)
  session$onSessionEnded(function() unlink(root,recursive=TRUE))
  state <- reactiveVal(NULL)
  problem <- reactiveVal(NULL)
  observeEvent(list(input$book,input$mode),{state(NULL);problem(NULL)},priority=10)
  output$heading <- renderText(if(identical(input$mode,"extract")) "IOTC data extraction" else "IOTC data validation")
  observeEvent(input$run,{
    state(NULL);problem(NULL)
    tryCatch(withProgress(message="Checking Form 3DA",{
      b <- input$book
      if(is.null(b) || !grepl("[.]xlsx$",b$name,ignore.case=TRUE)) stop("Choose a Form 3DA .xlsx workbook.")
      work <- tempfile(tmpdir=root)
      dir.create(work)
      path <- file.path(work,basename(b$name))
      stopifnot(file.copy(b$datapath,path))
      dir <- file.path(work,"report")
      x <- IOTCvalidate::validate_3da(path,directory=dir)
      speed_card(x$report_path)
      incProgress(.7)
      tabs <- if(input$mode=="extract" && isTRUE(x$structure_passed))
        extract_data(path,x$metadata$catch_columns) else list()
      updateSelectInput(session,"view",choices=names(tabs),selected=names(tabs)[1])
      state(list(dir=dir,tabs=tabs,url=publish_report(session,dir)))
    }),error=function(e) problem(conditionMessage(e)))
  })
  output$ready <- reactive(!is.null(state()))
  outputOptions(output,"ready",suspendWhenHidden=FALSE)
  output$summary <- renderUI({
    if(!is.null(problem())) return(div(class="alert alert-danger",problem()))
    s <- state()
    if(is.null(s)) return(tagList(h3("Select a workbook"),p("Run the checks to review findings and download the report.")))
    if(input$mode=="extract") return(p(if(length(s$tabs))
      "Wide shows events. Catch shows reported quantities. Review the report below before use."
      else "Extraction unavailable. Check the validation report below."))
    h3("Validation report")
  })
  output$openReport <- renderUI(tags$a(class="btn btn-primary",href=req(state())$url,
    target="_blank",rel="noopener noreferrer","Open in new tab"))
  output$reportFrame <- renderUI(tags$iframe(title="Form 3DA validation report",
    src=req(state())$url, sandbox="allow-scripts allow-downloads",
    style="width:100%;height:82vh;border:1px solid #dbe5ec;background:white"))
  output$fixes <- downloadHandler("corrections.csv",function(file)
    file.copy(file.path(req(state())$dir,"corrections.csv"),file))
  current <- reactive({req(input$view %in% names(state()$tabs));state()$tabs[[input$view]]})
  output$table <- DT::renderDT(current(),rownames=FALSE,escape=TRUE,options=list(scrollX=TRUE,pageLength=10))
  output$csv <- downloadHandler(function() paste0("3DA-",input$view,".csv"),function(file){
    d <- current()
    if(input$view %in% c("Wide","Catch")) d[] <- lapply(d,function(z) sub("^([[:space:]]*(?:[=+@]|-(?![0-9.]+$)))","'\\1",z,perl=TRUE))
    write.csv(d,file,row.names=FALSE,na="",fileEncoding="UTF-8")
  })
  output$bundle <- downloadHandler("3DA-report.zip",function(file){
    dir <- req(state())$dir
    zip::zipr(file, list.files(dir, recursive=TRUE), root=dir, mode="mirror")
  })
}
shinyApp(ui,server)

