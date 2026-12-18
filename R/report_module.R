# M6.4b.1: independent document downloads with browser-side progress.
report_filename <- function(type, series_id=NULL, stamp=Sys.time()) {
  labels <- c(executive="Executive",portfolio="Portfolio",series="Series",archive="Archive")
  if (length(type)!=1L || is.na(type) || !type %in% names(labels)) stop("Unsupported report.")
  part <- ""
  if (type=="series") {
    if (length(series_id)!=1L || is.na(series_id) || !nzchar(series_id)) stop("Select a series.")
    safe <- substr(gsub("[^A-Za-z0-9_-]","_",series_id),1L,80L)
    part <- paste0("_",safe)
  }
  paste0("RQM_",unname(labels[type]),part,"_",format(stamp,"%Y%m%d_%H%M%S"),".html")
}

# Browser fetch keeps the loader visible even while synchronous Quarto blocks R.
# The completion message confirms receipt, not a successful save to disk.
report_download_script <- function() shiny::tags$script(shiny::HTML('
(function(){
  if(window.rqmReportDownloadInstalled) return;
  window.rqmReportDownloadInstalled=true;
  let busy=false;
  let generation=0;
  function clearStatus(root){
    if(!root) return;
    generation++;
    const status=root.querySelector(".rqm-report-status");
    if(status){status.textContent="";status.className="rqm-report-status";}
  }
  // Shiny input events also cover Selectize changes.
  $(document).on("shiny:inputchanged",function(e){
    if(e.name==="reports-product" || e.name==="reports-series" || e.name==="reports-include_diagnostics" || e.name==="reports-archive_mode" || e.name==="reports-archive_measures")
      clearStatus(document.querySelector(".rqm-report-root"));
  });
  Shiny.addCustomMessageHandler("rqm-report-reset",function(id){
    const node=document.getElementById(id);
    if(node) clearStatus(node.closest(".rqm-report-root"));
  });
  document.addEventListener("click",async function(e){
    const link=e.target.closest && e.target.closest("a.rqm-report-download");
    if(!link) return;
    e.preventDefault();
    e.stopImmediatePropagation();
    if(busy || !link.getAttribute("href") || link.getAttribute("href")==="#") return;
    const url=new URL(link.href,window.location.href);
    if(url.origin!==window.location.origin) return;
    const root=link.closest(".rqm-report-root");
    if(!root) return;
    const overlay=root.querySelector(".rqm-report-overlay");
    const status=root.querySelector(".rqm-report-status");
    busy=true;
    overlay.hidden=false;
    overlay.focus();
    clearStatus(root);
    const token=generation;
    const heading=root.querySelector(".rqm-report-dialog h3");
    const selected=root.querySelector("input[type=radio]:checked");
    const labels={executive:"Executive Summary",portfolio:"Portfolio Technical Report",series:"Selected Series Technical Report",archive:"Interactive Revision Analysis Archive"};
    const title=selected && labels[selected.value] || "Report";
    heading.textContent="Generating "+title;
    link.setAttribute("aria-disabled","true");
    try {
      const response=await fetch(url.href,{credentials:"same-origin",cache:"no-store"});
      const disposition=response.headers.get("content-disposition") || "";
      if(!response.ok || !/attachment/i.test(disposition)) throw new Error("Download unavailable");
      const blob=await response.blob();
      if(!blob.size) throw new Error("Empty report");
      const match=disposition.match(/filename="([^"]+)"/i) || disposition.match(/filename=([^;]+)/i);
      const candidate=match ? match[1].trim() : "RQM_Report.html";
      const name=/^[A-Za-z0-9_-]+[.]html$/.test(candidate) ? candidate : "RQM_Report.html";
      const objectUrl=URL.createObjectURL(blob);
      const a=document.createElement("a");
      a.href=objectUrl; a.download=name;
      document.body.appendChild(a); a.click(); a.remove();
      setTimeout(function(){URL.revokeObjectURL(objectUrl);},60000);
      if(token===generation){
        status.textContent=title+" generated successfully: "+name+". The file has been handed to your browser for download.";
        status.className="rqm-report-status text-success";
      }
    } catch(err) {
      if(token===generation){
        status.textContent=title+": generation or transfer failed. Please try again.";
        status.className="rqm-report-status text-danger";
      }
    } finally {
      overlay.hidden=true;
      link.removeAttribute("aria-disabled");
      busy=false;
      if(link.isConnected) link.focus();
    }
  },true);
})();
'))
reports_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::div(class="rqm-section rqm-report-root",
    report_download_script(),
    shiny::tags$style(shiny::HTML(".rqm-report-root h2,.rqm-report-root h3{color:#173b56}.rqm-report-root .rqm-report-context{background:#f7fafc;border:1px solid #dce5ec;border-radius:9px;padding:16px;margin:16px 0 22px}.rqm-report-root .rqm-report-cards{display:grid;grid-template-columns:repeat(auto-fit,minmax(180px,1fr));gap:12px}.rqm-report-root .rqm-report-card{background:white;border:1px solid #dce5ec;border-top:3px solid #087f8c;border-radius:6px;padding:12px 15px}.rqm-report-root .rqm-report-label{font-size:12px;font-weight:600;color:#536779}.rqm-report-root .rqm-report-value{font-size:19px;font-weight:650;color:#173b56;overflow-wrap:anywhere}.rqm-report-root .rqm-report-options .radio{margin:7px 0}.rqm-report-root .rqm-report-options .radio label{display:block;padding:10px 12px 10px 32px;border:1px solid #dce5ec;border-radius:6px;cursor:pointer;color:#173b56}.rqm-report-root .rqm-report-options .radio label:has(input:checked){background:#eaf4f5;border-color:#087f8c;font-weight:600}.rqm-report-root .rqm-report-download{background:#087f8c!important;border:1px solid #087f8c!important;color:white!important;font-weight:600;padding:10px 16px;border-radius:6px;margin:8px 0}.rqm-report-root .rqm-report-download:hover{background:#06636d!important;border-color:#06636d!important}.rqm-report-root .rqm-report-download:focus-visible{outline:3px solid #91c6cc;outline-offset:3px}.rqm-report-root .rqm-report-download[aria-disabled=true]{opacity:.65;pointer-events:none}.rqm-report-root .rqm-report-status:not(:empty){padding:10px 14px;border-left:3px solid currentColor;background:#f7fafc;border-radius:4px}")),
    shiny::tags$style(shiny::HTML(".rqm-report-overlay[hidden]{display:none!important}.rqm-report-overlay{position:fixed;inset:0;z-index:11000;background:rgba(20,40,60,.35);display:flex;align-items:center;justify-content:center}.rqm-report-dialog{background:white;border-radius:10px;padding:24px;max-width:460px;margin:16px;box-shadow:0 8px 32px #0003}.rqm-report-spinner{width:30px;height:30px;border:4px solid #dce5ec;border-top-color:#087f8c;border-radius:50%;animation:rqm-report-spin .8s linear infinite;margin-bottom:12px}@keyframes rqm-report-spin{to{transform:rotate(360deg)}}@media(prefers-reduced-motion:reduce){.rqm-report-spinner{animation:none}}.rqm-report-status{margin-top:12px}")),
    shiny::div(class="rqm-report-overlay",hidden="hidden",tabindex="-1",role="status",`aria-live`="polite",
      shiny::div(class="rqm-report-dialog",shiny::div(class="rqm-report-spinner",`aria-hidden`="true"),
        shiny::h3("Generating report"),shiny::p("Preparing analysis results and rendering the HTML document. Please wait."))),
    shiny::h2("Reports & Export"),
    shiny::p(class="rqm-muted","Create independent HTML products from the active revision analysis."),
    shiny::uiOutput(ns("content")),
    shiny::div(class="rqm-report-status",role="status",`aria-live`="polite"))
}

reports_server <- function(id, active, cache = function() list()) {
  shiny::moduleServer(id,function(input,output,session) {
    ns <- session$ns
    # Each session owns a private render root; never scan or delete other sessions.
    work_root <- tempfile("rqm-session-")
    session$onSessionEnded(function() {
      if (dir.exists(work_root) &&
          (unlink(work_root, recursive=TRUE, force=TRUE)!=0L || dir.exists(work_root)))
        warning("Session report cleanup incomplete.", call.=FALSE)
    })
    shiny::observeEvent(active(), {
      session$sendCustomMessage("rqm-report-reset", ns("content"))
    }, ignoreNULL=FALSE, ignoreInit=TRUE)
    available <- rqm_report_available
    output$content <- shiny::renderUI({
      a <- active()
      if (is.null(a) || !identical(a$status,"ready"))
        return(shiny::div(class="rqm-empty","No active analysis. Upload both production exports and click Run Analysis first."))
      ids <- explorer_series_ids(a)
      groups <- unique(a$metrics[c("frequency","window_start","window_end","requested_n")])
      component <- csv_component_display(a$provenance)
      card <- function(label,value,detail=NULL) shiny::div(class="rqm-report-card",
        shiny::div(class="rqm-report-label",label),
        shiny::div(class="rqm-report-value",value),
        if(!is.null(detail)) shiny::div(class="rqm-muted",detail))
      window_label <- if(nrow(groups)==1L) paste(groups$requested_n[1],
        if(groups$frequency[1]==12) "months" else if(groups$frequency[1]==4) "quarters" else "periods") else
        paste(nrow(groups),"groups")
      shiny::tagList(
        shiny::div(class="rqm-report-context",
          shiny::h3("Analysis context"),
          shiny::div(class="rqm-report-cards",
            card("Common analyzed series",length(ids)),
            card("Monitoring window",window_label,shiny::tagList(
              shiny::div(a$window_spec$mode),
              if(nrow(groups)==1L) shiny::div(paste(groups$window_start[1],"to",groups$window_end[1])))),
            card("Component",component)),
          if(nrow(groups)>1L) shiny::tags$details(style="margin-top:12px",
            shiny::tags$summary("Monitoring intervals by comparable group"),
            shiny::tags$ul(style="margin-top:6px;margin-bottom:0",lapply(seq_len(nrow(groups)),function(i) {
            g <- groups[i,,drop=FALSE]
            shiny::tags$li(paste(g$window_start,"to",g$window_end,"·",g$requested_n,
              if(g$frequency==12) "months" else if(g$frequency==4) "quarters" else "periods"))
          })))),
        shiny::fluidRow(
          shiny::column(5,
            shiny::div(class="rqm-report-options",shiny::radioButtons(ns("product"),"Report type",choices=c(
              "Executive Summary"="executive",
              "Portfolio Technical Report"="portfolio",
              "Selected Series Technical Report"="series",
              "Interactive Revision Analysis Archive"="archive"),selected="executive")),
            shiny::conditionalPanel(sprintf("input['%s'] === 'series'",ns("product")),
              shiny::selectizeInput(ns("series"),"Selected series",choices=ids)),
            shiny::conditionalPanel(sprintf("input['%s'] === 'series'",ns("product")),
              shiny::checkboxInput(ns("include_diagnostics"),"Include available executed diagnostics",value=FALSE)),
            shiny::conditionalPanel(sprintf("input['%s'] === 'archive'",ns("product")),
              shiny::radioButtons(ns("archive_mode"),"Diagnostic coverage",choices=c("No statistical diagnostics"="none","Previously executed diagnostics only"="cached","Run diagnostics for all analyzed series"="all"),selected="none"),
              shiny::conditionalPanel(sprintf("input['%s'] === 'all'",ns("archive_mode")),
                shiny::checkboxGroupInput(ns("archive_measures"),"Diagnostic measures",choices=c("Level"="level","Short-term growth"="short","Annual growth"="annual"),selected=c("level","short","annual")))),
            shiny::conditionalPanel(sprintf("input['%s'] === 'series' || input['%s'] === 'archive'",ns("product"),ns("product")),shiny::uiOutput(ns("diagnostic_count")))),
          shiny::column(7,shiny::div(class="rqm-section",
            shiny::uiOutput(ns("description")),
            shiny::p(shiny::strong("Output format: "), "Self-contained HTML"),
            shiny::p(class="rqm-note","Reports may contain confidential statistical information. Store and share according to institutional policies."),
            shiny::uiOutput(ns("download_control"))))))
    })
    output$diagnostic_count <- shiny::renderUI({
      shiny::req(active(),input$product)
      d <- cache()
      if(input$product=="series") d <- Filter(function(x) identical(x$series_id,input$series),d)
      if(input$product=="archive" && identical(input$archive_mode,"all")) {
        measures <- input$archive_measures
        return(shiny::p(class="rqm-muted",paste(length(explorer_series_ids(active()))*length(measures),
          "requested result sets. Matching complete cached results will be reused; remaining diagnostics will be run before rendering. New batch results are included in this archive only and are not added to the session cache.")))
      }
      if(input$product=="archive" && identical(input$archive_mode,"none"))
        return(shiny::p(class="rqm-muted","No diagnostics will be included."))
      shiny::p(class="rqm-muted",paste(length(d),"stored selected-series diagnostic result sets available.",
        "No new diagnostics will be run."))
    })
    output$download_control <- shiny::renderUI({
      shiny::req(active(),input$product)
      if (!available(input$product))
        return(shiny::p(class="rqm-note","Report rendering unavailable. Check Quarto CLI, required R packages and templates for this report."))
      if (identical(input$product,"series") &&
          !isTRUE(input$series %in% explorer_series_ids(active()))) return(NULL)
      if (identical(input$product,"archive") && identical(input$archive_mode,"all") && !length(input$archive_measures))
        return(shiny::p(class="rqm-note","Select at least one diagnostic measure."))
      shiny::tagList(shiny::downloadButton(ns("download"),"Generate & Download Report",class="rqm-report-download"),
        shiny::p(class="rqm-muted",if(input$product=="archive") "Archive generation may take longer for large portfolios. All analyzed series will be included." else "Rendering may take several seconds. Only the selected report is generated."))
    })
    output$download <- shiny::downloadHandler(
      filename=function() {
        type <- input$product
        if (!isTRUE(type %in% c("executive","portfolio","series","archive"))) stop("Unsupported report.")
        report_filename(type, if(type=="series") input$series else NULL)
      },
      contentType="text/html",
      content=function(file) {
        a <- shiny::isolate(active())
        type <- shiny::isolate(input$product)
        id <- shiny::isolate(input$series)
        d <- if(isTRUE(shiny::isolate(input$include_diagnostics))) shiny::isolate(cache()) else list()
        if (is.null(a) || !identical(a$status,"ready") || !available(type) ||
            !isTRUE(type %in% c("executive","portfolio","series","archive"))) stop("Report unavailable.")
        tryCatch({
          if (!dir.exists(work_root) && !dir.create(work_root, mode="0700"))
            stop("Could not create session report directory.", call.=FALSE)
          html <- if (type=="archive") {
            mode <- shiny::isolate(input$archive_mode)
            if (!isTRUE(mode %in% c("none","cached","all"))) stop("Invalid diagnostic coverage.")
            if (mode=="all") {
              # Batch results belong to this download only; cache is read-only here.
              batch <- run_portfolio_diagnostics(a, measures=shiny::isolate(input$archive_measures), cache=shiny::isolate(cache()))
              render_revision_archive(build_archive_data(a, diagnostics=batch$results,batch_coverage=batch$coverage), work_parent=work_root)
            } else {
              render_revision_archive(build_archive_data(a,diagnostics=if(mode=="cached") shiny::isolate(cache()) else list()), work_parent=work_root)
            }
          } else {
            report <- if (type=="series") build_series_report_with_cache(a,id,d) else
              build_report_data(a,"portfolio",if(type=="executive") "executive" else "technical")
            render_revision_report(report, work_parent=work_root)
          }
          on.exit({
            work <- dirname(html)
            if (unlink(work, recursive=TRUE, force=TRUE)!=0L || dir.exists(work))
              warning("Temporary report cleanup incomplete.", call.=FALSE)
          },add=TRUE)
          if (!file.copy(html,file,overwrite=TRUE)) stop("Could not copy report.")
        },error=function(e) {
          shiny::showNotification("Report could not be generated. Check the local reporting environment.",type="error")
          stop("Report generation failed.",call.=FALSE)
        })
      })
    output$description <- shiny::renderUI({
      shiny::req(active(),input$product)
      descriptions <- c(executive="Concise portfolio findings and review candidates for managers.",
        portfolio="Comparable-group rankings, coverage, indicators and charts for production experts.",
        series="Detailed vintage and revision evidence for one selected series.",
        archive="All analyzed series in one interactive HTML snapshot for retrospective review.")
      shiny::tagList(shiny::h3("Report contents"),shiny::p(unname(descriptions[input$product])))
    })
  })
}
