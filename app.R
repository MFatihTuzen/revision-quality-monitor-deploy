# Revision Quality Monitor — first functional M3 Shiny shell.
# Start from repository root: shiny::runApp(".", launch.browser = TRUE)
# Browser testing and Shiny-side retention are not yet release acceptance.
if (!requireNamespace("shiny", quietly = TRUE))
  stop("Install the shiny package before starting the application.")
if (!requireNamespace("DT", quietly = TRUE))
  stop("Install the DT package for the interactive portfolio table: install.packages('DT').")
if (!requireNamespace("plotly", quietly = TRUE))
  stop("Install plotly for interactive Series Explorer charts: install.packages('plotly').")
source("R/bootstrap.R")
for (f in c("diagnostics_native.R", "diagnostics_support.R", "diagnostics_runner.R", "portfolio_diagnostics.R", "diagnostics_findings.R", "diagnostics_panels.R", "diagnostics_module.R", "report_data.R", "report_render.R", "archive_data.R", "archive_render.R", "report_module.R"))
  source(file.path("R", f))
# HTTP request limit is larger than two permitted 25 MiB files plus form overhead.
# analyze_native_pair() enforces the per-file limit separately.
options(shiny.maxRequestSize = 60 * 1024^2)

ui <- shiny::navbarPage(
  title = "Revision Quality Monitor",
  id = "screen",
  header = shiny::tags$head(
    shiny::tags$style(shiny::HTML("
      body { background: #f8fafc; }
      /* Keep the primary navigation reachable across long Overview/Explorer
         pages. The Explorer picker sits directly below this 50px bar. */
      .navbar.navbar-default {
        position: sticky;
        top: 0;
        z-index: 1050;
        background: #ffffff;
        border-bottom: 1px solid #dfe8f1;
        box-shadow: 0 2px 8px rgba(25, 45, 69, 0.06);
      }
      .container-fluid { max-width: 1320px; }
      .well { background: white; border: 1px solid #e2e8f0; }
      .rqm-muted { color: #526174; font-size: 0.95em; }
      .rqm-stat { background: #fff; border: 1px solid #e2e8f0;
                  padding: 16px; border-radius: 8px; margin-bottom: 12px; }
      .rqm-stat strong { font-size: 1.4em; }
      .rqm-stat small { display: block; color: #526174; }
      .rqm-panel { max-width: 980px; margin: 24px auto; background: #fff;
                   border: 1px solid #e2e8f0; border-radius: 10px; padding: 24px; }
      .rqm-panel .table { width: 100%; }
      .rqm-actions { text-align: center; margin: 18px 0 12px; }
      .rqm-actions .btn { min-width: 190px; }
      .rqm-coverage-note { color: #526174; margin-bottom: 12px; }
      /* M3.2: presentation only. No change to the revision engine. */
      .rqm-overview { padding-top: 24px; padding-bottom: 48px; }
      .rqm-eyebrow { color: #426482; font-size: 12px; font-weight: 700;
                     text-transform: uppercase; letter-spacing: .09em; }
      .rqm-page-title { color: #162b44; font-size: 30px; font-weight: 750;
                        margin: 7px 0 6px; }
      .rqm-lead { color: #526174; margin-bottom: 22px; }
      .rqm-section { background: #fff; border: 1px solid #e1e8f0;
                     border-radius: 12px; padding: 22px; margin-bottom: 20px; }
      .rqm-section h3 { margin: 0 0 10px; font-size: 19px; color: #1c3048; }
      .rqm-context-grid { display: grid; grid-template-columns: repeat(2, minmax(0,1fr));
                          gap: 16px; }
      .rqm-context-label { display: block; color: #617084; font-size: 12px;
                           text-transform: uppercase; letter-spacing: .05em; margin-bottom: 5px; }
      .rqm-context-value { color: #1b2e44; font-size: 14px; overflow-wrap: anywhere; }
      .rqm-intervals { margin-top: 12px; color: #526174; font-size: 13px; }
      .rqm-stat { border-radius: 12px; border-color: #e1e8f0; padding: 19px; }
      .rqm-stat small { font-size: 13px; margin-bottom: 8px; }
      .rqm-stat strong { color: #182e48; font-size: 27px; font-weight: 750; }
      .rqm-stat .rqm-stat-help { display:block; color:#617084; font-size:12px; margin-top:8px; }
      .rqm-definition { color: #43566d; line-height: 1.55; margin: 8px 0 14px; }
      .rqm-definition code { color: #204e79; background: #eef4f9; }
      .rqm-note { padding: 12px 14px; border-left: 3px solid #8ca6bd;
                   background: #f5f8fb; color: #42556b; font-size: 13px;
                   border-radius: 4px; margin-bottom: 14px; }
      .rqm-section .table { width: 100%; }
      .rqm-section .table th { background: #f2f6fa; color: #38506a;
                               font-size: 12px; border-bottom: 1px solid #d7e0e9; }
      .rqm-section .table td { vertical-align: middle; font-size: 13px; }
      .rqm-overview .dataTables_wrapper { width: 100%; margin-top: 12px; }
      .rqm-overview .dataTables_wrapper .dataTables_filter input {
        border: 1px solid #cbd5e1; border-radius: 7px; padding: 6px 10px;
      }
      .rqm-overview .dataTables_wrapper .dataTables_length select {
        border: 1px solid #cbd5e1; border-radius: 7px; padding: 5px;
      }
      .rqm-overview table.dataTable { width: 100% !important; table-layout: auto; }
      .rqm-overview .rqm-table-scroll { width: 100%; overflow-x: auto; }
      .rqm-overview table.dataTable th, .rqm-overview table.dataTable td {
        max-width: 260px; overflow: hidden; text-overflow: ellipsis;
      }
      .rqm-overview table.dataTable thead th { white-space: nowrap; }
      .rqm-overview table.dataTable tbody td { white-space: nowrap; }
      .rqm-metric-info { color: #2e648a; cursor: help; font-weight: 600;
                         text-decoration: underline dotted; text-underline-offset: 3px; }
      .rqm-glossary { margin: 14px 0 18px; color: #42556b; }
      /* Shared native disclosure affordance across application sections. */
      details[class*='rqm-'] > summary {
        display:flex; align-items:center; gap:10px; cursor:pointer;
        list-style:none; border-radius:7px;
      }
      details[class*='rqm-'] > summary::-webkit-details-marker {display:none}
      details[class*='rqm-'] > summary::after {
        content:''; flex:0 0 9px; width:9px; height:9px;
        border-right:2px solid #47718f; border-bottom:2px solid #47718f;
        transform:rotate(-45deg); margin-left:auto; margin-right:5px;
        transition:transform .15s ease;
      }
      details[class*='rqm-'][open] > summary::after {transform:rotate(45deg)}
      details[class*='rqm-'] > summary:hover {background:#eef4f9}
      details[class*='rqm-'] > summary:focus-visible {outline:2px solid #226b9c;outline-offset:3px}
      @media(prefers-reduced-motion:reduce){details[class*='rqm-'] > summary::after{transition:none}}

      .rqm-glossary summary { cursor: pointer; font-weight: 600; padding: 7px 0; }
      .rqm-glossary-open { padding: 14px 18px; background: #f8fafc;
                           border: 1px solid #e3eaf2; border-radius: 9px; }
      .rqm-methodology .rqm-glossary-open { background: transparent;
        border: 0; padding: 0; margin: 16px 0 0; }
      .rqm-method-heading { display: flex; align-items: center; gap: 12px;
        padding: 14px 16px; margin: 28px 0 16px; border-radius: 9px;
        background: #eef4fa; border-left: 4px solid #376a98; }
      .rqm-method-heading:first-child { margin-top: 0; }
      .rqm-method-heading h4 { margin: 0; color: #193752;
        font-size: 19px; font-weight: 700; line-height: 1.35; }
      .rqm-method-step { flex: 0 0 auto; display: inline-flex;
        align-items: center; justify-content: center; width: 32px;
        height: 32px; border-radius: 50%; background: #245c87;
        color: white; font-size: 13px; font-weight: 700; }
      .rqm-methodology .rqm-glossary h5 { margin: 18px 0 8px;
        font-size: 15px; font-weight: 700; color: #203f5e; }
      .rqm-methodology .rqm-glossary p { line-height: 1.65; margin: 11px 0; }
      .rqm-equation { overflow-x: auto; padding: 12px 10px;
        margin: 12px 0 18px; text-align: center; background: #f7f9fc;
        border: 1px solid #e8eef5; border-radius: 8px; }
      .rqm-equation .MathJax_Display { margin: .35em 0 !important; }
      .rqm-glossary p { margin: 8px 0; }
      .rqm-glossary a { text-decoration: underline; }
      .rqm-table-help { color: #526174; font-size: 13px; line-height: 1.55; }
      .rqm-indicator-heading { display: flex; align-items: baseline; flex-wrap: wrap;
        gap: 12px; margin-bottom: 14px; }
      .rqm-indicator-heading h3 { margin: 0; }
      .rqm-indicator-grid { display: grid;
        grid-template-columns: repeat(3, minmax(0, 1fr)); gap: 12px; }
      .rqm-indicator-card { background: #f9fbfd; border: 1px solid #e1e8f0;
        border-radius: 10px; padding: 14px 15px; min-width: 0; }
      .rqm-indicator-name { font-size: 13px; color: #415976; font-weight: 650; }
      .rqm-indicator-value { font-size: 25px; color: #182e48;
        font-weight: 750; font-variant-numeric: tabular-nums; margin: 7px 0; }
      .rqm-indicator-meta { color: #526174; font-size: 12px; }
      .rqm-indicator-eligibility { font-size: 12px; color: #335d7e; margin: 7px 0; }
      .rqm-indicator-definition { font-size: 12px; color: #627388; line-height: 1.4; }
      /* Shared explanations are deliberately separated from the metric cards:
         do not visually attach a cross-metric caveat to the final card. */
      .rqm-indicator-guidance { margin: 18px 0 6px; padding: 13px 16px;
        background: #f5f8fc; border: 1px solid #dce7f1; border-radius: 9px; }
      .rqm-indicator-guidance-title { font-size: 13px; color: #244e71;
        font-weight: 700; margin-bottom: 5px; }
      .rqm-indicator-guidance p { font-size: 12px; color: #4b6379;
        line-height: 1.6; margin: 0; }
      .rqm-transition-explanation { margin: 14px 0 18px;
        padding: 12px 16px; border-left: 3px solid #91adc2;
        background: #f6f9fc; border-radius: 6px; color: #425d75;
        font-size: 12px; line-height: 1.7; }
      .rqm-transition-explanation strong { color: #274967; }
      .rqm-max-event { margin-top: 14px; padding: 12px 15px;
        border-left: 3px solid #087f8c; border-radius: 6px;
        background: #f3f8fa; color: #243d55; }
      .rqm-max-event-period { margin-left: 12px; }
      .rqm-event-actions { display: flex; flex-wrap: wrap; gap: 10px; margin-top: 10px; }
      .rqm-event-actions .btn { border: 1px solid #cbdae7; background: #fff;
        color: #235474; border-radius: 7px; font-weight: 600; }
      .rqm-event-actions .btn:hover { background: #edf5f9; }
      .rqm-transition-summary { display: grid; grid-template-columns: repeat(2,minmax(0,1fr));
        gap: 12px; margin: 18px 0 0; }
      .rqm-transition-card { background: #f8fafc; border: 1px solid #dce6f0;
        border-radius: 9px; padding: 12px 16px; }
      .rqm-transition-card h4 { margin: 0 0 10px; font-size: 14px; color: #213c57; }
      .rqm-transition-heading { display: flex; align-items: center; justify-content: space-between; gap: 8px; margin-bottom: 8px; }
      .rqm-transition-values { display: flex; flex-wrap: wrap; gap: 16px; }
      .rqm-transition-values span { color: #475d72; font-size: 12px; }
      .rqm-transition-values strong { display: block; color: #1a3b58; font-size: 19px; }
      .rqm-method-details > summary { font-size: 19px; font-weight: 650;
        color: #1c3048; cursor: pointer; }
      .rqm-method-details > summary:hover { color: #235474; }
      @media (max-width: 700px) { .rqm-transition-summary { grid-template-columns: 1fr; } }

      .rqm-event-details summary { cursor: pointer; color: #1b3855;
        font-size: 18px; font-weight: 650; }
      .rqm-event-details .dataTables_wrapper { margin-top: 14px; }

      @media (max-width: 900px) {
        .rqm-indicator-grid { grid-template-columns: repeat(2, minmax(0, 1fr)); }
      }
      @media (max-width: 560px) {
        .rqm-indicator-grid { grid-template-columns: 1fr; }
        .rqm-max-event-period { display: block; margin: 5px 0 0; }
      }
      .rqm-overview-explore { display: flex; flex-wrap: wrap; gap: 12px;
        align-items: center; margin: 14px 0 4px; }
      .rqm-overview-explore .btn { border-radius: 7px; }
      .rqm-explorer-intro { margin: 4px 0 18px; }
      .rqm-explorer-sticky { position: sticky; top: 52px; z-index: 1020;
        display: flex; align-items: end; flex-wrap: wrap; gap: 18px;
        padding: 12px 18px; margin-bottom: 14px; background: #ffffff;
        border: 1px solid #dbe5ef; border-radius: 12px;
        box-shadow: 0 3px 14px rgba(22,43,68,.06); }
      .rqm-explorer-picker { min-width: 230px; max-width: 330px; flex: 1 1 260px; }
      .rqm-explorer-picker .form-group { margin-bottom: 0; }
      .rqm-explorer-sticky .rqm-explorer-nav { margin: 0 0 2px; }
      .rqm-explorer-context { padding: 16px 20px; }
      .rqm-explorer-layoutbar { display: flex; justify-content: space-between;
        align-items: center; flex-wrap: wrap; gap: 12px; margin-bottom: 12px;
        padding: 6px 3px; }
      .rqm-explorer-layoutlabel { display: flex; align-items: center; gap: 14px;
        flex-wrap: wrap; }
      .rqm-explorer-layoutbar .form-group { margin: 0; }
      .rqm-explorer-layoutbar .radio-inline { margin: 0 12px 0 0; }
      .rqm-explorer-chart { margin-bottom: 14px; }
      .rqm-chart-series-id { color: #54728c; font-size: .9em;
        font-weight: 600; white-space: normal; overflow-wrap: anywhere; }

      .rqm-growth-controls { display: flex; align-items: flex-end; flex-wrap: wrap;
        column-gap: 32px; row-gap: 3px; padding: 10px 12px; margin: 12px 0 4px;
        background: #f7fafc; border: 1px solid #e4eaf1; border-radius: 8px; }
      .rqm-growth-controls .form-group { margin: 0; }
      .rqm-growth-controls .control-label { display: block; margin-bottom: 6px;
        color: #42556b; font-size: 12px; }
      .rqm-growth-controls .radio-inline { margin: 0 14px 4px 0; font-size: 13px; }

      .rqm-explorer-tabs > .nav-tabs { border-bottom: 1px solid #dae5ef; }
      .rqm-explorer-tabs > .tab-content { padding-top: 16px; }
      @media (max-width: 767px) {
        .rqm-explorer-sticky { top: 52px; gap: 8px; padding: 10px; }
        .rqm-explorer-picker { min-width: 170px; }
      }
      .rqm-explorer-nav { display: flex; align-items: center; flex-wrap: wrap;
                          gap: 12px; margin: 12px 0 20px; }
      .rqm-explorer-nav .btn { border: 1px solid #cad8e7; border-radius: 8px;
                              color: #215579; background: #fff; font-weight: 600; }
      .rqm-explorer-nav .btn:hover { background: #edf5f9; }
      .rqm-explorer-nav .btn:disabled { color: #8998a8; background: #f5f7f9; }
      .rqm-explorer-position { color: #566b80; font-size: 13px; }
      .rqm-empty { padding: 18px; background: #f5f8fb; border-radius: 8px;
                    color: #526174; }
      @media (max-width: 767px) {
        .rqm-context-grid { grid-template-columns: 1fr; }
        .rqm-page-title { font-size: 25px; }
        .rqm-section { padding: 16px; }
        .rqm-stat { margin-bottom: 10px; }
        .rqm-table-scroll { overflow-x: auto; }
      }
      /* Shared navigation and upload styling: understated blue/teal accents. */
      .navbar-default { background: #fff; border-color: #dde7f1; }
      .navbar-default .navbar-brand { color: #193752; font-weight: 700; }
      .navbar-default .navbar-nav > .active > a,
      .navbar-default .navbar-nav > .active > a:focus {
        background: #eaf2f9; color: #174e78; font-weight: 700;
        box-shadow: inset 0 -3px 0 #24779b;
      }
      /* Compact introductory hero — describes only current M3 capabilities. */
      .rqm-intro { position: relative; overflow: hidden;
        background: linear-gradient(115deg, #eaf3fc 0%, #f4f8fd 62%, #eaf7f5 100%);
        border: 1px solid #cedfea; border-radius: 14px;
        padding: 25px 28px; margin-bottom: 23px; }
      .rqm-intro::after { content: ''; position: absolute;
        width: 170px; height: 170px; border-radius: 50%;
        top: -100px; right: -45px; background: rgba(35, 138, 136, 0.10);
        pointer-events: none; }
      .rqm-intro-label { color: #245c87; text-transform: uppercase;
        font-size: 11px; letter-spacing: .10em; font-weight: 750;
        margin-bottom: 8px; }
      .rqm-intro h2 { color: #153555; font-size: 24px; font-weight: 750;
        line-height: 1.3; margin: 0 0 10px; }
      .rqm-intro p { color: #41586e; font-size: 14px; line-height: 1.6;
        max-width: 820px; margin: 0 0 16px; }
      .rqm-intro-tags { display: flex; flex-wrap: wrap; gap: 9px; }
      .rqm-intro-tag { display: inline-block; border: 1px solid #cddfea;
        border-radius: 999px; background: rgba(255, 255, 255, .80);
        padding: 6px 11px; color: #255473; font-size: 12px;
        font-weight: 600; }
      .rqm-upload .rqm-upload-heading { margin-bottom: 17px; }
      .rqm-upload .rqm-upload-heading .rqm-page-title { font-size: 25px; }
      .rqm-upload { padding-top: 24px; padding-bottom: 42px; }
      .rqm-upload .rqm-section { margin-bottom: 16px; }
      .rqm-upload .rqm-step-header { display: flex; align-items: center;
        gap: 11px; margin: 0 0 12px; }
      .rqm-upload .rqm-step-header h3 { margin: 0; }
      .rqm-step-number { display: inline-flex; align-items: center;
        justify-content: center; width: 30px; height: 30px; flex: 0 0 30px;
        border-radius: 50%; background: #245c87; color: #fff;
        font-weight: 700; font-size: 13px; }
      .rqm-file-card { border: 1px solid #dce7f1; background: #fafcfe;
        border-radius: 10px; padding: 16px; min-height: 142px; }
      .rqm-file-card.rqm-file-current { border-top: 3px solid #238a88; }
      .rqm-file-card.rqm-file-previous { border-top: 3px solid #477fb0; }
      .rqm-file-card .form-group { margin-bottom: 6px; }
      .rqm-file-card label { color: #233d58; font-weight: 700; }
      .rqm-file-card .rqm-file-help { color: #526174; font-size: 12px;
        margin: 8px 0 0; }
      .rqm-input-help { color: #53677d; font-size: 13px; line-height: 1.55; }
      .rqm-option-row { margin-top: 14px; }
      .rqm-import-settings { margin-top: 22px; padding-top: 18px; border-top: 1px solid #dce7f1; }
      .rqm-import-title { color: #233d58; font-size: 15px; font-weight: 700; margin: 0 0 4px; }
      .rqm-import-grid { display: grid; grid-template-columns: repeat(2,minmax(0,1fr)); gap: 12px; }
      .rqm-import-card { background: #f7f9fc; border: 1px solid #dce7f1; border-radius: 9px; padding: 14px 16px; min-width: 0; }
      .rqm-import-settings label { color: #233d58; font-weight: 600; }
      .rqm-import-settings .form-group { width: 100%; margin-bottom: 8px; }
      .rqm-import-settings .selectize-control { margin-bottom: 0; }
      .rqm-import-settings .selectize-input, .rqm-import-settings input.form-control { border-color: #c9d8e6; border-radius: 6px; box-shadow: none; }
      .rqm-import-settings .selectize-input.focus, .rqm-import-settings input.form-control:focus { border-color: #477fb0; box-shadow: 0 0 0 2px rgba(71,127,176,.16); }
      .rqm-import-help { color: #53677d; font-size: 12px; line-height: 1.5; margin: 0; }
      .rqm-import-profile { margin-top: 12px; padding: 10px 14px; border-left: 3px solid #477fb0; border-radius: 4px; background: #f1f5f9; color: #38506a; font-size: 13px; overflow-wrap: anywhere; }
      .rqm-import-mapping { margin-top: 12px; padding: 14px 16px; border: 1px solid #dce7f1; border-radius: 9px; background: #fff; }
      .rqm-import-mapping .rqm-import-title { margin-bottom: 10px; }
      .rqm-import-mapping .rqm-import-help { margin-top: 6px; }
      .rqm-import-settings .rqm-option-row { margin-top: 0; }
      @media (max-width: 767px) { .rqm-import-grid { grid-template-columns: 1fr; } }
      .rqm-upload .rqm-actions { margin: 18px 0 4px; text-align: left; }
      .rqm-upload .rqm-actions .btn-primary { background: #226b9c;
        border-color: #226b9c; border-radius: 8px; padding: 10px 24px;
        font-weight: 700; }
      .rqm-upload .rqm-actions .btn-primary:hover { background: #15537d; }
      .rqm-validation-state { padding: 11px 14px; border-radius: 8px;
        background: #f1f6fa; color: #27455f; margin-bottom: 14px;
        border-left: 3px solid #729fbd; line-height: 1.5; }
      .rqm-validation-state.rqm-ready { background: #ecf7f5;
        color: #1a605b; border-left-color: #238a88; }
      .rqm-validation-state.rqm-blocked { background: #fcf2f1;
        color: #803c35; border-left-color: #bc6558; }
      .rqm-message-group { padding: 13px 15px; border-radius: 8px;
        margin: 10px 0; background: #f8fafc; border: 1px solid #dce5ee; }
      .rqm-message-group h4 { margin: 0 0 8px; font-size: 14px;
        font-weight: 700; color: #244461; }
      .rqm-message-group ul { margin: 0; padding-left: 20px; line-height: 1.55; }
      .rqm-message-group li + li { margin-top: 5px; }
      .rqm-warning-group { background: #fff9ee; border-color: #f0dfb7; }
      .rqm-warning-group h4 { color: #806026; }
      .rqm-error-group { background: #fff5f4; border-color: #eacbc6; }
      .rqm-error-group h4 { color: #8a3e36; }
      .rqm-upload-coverage { display: grid;
        grid-template-columns: repeat(3, minmax(0, 1fr)); gap: 12px;
        margin: 14px 0; }
      .rqm-upload-coverage > div { padding: 13px 15px; background: #f7fafc;
        border: 1px solid #e1e9f0; border-radius: 9px; }
      .rqm-upload-coverage .rqm-cov-label { display: block; color: #526174;
        font-size: 12px; margin-bottom: 5px; }
      .rqm-upload-coverage .rqm-cov-value { display: block; font-weight: 750;
        font-size: 22px; color: #1d405e; font-variant-numeric: tabular-nums; }
      .rqm-window-heading { color: #204362; font-size: 15px;
        font-weight: 700; margin: 16px 0 7px; }
      @media (max-width: 767px) {
        .rqm-upload-coverage { grid-template-columns: 1fr; }
      }
      .rqm-upload .rqm-detail-table { max-width: 850px; overflow-x: auto; }
      .rqm-upload .rqm-detail-table .table th { color: #35506a; }
      .rqm-privacy-note { font-size: 12px; color: #637589; line-height: 1.5;
        padding: 8px 4px; }
      @media (max-width: 767px) {
        .rqm-file-card { margin-bottom: 12px; min-height: auto; }
        .rqm-upload .rqm-actions { text-align: center; }
      }
      /* Shiny 1.x notifications use .shiny-notification; do not rely on
         an unverified .shiny-notification-progress class. This app displays
         only the analysis progress notification at this point. */
      #shiny-notification-panel {
        position: fixed !important;
        top: 50% !important;
        left: 50% !important;
        right: auto !important;
        bottom: auto !important;
        transform: translate(-50%, -50%);
        width: min(580px, 92vw) !important;
        z-index: 1100 !important;
        opacity: 1 !important;
      }
      #shiny-notification-panel .shiny-notification {
        position: relative !important;
        display: block !important;
        box-sizing: border-box !important;
        width: 100% !important;
        min-height: 150px;
        margin: 0 !important;
        padding: 34px 30px 30px 118px !important;
        background: rgb(255, 255, 255) !important;
        opacity: 1 !important;
        color: #1f2937 !important;
        border: 1px solid #cad6e2 !important;
        border-radius: 14px !important;
        box-shadow: 0 18px 50px rgba(22, 39, 61, 0.24) !important;
        font-size: 16px !important;
        line-height: 1.5 !important;
        white-space: normal !important;
      }
      #shiny-notification-panel .shiny-notification::before {
        content: '';
        display: block;
        position: absolute;
        left: 38px;
        top: 42px;
        width: 52px;
        height: 52px;
        border: 5px solid #d9e6f4;
        border-top-color: #2563a6;
        border-radius: 50%;
        animation: rqm-spin 0.85s linear infinite;
      }
      #shiny-notification-panel .progress-text,
      #shiny-notification-panel .progress-message,
      #shiny-notification-panel .progress-detail {
        display: block !important;
        width: 100%;
        max-width: 100%;
        white-space: normal !important;
        float: none !important;
      }
      #shiny-notification-panel .progress-message {
        color: #172b4d !important;
        font-size: 21px !important;
        font-weight: 700 !important;
        line-height: 1.3 !important;
        margin-bottom: 12px !important;
      }
      #shiny-notification-panel .progress-detail {
        color: #56657a !important;
        font-size: 15px !important;
        line-height: 1.5 !important;
      }
      #shiny-notification-panel .progress {
        display: none !important;
      }
      @keyframes rqm-spin { to { transform: rotate(360deg); } }
      @media (prefers-reduced-motion: reduce) {
        #shiny-notification-panel .shiny-notification::before {
          animation: none;
          border-color: #d9e6f4;
          border-top-color: #2563a6;
        }
      }
      @media (max-width: 520px) {
        #shiny-notification-panel .shiny-notification {
          padding: 100px 24px 24px !important;
          text-align: center;
        }
        #shiny-notification-panel .shiny-notification::before {
          left: calc(50% - 26px);
          top: 24px;
        }
      }
    "))
  ),
  shiny::tabPanel("Upload & Validation", value = "Upload",
    shiny::fluidPage(class = "rqm-upload",
      shiny::div(class = "rqm-intro",
        shiny::div(class = "rqm-intro-label", "Revision Quality Monitor"),
        shiny::h2("Understand revisions. Identify what needs attention."),
        shiny::p(
          "An operational framework for examining revisions in official time series.",
          " Compare two JDemetra+ production outputs, assess level and growth",
          " revisions, and identify series for expert review.",
          " Large revisions are signals for investigation, not automatic evidence of poor quality."),
        shiny::div(class = "rqm-intro-tags",
          shiny::span(class = "rqm-intro-tag", "Compare two vintages"),
          shiny::span(class = "rqm-intro-tag", "Review portfolio indicators"))),
      shiny::div(class = "rqm-upload-heading",
        shiny::div(class = "rqm-eyebrow", "Start a revision comparison"),
        shiny::h2(class = "rqm-page-title", "Upload & Validation"),
        shiny::p(class = "rqm-muted",
          "Upload JDemetra+, publication or compatible wide-table exports. Automatic identification is the default.")),
      shiny::div(class = "rqm-section",
        shiny::div(class = "rqm-step-header",
          shiny::span(class = "rqm-step-number", "01"),
          shiny::h3("Select production exports")),
        shiny::p(class = "rqm-input-help",
          "Upload Previous (earlier production result) and Current (newer production result).",
          " Use two compatible Excel workbooks or two CSV exports. Mixed Excel/CSV pairs are not supported."),
        shiny::fluidRow(
          shiny::column(6,
            shiny::div(class = "rqm-file-card rqm-file-previous",
              shiny::fileInput("previous_file", "Previous export",
                accept = c(".xlsx", ".xls", ".csv")),
              shiny::p(class = "rqm-file-help",
                "Earlier production result. Its filename need not contain a release date."))),
          shiny::column(6,
            shiny::div(class = "rqm-file-card rqm-file-current",
              shiny::fileInput("current_file", "Current export",
                accept = c(".xlsx", ".xls", ".csv")),
              shiny::p(class = "rqm-file-help",
                "Newer production result. Revision direction is Current − Previous.")))),
        shiny::div(class = "rqm-import-settings",
          shiny::h4(class = "rqm-import-title", "Input settings"),
          shiny::p(class = "rqm-input-help",
            "Keep the automatic defaults for recognized exports, or configure the inputs explicitly."),
          shiny::div(class = "rqm-import-grid",
            shiny::div(class = "rqm-import-card",
              shiny::selectInput("component_mode", "Component identification",
                choices = c("Automatic (default)" = "automatic", "Manual selection" = "manual"),
                selected = "automatic", width = "100%"),
              shiny::p(class = "rqm-import-help",
                "Identifies what the values represent, such as SA, calendar adjusted or original.")),
            shiny::div(class = "rqm-import-card",
              shiny::selectInput("frequency_selection", "Frequency",
                choices = c("Automatic (default)" = "auto", "Monthly (12)" = "12", "Quarterly (4)" = "4"),
                selected = "auto", width = "100%"),
              shiny::p(class = "rqm-import-help",
                "Identifies the time interval. A manual selection must match the source periods."))),
          shiny::uiOutput("detected_profile"),
          shiny::div(class = "rqm-option-row", shiny::uiOutput("component_selector")),
          shiny::conditionalPanel(condition = "input.component_mode == 'manual'",
            shiny::div(class = "rqm-import-mapping",
              shiny::h4(class = "rqm-import-title", "Manual mapping"),
              shiny::uiOutput("manual_sheet_selector"),
              shiny::div(class = "rqm-import-grid",
                shiny::selectInput("manual_component", "Statistical component",
                  choices = c("Choose component" = "", "Seasonally adjusted (SA)" = "sa",
                    "Calendar adjusted (YCAL)" = "ycal", "Original / Unadjusted" = "y",
                    "Trend" = "t", "Other / Custom" = "other", "Unknown" = "unknown"),
                  selected = "", width = "100%"),
                shiny::conditionalPanel(condition = "input.manual_component == 'other'",
                  shiny::textInput("custom_component", "Custom component name", value = "",
                    placeholder = "Enter a descriptive component name", width = "100%"))),
              shiny::p(class = "rqm-import-help",
                "Manual component identity is user-declared, not independently verified. Confirm both vintages represent the same statistical quantity."))))),
      shiny::div(class = "rqm-section",
        shiny::div(class = "rqm-step-header",
          shiny::span(class = "rqm-step-number", "02"),
          shiny::h3("Choose monitoring coverage")),
        shiny::p(class = "rqm-input-help",
          "This setting determines which common calendar periods are assessed.",
          " Full-history revisions are still constructed by the analysis engine."),
        shiny::fluidRow(
          shiny::column(4, shiny::selectInput("monitor_window", "Monitoring window",
            choices = c("Default (36 months / 12 quarters)" = "Default",
                        "Full common history" = "Full",
                        "Custom" = "Custom"), selected = "Default")),
          shiny::column(4, shiny::conditionalPanel(
            condition = "input.monitor_window == 'Custom'",
            shiny::numericInput("custom_k", "Number of periods",
              value = 36, min = 1, step = 1))))),
      shiny::div(class = "rqm-section",
        shiny::div(class = "rqm-step-header",
          shiny::span(class = "rqm-step-number", "03"),
          shiny::h3("Run analysis & review validation")),
        shiny::p(class = "rqm-input-help",
          "Parsing, component checks and revision calculations run only when you click Run Analysis.",
          " Any blocking issues or coverage warnings will be shown below."),
        shiny::div(class = "rqm-actions",
          shiny::actionButton("run_analysis", "Run Analysis", class = "btn-primary")),
        shiny::uiOutput("validation_messages"),
        shiny::uiOutput("validation_coverage"),
        shiny::uiOutput("window_summary"),
        shiny::tags$details(class = "rqm-upload-details",
          shiny::tags$summary("Full input and validation details"),
          shiny::div(class = "rqm-detail-table",
            shiny::tableOutput("validation_summary")))),
      shiny::p(class = "rqm-privacy-note",
        "Uploads are processed in this Shiny session. Temporary files are scheduled for",
        " session-end cleanup; crash recovery and public-host retention guarantees",
        " have not been validated.")
    )
  ),
  shiny::tabPanel("Overview", value = "Overview",
    shiny::fluidPage(class = "rqm-overview",
      shiny::div(class = "rqm-eyebrow", "Operational revision monitoring"),
      shiny::h2(class = "rqm-page-title", "Portfolio Overview"),
      shiny::p(class = "rqm-lead",
        "Compare production vintages, review eligible samples and identify series for expert inspection."),
      shiny::div(class = "rqm-section",
        shiny::h3("Comparison context"),
        shiny::uiOutput("overview_context")),
      shiny::conditionalPanel(condition = "output.analysis_ready == 'ready'",
        shiny::uiOutput("overview_counts"),
        shiny::div(class = "rqm-section",
        shiny::h3("Revision Indicators — Portfolio Comparison"),
        shiny::p(class = "rqm-muted",
          "Compare series across three revision measures. Sort any metric column to identify larger revisions; these are review candidates, not automatic quality ratings."),
        shiny::uiOutput("overview_group_selector"),
        shiny::p(class = "rqm-table-help",
          shiny::strong("RMAR (%)"), " measures relative level revisions; ",
          shiny::strong("Short MAGR (pp)"), " measures M/M or Q/Q growth revisions; ",
          shiny::strong("Annual MAGR (pp)"), " measures Y/Y growth revisions."),
        shiny::p(class = "rqm-table-help",
          "Search by series ID, sort by column heading or change the page size.",
          " Blank cells are unavailable for complete-sample ranking, not zero revisions."),
        shiny::div(class = "rqm-table-scroll", DT::DTOutput("overview_portfolio_table")),
        shiny::div(class = "rqm-overview-explore",
          shiny::actionButton("overview_explore", "Explore selected series",
            icon = shiny::icon("arrow-right"), class = "btn-primary"),
          shiny::span(class = "rqm-muted",
            "Select a table row, then open it in Series Explorer.",
            " The current filter and sort order are retained.")),
        shiny::uiOutput("ranking_notice"),
        shiny::uiOutput("growth_eligibility_explanation")),
      shiny::div(class = "rqm-section",
        shiny::h3("Coverage & Ranking Eligibility"),
        shiny::p(class = "rqm-muted",
          "Distinguish genuinely incomplete level comparisons from growth measures that cannot meet full-window ranking requirements."),
        shiny::uiOutput("coverage_notice"),
        shiny::uiOutput("coverage_details"))
      ),
      shiny::tags$details(class = "rqm-section rqm-methodology rqm-method-details",
        shiny::tags$summary("Methodology & Indicator Definitions"),
        shiny::p(class = "rqm-muted",
          "Definitions, formulas, eligibility rules and sources for interpreting the portfolio table."),
        shiny::div(class = "rqm-glossary rqm-glossary-open",
          shiny::div(class = "rqm-method-heading",
            shiny::span(class = "rqm-method-step", "01"),
            shiny::h4("Level revisions — RMAR")),
          shiny::p("For eligible observation periods ", shiny::tags$code("E"),
            ", a level revision is Current minus Previous:"),
          shiny::withMathJax(shiny::div(class = "rqm-equation",
            shiny::HTML("\\[R_t^L = Y_t^{(Current)} - Y_t^{(Previous)}\\]"))),
          shiny::h5("Relative mean absolute level revision (%)"),
          shiny::withMathJax(shiny::div(class = "rqm-equation",
            shiny::HTML("\\[\\mathrm{RMAR}(\\%) = 100\\,\\frac{\\sum_{t\\in E}|R_t^L|}{\\sum_{t\\in E}|Y_t^{(Current)}|}\\]"))),
          shiny::p("Ratio of sums on the same eligible periods, not an average",
            " of observation-by-observation percentage revisions.",
            " The denominator must be valid and nonzero."),
          shiny::p("For example, an RMAR of 0.5% means that the sum of absolute revisions",
            " is 0.5% of the sum of absolute Current values over the eligible periods."),
          shiny::div(class = "rqm-method-heading",
            shiny::span(class = "rqm-method-step", "02"),
            shiny::h4("Growth revisions — MAGR")),
          shiny::p("Growth revisions measure changes in published growth rates, not level values."),
          shiny::withMathJax(shiny::div(class = "rqm-equation",
            shiny::HTML("\\[g_{t,h}^{(v)} = 100\\left(\\frac{Y_t^{(v)}}{Y_{t-h}^{(v)}}-1\\right)\\]"))),
          shiny::withMathJax(shiny::div(class = "rqm-equation",
            shiny::HTML("\\[\\mathrm{MAGR}_h = \\frac{1}{n_h}\\sum_{t\\in E_h}\\left|g_{t,h}^{(Current)}-g_{t,h}^{(Previous)}\\right|\\]"))),
          shiny::p("Here, v denotes the vintage (Previous or Current), t the observation period,",
            " h the calendar lag, E_h the set of eligible paired growth periods and n_h its size.",
            " MAGR is expressed in percentage points (pp), not percentages."),
          shiny::p(shiny::strong("Short-term MAGR: "),
            "h = 1 month (M/M) or 1 quarter (Q/Q)."),
          shiny::p(shiny::strong("Annual MAGR: "),
            "h = 12 months or 4 quarters (Y/Y).",
            " Growth is calculated within each vintage before differencing."),
          shiny::div(class = "rqm-method-heading",
            shiny::span(class = "rqm-method-step", "03"),
            shiny::h4("Growth direction indicators")),
          shiny::p(shiny::strong("Sign change: "),
            "A difference between signs of Previous and Current growth for the same period; zero transitions count."),
          shiny::p(shiny::strong("Strict reversal: "),
            "The growth rate switches between strictly positive and strictly negative; zero transitions do not count."),
          shiny::p(shiny::strong("Sign change rate: "),
            "100 × sign changes divided by eligible paired growth comparisons. No valid pairs means unavailable, not zero."),
          shiny::p("These are descriptive revision events, not automatic judgements of quality."),
          shiny::div(class = "rqm-method-heading",
            shiny::span(class = "rqm-method-step", "04"),
            shiny::h4("Sample rules & sources")),
          shiny::p(shiny::strong("Ranking eligibility: "),
            "Each metric requires its complete requested calendar sample and valid denominators.",
            " Blank means not ranking-eligible; it is not a zero revision.",
            " Entirely unavailable series remain in Coverage exceptions."),
          shiny::p(shiny::strong("Interpretation: "),
            "Consider series characteristics, revision policy, data availability and the production process.",
            " Larger revisions do not necessarily imply lower statistical quality."),
          shiny::p("Methodological sources: ",
            shiny::tags$a(href = "https://one.oecd.org/document/SDD/CSSP/WPNA%282018%292/En/pdf",
              target = "_blank", rel = "noopener noreferrer",
              "OECD revision indicators (2018)"), "; ",
            shiny::tags$a(href = "https://ec.europa.eu/eurostat/web/products-manuals-and-guidelines/w/ks-gq-24-012",
              target = "_blank", rel = "noopener noreferrer",
              "ESS Guidelines on Seasonal Adjustment (2024)"),
            ". Applying RMAR to SA levels and using MAGR as a display label",
            " are project applications, not claims of new statistical tests."))
      )
    )
  ),
  shiny::tabPanel("Series Explorer", value = "Explorer",
    shiny::fluidPage(class = "rqm-overview rqm-explorer",
      shiny::div(class = "rqm-explorer-intro",
        shiny::div(class = "rqm-eyebrow", "SERIES ANALYSIS"),
        shiny::h2(class = "rqm-page-title", "Series Explorer"),
        shiny::p(class = "rqm-lead",
          "Inspect production vintages and their revisions. Missing observations are not zero revisions.")),
      shiny::div(class = "rqm-explorer-sticky",
        shiny::div(class = "rqm-explorer-picker", shiny::uiOutput("explorer_series_ui")),
        shiny::uiOutput("explorer_navigation")),
      shiny::div(class = "rqm-section rqm-explorer-context",
        shiny::uiOutput("explorer_context")),
      shiny::conditionalPanel(condition = "output.analysis_ready == 'ready'",
        shiny::div(class = "rqm-section rqm-explorer-indicators",
          shiny::div(class = "rqm-indicator-heading",
            shiny::h3("Revision Indicators"),
            shiny::span(class = "rqm-muted",
              "Descriptive indicators over the selected monitoring window")),
          shiny::uiOutput("explorer_indicators"),
          shiny::uiOutput("explorer_transition_summary"),
          shiny::uiOutput("explorer_max_event"),
          shiny::div(class = "rqm-event-actions",
            shiny::actionButton("explorer_focus_max", "Focus on MaxAR period",
              icon = shiny::icon("crosshairs")),
            shiny::actionButton("explorer_reset_focus", "Reset chart range",
              icon = shiny::icon("arrows-alt-h")))),

        shiny::div(class = "rqm-explorer-layoutbar",
          shiny::div(class = "rqm-explorer-layoutlabel",
            shiny::strong("Chart layout"),
            shiny::span(class = "rqm-muted", "Views share the same analysis; layout does not change statistics.")),
          shiny::radioButtons("explorer_layout", NULL,
            choices = c("Tabbed", "Stacked"), selected = "Tabbed", inline = TRUE)),
        shiny::uiOutput("explorer_chart_layout"),
        shiny::tags$details(class = "rqm-section rqm-event-details",
          shiny::tags$summary("Revision Events · observation-level table"),
          shiny::p(class = "rqm-table-help",
            "Previous and Current values and signed revisions are shown in source units.",
            " Growth rates use percent; growth revisions use percentage points.",
            " Blank cells mean unavailable, never zero."),
          shiny::div(class = "rqm-event-actions",
            shiny::downloadButton("explorer_events_download", "Download events CSV",
              icon = shiny::icon("download"))),
          DT::DTOutput("explorer_events_table"))))),
  shiny::tabPanel("Statistical Diagnostics", value = "Diagnostics",
    shiny::fluidPage(diagnostics_ui("diagnostics"))),
  shiny::tabPanel("Reports & Export", value = "Reports",
    shiny::fluidPage(reports_ui("reports")))
)

server <- function(input, output, session) {
  active <- shiny::reactiveVal(NULL)
  diagnostics_handoff <- shiny::reactiveVal(NULL)
  diagnostic_cache <- shiny::reactiveVal(list())
  selected_diagnostics <- diagnostics_server("diagnostics", active, diagnostics_handoff, cache = diagnostic_cache)
  reports_server("reports", active, cache = diagnostic_cache)
  # Keep inactive Overview free of empty result sections, without changing
  # the server-side active() gating that clears stale metric values.
  output$analysis_ready <- shiny::renderText({
    if (is.null(active())) "inactive" else "ready"
  })
  shiny::outputOptions(output, "analysis_ready", suspendWhenHidden = FALSE)
  # A session-local snapshot of the selected Overview table ordering.
  # Cleared on input/analysis changes; not persisted across sessions.
  explorer_handoff <- shiny::reactiveVal(NULL)
  # M4.1 uses the M3 session-local analysis object, never reruns construction.
  output$explorer_series_ui <- shiny::renderUI({
    a <- active()
    if (is.null(a)) return(shiny::div(class = "rqm-empty",
      "No active analysis. Upload both production exports and click Run Analysis first."))
    ids <- explorer_series_ids(a)
    if (!length(ids)) return(shiny::div(class = "rqm-empty",
      "No common series available for exploration."))
    handoff <- explorer_handoff()
    choices <- if (!is.null(handoff) && length(handoff$ordered_ids) &&
      all(handoff$ordered_ids %in% ids)) handoff$ordered_ids else ids
    selected <- if (!is.null(handoff) && handoff$series_id %in% choices)
      handoff$series_id else shiny::isolate(input$explorer_series)
    if (is.null(selected) || !(selected %in% choices)) selected <- choices[[1L]]
    shiny::selectizeInput("explorer_series", "Find a series by ID",
      choices = choices, selected = selected,
      options = list(placeholder = "Search series ID"))
  })
  explorer_selection <- shiny::reactive({
    a <- active()
    if (is.null(a)) return(NULL)
    ids <- explorer_series_ids(a)
    if (!length(ids)) return(NULL)
    selected <- input$explorer_series
    handoff <- explorer_handoff()
    # Immediately use the newly requested series while the selector updates;
    # otherwise the old input can briefly be outside the review list.
    if (!is.null(handoff) && (length(selected) != 1L ||
        is.na(selected) || !selected %in% handoff$ordered_ids))
      return(handoff$series_id)
    if (length(selected) != 1L || is.na(selected) || !(selected %in% ids))
      return(ids[[1L]])
    selected
  })
  # M4 navigation starts from the All series list. A ranked/filter list can
  # replace this list when Overview drill-down is implemented, without changing
  # the neighbor logic.
  explorer_navigation_ids <- shiny::reactive({
    ids <- explorer_series_ids(active())
    handoff <- explorer_handoff()
    if (is.null(handoff)) return(ids)
    ordered <- handoff$ordered_ids
    if (!length(ordered) || anyNA(ordered) ||
        anyDuplicated(ordered) || !all(ordered %in% ids)) return(ids)
    ordered
  })
  output$explorer_navigation <- shiny::renderUI({
    id <- explorer_selection()
    ids <- explorer_navigation_ids()
    if (is.null(id) || !length(ids)) return(NULL)
    position <- match(id, ids)
    shiny::div(class = "rqm-explorer-nav",
      do.call(shiny::actionButton, c(
        list(inputId = "explorer_previous", label = "Previous",
             icon = shiny::icon("chevron-left")),
        if (position <= 1L) list(disabled = "disabled") else list())),
      shiny::span(class = "rqm-explorer-position",
                  paste(position, "/", length(ids), "·",
                    if (is.null(explorer_handoff())) "All series (ID order)"
                    else "Overview selection (filtered/sorted)")),
      do.call(shiny::actionButton, c(
        list(inputId = "explorer_next", label = "Next",
             icon = shiny::icon("chevron-right")),
        if (position >= length(ids)) list(disabled = "disabled") else list())),
      if (!is.null(explorer_handoff()))
        shiny::actionButton("explorer_all_series", "Return to all series",
                            icon = shiny::icon("list")),
      shiny::actionButton("explorer_open_diagnostics", "Open Statistical Diagnostics",
        class = "btn-primary", icon = shiny::icon("chart-line")))
  })
  shiny::observeEvent(input$explorer_open_diagnostics, {
    if (is.null(input$explorer_open_diagnostics) || input$explorer_open_diagnostics <= 0) return()
    id <- explorer_selection()
    if (is.null(active()) || is.null(id)) return()
    # Reset before a repeated handoff of the same series; deliver on next flush.
    diagnostics_handoff(NULL)
    a <- active()
    session$onFlushed(function() {
      if (identical(shiny::isolate(active()), a)) diagnostics_handoff(id)
    }, once = TRUE)
    shiny::updateNavbarPage(session, "screen", selected = "Diagnostics")
  })
  shiny::observeEvent(input$explorer_previous, {
    id <- explorer_neighbor(explorer_navigation_ids(), explorer_selection(), "previous")
    if (!is.null(id)) shiny::updateSelectizeInput(session, "explorer_series", selected = id)
  })
  shiny::observeEvent(input$explorer_next, {
    id <- explorer_neighbor(explorer_navigation_ids(), explorer_selection(), "next")
    if (!is.null(id)) shiny::updateSelectizeInput(session, "explorer_series", selected = id)
  })
  shiny::observeEvent(input$explorer_all_series, {
    current <- explorer_selection()
    explorer_handoff(NULL)
    if (!is.null(current))
      shiny::updateSelectizeInput(session, "explorer_series", selected = current)
  })
  explorer_data <- shiny::reactive({
    explorer_level_data(active(), explorer_selection())
  })
  output$explorer_context <- shiny::renderUI({
    a <- active(); id <- explorer_selection()
    if (is.null(a) || is.null(id)) return(NULL)
    m <- a$metrics[a$metrics$series_id == id, , drop = FALSE]
    if (!nrow(m)) return(NULL)
    label <- csv_component_display(a$provenance)
    shiny::div(class = "rqm-context-grid",
      shiny::div(shiny::span(class = "rqm-context-label", "Series / component"),
                 shiny::div(class = "rqm-context-value", paste(id, "·", label))),
      shiny::div(shiny::span(class = "rqm-context-label", "Monitoring interval"),
                 shiny::div(class = "rqm-context-value",
                   paste(m$window_start[1], "to", m$window_end[1]))),
      shiny::div(shiny::span(class = "rqm-context-label", "Eligible level pairs"),
                 shiny::div(class = "rqm-context-value",
                   paste(m$n_level[1], "of", m$requested_n[1], "requested periods"))),
      shiny::div(shiny::span(class = "rqm-context-label", "Production roles"),
                 shiny::div(class = "rqm-context-value", "Previous vs Current")))
  })
  output$explorer_indicators <- shiny::renderUI({
    a <- active(); id <- explorer_selection()
    if (is.null(a) || is.null(id)) return(NULL)
    d <- explorer_indicator_data(a, id)
    if (is.null(d)) return(NULL)
    titles <- c(MR = "Mean revision", MAR = "Mean absolute revision",
                RMAR = "Relative MAR", MaxAR = "Maximum absolute revision",
                MAGR_short = "Short-term MAGR", MAGR_annual = "Annual MAGR")
    explanation <- c(
      MR = "Mean of signed level revisions (Current minus Previous); indicates average revision direction",
      MAR = "Mean absolute level revision; measures magnitude irrespective of direction",
      RMAR = "100 × sum of absolute revisions / sum of absolute Current values",
      MaxAR = "Largest absolute level revision among eligible periods",
      MAGR_short = "Mean absolute M/M or Q/Q growth revision",
      MAGR_annual = "Mean absolute Y/Y growth revision")
    cards <- lapply(seq_len(nrow(d)), function(i) {
      metric <- d$metric[i]
      eligible <- d$rank_eligible[i]
      note <- if (is.na(eligible)) "Descriptive only · no ranking" else
        if (eligible) "Eligible for complete-sample ranking" else
          "Not eligible for complete-sample ranking"
      shiny::div(class = "rqm-indicator-card",
        shiny::div(class = "rqm-indicator-name", titles[[metric]]),
        shiny::div(class = "rqm-indicator-value",
          explorer_indicator_format(d$value[i], metric)),
        shiny::div(class = "rqm-indicator-meta",
          d$n[i], " / ", d$requested_n[i], " eligible periods",
          " · ", if (metric == "RMAR") "display %" else d$unit[i]),
        shiny::div(class = "rqm-indicator-eligibility", note),
        shiny::div(class = "rqm-indicator-definition", explanation[[metric]]))
    })
    shiny::tagList(
      do.call(shiny::div, c(list(class = "rqm-indicator-grid"), cards)),
      shiny::div(class = "rqm-indicator-guidance",
        shiny::div(class = "rqm-indicator-guidance-title",
          "Reading the indicators"),
        shiny::p("RMAR is displayed as a percentage (100 × the underlying ratio);",
          " MAGR revisions are in percentage points (pp).",
          " A descriptive value may be available even when the complete-sample",
          " ranking criteria are not met. Missing is not zero.",
          " The chart time slider changes the view, not these values.")))
  })
  output$explorer_transition_summary <- shiny::renderUI({
    a <- active(); id <- explorer_selection()
    if (is.null(a) || is.null(id)) return(NULL)
    d <- explorer_transition_summary(a, id)
    if (!nrow(d)) return(NULL)
    cards <- lapply(seq_len(nrow(d)), function(i) {
      valid <- d$eligible_n[i]
      share <- if (is.finite(d$direction_share[i]))
        sprintf("%.1f%%", 100 * d$direction_share[i]) else "Unavailable"
      shiny::div(class = "rqm-transition-card",
        shiny::h4(paste(d$growth_label[i], "growth direction")),
        shiny::div(class = "rqm-transition-values",
          shiny::span(shiny::strong(d$direction_cases[i]), "Sign changes"),
          shiny::span(shiny::strong(share), "Sign change rate"),
          shiny::span(shiny::strong(d$strict_reversals[i]), "Strict reversals"),
          shiny::span(shiny::strong(paste(valid, "/", d$requested_n[i])),
            "Eligible / requested")))
    })
    shiny::tagList(
      shiny::div(class = "rqm-transition-summary", cards),
      shiny::div(class = "rqm-transition-explanation",
        shiny::strong("How to interpret these counts"),
        shiny::p(shiny::strong("Sign change: "),
          "Previous and Current growth rates have different signs for the same reference period;",
          " transitions involving zero count."),
        shiny::p(shiny::strong("Strict reversal: "),
          "The growth rate switches from positive to negative or vice versa;",
          " transitions involving zero do not count."),
        shiny::p(shiny::strong("Sign change rate: "),
          "Sign changes divided by eligible paired growth observations (not all requested periods).",
          " These are descriptive events, not a good/bad quality classification.")))
  })
  output$explorer_max_event <- shiny::renderUI({
    a <- active(); id <- explorer_selection()
    if (is.null(a) || is.null(id)) return(NULL)
    event <- explorer_max_revision_event(a, id)
    if (is.null(event)) return(NULL)
    if (!is.finite(event$magnitude))
      return(shiny::div(class = "rqm-max-event",
        shiny::strong("Maximum revision event: "), "No eligible level revision."))
    shiny::div(class = "rqm-max-event",
      shiny::strong("Maximum absolute revision · "),
      explorer_indicator_format(event$magnitude, "MaxAR"), " source units",
      shiny::span(class = "rqm-max-event-period",
        paste0("Reference period", if (event$n_ties > 1L) "s" else "",
          ": ", paste(event$periods, collapse = ", "))),
      if (event$n_ties > 1L) shiny::span(class = "rqm-muted",
        " Tied maxima are retained; no arbitrary winner selected."))
  })
  # Series identification stays within each chart header; updating the
  # selection does not rebuild Plotly output, tabs or the statistical sample.
  for (title_id in c("explorer_level_title", "explorer_revision_title",
                     "explorer_growth_title")) {
    local({
      output_id <- title_id
      output[[output_id]] <- shiny::renderUI({
        id <- explorer_selection()
        if (is.null(id)) return(NULL)
        shiny::span(class = "rqm-chart-series-id", paste0(" · ", id))
      })
    })
  }
  # Render the same output IDs in either layout; no duplicate chart computation.
  output$explorer_chart_layout <- shiny::renderUI({
    if (is.null(active())) return(NULL)
    level_panel <- function(height = "470px") shiny::div(class = "rqm-section rqm-explorer-chart",
      shiny::h3("Previous vs Current Levels", shiny::uiOutput("explorer_level_title", inline = TRUE)),
      shiny::p(class = "rqm-muted",
        "Hover for both values and signed revision. Drag to zoom, double-click to reset.",
        " Triangles mark Current-only coverage, not revisions."),
      plotly::plotlyOutput("explorer_levels", height = height),
      shiny::uiOutput("explorer_plot_note"))
    revision_panel <- function(height = "390px") shiny::div(class = "rqm-section rqm-explorer-chart",
      shiny::h3("Signed Level Revisions", shiny::uiOutput("explorer_revision_title", inline = TRUE)),
      shiny::p(class = "rqm-muted",
        "Current minus Previous in source units. Hover to inspect values.",
        " Missing observations remain unavailable, not zero."),
      plotly::plotlyOutput("explorer_revisions", height = height),
      shiny::p(class = "rqm-table-help",
        "Only eligible comparisons in the monitoring window are shown."))
    growth_panel <- function(height = "520px") shiny::div(
      class = "rqm-section rqm-explorer-chart",
      shiny::h3("Growth Analysis", shiny::uiOutput("explorer_growth_title", inline = TRUE)),
      shiny::p(class = "rqm-muted",
        "Growth rates are percentages; Current minus Previous growth revisions are percentage points (pp).",
        " All rates use the original within-vintage calendar lags."),
      shiny::div(class = "rqm-growth-controls",
        shiny::radioButtons("explorer_growth_measure", "Growth period",
          choices = c("Short-term (M/M or Q/Q)" = "short", "Annual (Y/Y)" = "annual"),
          selected = "short", inline = TRUE),
        shiny::radioButtons("explorer_growth_view", "Display",
          choices = c("Previous / Current rates" = "rates", "Growth revisions (pp)" = "revision"),
          selected = "revision", inline = TRUE)),
      plotly::plotlyOutput("explorer_growth", height = height),
      shiny::uiOutput("explorer_growth_note"))
    if (identical(input$explorer_layout, "Stacked")) {
      shiny::tagList(level_panel(), revision_panel(), growth_panel("440px"))
    } else {
      shiny::div(class = "rqm-explorer-tabs",
        shiny::tabsetPanel(id = "explorer_chart_tab",
          shiny::tabPanel("Vintage levels", value = "levels", level_panel("520px")),
          shiny::tabPanel("Level revisions", value = "revisions", revision_panel("520px")),
          shiny::tabPanel("Growth analysis", value = "growth", growth_panel("520px"))))
    }
  })
  output$explorer_levels <- plotly::renderPlotly({
    shiny::req(!is.null(active()), !is.null(explorer_selection()))
    explorer_level_plotly(explorer_data())
  })
  # Focus changes only the Plotly viewport. MaxAR dates remain derived from
  # the existing monitoring-window metrics, including tied maximum dates.
  explorer_focused_series <- shiny::reactiveVal(NULL)
  shiny::observeEvent(input$explorer_focus_max, {
    id <- explorer_selection()
    focus <- explorer_max_focus(active(), id)
    if (is.null(focus)) {
      shiny::showNotification("No eligible MaxAR period is available for this series.",
                              type = "message")
      return()
    }
    explorer_focused_series(id)
    shiny::updateRadioButtons(session, "explorer_layout", selected = "Tabbed")
    # Tabs may be recreated on switching layouts; selection is applied after flush.
    session$onFlushed(function() {
      shiny::updateTabsetPanel(session, "explorer_chart_tab", selected = "revisions")
    }, once = TRUE)
  })
  shiny::observeEvent(input$explorer_reset_focus, {
    explorer_focused_series(NULL)
  })
  shiny::observeEvent(active(), {
    explorer_focused_series(NULL)
  }, ignoreInit = TRUE)
  shiny::observeEvent(explorer_selection(), {
    explorer_focused_series(NULL)
  }, ignoreInit = TRUE)
  output$explorer_revisions <- plotly::renderPlotly({
    a <- active(); id <- explorer_selection()
    shiny::req(!is.null(a), !is.null(id))
    max_event <- explorer_max_focus(a, id)
    focused <- identical(explorer_focused_series(), id)
    explorer_revision_plotly(explorer_data(),
      max_indices = if (is.null(max_event)) numeric() else max_event$indices,
      focus_range = if (focused && !is.null(max_event)) max_event$range else NULL)
  })
  output$explorer_events_table <- DT::renderDT({
    a <- active(); id <- explorer_selection()
    if (is.null(a) || is.null(id)) return(NULL)
    z <- explorer_revision_events(a, id)
    if (!nrow(z)) return(NULL)
    shown <- data.frame(
      "Period" = z$period, "Previous" = z$previous,
      "Current" = z$current, "Revision" = z$revision,
      "Abs revision" = z$abs_revision,
      "Previous short (%)" = z$growth_short_previous,
      "Current short (%)" = z$growth_short_current,
      "Short revision (pp)" = z$growth_revision_short,
      "Previous Y/Y (%)" = z$growth_annual_previous,
      "Current Y/Y (%)" = z$growth_annual_current,
      "Y/Y revision (pp)" = z$growth_revision_annual,
      "Short sign change" = explorer_event_flag_label(z$direction_change_short),
      "Annual sign change" = explorer_event_flag_label(z$direction_change_annual),
      "Short strict reversal" = explorer_event_flag_label(z$strict_reversal_short),
      "Annual strict reversal" = explorer_event_flag_label(z$strict_reversal_annual),
      "Status" = z$status, check.names = FALSE)
    DT::datatable(shown, rownames = FALSE, selection = "none", filter = "top",
      options = list(pageLength = 12, scrollX = TRUE, autoWidth = TRUE,
                     order = list(list(0, "desc")),
                     language = list(search = "Find period:")),
      width = "100%") |>
      DT::formatRound(columns = names(shown)[2:11], digits = 4) |>
      DT::formatStyle(
        columns = c("Short sign change", "Annual sign change",
                    "Short strict reversal", "Annual strict reversal"),
        backgroundColor = DT::styleEqual(c("Yes", "No", "—"), c("#FFF1DC", "#FFFFFF", "#FFFFFF")),
        color = DT::styleEqual(c("Yes", "No", "—"), c("#795019", "#31445B", "#8B99A8")),
        fontWeight = DT::styleEqual(c("Yes", "No", "—"), c("600", "400", "400")))
  }, server = FALSE)
  output$explorer_events_download <- shiny::downloadHandler(
    filename = function() {
      id <- explorer_selection()
      safe_id <- if (is.null(id)) "unknown" else gsub("[^A-Za-z0-9_-]", "_", id)
      paste0("revision_events_", safe_id, ".csv")
    },
    content = function(file) {
      a <- active(); id <- explorer_selection()
      shiny::req(!is.null(a), !is.null(id))
      utils::write.csv(explorer_event_export(a, id), file,
                       row.names = FALSE, na = "")
    },
    contentType = "text/csv")
  explorer_growth_data_current <- shiny::reactive({
    shiny::req(!is.null(active()), !is.null(explorer_selection()))
    measure <- input$explorer_growth_measure
    if (is.null(measure) || !measure %in% c("short", "annual")) measure <- "short"
    explorer_growth_data(active(), explorer_selection(), measure)
  })
  output$explorer_growth <- plotly::renderPlotly({
    shiny::req(!is.null(active()), !is.null(explorer_selection()))
    measure <- input$explorer_growth_measure
    if (is.null(measure) || !measure %in% c("short", "annual")) measure <- "short"
    view <- input$explorer_growth_view
    if (is.null(view) || !view %in% c("rates", "revision")) view <- "revision"
    explorer_growth_plotly(explorer_growth_data_current(), measure, view)
  })
  output$explorer_growth_note <- shiny::renderUI({
    a <- active(); id <- explorer_selection()
    if (is.null(a) || is.null(id)) return(NULL)
    m <- a$metrics[a$metrics$series_id == id, , drop = FALSE]
    if (!nrow(m)) return(NULL)
    measure <- input$explorer_growth_measure
    if (is.null(measure) || !measure %in% c("short", "annual")) measure <- "short"
    n <- if (measure == "short") m$n_short[1] else m$n_annual[1]
    label <- explorer_growth_label(m$frequency[1], measure)
    shiny::p(class = "rqm-table-help",
      label, " growth revision sample: ", n, " eligible of ", m$requested_n[1],
      " requested calendar periods. This plot does not change ranking eligibility.",
      " Missing growth lags or invalid denominators remain unavailable.")
  })
  output$explorer_plot_note <- shiny::renderUI({
    a <- active()
    if (is.null(a) || is.null(explorer_selection())) return(NULL)
    z <- explorer_data()
    only <- sum(z$period_match == "current_only" & is.finite(z$current))
    shiny::p(class = "rqm-table-help",
      "Graph follows the selected monitoring interval; ",
      only, " Current-only coverage point(s) are shown separately, when available.",
      " These observations are excluded from revision metrics.",
      " Changing the monitoring window requires Run Analysis; no plot choice recomputes the revision engine.")
  })
  # Track only Shiny-owned uploaded temporary paths for session cleanup.
  observed_paths <- shiny::reactiveVal(character())
  shiny::observeEvent(list(input$previous_file, input$current_file), {
    uploaded <- c(if (!is.null(input$previous_file)) input$previous_file$datapath,
                  if (!is.null(input$current_file)) input$current_file$datapath)
    observed_paths(unique(c(shiny::isolate(observed_paths()), uploaded)))
  }, ignoreInit = TRUE)
  session$onSessionEnded(function() {
    paths <- shiny::isolate(observed_paths())
    # File paths come only from Shiny fileInput; never delete user-local paths.
    if (length(paths) && (unlink(paths, force = TRUE) != 0L || any(file.exists(paths))))
      warning("Session upload cleanup incomplete.", call. = FALSE)
  })

  files_present <- shiny::reactive({
    !is.null(input$previous_file) && !is.null(input$current_file) &&
      nrow(input$previous_file) == 1L && nrow(input$current_file) == 1L
  })
  family <- shiny::reactive({
    if (!files_present()) return("none")
    ext <- tolower(tools::file_ext(c(input$previous_file$name,
                                      input$current_file$name)))
    if (all(ext %in% c("xls", "xlsx"))) return("excel")
    if (all(ext == "csv")) return("csv")
    "unsupported"
  })
  # Lightweight sheet-name discovery only. Reading and validation of observation
  # data are deferred until the user explicitly clicks Run Analysis.
  excel_discovery <- shiny::reactive({
    if (family() != "excel") return(NULL)
    tryCatch(discover_excel_pair(input$previous_file$datapath,
                                input$current_file$datapath),
             error = function(e) NULL)
  })
  available_components <- shiny::reactive({
    z <- excel_discovery()
    if (is.null(z)) character() else z$components
  })
  manual_mode <- shiny::reactive(identical(input$component_mode, "manual"))
  output$detected_profile <- shiny::renderUI({
    if (!files_present()) return(NULL)
    label <- if (family()=="csv") "CSV VTable / Publication Output (layout checked on analysis)" else
      if (family()=="excel" && manual_mode()) "Manual Excel sheet selection" else
      if (family()=="excel") {
        z <- excel_discovery()
        if (is.null(z)) "Unrecognized or incompatible Excel profiles. Check files or use Manual selection for compatible tables." else
          if (z$profile=="publication") "Publication Output (Excel)" else "JDemetra+ Excel By Component"
      } else "Unsupported or mixed file types"
    shiny::div(class="rqm-import-profile", shiny::strong("Input profile: "), label)
  })
  output$manual_sheet_selector <- shiny::renderUI({
    if (family()!="excel") return(NULL)
    sheets <- function(path) tryCatch(readxl::excel_sheets(path), error=function(e) character())
    p <- sheets(input$previous_file$datapath)
    q <- sheets(input$current_file$datapath)
    shiny::div(class="rqm-import-grid",
      shiny::selectInput("previous_sheet","Previous sheet",
        choices=c("Choose sheet"="",stats::setNames(p,p)),selected="",width="100%"),
      shiny::selectInput("current_sheet","Current sheet",
        choices=c("Choose sheet"="",stats::setNames(q,q)),selected="",width="100%"))
  })
  output$component_selector <- shiny::renderUI({
    if (manual_mode()) return(NULL)
    if (family() != "excel") {
      if (family() == "csv")
        return(shiny::div(class = "rqm-import-mapping",
          shiny::p(class="rqm-import-help", "CSV filenames may suggest a component, but cannot verify it. Use Manual selection to declare the component.")))
      return(NULL)
    }
    components <- available_components()
    if (!length(components))
      return(shiny::div(class="rqm-import-mapping", shiny::p(class="rqm-import-help",
        "No common recognized Excel component. Check the files or select sheets manually.")))
    chosen <- if ("sa" %in% components) "sa" else
      if (length(components) == 1L) components[[1L]] else ""
    labels <- c(sa = "Seasonally adjusted (SA)", ycal = "Calendar adjusted (YCAL)",
                t = "Trend", y = "Original")
    choices <- stats::setNames(components, labels[components])
    if (!nzchar(chosen)) choices <- c("Choose a common component" = "", choices)
    shiny::div(class="rqm-import-mapping",
      shiny::div(class="rqm-import-grid",
        shiny::selectInput("component", "Detected component", choices=choices, selected=chosen,width="100%"),
        shiny::p(class="rqm-import-help", "Only common recognized components are listed. Table contents are validated when you run the analysis.")))
  })
  selected_component <- shiny::reactive({
    if (manual_mode()) return(input$manual_component)
    if (family() != "excel") return(NULL)
    components <- available_components()
    selected <- input$component
    if (!length(components)) return("")
    if (length(components) == 1L) return(components[[1L]])
    if (is.null(selected) || !selected %in% components)
      return(if ("sa" %in% components) "sa" else "")
    selected
  })
  # Only the button triggers expensive parsing, construction and metrics.
  # A change to files/component/window invalidates the displayed result; users
  # choose every option before explicitly starting a new analysis.
  attempt <- shiny::reactiveVal(NULL)
  shiny::observeEvent(list(input$previous_file, input$current_file,
                           input$component, input$component_mode, input$manual_component,
                           input$previous_sheet, input$current_sheet, input$custom_component,
                           input$frequency_selection, input$monitor_window, input$custom_k), {
    attempt(NULL)
    active(NULL)
    explorer_handoff(NULL)
    diagnostics_handoff(NULL)
  }, ignoreInit = TRUE)
  shiny::observeEvent(input$run_analysis, {
    if (!isTRUE(shiny::isolate(files_present()))) {
      attempt(blocked_upload("upload_missing",
        "Upload both Previous and Current exports before running analysis."))
      return()
    }
    component <- shiny::isolate(selected_component())
    if (!shiny::isolate(manual_mode()) && shiny::isolate(family()) == "excel" && identical(component, "")) {
      attempt(blocked_upload("component_selection_required",
        "Choose a common Excel component before running analysis."))
      return()
    }
    # This is genuine busy feedback, not a fabricated percentage estimate.
    # withProgress uses Shiny's notification channel, positioned centrally by CSS.
    result <- shiny::withProgress(
      message = "Analyzing the selected vintages",
      detail = "Reading files, validating coverage and computing revisions…",
      value = NULL, {
        tryCatch(analyze_native_pair(
          previous_path = shiny::isolate(input$previous_file$datapath),
          current_path = shiny::isolate(input$current_file$datapath),
          previous_name = shiny::isolate(input$previous_file$name),
          current_name = shiny::isolate(input$current_file$name),
          component = component,
          component_mode = if (shiny::isolate(manual_mode())) "manual" else "automatic",
          previous_sheet = if (shiny::isolate(manual_mode())) shiny::isolate(input$previous_sheet) else NULL,
          current_sheet = if (shiny::isolate(manual_mode())) shiny::isolate(input$current_sheet) else NULL,
          custom_component = if (shiny::isolate(manual_mode())) shiny::isolate(input$custom_component) else NULL,
          frequency = if (identical(shiny::isolate(input$frequency_selection), "auto") ||
                          is.null(shiny::isolate(input$frequency_selection))) NULL else
            as.integer(shiny::isolate(input$frequency_selection)),
          window_mode = shiny::isolate(input$monitor_window),
          k = if (identical(shiny::isolate(input$monitor_window), "Custom"))
            shiny::isolate(input$custom_k) else NULL,
          max_file_mb = 25
        ), error = function(e) blocked_upload("analysis_unavailable",
          "Analysis could not be completed. Check the supported input format."))
      })
    attempt(result)
    if (identical(result$status, "ready")) {
      active(result)
      shiny::updateNavbarPage(session, "screen", selected = "Overview")
    } else active(NULL)
  })
  output$validation_messages <- shiny::renderUI({
    if (!files_present()) return(shiny::div(class = "rqm-validation-state",
      "Waiting for both exports. The application has not run validation yet."))
    a <- attempt()
    if (is.null(a)) return(shiny::div(class = "rqm-validation-state",
      "Files selected. Click Run Analysis to validate and compare them. No results have been computed yet."))
    errors <- a$validation$errors
    warnings <- a$validation$warnings
    blocked <- !identical(a$status, "ready")
    headline <- if (blocked)
      shiny::div(class = "rqm-validation-state rqm-blocked",
        shiny::strong("Analysis blocked. "),
        "Review the errors below; no comparable portfolio result is available.")
    else shiny::div(class = "rqm-validation-state rqm-ready",
      shiny::strong("Analysis completed. "),
      "The Portfolio Overview is available. Review any coverage or provenance warnings below.")
    items <- list(headline)
    if (!is.null(errors) && nrow(errors)) {
      items <- c(items, list(shiny::div(class = "rqm-message-group rqm-error-group",
        shiny::h4(paste0("Blocking errors (", nrow(errors), ")")),
        shiny::tags$ul(lapply(seq_len(nrow(errors)),
          function(i) shiny::tags$li(errors$message[i]))))))
    }
    if (!is.null(warnings) && nrow(warnings)) {
      items <- c(items, list(shiny::div(class = "rqm-message-group rqm-warning-group",
        shiny::h4(paste0("Warnings & coverage notes (", nrow(warnings), ")")),
        shiny::tags$ul(lapply(seq_len(nrow(warnings)),
          function(i) shiny::tags$li(warnings$message[i]))))))
    }
    do.call(shiny::tagList, items)
  })
  output$validation_coverage <- shiny::renderUI({
    a <- attempt()
    if (is.null(a) || !identical(a$status, "ready") ||
        is.null(a$validation$summary)) return(NULL)
    s <- a$validation$summary
    one <- function(label, value) shiny::div(
      shiny::span(class = "rqm-cov-label", label),
      shiny::span(class = "rqm-cov-value",
        format(value, big.mark = ",", scientific = FALSE)))
    shiny::tagList(
      shiny::h4(class = "rqm-window-heading", "Input comparison — full available history"),
      shiny::div(class = "rqm-upload-coverage",
        one("Common series", s$common_series),
        one("Eligible level comparisons", s$eligible_level_records),
        one("Matched but unavailable", s$unavailable_matched_records)),
      shiny::p(class = "rqm-input-help",
        "Full-history counts are distinct from the requested monitoring window below.",
        " A Current-only observation is coverage, not a revision.")
    )
  })
  output$validation_summary <- shiny::renderTable({
    a <- attempt()
    if (is.null(a) || is.null(a$validation$summary)) return(NULL)
    s <- a$validation$summary
    data.frame(
      Measure = c("Previous", "Current", "Export family", "Component",
                  "Frequency", "Frequency selection", "Previous sheet", "Current sheet", "Previous series", "Current series",
                  "Common series", "Eligible level comparisons (full history)",
                  "Current-only observation records",
                  "Matched records without finite comparison (full history)"),
      Value = c(a$provenance$previous_filename,
                a$provenance$current_filename,
                a$provenance$input_profile,
                csv_component_display(a$provenance),
                paste(ifelse(s$frequency == 12L, "Monthly", "Quarterly"),
                      collapse = ", "),
                a$provenance$frequency_selection,
                if (is.null(a$provenance$previous_sheet)) "—" else a$provenance$previous_sheet,
                if (is.null(a$provenance$current_sheet)) "—" else a$provenance$current_sheet,
                s$previous_series, s$current_series, s$common_series,
                s$eligible_level_records, s$current_only_observation_records,
                s$unavailable_matched_records),
      check.names = FALSE
    )
  }, striped = TRUE, spacing = "xs")
  output$window_summary <- shiny::renderUI({
    a <- attempt()
    if (is.null(a) || !identical(a$status, "ready")) return(NULL)
    n <- sum(a$window$eligible_level, na.rm = TRUE)
    complete <- sum(a$metrics$n_level == a$metrics$requested_n, na.rm = TRUE)
    requested <- unique(a$metrics$requested_n)
    shiny::div(class = "rqm-coverage-note",
      shiny::h4(class = "rqm-window-heading", "Operational monitoring — selected window"),
      shiny::p("Window: ", a$window_spec$mode,
        if (identical(a$window_spec$mode, "Custom"))
          paste0(" (", a$window_spec$k, " periods)") else "",
        " | Requested calendar periods per series: ",
        paste(requested, collapse = ", ")),
      shiny::p("Eligible level observations in selected window: ",
        shiny::strong(format(n, big.mark = ",")),
        " | Series with complete level windows: ",
        shiny::strong(format(complete, big.mark = ",")))
    )
  })
  output$overview_context <- shiny::renderUI({
    a <- active()
    if (is.null(a)) return(shiny::div(class = "rqm-empty",
      shiny::strong("No active analysis. "),
      if (files_present())
        "Inputs have changed or have not been analysed. Return to Upload & Validation and click Run Analysis."
      else
        "Upload Previous and Current exports in Upload & Validation to begin."))
    w <- a$window
    windows <- unique(paste(w$window_start, "to", w$window_end))
    component <- a$provenance$component
    component_label <- csv_component_display(a$provenance)
    freqs <- unique(w$frequency)
    frequency_label <- paste(ifelse(freqs == 12L, "Monthly",
                                    ifelse(freqs == 4L, "Quarterly", "Unverified")),
                             collapse = ", ")
    window_label <- switch(a$window_spec$mode,
      Default = "Default (36 months / 12 quarters)",
      Full = "Full common history",
      Custom = paste("Custom:", a$window_spec$k, "periods"),
      a$window_spec$mode)
    shiny::tagList(
      shiny::div(class = "rqm-context-grid",
        shiny::div(shiny::span(class = "rqm-context-label", "Previous production export"),
                   shiny::div(class = "rqm-context-value", a$provenance$previous_filename)),
        shiny::div(shiny::span(class = "rqm-context-label", "Current production export"),
                   shiny::div(class = "rqm-context-value", a$provenance$current_filename)),
        shiny::div(shiny::span(class = "rqm-context-label", "Component / frequency"),
                   shiny::div(class = "rqm-context-value",
                     paste(component_label, "·", frequency_label))),
        shiny::div(shiny::span(class = "rqm-context-label", "Monitoring window"),
                   shiny::div(class = "rqm-context-value", window_label))),
      shiny::div(class = "rqm-intervals",
        shiny::strong("Actual requested intervals: "),
        if (length(windows) == 1L) windows else
          paste(length(windows), "distinct intervals across series;",
                "ranking groups are kept separate by interval and frequency.")),
      shiny::p(class = "rqm-muted",
        "Previous and Current are user-assigned production roles; filenames do not verify release dates."),
      if (identical(a$provenance$component_identification,"user-declared"))
        shiny::div(class="rqm-note", "Component identity is user-declared, not independently verified.")
      else if (length(component) != 1L || is.na(component))
        shiny::div(class = "rqm-note",
          if (identical(a$provenance$csv_component_hint_status, "matching_filename_hints"))
            "Both CSV filenames suggest the same component; the filename alone cannot independently verify the file contents."
          else if (identical(a$provenance$csv_component_hint_status, "conflicting_filename_hints"))
            "CSV filenames suggest different components. Check that both exports contain the same component."
          else
            "CSV component identity cannot be inferred from the supplied filenames.",
          " Confirm both production outputs are from the same component; matching values/dates cannot establish this.")
    )
  })
  # Group filters prevent sorting unlike frequencies or calendar intervals as
  # if they were directly comparable. All series in a chosen group remain visible.
  overview_groups <- shiny::reactive({
    a <- active()
    if (is.null(a)) return(character())
    m <- a$metrics
    if (is.null(m) || !nrow(m)) return(character())
    ids <- paste(m$frequency, m$window_start, m$window_end, sep = "|")
    labels <- paste(ifelse(m$frequency == 12L, "Monthly", "Quarterly"),
                    m$window_start, "to", m$window_end)
    keep <- !duplicated(ids)
    stats::setNames(ids[keep], labels[keep])
  })
  output$overview_group_selector <- shiny::renderUI({
    groups <- overview_groups()
    if (!length(groups)) return(NULL)
    if (length(groups) == 1L)
      return(shiny::p(class = "rqm-muted",
        shiny::strong("Comparable group: "), names(groups)[1]))
    shiny::selectInput("overview_group", "Comparable frequency and calendar interval",
      choices = groups, selected = unname(groups[1]), width = "100%")
  })
  chosen_group <- shiny::reactive({
    groups <- overview_groups()
    if (!length(groups)) return(NULL)
    selected <- input$overview_group
    if (length(selected) != 1L || is.na(selected) || !selected %in% groups)
      return(unname(groups[1]))
    selected
  })
  overview_group_metrics <- shiny::reactive({
    a <- active()
    group <- chosen_group()
    if (is.null(a) || is.null(group)) return(NULL)
    m <- a$metrics
    ids <- paste(m$frequency, m$window_start, m$window_end, sep = "|")
    m[ids == group, , drop = FALSE]
  })
  output$overview_counts <- shiny::renderUI({
    a <- active()
    if (is.null(a)) return(NULL)
    s <- a$validation$summary
    m <- a$metrics
    complete_level <- sum(m$n_level == m$requested_n, na.rm = TRUE)
    window_n <- sum(a$window$eligible_level, na.rm = TRUE)
    stat <- function(label, value, help) shiny::column(4,
      shiny::div(class = "rqm-stat",
        shiny::tags$small(label),
        shiny::tags$strong(format(value, big.mark = ",", scientific = FALSE)),
        shiny::span(class = "rqm-stat-help", help)))
    shiny::fluidRow(
      stat("Common series", s$common_series,
           "Series present in both supplied vintages."),
      stat("Eligible level pairs", window_n,
           "Finite comparable level observations in the monitoring window."),
      stat("Complete level samples", complete_level,
           "Series with an eligible level value for every requested period.")
    )
  })
  overview_table_data <- shiny::reactive({
    m <- overview_group_metrics()
    if (is.null(m) || !nrow(m)) return(NULL)
    # Keep the same eligibility and grouping as the existing M3 portfolio.
    any_sample <- rowSums(cbind(m$n_level, m$n_short, m$n_annual) > 0,
                          na.rm = TRUE) > 0
    m <- m[any_sample, , drop = FALSE]
    if (!nrow(m)) return(NULL)
    show_if <- function(flag, value) {
      ifelse(!is.na(flag) & flag & is.finite(value), value, NA_real_)
    }
    data.frame(
      "Series" = m$series_id,
      "RMAR (%)" = show_if(m$RMAR_rank_eligible, 100 * m$RMAR),
      "Short MAGR (pp)" = show_if(m$growth_rank_eligible_short, m$MAGR_short),
      "Annual MAGR (pp)" = show_if(m$growth_rank_eligible_annual, m$MAGR_annual),
      check.names = FALSE)
  })
  output$overview_portfolio_table <- DT::renderDT({
    z <- overview_table_data()
    if (is.null(z)) return(NULL)
    # Use plain column names: DT escapes HTML headings by default. Metric
    # explanations are available in the details element above the table.
    DT::datatable(z, rownames = FALSE,
      options = list(
        pageLength = 15, lengthMenu = c(10, 15, 25, 50),
        order = list(list(1, "desc")),
        # Avoid separate scrollX header/body tables becoming misaligned when
        # Shiny initially renders DT in a hidden tab. Use a CSS scroll wrapper.
        scrollX = FALSE, autoWidth = FALSE,
        language = list(search = "Find series:"),
        columnDefs = list(list(className = "dt-right", targets = c(1, 2, 3)))
      ), selection = list(mode = "single", target = "row"), width = "100%") |>
      DT::formatRound(columns = c("RMAR (%)", "Short MAGR (pp)",
                                  "Annual MAGR (pp)"), digits = 3)
  }, server = FALSE)
  shiny::observeEvent(input$overview_explore, {
    z <- overview_table_data()
    selected <- input$overview_portfolio_table_rows_selected
    ordered <- input$overview_portfolio_table_rows_all
    if (is.null(z) || !nrow(z) || length(selected) != 1L ||
        is.null(ordered) || !length(ordered)) {
      shiny::showNotification(
        "Select one visible series row in the Overview table first.",
        type = "warning")
      return()
    }
    context <- explorer_overview_navigation(z$Series, ordered, selected)
    if (is.null(context)) {
      shiny::showNotification(
        "The selected series is no longer in the visible table. Select a visible row again.",
        type = "warning")
      return()
    }
    explorer_handoff(context)
    shiny::updateSelectizeInput(session, "explorer_series",
                                selected = context$series_id)
    shiny::updateNavbarPage(session, "screen", selected = "Explorer")
  })
  # A new table group invalidates a previously captured review list.
  shiny::observeEvent(chosen_group(), {
    explorer_handoff(NULL)
  }, ignoreInit = TRUE)
  output$growth_eligibility_explanation <- shiny::renderUI({
    a <- active()
    m <- overview_group_metrics()
    if (is.null(a) || is.null(m) || !nrow(m)) return(NULL)
    if (!identical(a$window_spec$mode, "Full")) return(NULL)
    short <- sum(m$growth_rank_eligible_short, na.rm = TRUE)
    annual <- sum(m$growth_rank_eligible_annual, na.rm = TRUE)
    if (short == nrow(m) && annual == nrow(m)) return(NULL)
    shiny::div(class = "rqm-note",
      shiny::strong("Full-history growth eligibility: "),
      paste(short, "of", nrow(m), "series have complete eligible short-term",
            "growth samples;", annual, "have complete annual growth samples."),
      " At the beginning of a vintage, prior months/quarters needed for",
      " M/M, Q/Q or Y/Y growth may not exist. Other missing values or",
      " denominator restrictions may also reduce eligibility.",
      " Partial-sample MAGR may have been computed internally but is",
      " deliberately excluded from this comparable ranking.",
      " Use a shorter monitoring window to examine a fully eligible period.")
  })
  output$ranking_notice <- shiny::renderUI({
    m <- overview_group_metrics()
    if (is.null(m)) return(NULL)
    has_sample <- rowSums(cbind(m$n_level, m$n_short, m$n_annual) > 0,
                          na.rm = TRUE) > 0
    shiny::p(class = "rqm-table-help",
      sum(has_sample), " series shown; ",
      sum(!has_sample), " without eligible observations appear in Coverage exceptions. ",
      sum(m$RMAR_rank_eligible, na.rm = TRUE), " eligible for RMAR; ",
      sum(m$growth_rank_eligible_short, na.rm = TRUE),
      " for short-term MAGR; ",
      sum(m$growth_rank_eligible_annual, na.rm = TRUE),
      " for annual MAGR. Values describe revisions, not overall accuracy.")
  })
  coverage_flags <- shiny::reactive({
    a <- active()
    if (is.null(a)) return(NULL)
    z <- a$metrics
    list(
      level = !is.na(z$n_level) & z$n_level < z$requested_n,
      short = !is.na(z$n_short) & z$n_short < z$requested_n,
      annual = !is.na(z$n_annual) & z$n_annual < z$requested_n
    )
  })
  output$coverage_notice <- shiny::renderUI({
    a <- active()
    flags <- coverage_flags()
    if (is.null(a) || is.null(flags)) return(NULL)
    n <- nrow(a$metrics)
    level_n <- sum(flags$level)
    short_n <- sum(flags$short)
    annual_n <- sum(flags$annual)
    shiny::tagList(
      shiny::div(class = "rqm-note",
        shiny::strong(paste0(level_n, " of ", n, " series have incomplete level samples. ")),
        if (level_n == 0L) "No level coverage shortfall in the requested window."
        else "These series merit a closer look at missing or unavailable level observations."),
      shiny::p(class = "rqm-table-help",
        shiny::strong("Growth sample limitations: "),
        short_n, " series have fewer valid short-term growth revisions than requested; ",
        annual_n, " have fewer valid annual growth revisions.",
        " Initial growth lags, missing values and invalid denominators may contribute.",
        " This is not equivalent to missing level data or poor statistical quality."),
      shiny::p(class = "rqm-table-help",
        "Ranking eligibility may also be restricted by denominator conditions",
        " even when the eligible observation count is complete.")
    )
  })
  output$coverage_details <- shiny::renderUI({
    a <- active()
    flags <- coverage_flags()
    if (is.null(a) || is.null(flags)) return(NULL)
    count <- sum(flags$level | flags$short | flags$annual)
    if (!count) return(NULL)
    shiny::tags$details(class = "rqm-glossary",
      shiny::tags$summary(
        paste0("View series-level coverage diagnostics (", count,
               " affected series; first 20 displayed)")),
      shiny::p(class = "rqm-table-help",
        "Counts describe valid observations in the selected monitoring window.",
        " Full-history growth can have fewer valid observations because its first",
        " periods lack within-vintage growth lags."),
      shiny::div(class = "rqm-table-scroll", shiny::tableOutput("overview_coverage")))
  })
  output$overview_coverage <- shiny::renderTable({
    a <- active()
    flags <- coverage_flags()
    if (is.null(a) || is.null(flags)) return(NULL)
    z <- a$metrics[flags$level | flags$short | flags$annual, , drop = FALSE]
    if (!nrow(z)) return(NULL)
    utils::head(data.frame(
      Series = z$series_id, Requested = z$requested_n,
      "Level n" = z$n_level, "Short-term n" = z$n_short,
      "Annual n" = z$n_annual, check.names = FALSE), 20)
  }, striped = TRUE, spacing = "xs")
}

shiny::shinyApp(ui, server)
