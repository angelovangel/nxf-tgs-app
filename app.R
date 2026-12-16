library(shiny)
library(shinyFiles)
library(shinyjs)
library(shinymanager)
library(bslib)
library(bsicons)
library(stringr)
library(dplyr)
library(processx)
library(shinybusy)
library(digest)
library(hover)
library(reactable)
library(prettyunits)

source('bin/global.R')
ip <- system("hostname -I | awk '{print $1}'", intern = TRUE)


git_commit <- tryCatch({
  sha <- system("git -C . rev-parse --short HEAD", intern = TRUE, ignore.stderr = TRUE)
  if (length(sha) > 0 && nzchar(sha[1])) sha[1] else "unknown"
}, error = function(e) "unknown")

sidebar <- sidebar(
 
  selectInput(
    'pipeline', 'Select workflow', 
    choices = c(
      'Plasmid assembly' = 'wf-clone-validation', 
      'Amplicon assembly' = 'wf-amplicon', 
      'Merge/rename + report' = 'report-only'), 
    selected = 'wf-clone-validation'),
  
  shiny::div(id = 'inputs',
  # fastq_pass folder
  shinyDirButton('fastq_folder', 'fastq_pass/bam_pass folder', title ='Please select a fastq_pass/bam_pass folder', multiple = F),
  fileInput('upload', 'Upload sample sheet', multiple = F, accept = c('.xlsx', '.csv'), placeholder = 'xlsx or csv file')
  ),
  
  # plasmid-specific options
  conditionalPanel(
    condition = ("input.pipeline == 'wf-clone-validation'"),
    selectInput('assembly_tool', 'Assembly tool', choices = c('flye', 'canu'), selected = 'flye'),
    checkboxInput('large_construct', 'Large construct (no filter)', value = F)
  ),
  # amplicon-specific options
  conditionalPanel(
    condition = ("input.pipeline == 'wf-amplicon'"),
    numericInput('min_read_len', 'Min read length', min = 50, max = 10000, value = 300)
  ),
  
  checkboxInput('advanced', 'Advanced settings', value = FALSE),
  conditionalPanel(
    condition = 'input.advanced',
    selectInput('profile', 'Nextflow profile', choices = c('standard', 'singularity', 'lowmem', 'test'), selected = 'singularity', multiple = TRUE),
    #selectInput('entry', 'Pipeline modules to execute', choices = c( 'Merge reads'='merge_reads', 'Merge reads + Report'='report', 'Full'='full'), selected = 'full'),
    selectInput('nxf_ver', 'NXF version (for epi2me wf)', choices = c('24.04.2', '24.10.9', '25.04.6'), selected = '24.10.9'),
    selectInput('cpus', 'CPUs to allocate', choices = c(4, 8, 16, 32, 64), selected = 32),
    numericInput('max_reads', label = HTML("Cap reads per sample <br>(01-fastq/bam only, empty = off)"), value = NA, min = 100, step = 100, max = 100000),
    textInput('additional_args', label = HTML("Additional arguments <br>(passed to epi2me wf)")),
    hover_action_button('cleanup_space', 'Cleanup Space', button_animation = 'overline-reveal',
                        icon = icon('trash-can'), style = 'color:#fff; background-color:#C0392B; border-color:#922B21;')
  ),
  verbatimTextOutput('nxf_tgs_version')
)

card1 <- card(
  card_header(
    id = 'header1',
    class = 'bg-secondary',
    tags$a('Sessions', tooltip(bsicons::bs_icon("question-circle"), 'Currently active tmux sessions'))
  ),
  card_body(
    tags$div(
      class = 'resizable',
      # the table fills this div, so it follows both the drag handle and the window size
      style = 'resize: vertical; overflow: auto; height: 25vh; min-height: 100px; max-height: 80vh;',
      reactableOutput('table', height = '100%')
    )
  )
)

card2 <- card(
  card_header(
    id = 'header2',
    class = 'bg-secondary',
    tags$a('Session output', tooltip(bsicons::bs_icon("question-circle"), 'Output from the selected nxf-tgs pipeline'))
  ),
  card_body(
    tags$div(
      class = 'resizable',
      style = 'resize: vertical; overflow: auto; min-height: 200px; max-height: 70vh;',
      verbatimTextOutput('stdout')
    )
  )
)

ui <- page_navbar(
  use_hover(),
  useShinyjs(),
  tags$head(
    tags$link(rel = 'stylesheet', type = 'text/css', href = 'style.css')
  ),
  fillable = FALSE,
  title = tags$span(
    tags$span(
      'NXF - TGS app',
      style = 'font-size: 1.2rem; font-weight: bold; margin-left: 0em; color: #0047AB;'
    ),
    tags$span(
      'Nextflow pipeline for ONT merge/rename, report generation, and de novo plasmid/amplicon assembly at BCL',
      style = 'font-size: 0.85rem; font-weight: normal; margin-left: 8em; color: #4B5563;'
    ),
    tags$a(
      href = 'https://github.com/angelovangel/nxf-tgs-app',
      target = '_blank',
      paste0('commit ', git_commit, ' ↗'),
      style = 'font-size: 0.75rem; font-weight: 500; color: #0047AB; margin-left: 3rem; vertical-align: middle; text-decoration: none;'
    )
  ),
  sidebar = sidebar,
  theme = bs_theme(
    version = 5,
    bootswatch = 'flatly',
    primary = '#0047AB',
    secondary = '#4169E1',
    base_font = font_google('Inter'),
    heading_font = font_google('Inter'),
    'font-size-base' = '0.9rem'
  ),
  tags$div(
    class = 'sticky-controls',
    hover_action_button('start', 'Start pipeline', icon = icon('play'), button_animation = 'overline-reveal'),
    hover_action_button('show_session', 'Show session', icon = icon('expand'), button_animation = 'overline-reveal'),
    hover_action_button('show_run_log', 'Show run log', icon = icon('file-lines'), button_animation = 'overline-reveal'),
    hover_action_button('show_urls', 'Show user data URLs', button_animation = 'overline-reveal'),
    hover_action_button('reset', 'Reset inputs', icon = icon('rotate-right'), button_animation = 'overline-reveal'),
    hover_action_button('kill', 'Kill session', icon = icon('xmark'), style = 'color:#0047AB;', button_animation = 'overline-reveal')
  ),
  card1,
  card2
)

### secure app -----------------------------###
ui <- secure_app(ui,theme = "simplex", fab_position = "none")
credentials <- readRDS("credentials.rds")


server <- function(input, output, session) {
  
  ### secure app -----------------------------###
  res_auth <- secure_server(
    check_credentials = check_credentials(credentials)
  )
  
  # start with start deactivated, activate only when minimum args selected
  shinyjs::disable('start')
  
  default_path <- Sys.getenv('DEFAULT_PATH') # path for shinyFiles volumes
  if (default_path == "") default_path <- "~"
  
  miniserve_path <- Sys.getenv('MINISERVE_PATH') # path where the files to share will be served
  if (miniserve_path == "") miniserve_path <- "miniserve"
  volumes <- c(ont_data = default_path, getVolumes()())
  get_nxftgs_ver <- paste0(
    "git ls-remote ", "https://github.com/angelovangel/nxf-tgs.git", " HEAD | awk '{print substr($1, 1, 8)}'"
  ) 
  
  # nxftgs_ver <- system(get_nxftgs_ver, intern = T)
  # output$nxf_tgs_version <- renderText({
  #   paste0("nxf-tgs commit: " , nxftgs_ver)
  #   })
  
  shinyDirChoose(
    input, 
    "fastq_folder", 
    roots = volumes,
    session = session,
    restrictions = system.file(package = "base"))
  
  empty_df <- data.frame(
    session_id = NA,
    pipeline = NA,
    started = NA,
    runtime = NA,
    pipeline_runtime = NA,
    status = NA,
    size = NA,
    results = NA
    #command = NA,
    #active = NA,
    #attached = NA
    #session_path = NA
  )
  
  ### REACTIVES ###
  
  tmux_sessions <- reactive({
    invalidateLater(3000, session)
    oldw <- getOption("warn")
    options(warn = -1)
    tmuxinfo <- system2("bin/tmux-info.sh", stdout = TRUE, stderr = TRUE)
    ###
    # write nxf log
    # write_nxf_status(nxflog)
    # nxf_info <- read.csv(nxflog, header = T)
    nxf_info <- nxf_log(".")
    ###
    options(warn = oldw)
    
    if (length(tmuxinfo) == 0 || any(str_detect(tmuxinfo, 'no server|error|failed')) || all(!nzchar(tmuxinfo))) {
      empty_df
    } else {
      df <- data.frame(
        session_id = str_split_i(tmuxinfo, " ", 2),
        pipeline = NA,
        started = as.POSIXct(as.numeric(str_split_i(tmuxinfo, " ", 1)), origin = "1970-01-01"),
        runtime = NA,
        pipeline_runtime = NA,
        status = NA,
        size = NA,
        results = NA
      )
      
    # filter out tmux sessions that don't belong to this app
    df <- 
      df %>%
      filter(str_detect(session_id, '^[A-Za-z0-9]{8}$'))
   
    # add status etc from nxflog
    df$status <- sapply(df$session_id, function(x) {
      
      status_info <- nxf_info[str_detect(nxf_info$COMMAND, x), ]$STATUS[1]
      if (is.na(status_info)) {
        status_info <- 'NA'
      }
      if (length(status_info) == 0) {
        "<a style='color:orange';> STARTING </a>"
      } else if (str_trim(status_info) == "-") {
        "<a style='color:orange;'> RUNNING </a>"
      } else if (str_trim(status_info) == "OK") {
        #"OK"
        "<a style='color:green;'> OK </a>"
      } else if(str_trim(status_info) == "ERR") {
        "<a style='color:red;'> ERR </a>"
      } else {
        status_info
      }
    })
    df$status <- as.character(df$status) # avoid a warning if status is not atomic
    df$pipeline_runtime = sapply(df$session_id, function(x) { nxf_info[str_detect(nxf_info$COMMAND, x), ]$DURATION })
    df$pipeline = sapply(df$session_id, function(x) {
      command <- nxf_info[str_detect(nxf_info$COMMAND, x), ]$COMMAND
      str_extract(command, "(?<=--pipeline\\s)\\S+") 
    }) 
    
    df <- df %>% mutate(
        status = ifelse(str_detect(status, "-"), "RUNNING", status),
        runtime = prettyunits::pretty_dt(difftime(Sys.time(), started), compact = T)
      ) %>%
      arrange(started)
    # Add tar size if exists
    df$size <- vapply(df$session_id, function(id) {
      tar_name <- paste0(id, ".tar.gz")
      tar_path <- file.path("www", tar_name)
      if (!is.na(id) && file.exists(tar_path)) {
        prettyunits::pretty_bytes(file.size(tar_path))
      } else {
        "-"
      }
    }, character(1))

    # Add direct download link if tarball exists
    df$results <- vapply(df$session_id, function(id) {
      tar_name <- paste0(id, ".tar.gz")
      tar_path <- file.path("www", tar_name)
      if (!is.na(id) && file.exists(tar_path)) {
        paste0('<a href="', tar_name, '" download>Download ', id, '</a>')
      } else {
        "-"
      }
    }, character(1))
    df
    }
  })

  
  samplesheet <- reactive({
    file <- input$upload
  })
  
  
  # NULL is returned here if no rows are selected
  row_selected1 <- reactive({
    getReactableState('table', 'selected')
  })
  
  row_selected <- row_selected1 %>% throttle(1000)
  
  # when no row selected, make sure session_selected() is not NA
  session_selected <- reactive({
    tmux_sessions()[row_selected(), ]$session_id
  })
  
  
  # this has to be "--assembly_tool canu --large_construct" # note the quotes
  assembly_args <- reactive({
    add_args <- if (!is.null(input$additional_args) && nzchar(input$additional_args)) input$additional_args else ""
    if (identical(input$pipeline, 'wf-clone-validation')) {
      tool <- if (!is.null(input$assembly_tool)) input$assembly_tool else 'flye'
      large <- if (isTRUE(input$large_construct)) '--large_construct' else ''
      clean_args <- trimws(paste('--assembly_tool', tool, large, add_args))
      paste0('"', clean_args, '"')
    } else if (identical(input$pipeline, 'wf-amplicon')) {
      min_len <- if (!is.null(input$min_read_len)) input$min_read_len else 300
      clean_args <- trimws(paste('--min_read_length', min_len, add_args))
      paste0('"', clean_args, '"')
    } else {
      ""
    }
  })
  
  
  ### OUTPUTS ###
  # show selection
  output$stdout <- renderText({
    path <- tryCatch(parseDirPath(volumes, input$fastq_folder), error = function(e) "")
    current_profile <- if (!is.null(input$profile) && length(input$profile) > 0) paste(input$profile, collapse = ",") else 'singularity'
    sheet <- samplesheet()
    sheet_name <- if (!is.null(sheet) && !is.null(sheet$name)) sheet$name else "None"
    
    paste0(
      "Selected parameters: \n",
      "-----------------------\n",
      "pipeline: ", if (!is.null(input$pipeline)) input$pipeline else "", "\n",
      "fastq path: ", path, "\n",
      "samplesheet: ", sheet_name, "\n",
      "profile: ", current_profile, "\n",
      "assembly_args: ", assembly_args(), "\n"
    )
  })
  
  output$table <- renderReactable({
    reactable(
      empty_df,
      #tmux_sessions(),
      pagination = FALSE, highlight = TRUE, height = '100%', compact = T, 
      fullWidth = T, selection = 'single', onClick = 'select', #defaultSelected = 1,
      theme = reactableTheme(
        rowSelectedStyle = list(backgroundColor = "#eee", boxShadow = "inset 2px 0 0 0 #7B241C")
      ),
      style = list(fontSize = '90%'),
      columns = list(
        started = colDef(format = colFormat(datetime = T, locales = 'en-GB'), width = 180),
        results = colDef(html = TRUE, width = 150),
        status = colDef(html = TRUE)
      )
    )
  })
  
  # remember the selected session by id (not row index), so the selection
  # survives sessions being added/removed between refreshes
  selected_session_id <- reactiveVal(NULL)
  observeEvent(row_selected1(), {
    sid <- isolate(tmux_sessions())[row_selected1(), ]$session_id
    if (length(sid) == 1 && !is.na(sid)) selected_session_id(sid)
  }, ignoreNULL = TRUE)

  # push new data only when the sessions refresh; do not depend on the
  # selection itself, otherwise each selection change re-sends the data
  # (which resets the selection client-side) and the table flickers
  observeEvent(tmux_sessions(), {
    df <- tmux_sessions()
    sid <- isolate(selected_session_id())
    idx <- if (is.null(sid)) NULL else match(sid, df$session_id)
    updateReactable('table', data = df, selected = idx, session = session)
  })
  
  # tar whnen ready and place in www
  # decide if ready by looking at the nxflog (OK for finished)
  observe({
  df <- tmux_sessions()
  for (id in df$session_id) {
    if (!is.na(id) && pipeline_finished(df = df, id = id)) {
    #if ( !is.na(id) && (df[df$session_id == id, ]$status == 'OK') ) {
      tar_path <- file.path("www", paste0(id, ".tar.gz"))
      outdir <- file.path("output", id)
      if (!file.exists(tar_path) && dir.exists(outdir)) {
        # Create tarball in www folder
        system2("tar", args = c("-czf", tar_path, "-C", "output", id))
      }
    }
  }
})

  observe({
    if(!is.integer(input$fastq_folder)) {
      shinyjs::enable('start')
    }
  })
  
  observe({
    if ('test' %in% input$profile) {
      shinyjs::hide('inputs')
      shinyjs::enable('start')
    } else {
      shinyjs::show('inputs')
    }
  })
  
  # reset inputs
  observeEvent(input$reset, {
    session$reload()
  })
  
  
  # main call
  observeEvent(input$start, {
    session_id <- digest(runif(1), algo = 'crc32')
    new_session_name <- session_id #paste0(session_id, "-", input$pipeline)
    selectedFolder <- tryCatch(parseDirPath(volumes, input$fastq_folder), error = function(e) "")
    profile_arg <- if (!is.null(input$profile) && length(input$profile) > 0) paste(input$profile, collapse = ",") else 'singularity'
    is_test <- 'test' %in% input$profile
    nxf_ver_val <- if (!is.null(input$nxf_ver)) input$nxf_ver else '24.10.9'
    cpus_val <- if (!is.null(input$cpus)) input$cpus else 32
    max_reads_val <- suppressWarnings(as.integer(input$max_reads))
    max_reads_arg <- if (!is.null(max_reads_val) && length(max_reads_val) == 1 && !is.na(max_reads_val) && max_reads_val >= 1) paste('--max_reads', max_reads_val) else ''
    sheet <- samplesheet()
    sheet_path <- if (!is.null(sheet) && !is.null(sheet$datapath)) sheet$datapath else ""

    # an empty --reads/--samplesheet becomes Boolean true in nextflow, so do not start without them
    if (!is_test) {
      if (length(selectedFolder) != 1 || !nzchar(selectedFolder) || !dir.exists(selectedFolder)) {
        notify_failure(text = 'Select a reads folder (fastq_pass or bam_pass) first', position = 'center-bottom')
        return()
      }
      if (length(sheet_path) != 1 || !nzchar(sheet_path) || !file.exists(sheet_path)) {
        notify_failure(text = 'Upload a samplesheet first', position = 'center-bottom')
        return()
      }
    }

    # launch new clean! session
    args1 <- c('new', '-d', '-s', new_session_name, '-x', '120', '-y', '30', "'bash --login'") # add 'bash --login' to prevent R from inheriting from previous tmux sessions?
    system2('tmux', args = args1)
    
    # execute command in the new session - this is application-specific, everything else is common
    tmux_command <- paste(
      #paste0('NXF_VER=', input$nxf_ver),
      'nextflow', 'run', 'angelovangel/nxf-tgs', 
      '--pipeline', input$pipeline,
      if (is_test) '' else paste0('--reads ', selectedFolder),
      if (is_test) '' else paste0('--samplesheet ', sheet_path),
      # allows per session cleanup
      '--outdir', file.path('output', session_id),
      '--nxf_ver', nxf_ver_val,
      '--cpus', cpus_val,
      max_reads_arg,
      '--assembly_args', assembly_args(), # these are given as "--large_construct --assembly_tool canu"
      '-profile', profile_arg,
      # allows per session cleanup
      '-w', file.path('work', session_id),
      #'-name', paste0(session_id, '_', session_id), # use for nextflow log to get status etc
      sep = ' '
      )
    
    tmux_command <- paste0("'", tmux_command, "'") # wrap the whole command in single quotes
    args2 <- c('send-keys', '-t', new_session_name, tmux_command, 'C-m')
    
    write(paste0(Sys.time(), " ", tmux_command), file = "logs/nxf-runs.log", append = TRUE)
    system2('tmux', args = args2)
    
    notify_success(text = paste0('Started session: ', session_id), position = 'center-bottom')
  })
  
  observeEvent(input$show_session, {
    withCallingHandlers({
      shinyjs::html(id = "stdout", "")
      #args <- paste0(' a', ' -t ', session_selected)
      args <- c('capture-pane', '-S', '-', '-E', '-', '-pt', session_selected())
      
      p <- processx::run(
        'tmux', args = args,
        stdout_callback = function(line, proc) {message(line)},
        #stdout_line_callback = function(line, proc) {message(line)},
        stderr_to_stdout = TRUE,
        error_on_status = FALSE
      )
    },
    message = function(m) {
      shinyjs::html(id = "stdout", html = m$message, add = T);
      #runjs("document.getElementById('stdout').parentElement.scrollTo(0,1e9);")
      runjs("document.getElementById('stdout').parentElement.scrollTo({ top: 1e9, behavior: 'smooth' });")
    }
    )
  })
  
  observeEvent(input$show_run_log, {
    withCallingHandlers({
      shinyjs::html(id = "stdout", "")
      log_file <- file.path("output", session_selected(), "pipeline.log")
      if (file.exists(log_file)) {
        p <- processx::run(
          'cat', args = log_file,
          stdout_callback = function(line, proc) {message(line)},
          stderr_to_stdout = TRUE,
          error_on_status = FALSE
        )
      } else {
        message(paste0("Log file not found: ", log_file, "\n"))
      }
    },
    message = function(m) {
      shinyjs::html(id = "stdout", html = m$message, add = T);
      runjs("document.getElementById('stdout').parentElement.scrollTo({ top: 1e9, behavior: 'smooth' });")
    }
    )
  })
  
  # copy to miniserve_path/ and show user URLs
  observeEvent(input$show_urls, {
    shinyjs::html(id = 'stdout', '')
    
    miniserver <- ip[1]
    df <- tmux_sessions()
    id <- session_selected()
    
    if (!is.na(id) && pipeline_finished(df = df, id = id)) {
      usersdirs <- list.dirs(paste0('output/', id), recursive = F)
      users <- fs::path_file(usersdirs)
      
      shinyjs::html('stdout', paste0('Analysis contains ', length(users), ' users. Datashare URLs:\n------------------------------------\n'), add = T)
      
      url_ui_list <- list()
      
      withProgress(message = 'Preparing archives...', value = 0, {
        n_users <- length(users)
        for (i in seq_along(users)) {
          u <- users[i]
          incProgress(1/n_users, detail = paste("User", i, "of", n_users))
          
          tar_name <- paste0(id, '-', u, '-', digest(paste0(id,u), algo = 'crc32'), '.tar.gz')
          tar_path <- file.path(miniserve_path, tar_name)
          
          if (!file.exists(tar_path) && dir.exists(miniserve_path)) {
            system2('tar', args = c('-czf', tar_path, '-C', 'output', file.path(id, u))) 
          }
          url <- paste0('http://', miniserver, ":8080/", tar_name)
          
          # Output plain text URL to stdout
          shinyjs::html('stdout', paste0(url, '\n'), add = T)
          
          clip_svg <- gsub("'", "\\\\'", gsub("\n", "", as.character(bsicons::bs_icon("clipboard"))))
          check_svg <- gsub("'", "\\\\'", gsub("\n", "", as.character(bsicons::bs_icon("check-lg"))))
          
          # Robust JS copy code that avoids Bootstrap Modal focus trap
          js_code <- paste0(
            "var text = '", url, "'; var s = this; ",
            "var cb = function() { s.innerHTML = '", check_svg, "'; s.style.color = 'green'; ",
            "setTimeout(function() { s.innerHTML = '", clip_svg, "'; s.style.color = '#0047AB'; }, 2000); }; ",
            "if (navigator.clipboard && window.isSecureContext) { navigator.clipboard.writeText(text).then(cb); } else { ",
            "var t = document.createElement('textarea'); t.value = text; t.style.position = 'fixed'; t.style.opacity = '0'; ",
            "s.parentNode.appendChild(t); t.focus(); t.select(); try { document.execCommand('copy'); cb(); } catch (err) {} ",
            "s.parentNode.removeChild(t); }"
          )
          
          url_div <- tags$div(
            style = "display: flex; align-items: center; justify-content: space-between; margin-bottom: 10px; padding: 10px; background-color: #f8f9fa; border-radius: 5px; border: 1px solid #dee2e6;",
            tags$span(style = "font-family: monospace; word-break: break-all;", url),
            tags$span(
              style = "cursor:pointer; color:#0047AB; margin-left:15px; font-size: 1.2em;",
              onclick = js_code,
              title = "Copy URL",
              HTML(as.character(bsicons::bs_icon("clipboard")))
            )
          )
          url_ui_list[[length(url_ui_list) + 1]] <- url_div
        }
      })
      
      myfile <- list.files(path = miniserve_path, pattern = id, full.names = T)[1]
      finfo <- file.info(myfile)
      expdays <- difftime(finfo$mtime+(60*60*24*14), Sys.time(), units = 'days') %>% as.numeric() %>% round()
      
      shinyjs::html('stdout', paste0('------------------------------------\n(will expire in ', expdays, ' days)\n'), add = T)
      
      showModal(modalDialog(
        title = paste0("Datashare URLs (", length(users), " users)"),
        tags$p(paste0("These URLs will expire in ", expdays, " days."), style = "color: #6c757d; margin-bottom: 15px;"),
        tagList(url_ui_list),
        size = "l",
        easyClose = TRUE,
        footer = modalButton("Close")
      ))
      
    } else {
      shinyjs::html('stdout', 'Pipeline not finished or no session selected!', add = F)    
    }
  })
  
  # kill session (and delete data)
  observeEvent(input$kill, {
   
    args <- paste0('kill-session -t ', session_selected())
    if (!is.null(row_selected())) {
      # kill session
      system2('tmux', args = args)
     
      
      # Remove tarball from www
      tar_path <- file.path("www", paste0(session_selected(), ".tar.gz"))
      if (file.exists(tar_path)) {
        file.remove(tar_path)
      }
      
      # Remove output directory
      outdir <- file.path("output", session_selected())
      if (dir.exists(outdir)) {
        unlink(outdir, recursive = TRUE)
      }
      
      # Remove work directory
      outdir <- file.path("work", session_selected())
      if (dir.exists(outdir)) {
        unlink(outdir, recursive = TRUE)
      }
      notify_success(text = paste0('Session ', session_selected(), ' killed!'), position = 'center-bottom')
    } else {
      notify_failure('Select session first!', timeout = 2000, position = 'center-bottom')
    }  
  })

  # cleanup space: remove www/ and work/ subdirs for sessions no longer active in tmux
  observeEvent(input$cleanup_space, {
    # Get active tmux session names via plain `tmux ls`
    # output format: "b488e891: 1 windows (created ...)"  -> extract part before ':'
    tmux_ls_raw <- tryCatch(
      system2('tmux', args = 'ls', stdout = TRUE, stderr = FALSE),
      error = function(e) character(0)
    )
    session_names <- sub(':.*', '', tmux_ls_raw)  # everything before the first colon
    # Keep only 8-char alphanumeric IDs (our session naming pattern)
    active_ids <- session_names[grepl('^[A-Za-z0-9]{8}$', session_names)]
    
    removed <- character(0)
    
    # Helper: remove inactive subdirs from a given parent directory
    cleanup_dir <- function(parent) {
      if (!dir.exists(parent)) return()
      subdirs <- list.dirs(parent, recursive = FALSE, full.names = FALSE)
      inactive <- subdirs[grepl('^[A-Za-z0-9]{8}$', subdirs) & !(subdirs %in% active_ids)]
      for (d in inactive) {
        full_path <- file.path(parent, d)
        unlink(full_path, recursive = TRUE)
        removed <<- c(removed, full_path)
      }
    }
    
    cleanup_dir('www')
    cleanup_dir('work')
    cleanup_dir('output')
    
    # Also remove orphaned tarballs from www/
    if (dir.exists('www')) {
      tarballs <- list.files('www', pattern = '\\.tar\\.gz$', full.names = TRUE)
      for (tb in tarballs) {
        id_match <- regmatches(basename(tb), regexpr('^[A-Za-z0-9]{8}', basename(tb)))
        if (length(id_match) == 1 && !(id_match %in% active_ids)) {
          file.remove(tb)
          removed <- c(removed, tb)
        }
      }
    }
    
    if (length(removed) == 0) {
      notify_success(text = 'Cleanup: nothing to remove.', position = 'center-bottom')
    } else {
      notify_success(
        text = paste0('Cleanup done! Removed:\n', paste(removed, collapse = '\n')),
        position = 'center-bottom'
      )
    }
  })
  
}

shinyApp(ui, server)

