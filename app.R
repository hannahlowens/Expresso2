library(shiny)
library(bslib)
library(udpipe)
library(dplyr)
library(stringr)
library(htmltools)
library(ggplot2)
library(DT)

# --- 1. Load or Download UDPipe Model ---
model_file <- "english-ewt-ud-2.5-191206.udpipe"
if (!file.exists(model_file)) {
  message("Downloading English UDPipe model (one-time setup)...")
  dl <- udpipe_download_model(language = "english-ewt")
  model_file <- dl$file_model
}
ud_model <- udpipe_load_model(model_file)

# --- 2. Style Dictionaries & Stopwords ---
weak_verbs <- c("be", "is", "am", "are", "was", "were", "been", "being",
                "have", "has", "had", "do", "does", "did", "get", "got", 
                "gotten", "make", "made", "go", "went", "gone", "seem", "appear")

filler_words <- c("just", "really", "very", "actually", "basically", "literally",
                  "quite", "rather", "somewhat", "perhaps", "maybe", "simply",
                  "totally", "completely", "absolutely", "definitely", "certainly")

stopwords_list <- c("the", "a", "an", "and", "or", "but", "in", "on", "at", "to",
                    "for", "of", "with", "by", "from", "up", "about", "into", "over",
                    "after", "is", "are", "was", "were", "be", "been", "being",
                    "have", "has", "had", "do", "does", "did", "it", "its", "this",
                    "that", "these", "those", "i", "you", "he", "she", "we", "they",
                    "as", "if", "when", "than", "because", "while", "where", "so")

nominalization_suffixes <- "(tion|sion|ment|ence|ance|ity|ness)$"

llm_vocab <- c(
  "delve", "tapestry", "testament", "underscore", "highlight", "pivotal",
  "crucial", "vital", "nuance", "nuanced", "multifaceted", "intricate",
  "foster", "bolster", "garner", "spearhead", "elevate", "seamless",
  "seamlessly", "meticulous", "meticulously", "realm", "landscape",
  "paradigm", "synergy", "beacon", "intricacy", "myriad", "plethora",
  "embody", "embodies", "transformative", "groundbreaking", "framework",
  "highlights"
)

llm_phrases_regex <- paste0(
  "\\b(",
  paste(c(
    "it is worth noting", "it's worth noting", "in conclusion",
    "moreover", "furthermore", "additionally", "on the other hand",
    "in summary", "in today's fast-paced world", "serves as a testament",
    "plays a crucial role", "plays a pivotal role", "a rich tapestry",
    "not only .* but also"
  ), collapse = "|"),
  ")\\b"
)

# --- 3. NLP Analysis Function ---
analyze_text <- function(raw_text) {
  if (is.null(raw_text) || nchar(trimws(raw_text)) == 0) return(NULL)
  
  anno <- udpipe_annotate(ud_model, x = raw_text)
  df <- as.data.frame(anno)
  
  if (nrow(df) == 0) return(NULL)
  
  # Filter out multi-word token summary rows (e.g., "1-2")
  df <- df %>% filter(!str_detect(token_id, "-"))
  
  # Compute exact start and end character offsets in raw_text
  n_tok <- nrow(df)
  starts <- integer(n_tok)
  ends <- integer(n_tok)
  cursor <- 1L
  total_len <- nchar(raw_text)
  
  for (i in seq_len(n_tok)) {
    tok <- df$token[i]
    remaining <- substr(raw_text, cursor, total_len)
    pos <- regexpr(tok, remaining, fixed = TRUE)[1]
    
    if (pos > 0) {
      starts[i] <- cursor + pos - 1L
      ends[i] <- starts[i] + nchar(tok) - 1L
      cursor <- ends[i] + 1L
    } else {
      starts[i] <- NA_integer_
      ends[i] <- NA_integer_
    }
  }
  
  df$tok_start <- starts
  df$tok_end <- ends
  
  # Calculate sentence word counts (excluding punctuation)
  sent_lengths <- df %>%
    filter(upos != "PUNCT") %>%
    group_by(sentence_id) %>%
    summarise(
      word_count = n(),
      preview = paste(head(token, 6), collapse = " "),
      .groups = "drop"
    )
  
  # Detect Clustered Nouns (3+ consecutive NOUN or PROPN tags within a sentence)
  df <- df %>%
    group_by(sentence_id) %>%
    mutate(
      is_noun = upos %in% c("NOUN", "PROPN"),
      noun_run_id = cumsum(is_noun & !lag(is_noun, default = FALSE))
    ) %>%
    group_by(sentence_id, noun_run_id, is_noun) %>%
    mutate(
      noun_cluster_len = ifelse(is_noun, n(), 0L),
      flag_noun_cluster = is_noun & noun_cluster_len >= 3
    ) %>%
    ungroup()
  
  # Find character spans of multi-word LLM phrases in raw_text
  phrase_matches <- gregexpr(llm_phrases_regex, raw_text, ignore.case = TRUE, perl = TRUE)[[1]]
  phrase_flags <- rep(FALSE, nrow(df))
  
  if (phrase_matches[1] != -1) {
    match_starts <- as.integer(phrase_matches)
    match_ends <- match_starts + attr(phrase_matches, "match.length") - 1L
    
    for (m in seq_along(match_starts)) {
      in_span <- !is.na(df$tok_start) & df$tok_start >= match_starts[m] & df$tok_end <= match_ends[m]
      phrase_flags <- phrase_flags | in_span
    }
  }
  
  # Join sentence metrics and flag all style rules
  df <- df %>%
    left_join(sent_lengths %>% select(sentence_id, word_count), by = "sentence_id") %>%
    mutate(
      is_word = upos != "PUNCT",
      flag_passive   = dep_rel %in% c("aux:pass", "nsubj:pass"),
      flag_weak_verb = upos %in% c("VERB", "AUX") & tolower(lemma) %in% weak_verbs,
      flag_filler    = tolower(token) %in% filler_words | (upos == "ADV" & str_ends(tolower(token), "ly")),
      flag_nominal   = upos == "NOUN" & nchar(token) > 6 & str_detect(tolower(token), nominalization_suffixes),
      flag_long_sent = is_word & word_count > 25,
      flag_short_sent = is_word & word_count < 6,
      flag_llm_punct = upos == "PUNCT" & (
        str_detect(token, "^(-{2,3}|—|–)$") |
          (token == "-" & (lag(token, default = "") == "-" | lead(token, default = "") == "-"))
      ),
      flag_llm_word  = (is_word & tolower(lemma) %in% llm_vocab) | phrase_flags,
      flag_llm_tell  = flag_llm_punct | flag_llm_word
    )
  
  # Top content words (lemmatized, excluding punctuation & stopwords)
  freq_table <- df %>%
    filter(is_word, !tolower(lemma) %in% stopwords_list, nchar(lemma) > 2) %>%
    mutate(lemma_clean = tolower(lemma)) %>%
    count(lemma_clean, upos, sort = TRUE, name = "Count") %>%
    rename(Lemma = lemma_clean, `Part of Speech` = upos)
  
  return(list(tokens = df, sent_lengths = sent_lengths, freq_table = freq_table))
}

# --- 4. HTML Span Builder (Clean Highlights, No Hover Tooltips) ---
render_highlighted_html <- function(raw_text, df, active_metrics, selected_word = NULL) {
  if (is.null(raw_text) || nchar(raw_text) == 0) return("")
  if (is.null(df)) return(htmlEscape(raw_text))
  
  tokens <- df %>% filter(!is.na(tok_start) & !is.na(tok_end)) %>% arrange(tok_start)
  
  out <- ""
  cursor <- 1L
  
  for (i in seq_len(nrow(tokens))) {
    tok <- tokens[i, ]
    
    if (tok$tok_start > cursor) {
      gap <- substr(raw_text, cursor, tok$tok_start - 1L)
      out <- paste0(out, htmlEscape(gap))
    }
    
    classes <- c()
    if ("passive" %in% active_metrics && tok$flag_passive)           classes <- c(classes, "hl-passive")
    if ("weak_verb" %in% active_metrics && tok$flag_weak_verb)       classes <- c(classes, "hl-weak")
    if ("filler" %in% active_metrics && tok$flag_filler)             classes <- c(classes, "hl-filler")
    if ("nominal" %in% active_metrics && tok$flag_nominal)           classes <- c(classes, "hl-nominal")
    if ("noun_cluster" %in% active_metrics && tok$flag_noun_cluster) classes <- c(classes, "hl-cluster")
    if ("llm_tell" %in% active_metrics && tok$flag_llm_tell)         classes <- c(classes, "hl-llm")
    if ("long_sent" %in% active_metrics && tok$flag_long_sent)       classes <- c(classes, "hl-long")
    if ("short_sent" %in% active_metrics && tok$flag_short_sent)     classes <- c(classes, "hl-short")
    
    if (!is.null(selected_word) &&
        tolower(tok$lemma) == selected_word$Lemma &&
        tok$upos == selected_word$`Part of Speech`) {
      classes <- c(classes, "hl-selected-word")
    }
    
    raw_tok <- substr(raw_text, tok$tok_start, tok$tok_end)
    escaped_tok <- htmlEscape(raw_tok)
    
    if (length(classes) > 0) {
      wrapped <- escaped_tok
      for (cls in classes) {
        wrapped <- sprintf("<span class='hl-tag %s'>%s</span>", cls, wrapped)
      }
      out <- paste0(out, wrapped)
    } else {
      out <- paste0(out, escaped_tok)
    }
    
    cursor <- tok$tok_end + 1L
  }
  
  if (cursor <= nchar(raw_text)) {
    out <- paste0(out, htmlEscape(substr(raw_text, cursor, nchar(raw_text))))
  }
  
  return(out)
}

# --- 5. UI Layout & Single-Window Editor JS ---
sample_text <- paste0(
  "The software system architecture implementation was completed by the engineering team yesterday. ",
  "Moreover, it is worth noting that this milestone underscores a pivotal shift -- there are basically several ",
  "very significant improvements that were made in order to ensure that the overall performance of the application ",
  "is totally optimized for end users who might experience slow loading times during peak operational hours.\n\n",
  "Write clearly. Cut clutter.\n\n",
  "Simply put, good writing requires active verbs, varied rhythm, and concise phrasing."
)

editor_js <- HTML("
  function getEditorPlainText(el) {
    return el.innerText.replace(/\\r\\n/g, '\\n');
  }

  function saveCaretOffset(el) {
    const sel = window.getSelection();
    if (!sel || sel.rangeCount === 0) return null;
    const range = sel.getRangeAt(0);
    if (!el.contains(range.startContainer)) return null;
    const preRange = range.cloneRange();
    preRange.selectNodeContents(el);
    preRange.setEnd(range.startContainer, range.startOffset);
    return preRange.toString().length;
  }

  function restoreCaretOffset(el, offset) {
    if (offset === null || offset === undefined) return;
    const sel = window.getSelection();
    const range = document.createRange();
    let charCount = 0;
    let found = false;

    function traverse(node) {
      if (found) return;
      if (node.nodeType === Node.TEXT_NODE) {
        const nextCount = charCount + node.length;
        if (offset <= nextCount) {
          range.setStart(node, Math.max(0, offset - charCount));
          range.collapse(true);
          found = true;
        }
        charCount = nextCount;
      } else {
        for (let i = 0; i < node.childNodes.length; i++) {
          traverse(node.childNodes[i]);
          if (found) return;
        }
      }
    }

    traverse(el);
    if (found) {
      sel.removeAllRanges();
      sel.addRange(range);
    }
  }

  $(document).on('shiny:connected', function() {
    const editor = document.getElementById('unified_editor');
    if (!editor) return;

    Shiny.setInputValue('editor_text', getEditorPlainText(editor));

    editor.addEventListener('input', function() {
      Shiny.setInputValue('editor_text', getEditorPlainText(editor));
    });

    editor.addEventListener('paste', function(e) {
      e.preventDefault();
      const text = (e.clipboardData || window.clipboardData).getData('text/plain');
      document.execCommand('insertText', false, text);
    });
  });

  Shiny.addCustomMessageHandler('updateEditorHTML', function(msg) {
    const editor = document.getElementById('unified_editor');
    if (!editor) return;

    const currentText = getEditorPlainText(editor);
    if (msg.force || currentText === msg.raw_text) {
      const hadFocus = (document.activeElement === editor);
      const caretPos = hadFocus ? saveCaretOffset(editor) : null;
      editor.innerHTML = msg.html;
      if (hadFocus && caretPos !== null) {
        restoreCaretOffset(editor, caretPos);
      }
    }
  });

  Shiny.addCustomMessageHandler('copyEditorText', function(msg) {
    const editor = document.getElementById('unified_editor');
    if (!editor) return;
    const text = getEditorPlainText(editor);

    function showCopiedFeedback() {
      const btn = document.getElementById('copy_btn');
      if (!btn) return;
      const origHTML = btn.innerHTML;
      btn.innerHTML = 'Copied!';
      btn.classList.remove('btn-outline-primary');
      btn.classList.add('btn-success');
      setTimeout(function() {
        btn.innerHTML = origHTML;
        btn.classList.remove('btn-success');
        btn.classList.add('btn-outline-primary');
      }, 1600);
    }

    if (navigator.clipboard && window.isSecureContext) {
      navigator.clipboard.writeText(text).then(showCopiedFeedback);
    } else {
      const tmp = document.createElement('textarea');
      tmp.value = text;
      document.body.appendChild(tmp);
      tmp.select();
      document.execCommand('copy');
      document.body.removeChild(tmp);
      showCopiedFeedback();
    }
  });
")

ui <- page_navbar(
  title = "Expresso R",
  theme = bs_theme(version = 5, bootswatch = "flatly"),
  fillable = TRUE,
  
  tags$head(
    tags$style(HTML("
      .col-panel-scroll {
        max-height: calc(100vh - 95px);
        overflow-y: auto;
      }
      .unified-editor {
        font-family: 'Georgia', serif;
        font-size: 1.06rem;
        line-height: 1.9;
        background: #ffffff;
        padding: 1.25rem 1.4rem;
        border: 1px solid #ced4da;
        border-radius: 0.375rem;
        height: 100%;
        min-height: 560px;
        max-height: calc(100vh - 165px);
        overflow-y: auto;
        white-space: pre-wrap;
        word-wrap: break-word;
        outline: none;
        transition: border-color 0.15s ease-in-out, box-shadow 0.15s ease-in-out;
      }
      .unified-editor:focus {
        border-color: #3498db;
        box-shadow: 0 0 0 0.2rem rgba(52, 152, 219, 0.2);
      }
      .unified-editor:empty:before {
        content: attr(data-placeholder);
        color: #95a5a6;
        pointer-events: none;
      }
      .hl-tag { padding: 1px 2px; border-radius: 3px; }
      .hl-passive   { background-color: rgba(231, 76, 60, 0.28);  border-bottom: 2px solid #e74c3c; }
      .hl-weak      { background-color: rgba(241, 196, 15, 0.35); border-bottom: 2px solid #f39c12; }
      .hl-filler    { background-color: rgba(155, 89, 182, 0.25); border-bottom: 2px solid #9b59b6; }
      .hl-nominal   { background-color: rgba(52, 152, 219, 0.25); border-bottom: 2px solid #3498db; }
      .hl-cluster   { background-color: rgba(230, 126, 34, 0.28); border-bottom: 2px solid #e67e22; }
      .hl-long      { background-color: rgba(149, 165, 166, 0.22); }
      .hl-short     { background-color: rgba(26, 188, 156, 0.22); border-bottom: 2px dashed #16a085; }
      .hl-llm       { background-color: rgba(232, 67, 147, 0.22); border-bottom: 2px dotted #e84393; }
      .hl-selected-word {
        background-color: rgba(46, 204, 113, 0.45);
        outline: 2px solid #27ae60;
        font-weight: bold;
        border-radius: 3px;
      }
      .metric-badge { float: right; font-weight: bold; }
      .status-pill  { font-size: 0.78rem; color: #6c757d; }
      .rhythm-bar-wrap {
        /* Compact styling for Top Repeated Content Words table */
      #word_freq_table table.dataTable {
        font-size: 0.82rem;
      }
      #word_freq_table table.dataTable thead th,
      #word_freq_table table.dataTable tbody td {
        padding: 4px 8px;
      }
      #word_freq_table .dataTables_paginate {
        font-size: 0.78rem;
        padding-top: 4px;
      }
    ")),
    tags$script(editor_js)
  ),
  
  nav_spacer(),
  nav_item(actionButton("about_btn", "About", class = "btn-outline-light btn-sm")),
  
  nav_panel(
    title = "Editor",
    
    # Three-Column Grid: Left Controls (3) | Middle Editor (5) | Right Analytics (4)
    layout_columns(
      col_widths = c(3, 5, 4),
      fill = TRUE,
      
      # COLUMN 1: Scrollable Style Metrics, Document Overview & Export
      card(
        class = "col-panel-scroll",
        card_header(
          class = "d-flex justify-content-between align-items-center",
          tags$strong("Style Metrics"),
          checkboxInput("live_mode", "Live", value = TRUE, width = "auto")
        ),
        card_body(
          p(class = "text-muted small mb-2", "Toggle inline highlights:"),
          uiOutput("metric_controls"),
          hr(),
          uiOutput("summary_stats"),
          hr(),
          downloadButton("download_report", "Export Metrics Report (.md)", class = "btn-outline-secondary btn-sm w-100")
        )
      ),
      
      # COLUMN 2: Flexible Middle Live Style Editor
      card(
        class = "col-panel-scroll",
        card_header(
          class = "d-flex justify-content-between align-items-center flex-wrap gap-2",
          tags$strong("Live Style Editor"),
          div(
            class = "d-flex align-items-center",
            span(class = "status-pill me-2", textOutput("status_text", inline = TRUE)),
            actionButton("copy_btn", "Copy", class = "btn-outline-primary btn-sm me-1"),
            actionButton("clear_btn", "Clear", class = "btn-outline-secondary btn-sm me-1"),
            actionButton("analyze_btn", "Refresh", class = "btn-primary btn-sm")
          )
        ),
        card_body(
          tags$div(
            id = "unified_editor",
            class = "unified-editor",
            contenteditable = "true",
            spellcheck = "true",
            `data-placeholder` = "Start typing or paste your draft here...",
            sample_text
          )
        )
      ),
      
      # COLUMN 3: Stacked Sentence Length Rhythm & Top Repeated Content Words
      div(
        class = "d-flex flex-column gap-3 col-panel-scroll",
        card(
          card_header(
            class = "d-flex justify-content-between align-items-center",
            tags$strong("Sentence Rhythm"),
            uiOutput("rhythm_range_badge", inline = TRUE)
          ),
          card_body(
            class = "py-2",
            uiOutput("rhythm_summary_bar"),
            plotOutput("sent_length_plot", height = "210px")
          )
        ),
        card(
          card_header(
            class = "d-flex justify-content-between align-items-center",
            tags$strong("Top Repeated Content Words"),
            actionButton("clear_word_sel", "Clear", class = "btn-outline-secondary btn-sm")
          ),
          card_body(
            class = "py-2",
            DTOutput("word_freq_table")
          )
        )
      )
    )
  )
)

# --- 6. Server Logic ---
server <- function(input, output, session) {
  
  # About Modal Dialog
  observeEvent(input$about_btn, {
    showModal(modalDialog(
      title = "About Expresso R",
      easyClose = TRUE,
      footer = modalButton("Close"),
      p(
        "Expresso R was created by ",
        tags$strong("Hannah Owens"),
        " (",
        tags$a(
          href = "https://github.com/hannahlowens/Expresso2",
          target = "_blank",
          rel = "noopener noreferrer",
          "github.com/hannahlowens/Expresso2"
        ),
        ") as a standalone R Shiny adaptation of ",
        tags$a(
          href = "https://github.com/mikpanko/expresso",
          target = "_blank",
          rel = "noopener noreferrer",
          "Expresso (mikpanko/expresso)"
        ),
        ", an open-source writing style analyzer originally created by Mikhail Panko to help writers spot passive voice, weak verbs, filler words, and pacing issues."
      ),
      p(
        "This modern R implementation replaces legacy Python NLTK taggers with Universal Dependencies parsing via ",
        tags$code("udpipe"),
        ", adding inline live editing, lemmatized word spotlighting, and LLM-pattern detection."
      ),
      hr(),
      p(
        class = "small text-muted mb-0",
        "Developed by Hannah Owens in collaboration with Google Gemini (2026)."
      )
    ))
  })
  
  # Debounced reactive for live typing
  debounced_text <- reactive({
    input$editor_text
  }) %>% debounce(850)
  
  # Active text source
  analysis_trigger <- reactive({
    if (isTRUE(input$live_mode)) {
      debounced_text()
    } else {
      input$analyze_btn
      isolate(input$editor_text)
    }
  })
  
  # Copy plain text to clipboard
  observeEvent(input$copy_btn, {
    session$sendCustomMessage("copyEditorText", list())
  })
  
  # Clear button handler
  observeEvent(input$clear_btn, {
    session$sendCustomMessage("updateEditorHTML", list(html = "", raw_text = "", force = TRUE))
    session$sendInputMessage("editor_text", "")
  })
  
  # Run NLP pipeline
  analysis_data <- reactive({
    txt <- analysis_trigger()
    analyze_text(txt)
  })
  
  output$status_text <- renderText({
    res <- analysis_data()
    if (is.null(res)) "Ready" else "Synced"
  })
  
  # Deselect row in DataTable
  observeEvent(input$clear_word_sel, {
    proxy <- dataTableProxy("word_freq_table")
    selectRows(proxy, NULL)
  })
  
  # Track clicked row in Repeated Words table
  selected_word_info <- reactive({
    res <- analysis_data()
    sel_idx <- input$word_freq_table_rows_selected
    if (is.null(res) || length(sel_idx) == 0) return(NULL)
    
    res$freq_table[sel_idx, c("Lemma", "Part of Speech")]
  })
  
  # Push updated highlight spans into the unified editor
  observe({
    res <- analysis_data()
    raw_txt <- isolate(analysis_trigger())
    if (is.null(raw_txt)) return()
    
    active <- input$active_metrics
    if (is.null(active)) {
      active <- c("passive", "weak_verb", "filler", "nominal", "noun_cluster", "llm_tell")
    }
    
    html_out <- render_highlighted_html(raw_txt, res$tokens, active, selected_word_info())
    session$sendCustomMessage("updateEditorHTML", list(
      html = as.character(html_out),
      raw_text = raw_txt,
      force = FALSE
    ))
  })
  
  output$metric_controls <- renderUI({
    res <- analysis_data()
    if (is.null(res)) return(NULL)
    df <- res$tokens
    
    n_passive <- sum(df$flag_passive, na.rm = TRUE)
    n_weak    <- sum(df$flag_weak_verb, na.rm = TRUE)
    n_filler  <- sum(df$flag_filler, na.rm = TRUE)
    n_nominal <- sum(df$flag_nominal, na.rm = TRUE)
    n_cluster <- df %>% filter(flag_noun_cluster) %>% distinct(sentence_id, noun_run_id) %>% nrow()
    n_llm     <- sum(df$flag_llm_tell, na.rm = TRUE)
    n_long    <- sum(res$sent_lengths$word_count > 25, na.rm = TRUE)
    n_short   <- sum(res$sent_lengths$word_count < 6, na.rm = TRUE)
    
    selected_vals <- isolate(input$active_metrics)
    if (is.null(selected_vals)) {
      selected_vals <- c("passive", "weak_verb", "filler", "nominal", "noun_cluster", "llm_tell")
    }
    
    checkboxGroupInput(
      "active_metrics",
      label = NULL,
      selected = selected_vals,
      choiceNames = list(
        HTML(sprintf("<span class='hl-tag hl-passive'>Passive Voice</span> <span class='metric-badge'>%d</span>", n_passive)),
        HTML(sprintf("<span class='hl-tag hl-weak'>Weak Verbs</span> <span class='metric-badge'>%d</span>", n_weak)),
        HTML(sprintf("<span class='hl-tag hl-filler'>Fillers & Adverbs</span> <span class='metric-badge'>%d</span>", n_filler)),
        HTML(sprintf("<span class='hl-tag hl-nominal'>Nominalizations</span> <span class='metric-badge'>%d</span>", n_nominal)),
        HTML(sprintf("<span class='hl-tag hl-cluster'>Clustered Nouns (3+)</span> <span class='metric-badge'>%d</span>", n_cluster)),
        HTML(sprintf("<span class='hl-tag hl-llm'>LLM Tells & Dashes</span> <span class='metric-badge'>%d</span>", n_llm)),
        HTML(sprintf("<span class='hl-tag hl-long'>Long Sentences (>25w)</span> <span class='metric-badge'>%d</span>", n_long)),
        HTML(sprintf("<span class='hl-tag hl-short'>Short Sentences (<6w)</span> <span class='metric-badge'>%d</span>", n_short))
      ),
      choiceValues = c("passive", "weak_verb", "filler", "nominal", "noun_cluster", "llm_tell", "long_sent", "short_sent")
    )
  })
  
  output$summary_stats <- renderUI({
    res <- analysis_data()
    raw_txt <- analysis_trigger()
    if (is.null(res) || is.null(raw_txt)) return(NULL)
    df <- res$tokens
    
    total_words       <- sum(df$is_word, na.rm = TRUE)
    chars_with_spaces <- nchar(raw_txt)
    chars_no_spaces   <- nchar(gsub("\\s+", "", raw_txt))
    total_sents       <- nrow(res$sent_lengths)
    avg_len           <- ifelse(total_sents > 0, round(total_words / total_sents, 1), 0)
    read_sec          <- round((total_words / 238) * 60)
    read_str          <- ifelse(read_sec < 60, sprintf("%d sec", read_sec), sprintf("%.1f min", read_sec / 60))
    
    unique_lemmas <- df %>% filter(is_word) %>% pull(lemma) %>% tolower() %>% n_distinct()
    lex_div       <- ifelse(total_words > 0, round((unique_lemmas / total_words) * 100, 1), 0)
    
    n_llm_words <- sum(df$flag_llm_word, na.rm = TRUE)
    n_llm_punct <- sum(df$flag_llm_punct, na.rm = TRUE)
    
    tagList(
      h6("Document Overview"),
      tags$ul(
        class = "list-unstyled small mb-0",
        tags$li(sprintf("Words: %d  |  Sentences: %d", total_words, total_sents)),
        tags$li(sprintf("Characters (with spaces): %d", chars_with_spaces)),
        tags$li(sprintf("Characters (no spaces): %d", chars_no_spaces)),
        tags$li(sprintf("Avg. Sentence Length: %s words", avg_len)),
        tags$li(sprintf("Lexical Diversity: %s%%", lex_div)),
        tags$li(sprintf("LLM Tells: %d words  |  %d dashes", n_llm_words, n_llm_punct)),
        tags$li(sprintf("Est. Reading Time: %s", read_str))
      )
    )
  })
  
  # Compact Range Badge in Rhythm Card Header
  output$rhythm_range_badge <- renderUI({
    res <- analysis_data()
    if (is.null(res) || nrow(res$sent_lengths) == 0) return(NULL)
    wc <- res$sent_lengths$word_count
    span(
      class = "badge bg-light text-dark border fw-normal",
      sprintf("%d–%d words", min(wc), max(wc))
    )
  })
  
  # Proportional Pacing Bar + Compact Counts (Readable at any width)
  output$rhythm_summary_bar <- renderUI({
    res <- analysis_data()
    if (is.null(res) || nrow(res$sent_lengths) == 0) return(NULL)
    
    wc <- res$sent_lengths$word_count
    n_tot   <- length(wc)
    n_short <- sum(wc < 6)
    n_bal   <- sum(wc >= 6 & wc <= 25)
    n_long  <- sum(wc > 25)
    
    pct_short <- round((n_short / n_tot) * 100, 1)
    pct_bal   <- round((n_bal / n_tot) * 100, 1)
    pct_long  <- max(0, 100 - pct_short - pct_bal)
    
    tagList(
      div(
        class = "rhythm-bar-wrap mb-2",
        div(style = sprintf("width: %s%%; background: #1abc9c;", pct_short)),
        div(style = sprintf("width: %s%%; background: #3498db;", pct_bal)),
        div(style = sprintf("width: %s%%; background: #95a5a6;", pct_long))
      ),
      div(
        class = "d-flex justify-content-between small text-muted mb-2",
        span(HTML(sprintf("<span style='color:#16a085;'>&#9679;</span> Short (&lt;6w): <strong>%d</strong>", n_short))),
        span(HTML(sprintf("<span style='color:#2980b9;'>&#9679;</span> Balanced: <strong>%d</strong>", n_bal))),
        span(HTML(sprintf("<span style='color:#7f8c8d;'>&#9679;</span> Long (&gt;25w): <strong>%d</strong>", n_long)))
      )
    )
  })
  
  # Clean Continuous Sparkline-Style Pacing Chart (No Crowded X-Axis Labels)
  # Clean Continuous Sparkline-Style Pacing Chart
  output$sent_length_plot <- renderPlot({
    res <- analysis_data()
    req(res, nrow(res$sent_lengths) > 0)
    
    plot_df <- res$sent_lengths %>%
      mutate(
        Category = case_when(
          word_count > 25 ~ "Long",
          word_count < 6  ~ "Short",
          TRUE            ~ "Balanced"
        )
      )
    
    ggplot(plot_df, aes(x = sentence_id, y = word_count)) +
      geom_hline(yintercept = 25, linetype = "dashed", color = "#e74c3c", alpha = 0.5, linewidth = 0.5) +
      geom_line(color = "#bdc3c7", linewidth = 0.75) +
      geom_point(aes(color = Category), size = 2.8) +
      scale_color_manual(values = c(
        "Long"     = "#7f8c8d",
        "Short"    = "#1abc9c",
        "Balanced" = "#3498db"
      )) +
      scale_x_continuous(breaks = scales::pretty_breaks(n = 4)) +
      scale_y_continuous(
        breaks = scales::pretty_breaks(n = 4),
        limits = c(0, NA),
        expand = expansion(mult = c(0.05, 0.15))
      ) +
      labs(x = "Sentence #", y = "Words") +
      theme_minimal(base_size = 11.5) +
      theme(
        legend.position = "none",
        panel.grid.minor = element_blank(),
        panel.grid.major.x = element_blank(),
        axis.title.y = element_text(margin = margin(r = 6)),
        axis.title.x = element_text(margin = margin(t = 4), size = 10, color = "#6c757d"),
        plot.margin = margin(6, 10, 4, 8)
      )
  }, res = 96)
  
  # Repeated Words DataTable (Compact)
  output$word_freq_table <- renderDT({
    res <- analysis_data()
    req(res)
    
    datatable(
      res$freq_table,
      rownames = FALSE,
      selection = "single",
      class = "compact stripe hover",
      options = list(
        pageLength = 4,
        dom = "tp",
        ordering = TRUE
      )
    )
  })
  
  # Export Metrics Report (.md)
  output$download_report <- downloadHandler(
    filename = function() {
      paste0("expresso-r-report-", format(Sys.time(), "%Y-%m-%d"), ".md")
    },
    content = function(file) {
      res <- analysis_data()
      raw_txt <- isolate(analysis_trigger())
      
      if (is.null(res) || is.null(raw_txt)) {
        writeLines("# Expresso R Style Report\n\nNo text analyzed.", file)
        return()
      }
      
      df <- res$tokens
      total_words       <- sum(df$is_word, na.rm = TRUE)
      chars_with_spaces <- nchar(raw_txt)
      chars_no_spaces   <- nchar(gsub("\\s+", "", raw_txt))
      total_sents       <- nrow(res$sent_lengths)
      avg_len           <- ifelse(total_sents > 0, round(total_words / total_sents, 1), 0)
      unique_lemmas     <- df %>% filter(is_word) %>% pull(lemma) %>% tolower() %>% n_distinct()
      lex_div           <- ifelse(total_words > 0, round((unique_lemmas / total_words) * 100, 1), 0)
      
      n_passive <- sum(df$flag_passive, na.rm = TRUE)
      n_weak    <- sum(df$flag_weak_verb, na.rm = TRUE)
      n_filler  <- sum(df$flag_filler, na.rm = TRUE)
      n_nominal <- sum(df$flag_nominal, na.rm = TRUE)
      n_cluster <- df %>% filter(flag_noun_cluster) %>% distinct(sentence_id, noun_run_id) %>% nrow()
      n_llm_w   <- sum(df$flag_llm_word, na.rm = TRUE)
      n_llm_p   <- sum(df$flag_llm_punct, na.rm = TRUE)
      n_long    <- sum(res$sent_lengths$word_count > 25, na.rm = TRUE)
      n_short   <- sum(res$sent_lengths$word_count < 6, na.rm = TRUE)
      
      top_words <- head(res$freq_table, 10)
      top_words_lines <- if (nrow(top_words) > 0) {
        sprintf("- **%s** (%s): %d", top_words$Lemma, top_words$`Part of Speech`, top_words$Count)
      } else {
        "- None"
      }
      
      report_lines <- c(
        "# Expresso R Style Report",
        sprintf("*Generated on %s*", format(Sys.time(), "%Y-%m-%d %H:%M")),
        "",
        "## Document Overview",
        sprintf("- **Words:** %d", total_words),
        sprintf("- **Characters (with spaces):** %d", chars_with_spaces),
        sprintf("- **Characters (no spaces):** %d", chars_no_spaces),
        sprintf("- **Sentences:** %d", total_sents),
        sprintf("- **Average Sentence Length:** %s words", avg_len),
        sprintf("- **Lexical Diversity:** %s%%", lex_div),
        "",
        "## Style Metrics Breakdown",
        sprintf("- **Passive Voice:** %d", n_passive),
        sprintf("- **Weak Verbs:** %d", n_weak),
        sprintf("- **Fillers & -ly Adverbs:** %d", n_filler),
        sprintf("- **Nominalizations:** %d", n_nominal),
        sprintf("- **Clustered Nouns (3+):** %d", n_cluster),
        sprintf("- **LLM Vocabulary/Phrase Tells:** %d", n_llm_w),
        sprintf("- **LLM Dash Punctuation (-- / —):** %d", n_llm_p),
        sprintf("- **Long Sentences (>25 words):** %d", n_long),
        sprintf("- **Short Sentences (<6 words):** %d", n_short),
        "",
        "## Top Repeated Content Words",
        top_words_lines,
        "",
        "## Analyzed Text",
        "```text",
        raw_txt,
        "```"
      )
      
      writeLines(report_lines, file)
    }
  )
  
  # Repeated Words DataTable
  output$word_freq_table <- renderDT({
    res <- analysis_data()
    req(res)
    
    datatable(
      res$freq_table,
      rownames = FALSE,
      selection = "single",
      options = list(
        pageLength = 5,
        dom = "tp",
        ordering = TRUE
      )
    )
  })
}

shinyApp(ui, server)