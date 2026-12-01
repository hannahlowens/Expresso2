# Expresso R (`Expresso2`)

A standalone, local R Shiny writing style analyzer and live prose editor inspired by Mikhail Panko's open-source [Expresso](https://github.com/mikpanko/expresso) web application. 

Built by **Hannah Owens** in collaboration with **Google Gemini (2026)**, Expresso R replaces legacy Python NLTK taggers with Universal Dependencies parsing via `udpipe`—running completely offline on your computer without sending your drafts to external servers.

---

## Features

* **Unified Live Style Editor:** Edit directly inside the highlighted text with automatic cursor preservation, plain-text paste sanitization, and a toggleable live auto-update debounce (`850 ms`).
* **Syntactic & Lexical Style Metrics:**
  * **Passive Voice:** Detects true passive auxiliaries (`aux:pass`) and passive subjects (`nsubj:pass`) via dependency parsing.
  * **Weak Verbs:** Flags over-reliance on forms of *be, have, do, get, make, go, seem,* and *appear*.
  * **Fillers & Adverbs:** Highlights hedge words (*just, really, basically, actually*) and `-ly` adverbs.
  * **Nominalizations:** Spots heavy nouns ending in `-tion, -sion, -ment, -ence, -ance, -ity,` and `-ness`.
  * **Clustered Nouns:** Identifies chains of 3 or more consecutive nouns (`NOUN`/`PROPN`).
  * **Sentence Pacing:** Flags extra-long sentences (`> 25` words) and short punchy sentences (`< 6` words), paired with a sentence-by-sentence rhythm bar chart.
* **LLM Pattern & Punctuation Detection:** Flags common AI-favored vocabulary and transitional phrases (e.g., *delve, tapestry, underscore, highlight, pivotal, moreover*) alongside double hyphens (`--`) and em-dashes (`—`).
* **Interactive Word Repetition Spotlight:** Displays a lemmatized frequency table of content words; clicking any row highlights every inflected occurrence of that lemma and part of speech in the editor.
* **Export:** Copy clean plain text to your clipboard, or export a timestamped Markdown (`.md`) style report.

---

## Installation

### 1. Prerequisites
Ensure you have **R** (version 4.1 or higher recommended) installed. Open R or RStudio and install the required CRAN packages:

```r
install.packages(c(
  "shiny",
  "bslib",
  "udpipe",
  "dplyr",
  "stringr",
  "htmltools",
  "ggplot2",
  "DT"
))
```

### 2. Clone or Download
Clone this repository to your local machine:

```bash
git clone https://github.com/hannahlowens/Expresso2.git
cd Expresso2
```

---

## Running the App

### From R / RStudio
Set your working directory to the repository folder and run:

```r
shiny::runApp("app.R")
```

> **First-Run Setup:** On initial launch, `udpipe` automatically downloads the English Universal Dependencies model (`english-ewt-ud-2.5-191206.udpipe`, ~16 MB) into your project directory and reuses it offline on subsequent runs.

### Optional: One-Click Desktop Launcher (macOS)
To launch Expresso R in a dedicated, borderless app window without browser tabs:

1. Create a file named `Launch_Expresso.command` inside the `Expresso2` directory:
   ```bash
   #!/bin/bash
   cd "$(dirname "$0")"
   Rscript -e "shiny::runApp('app.R', port = 5777, launch.browser = FALSE)" &
   sleep 2
   open -na "Google Chrome" --args --app="http://127.0.0.1:5777"
   ```
2. Make the script executable in Terminal:
   ```bash
   chmod +x Launch_Expresso.command
   ```
3. Double-click `Launch_Expresso.command` in Finder to start writing.

---

## Acknowledgments & Attribution

* **Original Concept:** Inspired by [Expresso (`mikpanko/expresso`)](https://github.com/mikpanko/expresso), created by Mikhail Panko.
* **R Implementation:** Built by [Hannah Owens](https://github.com/hannahlowens) in collaboration with Google Gemini (2026).

---

## License

This project is released under the [MIT License](LICENSE).