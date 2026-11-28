DSA 604 - WEEK 2 | 28 NOVEMBER 2026

FILES
  week2/week2.qmd       Student lecture (11 editable R cells, no lecturer solutions)
  week2/lecturer.qmd    Lecturer lecture (11 editable R cells + six solution sections)
  styles.css            Existing navy-blue theme, repaired hero and TOC, webR editor styling
  _quarto.yml           Minimal project config, required only if the project does not already have one
  TEST_INTERACTIVE.qmd  Small test to verify webR in browser

INSTALLATION
1. Before overwriting any files, back up your current project.
2. Copy both QMD files into dsa604/week2/. Copy styles.css into dsa604/.
3. If dsa604/_quarto.yml already exists, do NOT overwrite it. If absent, copy this minimal file.
4. Keep your existing dsa604/_extensions/r-wasm/live installation. Do not delete that folder.
5. If Google Drive's G: folder produces a database lock, copy the ENTIRE dsa604
   project to C:\QuartoProjects\dsa604 and render from that local folder.
   Close RStudio previews and render processes before attempting a cache cleanup.
6. From CMD, in the dsa604 root, run:

   quarto render TEST_INTERACTIVE.qmd --to live-html
   quarto render week2/week2.qmd --to live-html

   The test and lecture can then be served via Quarto preview or GitHub Pages.
   Browser R requires internet on first use. Do not open HTML using file://.

   quarto preview week2/week2.qmd --to live-html

LECTURER VERSION
   quarto render week2/lecturer.qmd --to live-html
   Do not publish the lecturer HTML to a public GitHub Pages repository.

NOTES
- The code blocks explicitly show editable R editors with Run Code and Start Over buttons.
- Quarto Live's static HTML requires the full dependency assets when publishing.
- Code uses base R so there is no CRAN package installation step.
- The YAML options and code fences have been statically validated.
- Rendering and running in a real browser have NOT been tested in this environment.
