# Gender of Authors in Political Science Journals

Interactive dashboard accompanying

> Gahn, Christina, and Michael Imre. "[Mechanical Change or Systematic Disparity? Gendered Authorship in Political Science Publishing Across Five Decades.](https://doi.org/10.1017/S153759272610680X)" *Perspectives on Politics*.

**Live app: <https://imrem.github.io/gendered_authorship_polsci/>**

The dashboard shows the gender composition of authors in 71 political science journals, 1975–2024, by team type and as a share of all authors, for any selection of journals.

The app is a [Shiny](https://shiny.posit.co/) app compiled with [shinylive](https://posit-dev.github.io/r-shinylive/). It runs entirely in your browser and it is hosted as a static site on GitHub Pages. The first load takes a few seconds while R starts in the browser.

The app code and the aggregated journal-by-year data it uses are in `app/`. Replication data for the paper are available on [Harvard Dataverse](https://dataverse.harvard.edu/dataset.xhtml?persistentId=doi:10.7910/DVN/HQS0OP)
