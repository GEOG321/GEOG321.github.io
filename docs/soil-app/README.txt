GEOG 321: Soil heat (Shiny app for Topics 10, 11 and 12)

The app runs in the student's browser, so the website needs no Shiny server and
students need no R. The page soil_app.qmd shows it on the website.

What is in this folder
  source/app.R   The app. This is the only file you edit.
  build.R        Copies source/app.R into app.json.
  app.json       The copy of the app that the website uses.
  index.html, shinylive-sw.js
                 These start the app. Leave them as they are.

R and Shiny for the browser are in radiation-app/shinylive/. Both apps use that
copy, so keep the radiation-app folder on the website next to this one.

To change the app
  1. Edit source/app.R in RStudio and click "Run App" to try it.
     (Needs install.packages(c("shiny", "bslib")) once.)
  2. Open build.R and click "Source".
  3. Render the website as usual.

Opening index.html by double-clicking does not work. Use quarto preview, or the
published website.
