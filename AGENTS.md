# Agent notes

Follow [mAI principles](https://github.com/jbkunst/mai-principles). Keep Shiny code simple and readable.

## Scope and workflow

- Questions and reviews authorize discussion. Implement only requested changes. Commits, pushes, publishing and deployment each require separate authorization.
- For a new app, read `app-template/app.R` and a similar app first. See `variable-effects/app.R` for comparisons. Start with the smallest working input-to-output flow.
- For edits, preserve unrelated design and behavior. Apply the layout defaults below to new apps and requested UI changes. Respect explicit user choices.
- Prefer existing Shiny, bslib and package features. Keep app code in its folder. Add helpers only to remove clear repetition or complexity. Reserve shared scripts for repository tasks.
- Document non-obvious assumptions, transformations and data splits. Give one recommendation and explain material tradeoffs.

## Layout defaults

- Use `vdltheme::theme_vdl()` and, for Highcharter, `vdltheme::highcharter_theme_vdl()`. Preserve the custom Pokémon and Matrix themes.
- Use `page_fillable(padding = 0)` with `layout_sidebar(fillable = TRUE, padding = "0.75rem")`. Set the sidebar width to 300 px. Preserve specialized layouts such as the two sidebars in `knn-umap-digits`.
- Set the sidebar title to the `Title` in `DESCRIPTION`. Start controls directly below it. Avoid decorative rules and spacers. Group related controls by purpose.
- Use `layout_columns(gap = "0.75rem")` for the main grid. Adjust column widths and row heights there. Give charts full-screen cards with `card_header()` and zero body padding so widgets fill the available space.
- In new apps, animate visible proxy changes to points, series, data and axes. Set animation on the call or inherited chart options. Animate the final redraw for batches and verify transitions in a browser.

## Sidebar help and credits

End the controls with `accordion(open = FALSE)`. Render Markdown with `tags$small()`. Keep labels and instructions short. These limits apply to existing and new apps.

- **How it works** uses `readme.md`. Explain what to change and observe in one or two paragraphs totaling at most 80 words. Omit headings, lists, derivations, implementation and deployment details.
- **Resources** is the last panel when `resources.md` exists. Include up to four links or citations totaling at most 60 words. Keep explanations out of this file.
- Show `credits.md` directly below the accordion so the signature stays visible when collapsed.

## Verification and publishing

- Match checks to the change. Check calculations first, use `shiny::testServer()` for reactive logic and a browser for drawing, widgets and layout. Report unverified behavior and fragile browser issues instead of adding workarounds.
- Never run `R/build_site.R` locally. GitHub Actions builds the site and generates `apps.yml` and `docs/`.
- Declare `ShinylivePool` in each public Shinylive app's `DESCRIPTION`. Group by dominant dependencies to reuse browser caches and limit cold starts. Use `standard` for Highcharter, `modeling` for ggplot2/modeling, `extended` for specialized stacks such as Plotly and `light` for small dependency sets. Avoid per-app pools.
