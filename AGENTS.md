# Agent notes

Follow [mAI principles](https://github.com/jbkunst/mai-principles). Keep Shiny code simple and readable.

## Scope and workflow

- During design iteration, apply the recommended change within the scope under review so the user can try it directly. Honor requests for discussion only. Commits, pushes, publishing and deployment each require separate authorization.
- For a new app, read `app-template/app.R` and a similar app first. See `variable-effects/app.R` for comparisons. Start with the smallest working input-to-output flow.
- For edits, preserve unrelated design and behavior. Apply the layout defaults below to new apps and requested UI changes. Respect explicit user choices.
- Prefer existing Shiny, bslib and package features. Keep app code in its folder. Add helpers only to remove clear repetition or complexity. Reserve shared scripts for repository tasks.
- Document non-obvious assumptions, transformations and data splits. Give one recommendation and explain material tradeoffs.

## Layout defaults

- Use `vdltheme::theme_vdl()` and, for Highcharter, `vdltheme::highcharter_theme_vdl()`. Preserve the custom Pokémon and Matrix themes.
- Change the shared primary color in `theme_vdl()`. Shiny action buttons, links, checked controls, sliders and the first Highcharter series inherit it. For a custom widget, read `--bs-primary` in the browser or `bslib::bs_get_variables(apptheme, "primary")` in R. Keep colors that convey data meaning, such as classification outcomes. After a palette change, check a button, a link, a selected control and a chart in the browser.
- When sample points provide context for fitted curves and their color carries no data meaning, use Open Color Gray 6 (`#868E96`) for the sample and the theme primary for the main fit. Give a draggable observation a distinct accent, as in `outlier-influence`.
- Inherit axis lines, ticks and gridlines from the Highcharter theme. Override them only when the chart calls for a different presentation.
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

### Publishing and deploying

- Keep the two workflows: `Release vdltheme WebAssembly` for package releases and `Build and deploy site` for Pages. Only `main` deploys.
- App-only changes: test locally, then commit and push to `main` with authorization. No PR is required.
- If `vdltheme` changes, bump `vdltheme/DESCRIPTION`, update `VDLTHEME_TAG` in `.github/workflows/pages.yml` and the README install example, and check the package and affected apps. Commit locally.
- With publication authorization, push **only the new tag** `vdltheme-v<version>` from that checked commit, publish its GitHub release, and wait for the WebAssembly workflow. Never move an existing tag.
- Verify the matching remote release is published and both `library.data.gz` and `library.js.metadata` are downloadable. If either is missing, do not push `main` with the new pin.
- Only then push `main` and verify the Pages build and deployment for that commit. Pages checks the remote tag and WASM assets before installing R dependencies. See [Release vdltheme](README.md#release-vdltheme) for details.
