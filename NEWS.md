# grattantheme 1.7.3
* `scale_colour_grattan()` and `scale_fill_grattan()` are now discrete by default. They are continuous if `palette` is `"sequential"` or `"diverging"`, which are continuous palettes, but `discrete = TRUE` or `FALSE` can still be set explicitly. Charts that use either scale on continuous data without setting `palette` or `discrete` now give a "Continuous values supplied to discrete scale" error; add `discrete = FALSE` to fix it. Charts that don't add either scale are unaffected.
* `reverse = TRUE` now reverses the colours of discrete `scale_colour_grattan()` and `scale_fill_grattan()` scales. Previously it was silently ignored.

# grattantheme 1.7.2
* The save functions gain a `background` argument for box and grey charts:
  * `background = "box"` gives report charts (`normal`, `wholecolumn`, `fullpage`) and their Powerpoint versions the light orange background of a report box. Other chart formats stay with a white background.
  * `background = "grey_blog"` makes `blog` charts, and their Powerpoint and web-ready versions, light grey. 
  * Use both with `grattan_save_all(..., background = c("box", "grey_blog"))`.
  * `check_chart()` gains the same `background` argument, to see how a chart will look.
  * Label boxes that usually have a white background fill, from `grattan_label()`, `grattan_label_repel()`, `grattan_richlegend()` and `geom_label()`, will adjust to background colours.
* Charts made with `theme_grattan(background = "box")` (or `"orange"`) are now treated as `background = "box"` when saved, so their fullslide, blog and web-ready versions are white rather than orange.
* Minor updates have been made to `blog` chart types, including an updated Powerpoint template that more easily fits longer titles, and adjustments to the width of captions and subtitles in .pdf and .png exports.
* `colour_text()` no longer bolds text by default; set `bold_labs = TRUE` to bold it, as before. Notes no longer need a colour, so `colour_text("my note", is_note = TRUE)` works (#218).

# grattantheme 1.7.1
* `grattan_save_overleaf()` now accepts a vector of chart types, saving a PDF of each and sending them to Overleaf together. `type = "all"` saves the three report chart types - `normal`, `wholecolumn` and `fullpage`.

# grattantheme 1.7.0
* Powerpoint and Excel files created by `grattan_save_pptx()`, `save_chartdata()`, `grattan_save()` and `grattan_save_all()` now record "Grattan Institute" as their author, rather than the template's original author.
* `grattan_save_overleaf()` can now sync charts to Overleaf over Overleaf's git integration, as well as via Dropbox. Which one you get depends on how you set up the project: give `set_overleaf_project()` an Overleaf project URL and charts are committed and pushed straight to Overleaf; give it a project name, as before, and charts are written to your local Dropbox folder. Saving a chart otherwise works the same way.
  * Added `set_overleaf_token()`, which stores the Overleaf git authentication token needed for git syncing.
  * Added `overleaf_push()`, for sending charts to Overleaf in a batch. `grattan_save_overleaf()` gains a `push` argument: save a run of charts locally with `push = FALSE` and call `overleaf_push()` once at the end, which is quicker than pushing to Overleaf for each chart.
  * Added `overleaf_cache_dir()` and `overleaf_clear_cache()`. Git syncing keeps a local clone of each Overleaf project in R's per-package cache directory; these report where that is and delete it.
  * Added `write_overleaf_tex()`, which writes a single number or piece of text to the Overleaf atlas, ready to `\input{}` into the report. It fits at the end of a pipe, writes numbers in full (or rounded, with `accuracy`), and ends the file with a `%` so LaTeX doesn't add a space after the value. Like `grattan_save_overleaf()`, it pushes to Overleaf unless `push = FALSE`.
  * Added `fetch_overleaf_report()`, which copies the text of the report (the main file, chapters, bibliography and atlas `.tex` files) into a read-only `report_cache/` folder in your working directory, for reading alongside your analysis. Nothing in the copy is ever sent back to Overleaf.
* `grattan_y_continuous()`, `grattan_x_continuous()` and their `scale_*_continuous_grattan()` aliases now have `labels` as a named argument. This fixes an error when the argument was abbreviated, as in `grattan_y_continuous(label = scales::label_percent())`, which works in `ggplot2::scale_y_continuous()`.
* `grattan_y_continuous()`, `grattan_x_continuous()` and their aliases gain an `expand` argument, so you can set the axis expansion the usual ggplot2 way (e.g. `expand = expansion(mult = c(0, 0.05))`) as an alternative to `expand_bottom`/`expand_top` or `expand_left`/`expand_right`. Previously a supplied `expand` was silently ignored.
* `grattan_save()` no longer includes the title, subtitle and caption when saving a patchwork chart made with `patchwork::plot_annotation()` (unless `force_labs = TRUE`). Previously these were left in the PDF/PNG.
* Fonts are now applied to every plot in a patchwork chart, not just the last one. This fixes mixed fonts in Powerpoint (`grattan_save_pptx()` / `save_pptx = TRUE`) and in fullslide, blog and web-ready charts made from patchwork plots.
* Removed the internal geom-aesthetics code that only ran on ggplot2 versions earlier than 4.0.0 (which grattantheme no longer supports), along with the `all_geoms` data object.
* Removed the defunct internal functions `create_pptx_shell()` and `create_slide_shell()`. `rmarkdown` is no longer needed to use the package.
* Various other unused code components removed as part of package tidy-up.
* Update handling of fonts and improve start-up message in cases where key fonts are not installed.
* File locations in Powerpoint speaker notes are now shortened for SharePoint and OneDrive folders.

# grattantheme 1.6.5
* Fixed the fonts used for on-chart annotations when `grattan_save_all()` or `grattan_save(type = "all")` are used.
* `ggtext::geom_richtext()` and `ggtext::geom_textbox()` annotations now use the chart's body font, as the other text geoms do.
* `grattan_save_pptx()` now uses the "slide" font (Avenir Next) for `blog` charts, matching the font used in the PNG.

# grattantheme 1.6.4
* Updates to colour palette to ensure consistency with Grattan branding. Notably, the `graph` palette now holds 9 colours rather than 10, since yellow no longer occupies two slots. `make_grattan_pal_discrete()` accepts `n` up to 9, and the deprecated `grattan_pal()` up to 9.
* Updated the light orange shading used by `theme_grattan(background = "box")` and `theme_grattan(background = "orange")`.
* `grattan_save()` gains a `save_web` argument, which writes a web-ready PNG using the "slide" font alongside your image. `grattan_save_all()` now sets it, so it produces web-ready PNGs of the `normal`, `wholecolumn`, `fullpage` and `blog` formats in addition to the existing outputs. 
* Fixes to powerpoint slide captions in .pptx format to ensure wrapping across lines is done automatically by the slide template.
* Old chart types are now treated consistently across use-cases, and split into two states following the `lifecycle` convention. Chart styles that are no longer supported are *defunct*, while those that are only partially supported are *deprecated*. 
* Package documentation is now generated with roxygen2 8.1.0.

# grattantheme 1.6.3
* `save_chartdata()` (and `grattan_save(save_data = TRUE)` / `grattan_save_all()`) now fail gracefully when the main `ggplot()` call carries no data because it was all supplied directly to the geoms. The data is recovered from the geom layers, with a warning; distinct data tables across geoms are written out as separate blocks. A chart with no data anywhere still errors as before.
* `grattan_richlegend()` now works on faceted charts. By default the legend is drawn only on the top-left panel; use `facet = "all"` to repeat it on every panel, or pass a numeric vector of panel numbers to choose specific panels. This also fixes a crash that previously occurred whenever `grattan_richlegend()` was combined with faceting.
* Updated the AI style guide written by `grattan_write_ai_guide()` to cover `grattan_richlegend()` on faceted charts, and to suggest some preferred coding behaviour.
* Length of fullslide chart titles has been reduced to avoid clipping with grattan logo.

# grattantheme 1.6.2
* Reverted the Grattan logo in `create_fullslide()` and `create_blog()` back to a transparent background so the grey title bar shows through, rather than sitting in a white box that clipped the chart title.
* Reduced the blog title wrap width so long titles break before reaching the logo instead of overlapping it.

# grattantheme 1.6
* Added `grattan_richlegend()`, an on-chart legend that places coloured labels at a chosen panel corner with a white background behind the text so it's readable over gridlines. Inspired by `ggdirectlabel::geom_richlegend()`, in the no-border style of `grattan_label()`.
* Added `grattan_save_web()`, a wrapper around `grattan_save()` that saves a PNG using the "slide" font (Avenir Next), without creating a PowerPoint or chart data.
* Resurrected the `"blog"` chart type as an active, square (23.16cm x 23.16cm) format with a grey title bar, Grattan logo, subtitle, chart panel, and caption area. Assembly is handled by the new `create_blog()` function. `type = "blog"` is now included in `type = "all"` exports.
* Updated font handling so fonts are now applied to all layers of a ggplot, not theme-controlled layers. This ensures annotations are in the appropriate font.
* Label wrapping for fullslide and blog types is now handled entirely within `create_fullslide()` and `create_blog()`, rather than in `grattan_save()`.
* Fixed the Grattan logo in `create_fullslide()` and `create_blog()` to render with a white background instead of a transparent one, as per the powerpoint formatting.

# grattantheme 1.5.1
* `grattan_save()` now applies the slide font (Avenir Next) to non-fullslide chart types when `font = "slide"` is explicitly set.
* Fixed `grattan_label_repel()` border visibility caused by ggrepel switching from `label.size` to `linewidth` aesthetic for border control. Labels now explicitly set `linewidth = 0` to suppress borders.

# grattantheme 1.5
* New `grattan_write_ai_guide()` function writes a style guide for AI coding assistants (Claude, Codex, Gemini) to your project directory.
* `theme_grattan()` now auto-detects horizontal/flipped charts and applies `flipped = TRUE` automatically. Detection triggers for `coord_flip()` and bar charts (discrete y + continuous x). A message is shown every 8 hours when auto-detection fires. Set `flipped = TRUE` explicitly to silence the message, or `flipped = FALSE` to opt out of auto-detection.
* Renamed `check_chart_aspect_ratio()` to `check_chart()`.
* Updated `grattan_point_filled` function signature for consistency with `geom_point`.
* Updates `export_latex_code` for consistency with `grattan_save_overleaf`.
* Bug fixes for `save_chartdata` function.

# grattantheme 1.4
* Updated chart types. Deprecated 'a4', 'tiny', and 'fullslide'. Added 'fullslide_half' chart type.
* Add new `grattan_save_overleaf` function and associated utilities to identify and save charts to an Overleaf atlas.
* Update `create_fullslide` function to ensure .pdf outputs match Grattan's current powerpoint template.
* Add new font handling utilities to better enable fonts to match Grattan's current style guide.
* Updated start-up message to add font message and remove references to colour palette.
* Updated `grattan_scale` functions to by default hide the zero label if the axis starts at zero.
* Now uses `ragg` for export of .png and .jpeg charts.
* Made consequential updates to tests and added new tests to expand coverage for functions added in version 1.3 and current version.

# grattantheme 1.3.1
* Updated aesthetics and handling of default geoms to ensure compatibility with ggplot2 version 4.0.0.

# grattantheme 1.3.0
* Updates to `grattan_save` and `grattan_save_pptx`, including adding `no_new_folder` option to prevent creation of subfolders, setting cairo_pdf as the default `device`, and adding `rich_subtitle` option for preserving markdown formatting in PowerPoint exports. Powerpoint templates are also updated for consistency with internal Grattan templates.
* Updates to `save_chartdata`, including adding `select_data` option to remove extraneous columns from chartdata, and adding the `round` parameter to control decimal places in numeric data.

# grattantheme 1.2.0
* fix the spacing in the new slide template 
* create new template with a narrower chart area to align more with reports 


# grattantheme 1.1.0
* add `paulify_classifications` to `grattantheme`

# grattantheme 1.0.4
* update the read me

# grattantheme 1.0.3
* correct the order of the colours

# grattantheme 1.0.2
* update `grattan_orange` to the new colour again??
* clean readme 

# grattantheme 1.0.1
* update `grattan_orange` to the new colour 

# grattantheme 1.0.0
### Colours 
* deprecate `grattan_fill_manual` and `grattan_fill_manual` in favour of a different implementation of `scale_fill_manual` and `scale_colour_manual`
* set default geoms on load 
* change colours from being called as data and rather being called as objects
* creates a base colour and uses `grDevices::colorRampPalette` to make the lighter/darker permutations 
* deprecates `grattan_pal` in favour of `make_grattan_pal` and `make_grattan_pal_discrete`

### Chart templates 
* deprecate `create_pptx_shell` and `create_slide_shell` as `officer` now offers functionality to edit notes directly
* makes the caption a text box and placeholder for easier editing
* includes the template for the new theme 
* updates the older templates for better caption management
* removes the `helvetica` font choice as arial is now the standard font choice

### Clean up 
* delete `make_slide` as it was deprecated
* rename `chart_helper.R` to `chart_helpers.R`
* delete deprecated chart templates 
* simplifies `grattan_arrow` test as it was failing


# grattantheme 0.11.1
* fix the slide template so slide number stops appearing in the top right hand corner when copying slides across decks

# grattantheme 0.11.0
* add `check_chart_aspect_ratio` to help with checking charts are formatted correctly

# grattantheme 0.10.0
* adds `colour_text` to help with ggtext colouring

# grattantheme 0.9.1.900
* Fixed bug that prevented saving chartdata of maps made with sf

# grattantheme 0.9.1
* add A4 save option, eg `grattan_save("plot.pdf", type = "a4")`

# grattantheme 0.9.0
* blue added to palette
* 8 tint (fade) options added to palette
* deprecated some export formats

# grattantheme 0.8.4
* path behaviour of export_latex_code() changed


# grattantheme 0.8.3.900
* When your chart has no subtitle, the chart will not leave space for it
* grattan_point_filled() added

# grattantheme 0.8.3
* Old-style ('Frankenstein') 16:9 chart now available

# grattantheme 0.8.2.2
* Explicit checking of font types when constructing Powerpoint slides

# grattantheme 0.8.2.1
* `chart_types` data frame is now exported, for contexts where it is useful to have
information about the chart types in the grattantheme package.

# grattantheme 0.8.2
* "blog_half" chart type now available. Main use is Powerpoint slides where you want the chart to take up half the slide.

# grattantheme 0.8.1
* Title and subtitle in patchwork plots now recognised by `create_fullslide()` and related functions.

# grattantheme 0.8.0.3
* Error in 'blog' PPTX template fixed.

# grattantheme 0.8.0.2
* A range of additional chart types are now able to be saved as Powerpoint files with `grattan_save_pptx()`, including 'blog', 'fullpage', 'normal', 'wholecolumn'.

# grattantheme 0.8.0.1
* Error fixed with new `grattan_save_pptx()` function - it would previously fail when title and/or subtitle was blank.
* Default lineheight for `grattan_label()` reduced to 0.8

# grattantheme 0.8.0
* New function `grattan_save_pptx()` saves a ggplot2 plot, or a list of plots, as a Powerpoint document with vector graphics and editable labels.
* `grattan_save()` gains an argument: `save_pptx`. When `TRUE`, it will use `grattan_save_pptx()` to also save your image as a Powerpoint document.
* Functions `make_slide()` and `make_presentation()` have been deprecated.
* In `grattan_save()`, `save_data` no longer automatically `TRUE` if `type = "all"`

# grattantheme 0.7.0
* `create_fullslide()` completely rewritten; now much more flexible + faster
* `warn_labs` argument to `grattan_save()` has been removed

# grattantheme 0.6.2
* fullslide_169 animations now possible

# grattantheme 0.6.1
* Title and caption now aligned with left of plot
* ggplot 3.3.0 now required
* Default panel spacing expanded

# grattantheme 0.6.0
* theme_grattan() has been rewritten and is now a complete theme
* theme_grattan() has gained a new chart_type argument; can be set to "scatter" to format scatterplots nicely.
* Minor revisions to reflect changes in ggplot2
* Bug fixes and improvements to save_chartdata() function

# grattantheme 0.5.1
* Charts without a subtitle that are saved as "fullslide" or similar will now vertically expand the plot to fill the space of the absent subtitle 
* save_chartdata() function added
* New 'faded' versions of the Grattan palette available

# grattantheme 0.5.0
* grattan_anim_save() allows users to save gganimate animations formatted in the Grattan style
* theme_grattan() gains a panel_borders argument
* Minor visual fixes to fullslide charts
* More testing of functions to ensure style guide-compatibility
* stitch_pdfs() function is now hard-deprecated

# grattantheme 0.4.0
* New "blog" type available with grattan_save()
* Users can now manually specify height of figures, overriding defaults
* New palettes options added
* Left and white plot margins reduced
* stitch_pdfs() function is now deprecated
* grattan_save() now accepts additional arguments ... to pass to ggsave()
* Warnings about labels are no longer displayed when using grattan_save(type = "all")
* fullslide charts are now quicker to save, and don't print chart elements
* Vertical alignment of subtitles in fullslide charts fixed, to ensure appropriate whitespace between subtitle and plot
* make_presentation() now includes the chart title, subtitle, and caption in .pptx notes
* Grattan-ish Word template now included for use with redoc/Rmarkdown
* fixes bug in create_fullslide() introduced with ggplot 3.2.0

# grattantheme 0.3.1
* New make_presentation() function takes a list of graphs and creates a .pptx presentation with multiple slides
* grattan_save() accepts type="all", which will save your graph in all available types
* Bugs fixed

# grattantheme 0.3.0
* New make_slide() function creates a .pptx slide with an embedded Grattan-y graph
* Labels now wrap nicely for various graph types
* New stitch_pdfs() function allows you to combine multiple pdfs into one; useful for creating a chart pack from multiple charts saved with grattan_save()
* grattan_pal now copes with `n` up to 9
* More geoms are now updated by default to make them Grattan-y
* grattan_save() now has more save types, including fullslide_169 and fullslide_44
