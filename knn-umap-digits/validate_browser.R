# From the repository root: Rscript knn-umap-digits/validate_browser.R
# Runs a disposable local Shiny server and headless Chrome. Requires chromote
# and callr; saves the gallery screenshot plus a temporary narrow-screen image.
main <- function() {
  app_dir <- normalizePath("knn-umap-digits", winslash = "/")
  port <- httpuv::randomPort()
  log <- tempfile(fileext = ".log")
  app <- callr::r_bg(function(path, port) {
    options(sass.cache = FALSE)
    shiny::runApp(path, host = "127.0.0.1", port = port, launch.browser = FALSE)
  }, args = list(app_dir, port), stdout = log, stderr = log)
  on.exit(app$kill(), add = TRUE)
  for (attempt in 1:100) {
    if (file.exists(log) && any(grepl("Listening on", readLines(log, warn = FALSE)))) break
    if (!app$is_alive()) stop(paste(readLines(log, warn = FALSE), collapse = "\n"))
    Sys.sleep(0.1)
  }
  browser <- chromote::ChromoteSession$new(width = 1440, height = 900)
  on.exit(browser$close(), add = TRUE)
  js <- function(expression) {
    result <- browser$Runtime$evaluate(expression, returnByValue = TRUE, awaitPromise = TRUE)
    if (!is.null(result$exceptionDetails)) stop(result$exceptionDetails$text)
    result$result$value
  }
  wait_for <- function(expression) {
    for (attempt in 1:150) {
      if (isTRUE(js(expression))) return(invisible(TRUE))
      Sys.sleep(0.1)
    }
    stop("Browser condition timed out: ", expression, "\n", js("JSON.stringify({errors:window.uiErrors,lastClick:window.lastClickTag,input:Shiny.shinyapp.$inputValues.map_digit,seriesClick:typeof mapChart().series[0].options.events?.click,tracker:mapChart().runTrackerClick})"), "\n", js("document.body.innerText"))
  }
  browser$Page$navigate(paste0("http://127.0.0.1:", port))
  wait_for("typeof Shiny !== 'undefined' && typeof Highcharts !== 'undefined' && Highcharts.charts.some(c => c && c.renderTo.closest('#map') && c.get('digit-0'))")
  js("window.mapChart = () => Highcharts.charts.find(c => c && c.renderTo.closest('#map')); window.trainingSnapshot = JSON.stringify(mapChart().series.slice(0,10).map(s=>s.options.data)); true")
  wait_for("mapChart().series.slice(0,10).every(s=>s.boosted)")
  stopifnot(isTRUE(js("mapChart().series.slice(0,10).every(s=>Array.isArray(s.options.data[0]) && s.options.data.length===s.options.digitIds.length)")))
  stopifnot(isTRUE(js("(() => {const a=document.getElementById('clear').closest('aside').getBoundingClientRect(), b=document.getElementById('neighbor_space').closest('aside').getBoundingClientRect(); return Math.abs(a.width-b.width)<1;})()")))
  stopifnot(isTRUE(js("(() => {const group=document.getElementById('clear').parentElement.getBoundingClientRect(), button=document.getElementById('predict').getBoundingClientRect(); return button.right <= group.right + 1;})()")))
  stopifnot(isTRUE(js("Array.from(document.querySelectorAll('.k-ticks span'),e=>e.textContent).join(',') === '1,5,10,15,20,25,30'")))
  wait_for("!!mapChart().options.chart.plotBackgroundImage")
  stopifnot(isTRUE(js("!mapChart().xAxis[0].visible && !mapChart().yAxis[0].visible")))
  js("window.uiErrors=[]; window.addEventListener('error',e=>uiErrors.push(e.message)); document.addEventListener('click',e=>window.lastClickTag=e.target.tagName); true")
  js("document.getElementById('example').click(); true")
  wait_for("document.querySelectorAll('.neighbor-row').length === 10 && mapChart().get('query').points.length === 1")
  stopifnot(!isTRUE(js("!!document.querySelector('.shiny-output-error')")))
  stopifnot(js("mapChart().get('shared').points.length + mapChart().get('lost').points.length") == 10)
  stopifnot(js("mapChart().get('shared').points.length + mapChart().get('new').points.length") == 10)
  stopifnot(isTRUE(js("document.querySelector('.inspection img').naturalWidth === 28")))
  browser$screenshot(file.path(app_dir, "screenshot.png"), delay = 0)
  js("window.querySnapshot = JSON.stringify(mapChart().get('query').points.map(p=>[p.x,p.y])); Shiny.setInputValue('k',3,{priority:'event'}); true")
  wait_for("document.querySelectorAll('.neighbor-row').length === 3 && mapChart().get('shared').points.length + mapChart().get('lost').points.length === 3")
  stopifnot(isTRUE(js("querySnapshot === JSON.stringify(mapChart().get('query').points.map(p=>[p.x,p.y]))")))
  js("document.querySelector('input[name=neighbor_space][value=map]').click(); true")
  wait_for("document.querySelector('.neighbor-row').dataset.space === 'map' && document.querySelectorAll('.neighbor-row').length === 3")
  js("document.querySelectorAll('.neighbor-row')[1].click(); true")
  wait_for("Number(document.querySelectorAll('.neighbor-row')[1].dataset.digitId) === mapChart().get('inspected').points[0].options.digitId")
  js("window.coloredBackground = mapChart().plotBGImage.attr('href'); document.getElementById('regions').click(); true")
  wait_for("mapChart().plotBGImage.attr('href') !== coloredBackground")
  # Check the actual rendered image, not only chart.options. The off image
  # must be transparent; Highcharts otherwise leaves the previous image up.
  stopifnot(isTRUE(js("new Promise((resolve,reject)=>{const image=new Image(); image.onload=()=>{const canvas=document.createElement('canvas');canvas.width=canvas.height=1;const ctx=canvas.getContext('2d');ctx.drawImage(image,0,0,1,1);resolve(ctx.getImageData(0,0,1,1).data[3]===0);};image.onerror=reject;image.src=mapChart().plotBGImage.attr('href');})")))
  browser$screenshot(file.path(Sys.getenv("TEMP", unset = tempdir()), "knn-umap-digits-no-zones.png"), delay = 0)
  js("document.getElementById('regions').click(); true")
  wait_for("mapChart().plotBGImage.attr('href') === coloredBackground")
  # A real mouse click on a boosted point must resolve its compact series ID
  # and load the corresponding training image into the left-hand canvas.
  target <- js("(() => {const c=mapChart(), p=c.get('digit-0').options.data[50]; return {x:c.xAxis[0].toPixels(p[0]),y:c.yAxis[0].toPixels(p[1]),left:c.container.getBoundingClientRect().left,top:c.container.getBoundingClientRect().top};})()")
  browser$Input$dispatchMouseEvent(type = "mouseMoved", x = target$x + target$left, y = target$y + target$top)
  wait_for("!!mapChart().hoverPoint && !!mapChart().hoverPoint.series.options.digitIds")
  browser$Input$dispatchMouseEvent(type = "mousePressed", x = target$x + target$left, y = target$y + target$top, button = "left", clickCount = 1)
  browser$Input$dispatchMouseEvent(type = "mouseReleased", x = target$x + target$left, y = target$y + target$top, button = "left", clickCount = 1)
  wait_for("document.getElementById('drawing-status').textContent.includes('Training image loaded')")
  wait_for("document.querySelector('.inspection img').naturalWidth === 28")
  stopifnot(isTRUE(js("document.getElementById('query_caption').textContent.includes('Training image')")))
  stopifnot(isTRUE(js("['shared','lost','new'].every(name=>mapChart().get(name).points.every(p=>p.options.digitId!==mapChart().get('inspected').points[0].options.digitId))")))
  # Exercise actual canvas pointer handlers, then the Predict button.
  js("document.getElementById('clear').click(); true")
  wait_for("mapChart().get('query').points.length === 0 && document.querySelectorAll('.neighbor-row').length === 0")
  box <- js("(() => {const r=document.getElementById('digit-canvas').getBoundingClientRect(); return {x:r.x,y:r.y,width:r.width,height:r.height};})()")
  x <- box$x + box$width * 0.6
  browser$Input$dispatchMouseEvent(type = "mousePressed", x = x, y = box$y + box$height * 0.2, button = "left", clickCount = 1)
  browser$Input$dispatchMouseEvent(type = "mouseMoved", x = x, y = box$y + box$height * 0.8, button = "left", buttons = 1)
  browser$Input$dispatchMouseEvent(type = "mouseReleased", x = x, y = box$y + box$height * 0.8, button = "left", clickCount = 1)
  paint_sum <- js("Array.from(document.getElementById('digit-canvas').getContext('2d').getImageData(0,0,28,28).data).reduce((sum,v,i)=>sum+(i%4===0?v:0),0)")
  stopifnot(paint_sum > 0)
  js("document.getElementById('predict').click(); true")
  wait_for("mapChart().get('query').points.length === 1 && document.querySelectorAll('.neighbor-row').length === 3")
  js("document.querySelector('input[name=tool][value=erase]').click(); true")
  browser$Input$dispatchMouseEvent(type = "mousePressed", x = x, y = box$y + box$height * 0.2, button = "left", clickCount = 1)
  browser$Input$dispatchMouseEvent(type = "mouseMoved", x = x, y = box$y + box$height * 0.8, button = "left", buttons = 1)
  browser$Input$dispatchMouseEvent(type = "mouseReleased", x = x, y = box$y + box$height * 0.8, button = "left", clickCount = 1)
  stopifnot(js("Array.from(document.getElementById('digit-canvas').getContext('2d').getImageData(0,0,28,28).data).reduce((sum,v,i)=>sum+(i%4===0?v:0),0)") < paint_sum)
  js("document.querySelector('input[name=tool][value=draw]').click(); true")
  stopifnot(isTRUE(js("trainingSnapshot === JSON.stringify(mapChart().series.slice(0,10).map(s=>s.options.data))")))
  stopifnot(!isTRUE(js("!!document.querySelector('.shiny-output-error')")))
  # Save an example with enough neighbors to make the comparison visible.
  js("Shiny.setInputValue('k',10,{priority:'event'}); document.getElementById('example').click(); true")
  wait_for("document.querySelectorAll('.neighbor-row').length === 10 && document.body.innerText.includes('True test label:')")
  stopifnot(isTRUE(js("Highcharts.charts.find(c=>c && c.renderTo.closest('#votes')).plotHeight > 60")))
  browser$screenshot(file.path(app_dir, "screenshot.png"), delay = 0)
  # Switching datasets must replace the map and class names, clear the query,
  # and never reuse the previous dataset's canvas, neighbors, or regions.
  js("window.mnistBackground=mapChart().plotBGImage.attr('href'); document.getElementById('dataset').selectize.setValue('fashion'); true")
  wait_for("mapChart().get('digit-0').name === 'T-shirt/top' && mapChart().get('query').points.length === 0 && document.querySelectorAll('.neighbor-row').length === 0")
  wait_for("mapChart().plotBGImage.attr('href') !== mnistBackground")
  stopifnot(isTRUE(js("Array.from(document.getElementById('digit-canvas').getContext('2d').getImageData(0,0,28,28).data).every((v,i)=>i%4===3 || v===0)")))
  js("document.getElementById('example').click(); true")
  wait_for("document.querySelectorAll('.neighbor-row').length === 10 && mapChart().get('query').points.length === 1 && document.body.innerText.includes('True test label:')")
  stopifnot(isTRUE(js("Highcharts.charts.find(c=>c && c.renderTo.closest('#votes')).xAxis[0].categories[0] === 'T-shirt/top'")))
  stopifnot(!isTRUE(js("!!document.querySelector('.shiny-output-error')")))
  stopifnot(isTRUE(js("Highcharts.charts.find(c=>c && c.renderTo.closest('#votes')).plotHeight > 60")))
  browser$screenshot(file.path(app_dir, "screenshot-fashion.png"), delay = 0)
  js("document.getElementById('dataset').selectize.setValue('mnist'); true")
  wait_for("mapChart().get('digit-0').name === '0' && mapChart().get('query').points.length === 0 && document.querySelectorAll('.neighbor-row').length === 0")
  browser$Emulation$setDeviceMetricsOverride(width = 390, height = 844, deviceScaleFactor = 1, mobile = TRUE)
  stopifnot(isTRUE(js("document.documentElement.scrollWidth <= window.innerWidth + 1")))
  narrow <- file.path(Sys.getenv("TEMP", unset = tempdir()), "knn-umap-digits-narrow.png")
  browser$screenshot(narrow, delay = 0)
  cat("Passed browser checks: drawing, eraser, prediction, neighbors, selection, regions, fixed map, and narrow layout.\n")
  cat("Narrow screenshot:", narrow, "\n")
}
main()
