# Plot observed versus model-based WCPM

Creates an interactive scatter plot comparing observed WCPM with
model-based WCPM estimates from a `"scoring"` object produced with
`type = "orf"`.

## Usage

``` r
# S3 method for class 'wcpm'
plot(x, person = NULL, show.se = TRUE, show.abline = TRUE, ...)
```

## Arguments

- x:

  A scoring object of class `"scoring"` containing `wcpm.obs` and a
  model-based WCPM estimate.

- person:

  Optional vector of person identifiers. If `NULL`, all persons are
  included.

- show.se:

  Logical. If `TRUE`, vertical error bars show approximately 95 percent
  intervals based on `1.96` standard errors.

- show.abline:

  Logical. If `TRUE`, the identity line `y = x` is added.

- ...:

  Additional arguments reserved for the plotting function.

## Value

A `plotly` scatter plot.

## Details

The x-axis is observed WCPM and the y-axis is model-based WCPM. The
function requires scoring results generated with `type = "orf"`.

This function is intended to be called directly as `plot.wcpm(...)`. It
is not designed for automatic dispatch through
[`plot()`](https://rdrr.io/r/graphics/plot.default.html).

## Examples

``` r
# \donttest{
scores <- data.frame(
  person.id = c("1", "2"),
  wcpm.obs = c(100, 120),
  wcpm.map = c(105, 118),
  se.wcpm.map = c(5, 6)
)
class(scores) <- c("scoring", "data.frame")
plot.wcpm(scores)

{"x":{"visdat":{"20f34878f929":["function () ","plotlyVisDat"]},"cur_data":"20f34878f929","attrs":{"20f34878f929":{"x":{},"y":{},"mode":"markers","error_y":{"array":{},"color":"lightgray","width":"2"},"text":{},"showlegend":false,"hoverinfo":"text","textposition":"none","color":["#CC0035"],"alpha_stroke":1,"sizes":[10,100],"spans":[1,20],"type":"scatter"},"20f34878f929.1":{"x":{},"y":{},"mode":"lines","text":{},"showlegend":false,"hoverinfo":"none","textposition":"none","color":["#CC0035"],"alpha_stroke":1,"sizes":[10,100],"spans":[1,20],"type":"scatter","name":"Identity Line","line":{"color":"black","width":1},"inherit":true}},"layout":{"margin":{"b":40,"l":60,"t":25,"r":10},"xaxis":{"domain":[0,1],"automargin":true,"title":{"text":"wcpm.obs"},"nticks":10},"yaxis":{"domain":[0,1],"automargin":true,"title":{"text":"wcpm.map"},"nticks":10},"hovermode":"closest","showlegend":false},"source":"A","config":{"modeBarButtonsToAdd":["hoverclosest","hovercompare"],"showSendToCloud":false},"data":[{"x":[100,120],"y":[105,118],"mode":"markers","error_y":{"color":"lightgray","array":[9.8000000000000007,11.76],"width":"2"},"text":["person ID:  1 <br> wcpm.obs : 100 <br> wcpm.map : 105 [ 95.2 , 114.8 ]","person ID:  2 <br> wcpm.obs : 120 <br> wcpm.map : 118 [ 106.24 , 129.76 ]"],"showlegend":false,"hoverinfo":["text","text"],"textposition":["none","none"],"type":"scatter","marker":{"color":"rgba(204,0,53,1)","line":{"color":"rgba(204,0,53,1)"}},"textfont":{"color":"rgba(204,0,53,1)"},"error_x":{"color":"rgba(204,0,53,1)"},"line":{"color":"rgba(204,0,53,1)"},"xaxis":"x","yaxis":"y","frame":null},{"x":[100,120],"y":[100,120],"mode":"lines","text":["person ID:  1 <br> wcpm.obs : 100 <br> wcpm.map : 105 [ 95.2 , 114.8 ]","person ID:  2 <br> wcpm.obs : 120 <br> wcpm.map : 118 [ 106.24 , 129.76 ]"],"showlegend":false,"hoverinfo":["none","none"],"textposition":["none","none"],"type":"scatter","name":"Identity Line","line":{"color":"black","width":1},"marker":{"color":"rgba(204,0,53,1)","line":{"color":"rgba(204,0,53,1)"}},"textfont":{"color":"rgba(204,0,53,1)"},"error_y":{"color":"rgba(204,0,53,1)"},"error_x":{"color":"rgba(204,0,53,1)"},"xaxis":"x","yaxis":"y","frame":null}],"highlight":{"on":"plotly_click","persistent":false,"dynamic":false,"selectize":false,"opacityDim":0.20000000000000001,"selected":{"opacity":1},"debounce":0},"shinyEvents":["plotly_hover","plotly_click","plotly_selected","plotly_relayout","plotly_brushed","plotly_brushing","plotly_clickannotation","plotly_doubleclick","plotly_deselect","plotly_afterplot","plotly_sunburstclick"],"base_url":"https://plot.ly"},"evals":[],"jsHooks":[]}# }
```
