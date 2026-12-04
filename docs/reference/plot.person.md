# Plot estimated person scores

Creates an interactive plot of person-level scores from a `"scoring"`
object.

## Usage

``` r
# S3 method for class 'person'
plot(x, person = NULL, parameter, show.se = TRUE, sort = FALSE, ...)
```

## Arguments

- x:

  A scoring object of class `"scoring"`.

- person:

  Optional vector of person identifiers. If `NULL`, all persons are
  included.

- parameter:

  Character vector specifying one or two score types: `"theta"`,
  `"tau"`, or `"wcpm"`.

- show.se:

  Logical. If `TRUE`, approximately 95 percent intervals based on
  estimate plus or minus `1.96` standard errors are shown.

- sort:

  Logical. For a single score, if `TRUE`, persons are sorted by the
  estimated score.

- ...:

  Additional arguments reserved for the plotting function.

## Value

A `plotly` object.

## Details

One score produces a person-by-score plot; two scores produce a scatter
plot. For `"wcpm"`, the observed WCPM column is excluded and the
model-based WCPM estimate is used.

This function is intended to be called directly as `plot.person(...)`.
It is not designed for automatic dispatch through
[`plot()`](https://rdrr.io/r/graphics/plot.default.html).

## Examples

``` r
# \donttest{
scores <- data.frame(
  person.id = c("1", "2"),
  theta.map = c(-0.5, 0.6),
  tau.map = c(-0.2, 0.3),
  se.theta.map = c(0.2, 0.2),
  se.tau.map = c(0.1, 0.1)
)
class(scores) <- c("scoring", "data.frame")
plot.person(scores, parameter = "theta")

{"x":{"visdat":{"20f327150e4c":["function () ","plotlyVisDat"]},"cur_data":"20f327150e4c","attrs":{"20f327150e4c":{"y":{},"x":{},"mode":"markers","text":{},"showlegend":false,"hoverinfo":"text","error_x":{"array":{},"color":"lightgray","width":"2"},"textposition":"none","color":["#CC0035"],"alpha_stroke":1,"sizes":[10,100],"spans":[1,20],"type":"scatter"}},"layout":{"height":400,"margin":{"b":40,"l":60,"t":25,"r":10},"xaxis":{"domain":[0,1],"automargin":true,"title":"theta.map","zeroline":false,"showline":false,"showticklabels":true,"showgrid":true},"yaxis":{"domain":[0,1],"automargin":true,"title":"Person ID","zeroline":false,"showline":false,"showticklabels":true,"showgrid":true,"dtick":1,"autosize":true,"tickmode":"linear","type":"category","categoryorder":"array","categoryarray":["1","2"]},"hovermode":"closest","showlegend":false},"source":"A","config":{"modeBarButtonsToAdd":["hoverclosest","hovercompare"],"showSendToCloud":false},"data":[{"y":["1","2"],"x":[-0.5,0.59999999999999998],"mode":"markers","text":["person ID:  1 <br>Estimate: -0.5 <br>CI Low: -0.892 <br>CI High: -0.108","person ID:  2 <br>Estimate: 0.6 <br>CI Low: 0.208 <br>CI High: 0.992"],"showlegend":false,"hoverinfo":["text","text"],"error_x":{"color":"lightgray","array":[0.39200000000000002,0.39200000000000002],"width":"2"},"textposition":["none","none"],"type":"scatter","marker":{"color":"rgba(204,0,53,1)","line":{"color":"rgba(204,0,53,1)"}},"textfont":{"color":"rgba(204,0,53,1)"},"error_y":{"color":"rgba(204,0,53,1)"},"line":{"color":"rgba(204,0,53,1)"},"xaxis":"x","yaxis":"y","frame":null}],"highlight":{"on":"plotly_click","persistent":false,"dynamic":false,"selectize":false,"opacityDim":0.20000000000000001,"selected":{"opacity":1},"debounce":0},"shinyEvents":["plotly_hover","plotly_click","plotly_selected","plotly_relayout","plotly_brushed","plotly_brushing","plotly_clickannotation","plotly_doubleclick","plotly_deselect","plotly_afterplot","plotly_sunburstclick"],"base_url":"https://plot.ly"},"evals":[],"jsHooks":[]}plot.person(scores, parameter = c("theta", "tau"))

{"x":{"visdat":{"20f3575db39f":["function () ","plotlyVisDat"]},"cur_data":"20f3575db39f","attrs":{"20f3575db39f":{"x":{},"y":{},"mode":"markers","error_x":{"array":{},"color":"lightgray","width":"2"},"error_y":{"array":{},"color":"lightgray","width":"2"},"text":["function (x, ...) ","UseMethod(\"text\")"],"showlegend":false,"hoverinfo":"text","textposition":"none","color":["#CC0035"],"alpha_stroke":1,"sizes":[10,100],"spans":[1,20],"type":"scatter"}},"layout":{"margin":{"b":40,"l":60,"t":25,"r":10},"xaxis":{"domain":[0,1],"automargin":true,"title":{"text":"theta.map"}},"yaxis":{"domain":[0,1],"automargin":true,"title":{"text":"tau.map"}},"hovermode":"closest","showlegend":false},"source":"A","config":{"modeBarButtonsToAdd":["hoverclosest","hovercompare"],"showSendToCloud":false},"data":[{"x":[-0.5,0.59999999999999998],"y":[-0.20000000000000001,0.29999999999999999],"mode":"markers","error_x":{"color":"lightgray","array":[0.39200000000000002,0.39200000000000002],"width":"2"},"error_y":{"color":"lightgray","array":[0.19600000000000001,0.19600000000000001],"width":"2"},"text":["function (x, ...) ","UseMethod(\"text\")"],"showlegend":false,"hoverinfo":["text","text"],"textposition":["none","none"],"type":"scatter","marker":{"color":"rgba(204,0,53,1)","line":{"color":"rgba(204,0,53,1)"}},"textfont":{"color":"rgba(204,0,53,1)"},"line":{"color":"rgba(204,0,53,1)"},"xaxis":"x","yaxis":"y","frame":null}],"highlight":{"on":"plotly_click","persistent":false,"dynamic":false,"selectize":false,"opacityDim":0.20000000000000001,"selected":{"opacity":1},"debounce":0},"shinyEvents":["plotly_hover","plotly_click","plotly_selected","plotly_relayout","plotly_brushed","plotly_brushing","plotly_clickannotation","plotly_doubleclick","plotly_deselect","plotly_afterplot","plotly_sunburstclick"],"base_url":"https://plot.ly"},"evals":[],"jsHooks":[]}# }
```
