# bhstyle

Beauhurst chart styling for R and ggplot2: brand colours, the house theme,
number formats and a few chart helpers. **Styling only** — this package has
no data access, credentials or client data, which is why it can be public.

## Install

```r
# install.packages("remotes")
remotes::install_github("Beauhurst/insights-gRaphs")
```

No GitHub token needed.

## Use

```r
library(ggplot2)
library(bhstyle)

theme_set(theme_beauhurst())

ggplot(mtcars, aes(factor(cyl), mpg)) +
  geom_col() +
  scale_y_continuous(labels = label_num(axis = TRUE)) +
  add_y_grid()
```

The theme uses the **Public Sans** font
([Google Fonts](https://fonts.google.com/specimen/Public+Sans)); install it
locally or R will fall back to the system default.

## What's in it

| Area | Functions |
|---|---|
| Colours | `bh_palettes`, `bh_pal()`, `bh_<hue>_<n>` constants, `bh_colors`, `bh_purple`, `bh_yellow`, ... |
| Theme | `theme_beauhurst()`, `add_x_grid()`, `add_y_grid()`, `facet_fill()` |
| Number formats | `fmt_gbp()`, `fmt_num()`, `fmt_pct()`, `label_gbp()`, `label_num()`, `label_pct()` |
| Labels & charts | `text_contrast()`, `geom_text_contrast()`, `geom_stackbar()`, `bh_rank_bars()` |
| Export | `save_chart()` |

See `?function_name` for details.

## Contributing

This repo is public. Never commit data, client names or figures,
credentials, or anything from internal systems. Data-access helpers belong
in the private `bhinsights` package.
