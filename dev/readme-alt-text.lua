-- Used by README.qmd. With format: gfm, Quarto writes a chunk's fig-alt as
-- data-fig-alt on the <img> tag, which screen readers and pkgdown ignore.
-- This filter moves it into the image description, which gfm writes as alt.
function Image(el)
  local alt = el.attributes["fig-alt"]
  if alt then
    el.caption = pandoc.Inlines(pandoc.Str(alt))
    el.attributes["fig-alt"] = nil
  end
  return el
end
