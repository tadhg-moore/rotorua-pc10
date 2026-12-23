-- PDF and Word copies are read away from the website, so links to other pages need full addresses.
local site = "https://tadhg-moore.github.io/rotorua-pc10/"
function Link(l)
  if FORMAT:match("html") then return nil end
  -- Older Quarto drops the label of an unnumbered heading in typst, newer keeps it. PDF links to
  -- Appendix K use an anchor with its own name (typst block under the heading in volume 2).
  if FORMAT:match("typst") and l.target == "#sec-app-history" then
    l.target = "#pdf-app-history"
    return l
  end
  if l.target:match("^[%w_%-]+%.qmd") then
    l.target = site .. l.target:gsub("%.qmd", ".html", 1)
    return l
  end
end
