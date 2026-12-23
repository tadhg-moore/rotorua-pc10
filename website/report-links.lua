-- PDF and Word copies are read away from the website, so links to other pages need full addresses.
local site = "https://tadhg-moore.github.io/rotorua-pc10/"
function Link(l)
  if FORMAT:match("html") then return nil end
  if l.target:match("^[%w_%-]+%.qmd") then
    l.target = site .. l.target:gsub("%.qmd", ".html", 1)
    return l
  end
end
