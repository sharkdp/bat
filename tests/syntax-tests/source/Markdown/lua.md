# Lua fenced code blocks

```lua
-- Library required for parsing HTML
local htmlparser = require("htmlparser")

local function get_links(html)
  local links = {}
  for _, attr in ipairs(html.attrs) do
    if attr.key == "href" and attr.value ~= nil then
      links[#links + 1] = attr.value
    end
  end
  return links
end
```

Paragraph with **bold**, *italic*, and `inline code` after lua.

~~~LUA
--[[ Multiline
     comment ]]
local count = 42
~~~

Paragraph with **bold** after a tilde fence.

```luau
local not_lua = true
```
