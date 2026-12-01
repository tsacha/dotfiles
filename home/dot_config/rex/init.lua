rex.bind("alt+shift+h", "pane.focus", { direction = "left" })
rex.bind("alt+shift+j", "pane.focus", { direction = "down" })
rex.bind("alt+shift+k", "pane.focus", { direction = "up" })
rex.bind("alt+shift+l", "pane.focus", { direction = "right" })
rex.bind("alt+shift+r", "client.tab.next")
rex.bind("alt+shift+n", "client.tab.previous")
rex.bind("alt+shift+t", "client.tab.new")
rex.bind("ctrl+shift+t", "client.tab.new")
rex.bind("alt+shift+,", "client.tab.rename")
rex.bind("alt+shift+m", "pane.split", { direction = "right" })
rex.bind("alt+shift+p", "pane.split", { direction = "down" })
rex.bind("alt+shift+s", "session.new")
rex.bind("alt+shift+o", "session.switch")
rex.bind("ctrl+shift+,", "session.rename")
rex.bind("alt+tab", "session.next")
rex.bind("alt+shift+tab", "session.previous")

-- client.font.increase/decrease take no step, so queue them twice to match Ghostty's :2
rex.action{
  name  = "font_up_2",
  title = "Increase Font Size by 2",
  run   = function()
    rex.client.queue("client.font.increase")
    rex.client.queue("client.font.increase")
  end,
}
rex.action{
  name  = "font_down_2",
  title = "Decrease Font Size by 2",
  run   = function()
    rex.client.queue("client.font.decrease")
    rex.client.queue("client.font.decrease")
  end,
}
rex.bind("ctrl+shift+r", "font_up_2")
rex.bind("ctrl+shift+n", "font_down_2")

-- init.lua has no client while it loads, so settings go through this action, which chezmoi runs after each change.
-- themes_dir: the client reads theme files on its own machine, which may not be this server's.
local settings = require("settings")
local config_dir = debug.getinfo(1, "S").source:match("^@?(.*)[/\\]")
rex.action{
  name  = "apply_settings",
  title = "Apply Settings from settings.lua",
  args  = { themes_dir = "string?" },
  run   = function(ctx, args)
    local found = rex.call("client.inspect", { client_id = ctx.client_id })
    local platform = found and found.client.info.platform
    local wanted = settings[platform]
    if not wanted then
      return "no settings for platform " .. tostring(platform)
    end

    local dir = args and args.themes_dir or config_dir .. package.config:sub(1, 1) .. "themes"
    local sep = dir:find("\\", 1, true) and "\\" or "/"
    -- Imported first: the palette settings only accept themes Rex already knows.
    for _, title in ipairs(settings.themes) do
      rex.client.queue("client.theme.import", { path = dir .. sep .. title })
    end
    for key, value in pairs(wanted) do
      rex.client.queue("client.setting." .. key, { value = value })
    end
    return platform
  end,
}
