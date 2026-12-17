-- Hammerspoon config for nemo (installed by hosts/nemo.nix as ~/.hammerspoon/init.lua).
-- The main display is the one with the menu bar in System Settings > Displays > Arrange.
-- Needs Accessibility permission (System Settings > Privacy & Security > Accessibility).

local function mainScreen()
  return hs.screen.primaryScreen()
end

local function onMainScreen(win)
  local screen = win:screen()
  return screen ~= nil and screen:id() == mainScreen():id()
end

-- Newly opened windows go to the main display. Windows that are already open (e.g. on the
-- MacBook display) stay where they are, also when switching desktops on the main display.
newWindowsToMainScreen = hs.window.filter.new() -- global, so it isn't garbage collected
newWindowsToMainScreen:subscribe(hs.window.filter.windowCreated, function(win)
  if not onMainScreen(win) then
    win:moveToScreen(mainScreen(), false, true, 0)
  end
end)

-- Spotlight on the main display. Spotlight opens on the active display (the focused window's),
-- so focus the frontmost window on the main display first, then send command + space.
-- Karabiner sends ctrl + option + command + space for physical option + space.
hs.hotkey.bind({ "ctrl", "alt", "cmd" }, "space", function()
  for _, win in ipairs(hs.window.orderedWindows()) do
    if onMainScreen(win) then
      win:focus()
      break
    end
  end
  hs.timer.doAfter(0.1, function()
    hs.eventtap.keyStroke({ "cmd" }, "space", 0)
  end)
end)
