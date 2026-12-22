-- Sliding 4-line top drawer with predefined apps (qalc calculator, scratch pad)

local M = {}
local scratch = require("scratch")

local webview = nil
local usercontent = nil
local isVisible = false
local isAnimating = false
local animTimer = nil
local prevWindow = nil
local activeConfig = nil
local activeAppId = "calculator"

local function readScratchpad(path)
  local f = io.open(path, "r")
  if not f then return "" end
  local content = f:read("*a") or ""
  f:close()
  return content
end

local function writeScratchpad(path, content)
  local f = io.open(path, "w")
  if not f then return false end
  f:write(content or "")
  f:close()
  return true
end

local function computeGeometry()
  local screen = hs.screen.mainScreen()
  local sf = screen:frame()
  local d = activeConfig.drawer
  local width = math.floor(sf.w * (d.widthRatio or 0.56))
  width = math.max(d.minWidth or 640, math.min(d.maxWidth or 920, width))

  -- Header (28px) + 4 lines (~22px each + 16px vertical padding) = 132px
  local headerHeight = 28
  local lineHeight = 22
  local contentPadding = 16
  local height = headerHeight + (d.lines or 4) * lineHeight + contentPadding

  local x = math.floor(sf.x + (sf.w - width) / 2)
  local yTarget = sf.y
  local yHidden = sf.y - height - 4

  return {
    x = x,
    yTarget = yTarget,
    yHidden = yHidden,
    w = width,
    h = height,
  }
end

local function stopAnim()
  if animTimer then
    animTimer:stop()
    animTimer = nil
  end
  isAnimating = false
end

local function animateY(fromY, toY, geom, onDone)
  stopAnim()
  isAnimating = true
  local duration = activeConfig.drawer.animDuration or 0.14
  local startTime = hs.timer.secondsSinceEpoch()

  animTimer = hs.timer.doEvery(1 / 60, function()
    local elapsed = hs.timer.secondsSinceEpoch() - startTime
    local t = math.min(1, elapsed / duration)
    -- Ease-out cubic
    local eased = 1 - math.pow(1 - t, 3)
    local curY = math.floor(fromY + (toY - fromY) * eased)

    if webview then
      webview:frame({ x = geom.x, y = curY, w = geom.w, h = geom.h })
    end

    if t >= 1 then
      stopAnim()
      if onDone then onDone() end
    end
  end)
end

local function buildHTML(apps, initialScratch)
  local tabsHtml = {}
  for i, app in ipairs(apps) do
    table.insert(tabsHtml, string.format(
      '<button class="tab" data-app="%s" onclick="switchApp(\'%s\')"><span class="idx">%d</span>%s</button>',
      app.id, app.id, i, app.title
    ))
  end

  local escapedScratch = initialScratch
    :gsub("&", "&amp;")
    :gsub("<", "&lt;")
    :gsub(">", "&gt;")

  return [[<!DOCTYPE html>
<html>
<head>
<meta charset="utf-8">
<style>
  * { box-sizing: border-box; margin: 0; padding: 0; }
  html, body {
    width: 100%; height: 100%;
    background: transparent;
    font-family: "SF Mono", Menlo, Monaco, Consolas, monospace;
    color: #e6edf3;
    overflow: hidden;
    user-select: none;
  }
  .shell {
    width: 100%; height: 100%;
    background: rgba(20, 23, 28, 0.96);
    border: 1px solid rgba(255, 255, 255, 0.14);
    border-top: none;
    border-radius: 0 0 10px 10px;
    display: flex;
    flex-direction: column;
    box-shadow: 0 10px 28px rgba(0, 0, 0, 0.45);
  }
  .topbar {
    height: 28px;
    display: flex;
    align-items: center;
    justify-content: space-between;
    padding: 0 10px;
    background: rgba(255, 255, 255, 0.04);
    border-bottom: 1px solid rgba(255, 255, 255, 0.08);
    flex-shrink: 0;
  }
  .tabs { display: flex; gap: 6px; align-items: center; }
  .tab {
    background: transparent;
    border: none;
    color: #8b949e;
    font-family: inherit;
    font-size: 11px;
    padding: 3px 8px;
    border-radius: 5px;
    cursor: pointer;
    display: flex;
    align-items: center;
    gap: 5px;
  }
  .tab:hover { color: #e6edf3; background: rgba(255, 255, 255, 0.06); }
  .tab.active { color: #ffffff; background: rgba(88, 166, 255, 0.22); }
  .idx { font-size: 10px; opacity: 0.65; }
  .hint { font-size: 10px; color: #6e7681; }
  .panes {
    flex: 1;
    padding: 6px 12px 8px 12px;
    display: flex;
    flex-direction: column;
    min-height: 0;
  }
  .pane { display: none; flex-direction: column; height: 100%; }
  .pane.active { display: flex; }

  /* 4-line qalc pane: 3 history lines + 1 input line */
  .calc-history {
    height: 66px;
    overflow-y: auto;
    font-size: 12.5px;
    line-height: 22px;
    color: #9da7b3;
  }
  .calc-row {
    display: flex;
    justify-content: space-between;
    padding: 0 2px;
    cursor: pointer;
    border-radius: 3px;
  }
  .calc-row:hover { background: rgba(255, 255, 255, 0.05); }
  .calc-res { color: #7ee787; font-weight: 600; }
  .calc-input-row {
    height: 22px;
    display: flex;
    align-items: center;
    gap: 6px;
    border-top: 1px solid rgba(255, 255, 255, 0.07);
    margin-top: 2px;
  }
  .prompt { color: #58a6ff; font-size: 13px; font-weight: bold; }
  #calc-input {
    flex: 1;
    background: transparent;
    border: none;
    outline: none;
    color: #f0f6fc;
    font-family: inherit;
    font-size: 13px;
    line-height: 22px;
  }
  #calc-preview {
    font-size: 12px;
    color: #79c0ff;
    max-width: 40%;
    white-space: nowrap;
    overflow: hidden;
    text-overflow: ellipsis;
  }

  /* 4-line scratchpad pane */
  #scratch-area {
    width: 100%;
    height: 88px;
    background: transparent;
    border: none;
    outline: none;
    resize: none;
    color: #e6edf3;
    font-family: inherit;
    font-size: 12.5px;
    line-height: 22px;
  }
</style>
</head>
<body>
  <div class="shell">
    <div class="topbar">
      <div class="tabs">]] .. table.concat(tabsHtml, "\n") .. [[</div>
      <div class="hint" id="status-hint">Ctrl+Tab switch • Enter copy • Esc close</div>
    </div>
    <div class="panes">
      <div class="pane" id="pane-calculator">
        <div class="calc-history" id="calc-history"></div>
        <div class="calc-input-row">
          <span class="prompt">&gt;</span>
          <input id="calc-input" type="text" placeholder="qalc expression (e.g. 320 * 15%, 0xff to bin, sqrt(144))" autocomplete="off" spellcheck="false" />
          <span id="calc-preview"></span>
        </div>
      </div>
      <div class="pane" id="pane-scratchpad">
        <textarea id="scratch-area" rows="4" placeholder="Quick 4-line scratch pad (auto-saved)..." spellcheck="false">]] .. escapedScratch .. [[</textarea>
      </div>
    </div>
  </div>
<script>
  const appOrder = ["calculator", "scratchpad", "terminal"];
  let currentApp = "calculator";
  let cmdHistory = [];
  let histIdx = -1;
  let previewTimer = null;
  let scratchTimer = null;

  function post(type, payload) {
    window.webkit.messageHandlers.drawer.postMessage({ type, payload });
  }

  function switchApp(appId) {
    currentApp = appId;
    document.querySelectorAll(".tab").forEach(t => {
      t.classList.toggle("active", t.dataset.app === appId);
    });
    document.querySelectorAll(".pane").forEach(p => {
      p.classList.toggle("active", p.id === "pane-" + appId);
    });
    focusActive();
    post("activeApp", appId);
  }

  function focusActive() {
    setTimeout(() => {
      if (currentApp === "calculator") {
        document.getElementById("calc-input").focus();
      } else if (currentApp === "scratchpad") {
        const area = document.getElementById("scratch-area");
        area.focus();
      }
    }, 10);
  }

  function flashStatus(msg) {
    const el = document.getElementById("status-hint");
    const prev = el.textContent;
    el.textContent = msg;
    el.style.color = "#7ee787";
    setTimeout(() => {
      el.textContent = prev;
      el.style.color = "#6e7681";
    }, 1100);
  }

  function appendCalcRow(expr, result) {
    const hist = document.getElementById("calc-history");
    const row = document.createElement("div");
    row.className = "calc-row";
    row.onclick = () => {
      post("copy", result);
      flashStatus("Copied: " + result);
    };
    const left = document.createElement("span");
    left.textContent = expr;
    const right = document.createElement("span");
    right.className = "calc-res";
    right.textContent = "= " + result;
    row.appendChild(left);
    row.appendChild(right);
    hist.appendChild(row);
    hist.scrollTop = hist.scrollHeight;
  }

  function onCalcResult(expr, result, commit) {
    if (commit) {
      appendCalcRow(expr, result);
      document.getElementById("calc-preview").textContent = "";
      post("copy", result);
      flashStatus("Copied: " + result);
    } else {
      document.getElementById("calc-preview").textContent = result ? ("= " + result) : "";
    }
  }

  const calcInput = document.getElementById("calc-input");
  calcInput.addEventListener("input", () => {
    clearTimeout(previewTimer);
    const expr = calcInput.value.trim();
    if (!expr) {
      document.getElementById("calc-preview").textContent = "";
      return;
    }
    previewTimer = setTimeout(() => {
      post("qalc", { expr, commit: false });
    }, 110);
  });

  calcInput.addEventListener("keydown", (e) => {
    if (e.key === "Enter") {
      e.preventDefault();
      const expr = calcInput.value.trim();
      if (!expr) return;
      cmdHistory.push(expr);
      histIdx = cmdHistory.length;
      calcInput.value = "";
      post("qalc", { expr, commit: true });
    } else if (e.key === "ArrowUp") {
      if (cmdHistory.length > 0 && histIdx > 0) {
        e.preventDefault();
        histIdx--;
        calcInput.value = cmdHistory[histIdx];
      }
    } else if (e.key === "ArrowDown") {
      if (histIdx < cmdHistory.length - 1) {
        e.preventDefault();
        histIdx++;
        calcInput.value = cmdHistory[histIdx];
      } else {
        histIdx = cmdHistory.length;
        calcInput.value = "";
      }
    }
  });

  const scratchArea = document.getElementById("scratch-area");
  scratchArea.addEventListener("input", () => {
    clearTimeout(scratchTimer);
    scratchTimer = setTimeout(() => {
      post("saveScratch", scratchArea.value);
    }, 250);
  });

  document.addEventListener("keydown", (e) => {
    if (e.key === "Escape") {
      e.preventDefault();
      if (currentApp === "scratchpad") {
        post("saveScratch", scratchArea.value);
      }
      post("close", null);
    } else if (e.ctrlKey && e.key === "Tab") {
      e.preventDefault();
      const nextIdx = (appOrder.indexOf(currentApp) + 1) % appOrder.length;
      switchApp(appOrder[nextIdx]);
    } else if (e.metaKey && e.key >= "1" && e.key <= String(appOrder.length)) {
      e.preventDefault();
      switchApp(appOrder[Number(e.key) - 1]);
    }
  });

  switchApp("calculator");
</script>
</body>
</html>]]
end

local function handleMessage(msg)
  local body = msg.body
  if type(body) ~= "table" then return end

  if body.type == "close" then
    M.hide()
  elseif body.type == "activeApp" then
    if body.payload == "scratchpad" then
      M.hide(true)
      scratch.show("nvim")
    elseif body.payload == "terminal" then
      M.hide(true)
      scratch.show("term")
    else
      activeAppId = body.payload
    end
  elseif body.type == "copy" then
    if body.payload and body.payload ~= "" then
      hs.pasteboard.setContents(body.payload)
    end
  elseif body.type == "saveScratch" then
    writeScratchpad(activeConfig.drawer.scratchpadFile, body.payload)
  elseif body.type == "qalc" then
    local expr = body.payload.expr
    local commit = body.payload.commit
    local qalcPath = activeConfig.drawer.qalcPath or "/opt/homebrew/bin/qalc"

    hs.task.new(qalcPath, function(exitCode, stdOut, _)
      if not webview then return end
      local result = (stdOut or ""):gsub("^%s+", ""):gsub("%s+$", "")
      if exitCode ~= 0 or result == "" then
        result = "err"
      end
      local js = string.format(
        "onCalcResult(%q, %q, %s);",
        expr,
        result,
        commit and "true" or "false"
      )
      webview:evaluateJavaScript(js)
    end, { "-t", expr }):start()
  end
end

local function ensureWebview()
  if webview then return end

  local geom = computeGeometry()
  usercontent = hs.webview.usercontent.new("drawer")
  usercontent:setCallback(handleMessage)

  webview = hs.webview.new(
    { x = geom.x, y = geom.yHidden, w = geom.w, h = geom.h },
    { developerExtrasEnabled = false },
    usercontent
  )
  webview:windowStyle({ "borderless" })
  webview:level(hs.drawing.windowLevels.floating)
  webview:behaviorAsLabels({ "canJoinAllSpaces", "transient" })
  webview:allowTextEntry(true)
  webview:shadow(true)
  webview:transparent(true)

  local initialScratch = readScratchpad(activeConfig.drawer.scratchpadFile)
  webview:html(buildHTML(activeConfig.drawer.apps, initialScratch))
end

function M.show()
  if isAnimating then return end
  ensureWebview()

  if not isVisible then
    prevWindow = hs.window.focusedWindow()
  end

  local geom = computeGeometry()
  webview:frame({ x = geom.x, y = geom.yHidden, w = geom.w, h = geom.h })
  webview:show()
  isVisible = true

  local win = webview:hswindow()
  if win then win:focus() end

  animateY(geom.yHidden, geom.yTarget, geom, function()
    if webview then
      local w = webview:hswindow()
      if w then w:focus() end
      webview:evaluateJavaScript("focusActive();")
    end
  end)
end

function M.hide(skipRestoreFocus)
  if not isVisible or isAnimating or not webview then return end

  local geom = computeGeometry()
  animateY(geom.yTarget, geom.yHidden, geom, function()
    if webview then
      webview:hide()
    end
    isVisible = false
    if not skipRestoreFocus and prevWindow and prevWindow:isStandard() then
      prevWindow:focus()
    end
    prevWindow = nil
  end)
end

function M.toggle()
  if isVisible then
    M.hide()
  else
    M.show()
  end
end

function M.init(config)
  activeConfig = config
  for _, hk in ipairs(config.drawer.hotkeys) do
    hs.hotkey.bind(hk.mods, hk.key, M.toggle)
  end
end

return M
