-- Eukhe-rex in Rex: command-palette actions and key bindings for the
-- eukhe-rex GUI. Rex loads this file from its configuration file
-- (`require("eukhe")`). See README.md for the actions, keys and limits.

local terminal = "com.superlogical.terminal"

local function trim(text)
  return (text:gsub("^%s+", ""):gsub("%s+$", ""))
end

-- Cut `text` to `limit` bytes without splitting a UTF-8 character.
local function clip(text, limit)
  if #text <= limit then
    return text
  end
  if utf8 and utf8.offset then
    local cut = utf8.offset(text, limit + 1)
    if not cut then
      return text
    end
    return text:sub(1, cut - 1) .. "..."
  end
  local cut = limit
  while cut > 0 do
    local byte = text:byte(cut + 1)
    if byte == nil or byte < 0x80 or byte >= 0xC0 then
      break
    end
    cut = cut - 1
  end
  return text:sub(1, cut) .. "..."
end

local function first_line(text)
  if type(text) ~= "string" then
    return nil
  end
  local line = text:match("^%s*([^\r\n]*)")
  if line == nil then
    return nil
  end
  line = trim(line)
  if line == "" then
    return nil
  end
  return line
end

-- `999`, `128K`, `1.3M`, `1M`, `2B`.
local function format_count(count)
  local function scaled(value, unit)
    local text = string.format("%.1f", value)
    if text:sub(-2) == ".0" then
      text = text:sub(1, -3)
    end
    return text .. unit
  end
  if count >= 1000000000 then
    return scaled(count / 1000000000, "B")
  end
  if count >= 1000000 then
    return scaled(count / 1000000, "M")
  end
  if count >= 1000 then
    return scaled(count / 1000, "K")
  end
  return string.format("%d", count)
end

local function context_detail(usage)
  if type(usage) ~= "table" then
    return nil
  end
  local tokens = usage.tokens
  local window = usage.contextWindow
  local percent = usage.percent
  local text = nil
  if type(percent) == "number" then
    text = string.format("%.1f%%", percent)
  end
  if type(tokens) == "number" and type(window) == "number" and window > 0 then
    local ratio = format_count(tokens) .. "/" .. format_count(window)
    text = text and (text .. " " .. ratio) or ratio
  end
  if text == nil then
    return nil
  end
  return "ctx " .. text
end

local function model_name(session)
  local model = session.model
  if type(model) ~= "table" then
    return nil
  end
  local provider = type(model.provider) == "string" and model.provider or nil
  local id = type(model.id) == "string" and model.id or nil
  if id == nil then
    return provider
  end
  if provider == nil or id == provider or id:sub(1, #provider + 1) == provider .. "/" then
    return id
  end
  return provider .. "/" .. id
end

local function session_title(session)
  for _, field in ipairs({ "sessionName", "name" }) do
    local value = session[field]
    local text = type(value) == "string" and trim(value) or ""
    if text ~= "" then
      return clip(text, 72)
    end
  end
  local first = first_line(session.firstMessage)
  if first ~= nil then
    return clip(first, 72)
  end
  return session.id or session.activeSessionId or session.sessionId
end

local function session_item(session)
  local id = session.activeSessionId or session.id or session.sessionId
  if type(id) ~= "string" or id == "" then
    return nil
  end
  local subtitle = {}
  if type(session.activity) == "string" then
    subtitle[#subtitle + 1] = session.activity
  end
  local model = model_name(session)
  if model ~= nil then
    subtitle[#subtitle + 1] = model
  end
  if type(session.cwd) == "string" then
    subtitle[#subtitle + 1] = session.cwd
  end
  return {
    id = id,
    title = session_title(session) or id,
    subtitle = #subtitle > 0 and table.concat(subtitle, " | ") or nil,
    icon = "terminal",
    detail = context_detail(session.contextUsage),
  }
end

local function load_sessions()
  local listed, exec_error = rex.exec({ "eukhe", "list", "--all", "--json" })
  if listed == nil then
    error("eukhe: " .. tostring(exec_error), 0)
  end
  if not listed.ok then
    local reason = trim(listed.stderr or "")
    if reason == "" then
      reason = "exit " .. tostring(listed.code)
    end
    error("eukhe: eukhe list failed: " .. reason, 0)
  end
  local decoded, decode_error = rex.json.decode(listed.stdout)
  if type(decoded) ~= "table" then
    error("eukhe: bad session list: " .. tostring(decode_error or "no document"), 0)
  end
  return decoded.sessions or {}
end

local function terminal_call(ctx, method, args)
  if type(ctx.block_id) == "string" then
    args.block_id = ctx.block_id
  end
  return rex.block.call(terminal, method, args)
end

-- The focused terminal's working directory; percent-decodes a file:// URL.
local function cwd_of(ctx)
  local pwd = terminal_call(ctx, "pwd", {})
  if type(pwd) ~= "table" or type(pwd.pwd) ~= "string" then
    return nil
  end
  local path = pwd.pwd:gsub("^file://", "")
  path = path:gsub("%%(%x%x)", function(hex)
    return string.char(tonumber(hex, 16))
  end)
  return path
end

local function open_split(argv, cwd, label)
  local options = { command = argv, shell = "none" }
  if cwd ~= nil then
    options.cwd = cwd
  end
  local result, err = rex.session.new_split({
    direction = "horizontal",
    focus = true,
    layout = rex.layout.block({
      flavor = terminal .. ".shell",
      options = options,
      label = label,
    }),
  })
  if result == nil then
    error("eukhe: could not open a pane: " .. tostring(err or "no result"), 0)
  end
  return result
end

local function is_eukhe_process(info)
  if type(info) ~= "table" then
    return false
  end
  for _, field in ipairs({ "name", "argv0", "path", "invoked_path" }) do
    local value = info[field]
    if type(value) == "string" then
      local name = value:match("([^/\\]+)$") or value
      if name == "eukhe-rex" or name == "eukhe-rex.exe" then
        return true
      end
    end
  end
  return false
end

-- The focused pane hosts eukhe-rex when its foreground process (or the
-- sole child, when the terminal reports no foreground) is the helper.
local function focused_block_is_eukhe(ctx)
  local info = terminal_call(ctx, "process", {})
  if type(info) ~= "table" then
    return false
  end
  if info.foreground ~= nil then
    return is_eukhe_process(info.foreground)
  end
  return is_eukhe_process(info.child)
end

local function require_eukhe_pane(ctx)
  if not focused_block_is_eukhe(ctx) then
    error("eukhe-rex: focus an eukhe-rex pane first", 0)
  end
end

local function write_to_focused(ctx, data)
  local result, err = terminal_call(ctx, "write", { data = data })
  if result == nil then
    error("eukhe: could not write to the focused pane: " .. tostring(err or "no result"), 0)
  end
  return result
end

local function send_command(ctx, line)
  require_eukhe_pane(ctx)
  return write_to_focused(ctx, line .. "\r")
end

-- One outcome rule for every rex.ui prompt. `cancelled` is a quiet no-op;
-- every other documented reason (timeout, no_client, unsupported, busy,
-- failed, or anything unforeseen) surfaces as an explicit error instead of
-- a silent nil.
local UI_REASONS = {
  timeout = "timed out",
  no_client = "no connected client can show the prompt",
  unsupported = "this client cannot show prompts",
  busy = "another prompt is already open",
  failed = "failed",
}

local function ui_outcome(value, why, what)
  if value ~= nil then
    return value
  end
  if why == "cancelled" then
    return nil
  end
  local text = UI_REASONS[why]
  if text == nil then
    text = "failed: " .. tostring(why)
  end
  error("eukhe: " .. what .. " " .. text, 0)
end

local function ask(title, placeholder, confirm)
  local text, why = rex.ui.input({
    title = title,
    placeholder = placeholder,
    confirm = confirm,
  })
  return ui_outcome(text, why, title)
end

local function pick(options)
  local chosen, why = rex.ui.pick(options)
  return ui_outcome(chosen, why, options.title)
end

-- The Eukhe slash commands offered by `eukhe_commands`. `argument_title`
-- marks a command that asks for arguments; `optional` accepts an empty
-- answer and sends the bare command. Icons come from Rex's fixed 16-icon
-- palette set.
local COMMANDS = {
  {
    name = "context",
    icon = "database",
    summary = "Token, cost, and context usage for the agent and sub-agents",
  },
  {
    name = "model",
    icon = "gear",
    summary = "Open the model hub",
  },
  {
    name = "effort",
    icon = "gear",
    summary = "Select the reasoning level",
  },
  {
    name = "compact",
    icon = "package",
    summary = "Compact the session context",
    argument_title = "Optional instructions",
    optional = true,
  },
  {
    name = "diff",
    icon = "code",
    summary = "Show what changed since the last prompt started",
    argument_title = "Optional argument (all)",
    optional = true,
  },
  {
    name = "undo",
    icon = "clock",
    summary = "Restore the workspace to the start of the last prompt",
  },
  {
    name = "effects",
    icon = "server",
    summary = "List the irreversible effects that ran and the steps a crash left unknown",
  },
  {
    name = "budget",
    icon = "clock",
    summary = "Show, set or add to this session's budget",
    argument_title = "Budget command (on | off | set ... | audit)",
    optional = true,
  },
  {
    name = "tree",
    icon = "branch",
    summary = "Navigate the session tree",
  },
  {
    name = "fork",
    icon = "branch",
    summary = "Create a fork from a previous user message",
  },
  {
    name = "agents",
    icon = "person",
    summary = "List this session's agents",
  },
  {
    name = "memory",
    icon = "database",
    summary = "Browse the chat memory tree",
  },
  {
    name = "copy",
    icon = "document",
    summary = "Copy the last agent message to the clipboard",
  },
  {
    name = "hotkeys",
    icon = "terminal",
    summary = "Show every keyboard shortcut",
  },
  {
    name = "reload",
    icon = "gear",
    summary = "Reload keybindings, skills, prompts, and themes",
  },
  {
    name = "accounts",
    icon = "person",
    summary = "List provider accounts and usage limits",
  },
  {
    name = "session",
    icon = "document",
    summary = "Show session info",
  },
  {
    name = "system-prompt",
    icon = "document",
    summary = "Show the exact system prompt sent to the model",
  },
  {
    name = "btw",
    icon = "person",
    summary = "Ask a side question without adding it to the session",
    argument_title = "Question",
  },
  {
    name = "name",
    icon = "tag",
    summary = "Set or show the session display name",
    argument_title = "Session name",
    optional = true,
  },
  {
    name = "new",
    icon = "plus",
    summary = "Start a new session, optionally named or with a prompt",
    argument_title = "Optional prompt",
    optional = true,
  },
  {
    name = "rules",
    icon = "star",
    summary = "Turn a complaint into a project rule",
    argument_title = "Complaint",
  },
  {
    name = "remind",
    icon = "clock",
    summary = "Put a reminder on the Director stack",
    argument_title = "Reminder",
  },
  {
    name = "auto",
    icon = "clock",
    summary = "Toggle autonomous mode or start it on a task",
    argument_title = "on | off | status | task",
    optional = true,
  },
  {
    name = "accept",
    icon = "star",
    summary = "Set or view the acceptance checks",
    argument_title = "status | clear | cmd <command> | judge <condition> | ...",
    optional = true,
  },
}

local COMMANDS_BY_NAME = {}
for _, command in ipairs(COMMANDS) do
  COMMANDS_BY_NAME[command.name] = command
end

rex.action({
  name = "eukhe_open",
  title = "eukhe: Open Here",
  description = "Open a Rex-native eukhe-rex pane in the focused pane's working directory",
  category = "Eukhe",
  keywords = "eukhe rex gui chat pane split",
  run = function(ctx)
    return open_split({ "eukhe-rex" }, cwd_of(ctx), "eukhe-rex")
  end,
})

rex.action({
  name = "eukhe_attach",
  title = "eukhe: Attach Session",
  description = "Pick a session and open it with eukhe-rex",
  category = "Eukhe",
  keywords = "eukhe rex gui chat sessions resume switch",
  run = function()
    local items = {}
    for _, session in ipairs(load_sessions()) do
      if type(session) == "table" then
        local item = session_item(session)
        if item ~= nil then
          items[#items + 1] = item
        end
      end
    end
    if #items == 0 then
      rex.log("info", "eukhe: no sessions")
      return
    end
    local chosen = pick({
      title = "Attach eukhe session",
      placeholder = "Filter sessions",
      confirm = "Attach",
      items = items,
    })
    if chosen == nil then
      return
    end
    return open_split({ "eukhe-rex", "--resume", chosen }, nil, "eukhe-rex")
  end,
})

rex.action({
  name = "eukhe_context",
  title = "eukhe: Context Window",
  description = "Show token, cost, and context usage for the focused eukhe pane",
  category = "Eukhe",
  keywords = "eukhe context window tokens usage cost",
  run = function(ctx)
    return send_command(ctx, "/context")
  end,
})

rex.action({
  name = "eukhe_model",
  title = "eukhe: Model Hub",
  description = "Open the model hub in the focused eukhe pane",
  category = "Eukhe",
  keywords = "eukhe model provider switch role",
  run = function(ctx)
    return send_command(ctx, "/model")
  end,
})

rex.action({
  name = "eukhe_commands",
  title = "eukhe: Commands",
  description = "Pick a slash command and send it to the focused eukhe pane",
  category = "Eukhe",
  keywords = "eukhe slash command palette",
  run = function(ctx)
    require_eukhe_pane(ctx)
    local items = {}
    for _, command in ipairs(COMMANDS) do
      items[#items + 1] = {
        id = command.name,
        title = "/" .. command.name,
        subtitle = command.summary,
        icon = command.icon,
      }
    end
    local chosen = pick({
      title = "Eukhe command",
      placeholder = "Filter commands",
      confirm = "Run",
      items = items,
    })
    if chosen == nil then
      return
    end
    local command = COMMANDS_BY_NAME[chosen]
    if command == nil then
      return
    end
    local line = "/" .. command.name
    if command.argument_title ~= nil then
      local argument = ask("eukhe " .. line, command.argument_title, "Run")
      if argument == nil then
        return
      end
      argument = trim(argument)
      if argument == "" and not command.optional then
        return
      end
      if argument ~= "" then
        line = line .. " " .. argument
      end
    end
    return write_to_focused(ctx, line .. "\r")
  end,
})

rex.action({
  name = "eukhe_prompt",
  title = "eukhe: Send Prompt",
  description = "Ask for a line of text and send it to the focused eukhe pane",
  category = "Eukhe",
  keywords = "eukhe prompt message send",
  run = function(ctx)
    require_eukhe_pane(ctx)
    local text = ask("Send to eukhe", "Message", "Send")
    if text == nil then
      return
    end
    text = trim(text)
    if text == "" then
      return
    end
    return write_to_focused(ctx, text .. "\r")
  end,
})

rex.action({
  name = "eukhe_paste_image",
  title = "eukhe: Paste Image",
  description = "Read an image from the clipboard and paste it into the focused eukhe pane (permission-gated)",
  category = "Eukhe",
  keywords = "eukhe image paste clipboard photo upload",
  run = function(ctx)
    require_eukhe_pane(ctx)
    -- `clipboard_read` asks the connected client for permission; a denial
    -- or an unavailable clipboard comes back as nil + reason.
    local clip, clip_err = terminal_call(ctx, "clipboard_read", {})
    if type(clip) ~= "table" then
      error("eukhe: clipboard read refused or unavailable: " .. tostring(clip_err or "no result"), 0)
    end
    local payload = clip.path or clip.data
    if type(payload) ~= "string" or payload == "" then
      error("eukhe: clipboard holds no image", 0)
    end
    -- The terminal's atomic `input` paste part delivers the image bytes or
    -- uploaded-file path to the program as one bracketed paste.
    local result, input_err = terminal_call(ctx, "input", { paste = payload })
    if result == nil then
      error("eukhe: could not paste into the focused pane: " .. tostring(input_err or "no result"), 0)
    end
    return result
  end,
})

rex.action({
  name = "eukhe_status",
  title = "eukhe: Program Status",
  description = "Read the focused eukhe pane's Program Status report and show it in the palette",
  category = "Eukhe",
  keywords = "eukhe status working waiting finished failed program",
  run = function(ctx)
    require_eukhe_pane(ctx)
    local status, status_err = terminal_call(ctx, "program_status", {})
    if type(status) ~= "table" then
      error("eukhe: no program status reported: " .. tostring(status_err or "no result"), 0)
    end
    local state = type(status.state) == "string" and status.state or "unknown"
    local subtitle = {}
    if type(status.detail) == "string" and trim(status.detail) ~= "" then
      subtitle[#subtitle + 1] = trim(status.detail)
    end
    if type(status.progress) == "string" and trim(status.progress) ~= "" then
      subtitle[#subtitle + 1] = trim(status.progress)
    end
    local detail = nil
    if type(status.updatedAt) == "string" then
      detail = "reported " .. status.updatedAt
    end
    pick({
      title = "eukhe status: " .. state,
      confirm = "Close",
      items = {
        {
          id = "status",
          title = state,
          subtitle = #subtitle > 0 and table.concat(subtitle, " | ") or nil,
          icon = "terminal",
          detail = detail,
        },
      },
    })
    return
  end,
})

rex.bind("alt+cmd+e", "eukhe_open")
rex.bind("alt+shift+cmd+e", "eukhe_attach")
rex.bind("alt+cmd+c", "eukhe_context")
rex.bind("alt+cmd+m", "eukhe_model")
rex.bind("alt+cmd+p", "eukhe_commands")
rex.bind("alt+cmd+s", "eukhe_prompt")
rex.bind("alt+cmd+v", "eukhe_paste_image")
