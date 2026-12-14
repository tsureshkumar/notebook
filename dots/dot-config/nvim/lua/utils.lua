local M = {}

local function capitalize(str)
    str = string.lower(str)
    return (string.gsub(str, "^%l", string.upper))
end

local function camel_case(str)
    local res = ""
    for word in (str .. "_"):gmatch("(%w+)_") do
        res = res .. capitalize(word)
    end
    return res
end

local function camel_case_vim()
    local line_number = vim.api.nvim_win_get_cursor(0)[1]
    local line = vim.api.nvim_get_current_line()
    local col = vim.api.nvim_win_get_cursor(0)[2] + 1

    local start_pos = col
    while start_pos > 1 and line:sub(start_pos - 1, start_pos - 1):match("%a") do
        start_pos = start_pos - 1
    end

    local end_pos = col
    while end_pos <= #line and line:sub(end_pos, end_pos):match("%a") do
        end_pos = end_pos + 1
    end

    local word = line:sub(start_pos, end_pos - 1)
    local camel_word = word:gsub("(%a)(%a*)", function(first, rest)
        return first:upper() .. rest:lower()
    end)

    local buf = vim.api.nvim_get_current_buf()
    vim.api.nvim_buf_set_text(buf, line_number - 1, start_pos - 1, line_number - 1, end_pos - 1, { camel_word })
    vim.api.nvim_win_set_cursor(0, { line_number, start_pos + #camel_word - 1 })
end

function M.camel_case_word()
    pcall(camel_case_vim)
end

local function switch_case()
    local line, col = unpack(vim.api.nvim_win_get_cursor(0))
    local word = vim.fn.expand("<cword>")
    local word_start = vim.fn.matchstrpos(vim.fn.getline("."), "\\k*\\%" .. (col + 1) .. "c\\k*")[2]

    if word:find("[a-z][A-Z]") then
        local snake = word:gsub("([a-z])([A-Z])", "%1_%2"):lower()
        vim.api.nvim_buf_set_text(0, line - 1, word_start, line - 1, word_start + #word, { snake })
    elseif word:find("_[a-z]") then
        local camel = word:gsub("(_)([a-z])", function(_, l) return l:upper() end)
        vim.api.nvim_buf_set_text(0, line - 1, word_start, line - 1, word_start + #word, { camel })
    end
end

M.switch_case = switch_case

local ref_buf = nil
local ref_pos = "side"

local function find_ref_win()
    if not ref_buf or not vim.api.nvim_buf_is_valid(ref_buf) then
        return nil
    end
    for _, win in ipairs(vim.api.nvim_tabpage_list_wins(0)) do
        if vim.api.nvim_win_get_buf(win) == ref_buf then
            return win
        end
    end
    return nil
end

local function jump_to_ref_source()
    if not ref_buf or not vim.api.nvim_buf_is_valid(ref_buf) then
        return
    end
    local cur_line = vim.api.nvim_win_get_cursor(0)[1]
    local buf_lines = vim.api.nvim_buf_get_lines(ref_buf, 0, cur_line, false)
    local filepath, lnum
    for i = #buf_lines, 1, -1 do
        local p, n = buf_lines[i]:match("^── (.+):(%d+) ──$")
        if p and n then
            filepath, lnum = p, tonumber(n)
            break
        end
    end
    if not filepath or not lnum then
        return vim.notify("No source location found for this reference", vim.log.levels.WARN)
    end

    -- Jump to an existing non-reference window in the current tabpage
    local target_win = nil
    for _, win in ipairs(vim.api.nvim_tabpage_list_wins(0)) do
        if vim.api.nvim_win_get_buf(win) ~= ref_buf and vim.api.nvim_win_get_config(win).relative == "" then
            target_win = win
            break
        end
    end
    if target_win then
        vim.api.nvim_set_current_win(target_win)
    else
        vim.cmd("topleft vsplit")
    end

    vim.cmd.edit(vim.fn.fnameescape(filepath))
    local max_line = vim.api.nvim_buf_line_count(0)
    vim.api.nvim_win_set_cursor(0, { math.min(lnum, max_line), 0 })
    vim.cmd("normal! zz")
end

local function ensure_ref_buf()
    if ref_buf and vim.api.nvim_buf_is_valid(ref_buf) then
        return ref_buf
    end
    ref_buf = vim.api.nvim_create_buf(false, true)
    vim.api.nvim_buf_set_name(ref_buf, "*Reference*")
    vim.bo[ref_buf].buftype = "nofile"
    vim.bo[ref_buf].bufhidden = "hide"
    vim.bo[ref_buf].swapfile = false

    vim.keymap.set("n", "<CR>", jump_to_ref_source, { buffer = ref_buf, desc = "Reference: Jump to source location" })
    vim.keymap.set("n", "<2-LeftMouse>", jump_to_ref_source, { buffer = ref_buf, desc = "Reference: Jump to source location" })
    return ref_buf
end

local function open_ref_win(pos, focus)
    local buf = ensure_ref_buf()
    local existing = find_ref_win()
    if existing then
        if focus then
            vim.api.nvim_set_current_win(existing)
        end
        return existing
    end

    local prev_win = vim.api.nvim_get_current_win()
    ref_pos = pos or ref_pos
    if ref_pos == "side" then
        local width = math.max(45, math.min(75, math.floor(vim.o.columns * 0.35)))
        vim.cmd("botright " .. width .. "vsplit")
    else
        vim.cmd("topleft 10split")
    end
    local win = vim.api.nvim_get_current_win()
    vim.api.nvim_win_set_buf(win, buf)
    vim.wo[win].number = true
    vim.wo[win].relativenumber = false
    vim.wo[win].wrap = true
    if ref_pos == "side" then
        vim.wo[win].winfixwidth = true
    else
        vim.wo[win].winfixheight = true
    end
    if not focus and vim.api.nvim_win_is_valid(prev_win) then
        vim.api.nvim_set_current_win(prev_win)
    end
    return win
end

function M.ref_add()
    local pos1 = vim.fn.getpos("v")
    local pos2 = vim.fn.getpos(".")
    local start_line = math.min(pos1[2], pos2[2])
    local end_line = math.max(pos1[2], pos2[2])
    local lines = vim.api.nvim_buf_get_lines(0, start_line - 1, end_line, false)
    vim.api.nvim_feedkeys(vim.api.nvim_replace_termcodes("<Esc>", true, false, true), "nx", false)
    if #lines == 0 then
        return
    end

    local src_path = vim.api.nvim_buf_get_name(0)
    local src_ft = vim.bo.filetype
    local block = {}
    if src_path ~= "" then
        table.insert(block, string.format("── %s:%d ──", src_path, start_line))
    end
    vim.list_extend(block, lines)

    local buf = ensure_ref_buf()
    local existing = vim.api.nvim_buf_get_lines(buf, 0, -1, false)
    local is_empty = (#existing == 1 and existing[1] == "")
    if is_empty then
        vim.api.nvim_buf_set_lines(buf, 0, -1, false, block)
        if src_ft ~= "" then
            vim.bo[buf].filetype = src_ft
        end
    else
        table.insert(block, 1, "")
        vim.api.nvim_buf_set_lines(buf, -1, -1, false, block)
    end
    open_ref_win(ref_pos, false)
end

function M.ref_toggle(pos)
    local win = find_ref_win()
    if win and (not pos or pos == ref_pos) then
        vim.api.nvim_win_close(win, true)
        return
    end
    if win and pos and pos ~= ref_pos then
        vim.api.nvim_win_close(win, true)
    end
    open_ref_win(pos or ref_pos, true)
end

function M.ref_clear()
    if ref_buf and vim.api.nvim_buf_is_valid(ref_buf) then
        vim.api.nvim_buf_set_lines(ref_buf, 0, -1, false, {})
    end
end

return M
