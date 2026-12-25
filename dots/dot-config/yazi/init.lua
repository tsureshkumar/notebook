local function safe_setup(name, opts)
	local ok, mod = pcall(require, name)
	if ok and mod and type(mod.setup) == "function" then
		mod:setup(opts)
	end
end

safe_setup("full-border")
safe_setup("git")

-- Keep launch CWD as Tab 1 while restoring autosession's remembered tabs as Tabs 2..N
local launch_cwd = (cx and cx.active and cx.active.current and cx.active.current.cwd)
	and tostring(cx.active.current.cwd):gsub("\\", "/")
	or nil

do
	local orig_sub_remote = ps.sub_remote
	ps.sub_remote = function(event, cb)
		if event == "@autosession-event" then
			return orig_sub_remote(event, function(body)
				if type(body) == "table" and type(body.tabs) == "table" then
					local cwd = launch_cwd or os.getenv("PWD")
					if cwd then
						local first = body.tabs[1] or {}
						local merged = {
							{
								cwd = cwd,
								sort = first.sort or {},
								linemode = first.linemode or "size_and_count",
								show_hidden = first.show_hidden or "hide",
							},
						}
						for _, t in ipairs(body.tabs) do
							if t.cwd ~= cwd then
								table.insert(merged, t)
							end
						end
						body.tabs = merged
						body.active_idx = 1
					end
				end
				return cb(body)
			end)
		end
		return orig_sub_remote(event, cb)
	end
	safe_setup("autosession")
	ps.sub_remote = orig_sub_remote
end

safe_setup("zoxide", { update_db = true })

th.dupes = th.dupes or {}
th.dupes.mark_style = ui.Style():fg("blue")
th.dupes.mark_sign = "X"

safe_setup("dupes", {
	save_op = false,
	profiles = {
		interactive = {
			args = { "-r" },
		},
		apply = {
			args = { "-r", "-N", "-d" },
			save_op = true,
		},
	},
})

-- Always show current working directory in the header bar
Header:children_add(function()
	local cwd = cx.active.current.cwd
	if not cwd then
		return ""
	end
	local path = tostring(cwd)
	if not launch_cwd then
		launch_cwd = path:gsub("\\", "/")
	end
	local home = os.getenv("HOME")
	if home and path:sub(1, #home) == home then
		path = "~" .. path:sub(#home + 1)
	end
	return ui.Span(" " .. path .. " "):fg("cyan"):bold()
end, 100, Header.LEFT)
