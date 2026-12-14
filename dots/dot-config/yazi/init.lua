local function safe_setup(name, opts)
	local ok, mod = pcall(require, name)
	if ok and mod and type(mod.setup) == "function" then
		mod:setup(opts)
	end
end

safe_setup("full-border")
safe_setup("git")
safe_setup("autosession")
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
