local M = {}

local function get_md5(path)
	-- macOS uses `md5 -q`, Linux uses `md5sum`
	local cmd = ya.target_os() == "macos" and "md5" or "md5sum"
	local args = ya.target_os() == "macos" and { "-q", path } or { path }

	local output, err = Command(cmd):arg(args):output()
	if not output or not output.status.success then
		return err and tostring(err) or "unavailable"
	end

	return output.stdout:match("(%x+)") or "unavailable"
end

function M:spot(job)
	if job.file.cha.is_dir then
		return require("folder"):spot(job)
	end

	local rows = require("file"):spot_base(job)
	local md5 = get_md5(tostring(job.file.url))

	table.insert(rows, ui.Row({ "  MD5:", md5 }))

	ya.spot_table(
		job,
		ui.Table(rows)
			:area(ui.Pos({ "center", w = 65, h = 22 }))
			:row(1)
			:col(1)
			:col_style(th.spot.tbl_col)
			:cell_style(th.spot.tbl_cell)
			:widths({ ui.Constraint.Length(14), ui.Constraint.Fill(1) })
	)
end

return M
