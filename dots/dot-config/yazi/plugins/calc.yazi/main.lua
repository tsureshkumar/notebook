local function make_env(ans)
	local env = {
		ans = ans or 0,
		e = math.exp(1),
		tau = 2 * math.pi,
		kb = 1024,
		mb = 1024 ^ 2,
		gb = 1024 ^ 3,
		tb = 1024 ^ 4,
		round = function(x, n)
			local mult = 10 ^ (n or 0)
			return math.floor(x * mult + 0.5) / mult
		end,
	}
	for k, v in pairs(math) do
		env[k] = v
	end
	return env
end

return {
	entry = function()
		local ans = 0
		local title = "Calculator (Esc to close):"

		while true do
			local expr, event = ya.input({
				title = title,
				pos = { "bottom-center", y = 1, w = 65 },
			})

			if event ~= 1 or not expr or expr:match("^%s*$") then
				break
			end

			local fn, compile_err = load("return " .. expr, "calc", "t", make_env(ans))
			if not fn then
				ya.notify({
					title = "Calculator",
					content = "Syntax error: " .. tostring(compile_err),
					level = "error",
					timeout = 4,
				})
			else
				local ok, res = pcall(fn)
				if not ok then
					ya.notify({
						title = "Calculator",
						content = "Error: " .. tostring(res),
						level = "error",
						timeout = 4,
					})
				else
					local out = tostring(res)
					if type(res) == "number" then
						ans = res
					end
					ya.clipboard(out)
					ya.notify({
						title = "Calculator",
						content = expr .. " = " .. out .. " (copied)",
						timeout = 5,
					})
					title = "Calc (ans = " .. out .. "):"
				end
			end
		end
	end,
}
