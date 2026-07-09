local hipatterns = require("mini.hipatterns")

hipatterns.setup({
	highlighters = {
		fixme = { pattern = "%f[%w]()FIXME()%f[%W]", group = "MiniHipatternsFixme" },
		hack = { pattern = "%f[%w]()HACK()%f[%W]", group = "MiniHipatternsHack" },
		todo = { pattern = "%f[%w]()TODO()%f[%W]", group = "MiniHipatternsTodo" },
		note = { pattern = "%f[%w]()NOTE()%f[%W]", group = "MiniHipatternsNote" },
		hex_color = {
			pattern = "#%x%x%x%x%x%x%f[%X]",
			group = function(_, match)
				return hipatterns.compute_hex_color_group(match, "bg")
			end,
			extmark_opts = function(_, match)
				return {
					virt_text = { { "  ", hipatterns.compute_hex_color_group(match, "bg") } },
					virt_text_pos = "inline",
				}
			end,
		},
	},
})
