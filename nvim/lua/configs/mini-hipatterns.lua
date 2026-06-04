local hipatterns = require("mini.hipatterns")

hipatterns.setup({
	highlighters = {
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
