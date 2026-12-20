vim.pack.add({ { src = "https://github.com/lewis6991/gitsigns.nvim" } })

require("sergio.keyregistry").group("<leader>h", "+hunks")

local gs = require("gitsigns")
gs.setup({
  on_attach = function(buf)
    local function map(mode, lhs, rhs, desc)
      vim.keymap.set(mode, lhs, rhs, { buffer = buf, desc = desc })
    end
    map("n", "]h", function() gs.nav_hunk("next") end, "Next hunk")
    map("n", "[h", function() gs.nav_hunk("prev") end, "Previous hunk")
    map("n", "<leader>hs", gs.stage_hunk, "Stage hunk")
    map("n", "<leader>hr", gs.reset_hunk, "Reset hunk")
    map("n", "<leader>hp", gs.preview_hunk_inline, "Preview hunk")
    map("n", "<leader>hb", function() gs.blame_line({ full = true }) end, "Blame line")
    map({ "o", "x" }, "ih", gs.select_hunk, "Hunk text object")
  end,
})
