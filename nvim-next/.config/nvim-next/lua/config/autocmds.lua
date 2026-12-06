local group = vim.api.nvim_create_augroup("nvim_next", { clear = true })
local au = function(ev, opts)
  opts.group = group
  vim.api.nvim_create_autocmd(ev, opts)
end

-- Autosave 1 s after the last change (Zed autosave.after_delay). It writes
-- with :noautocmd, so format-on-save does not run; an explicit :w formats.
local timers = {}
au({ "TextChanged", "InsertLeave" }, {
  callback = function(ev)
    local buf = ev.buf
    if vim.bo[buf].buftype ~= "" or not vim.bo[buf].modifiable
      or vim.api.nvim_buf_get_name(buf) == "" then
      return
    end
    if timers[buf] then timers[buf]:stop() end
    timers[buf] = vim.defer_fn(function()
      timers[buf] = nil
      if vim.api.nvim_buf_is_valid(buf) and vim.bo[buf].modified
        and vim.fn.mode() ~= "i" then
        vim.api.nvim_buf_call(buf, function() vim.cmd("silent! noautocmd update") end)
      end
    end, 1000)
  end,
})
au("BufDelete", { callback = function(ev) timers[ev.buf] = nil end })

-- Command-line autocompletion as you type for : / ? (:h cmdline-autocompletion)
vim.o.wildmode = "noselect:lastused,full"
vim.o.wildoptions = "pum,fuzzy"
au("CmdlineChanged", { pattern = { ":", "/", "?" }, callback = function() vim.fn.wildtrigger() end })
vim.keymap.set("c", "<Up>", function() return vim.fn.wildmenumode() == 1 and "<C-e><Up>" or "<Up>" end, { expr = true })
vim.keymap.set("c", "<Down>", function() return vim.fn.wildmenumode() == 1 and "<C-e><Down>" or "<Down>" end, { expr = true })

-- Highlight yanked text
au("TextYankPost", { callback = function() vim.hl.on_yank() end })

-- Markdown: wrap at the window, no indent guides (Zed language override)
au("FileType", {
  pattern = "markdown",
  callback = function(ev)
    vim.opt_local.wrap = true
    vim.opt_local.linebreak = true
    vim.opt_local.spell = false
    vim.b[ev.buf].snacks_indent = false
  end,
})

-- Come back to the last cursor position
au("BufReadPost", {
  callback = function(ev)
    local mark = vim.api.nvim_buf_get_mark(ev.buf, '"')
    if mark[1] > 0 and mark[1] <= vim.api.nvim_buf_line_count(ev.buf) then
      pcall(vim.api.nvim_win_set_cursor, 0, mark)
    end
  end,
})
