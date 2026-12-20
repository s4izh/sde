-- :W writes the buffer through sudo, :W! asks for the password again.
-- Based on wincent's https://www.youtube.com/watch?v=u1HgODpoijc

local CACHE_MS = 5 * 60 * 1000
local ENV_VAR = "NVIM_SUDO_PASSWORD"

local password, timer, askpass

local function forget()
  password = nil
  if timer and not timer:is_closing() then
    timer:stop()
    timer:close()
  end
  timer = nil
end

-- The script reads the password from the environment of the shell that runs
-- sudo, so it is never written to disk nor shown in any process' argv.
local function askpass_script()
  if not askpass then
    askpass = vim.fn.tempname()
    vim.fn.writefile({ "#!/bin/sh", 'printf "%s\\n" "$' .. ENV_VAR .. '"' }, askpass)
    vim.fn.setfperm(askpass, "rwx------")
  end
  return askpass
end

local function sudo_write(opts)
  local file = vim.fn.expand("%:p")
  if file == "" then
    vim.notify(":W needs a file name", vim.log.levels.ERROR)
    return
  end

  if opts.bang or not password then
    forget()
    local input = vim.fn.inputsecret("[sudo] password: ")
    if input == "" then return end
    password = input
    timer = vim.defer_fn(forget, CACHE_MS)
  end

  -- shellescape(_, true) also escapes the % and # that :write ! would expand
  local cmd = string.format("silent write !env SUDO_ASKPASS=%s sudo -A tee %s >/dev/null",
    vim.fn.shellescape(askpass_script(), true), vim.fn.shellescape(file, true))
  vim.env[ENV_VAR] = password
  local ok, err = pcall(vim.cmd, cmd)
  vim.env[ENV_VAR] = nil

  if not ok or vim.v.shell_error ~= 0 then
    forget() -- most likely a wrong password
    vim.notify("sudo write failed" .. (ok and "" or ": " .. err), vim.log.levels.ERROR)
    return
  end
  -- tee changed the file behind nvim's back: reload it so the buffer is not
  -- left modified and there is no "file changed" warning later
  vim.cmd("silent edit!")
end

vim.api.nvim_create_user_command("W", sudo_write, { bang = true, desc = "Write the buffer with sudo" })
