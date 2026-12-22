local function run_command(args)
    local result = mp.command_native({
        name = "subprocess",
        args = args,
        capture_stdout = true,
        capture_stderr = true,
    })

    if result.status ~= 0 then
        error(string.format(
            "Command %s failed (status %s): %s",
            table.concat(args, " "),
            tostring(result.status),
            result.stderr .. (result.error_string or "")
        ))
    end

    return result.stdout
end

local function save_screenshot(destination)
    local base_dir = run_command({ "xdg-user-dir", destination }):gsub("%s+$", "")

    local filename = mp.get_property("filename/no-ext")
    local time = mp.get_property_number("time-pos", 0)

    local hours = math.floor(time / 3600)
    local mins = math.floor((time % 3600) / 60)
    local secs = math.floor(time % 60)
    local ms = math.floor((time % 1) * 1000)

    local timestamp = string.format("%02d-%02d-%02d-%03d", hours, mins, secs, ms)

    -- Sanitize filename: keep only alphanumeric, dash, underscore
    local sanitized = filename:gsub("[^%w%-_]", "_"):gsub("_+", "_"):gsub("^_", ""):gsub("_$", "")

    -- Truncate to 48 characters
    local truncated = sanitized:sub(1, 48):gsub("_$", "")

    local dir
    local path

    if destination == "VIDEOS" then
        dir = base_dir .. "/video_screenshot/" .. truncated
        path = string.format("%s/%s.jpg", dir, timestamp)
    else
        dir = base_dir
        path = string.format("%s/%s_%s.jpg", dir, truncated, timestamp)
    end

    run_command({ "mkdir", "-p", "--", dir })

    mp.commandv("screenshot-to-file", path, "video")
    mp.osd_message("Saved: " .. path)
end

mp.add_key_binding("s", "screenshot-named", function()
    save_screenshot("VIDEOS")
end)

mp.add_key_binding("S", "screenshot-download", function()
    save_screenshot("DOWNLOAD")
end)
