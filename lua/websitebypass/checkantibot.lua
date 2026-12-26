-- don't change the function name (hardcoded, case sensitive)
-- must return 1 boolean value
-- this function will be called very often(for each of http request), keep it minimal
function ____CheckAntiBot(HTTP)
	local rc = HTTP.ResultCode
	if HTTP.Headers.Values['Content-Type']:lower():find('text/html') then
		if (rc == 403) or (rc == 429) or (rc == 503) then
			local server = HTTP.Headers.Values['Server']:lower()
			if server:find('cloudflare') or server:find('ddos%-guard') then
				return true
			end
		end
		if HTTP.Headers.Text:lower():find('set%-cookie:[^\r\n]*anubis') then
			return true
		end
		local size = HTTP.Document.Size
		if (size > 0) and (size < 131072) then
			local body = HTTP.Document.ToString()
			if body:find('anubis_challenge', 1, true) or body:find('/.within.website/x/cmd/anubis', 1, true) then
				return true
			end
		end
	end
	return false
end