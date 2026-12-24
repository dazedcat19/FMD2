local _m = {}

function _m.sleepOrBreak(self, delay)
	local count = 0
	while count < delay do
		if HTTP.Terminated then
			break
		end
		count = count + 250
		sleep(250)
	end
end

function _m.solveChallenge(self, url)
	local body = HTTP.Document.ToString()
	if (not body:find('check.ddos-guard.net/check.js', 1, true)) and
	   (not body:find('.well-known/ddos-guard', 1, true)) then
		return false
	end

	local result = false

	HTTP.EnabledCookies = false
	if HTTP.Request('POST', 'https://check.ddos-guard.net/check.js') then
		HTTP.RemoveCookie('__ddg2')
		local js = HTTP.Document.ToString()
		local rooturl = url:match('(https?://[^/]+)') or ''
		local beacons = {}
		local seen = {}
		for u in js:gmatch('[\'"]([^\'"]-/id/[^\'"]+)[\'"]') do
			if not seen[u] then
				seen[u] = true
				if u:find('^https?://') then
					table.insert(beacons, u)
				else
					table.insert(beacons, rooturl .. u)
				end
			end
		end

		if #beacons > 0 then
			HTTP.EnabledCookies = true
			for _, beacon in ipairs(beacons) do
				if (beacon:find(rooturl, 1, true) == 1) and HTTP.Request('GET', beacon) and (HTTP.ResultCode == 200) then
					result = true
				end
				if HTTP.Terminated then break end
			end
		else
			local headers = HTTP.Headers.Text
			if headers:lower():find('set%-cookie:[^\r\n]*__ddg') then
				local domain = url:match('https?://([^/]+)') or ''
				HTTP.Headers.Text = headers:gsub('check%.ddos%-guard%.net', domain)
				HTTP.ParseServerCookies()
				result = true
			end
			HTTP.EnabledCookies = true
		end
	else
		HTTP.EnabledCookies = true
	end

	if not result then
		LOGGER.SendWarning('WebsiteBypass[ddos-guard]: No DDoS-GUARD solution found!\r\n' .. url)
	end
	return result
end

function _m.bypass(self, METHOD, URL)
	local result = false
	local counter = 0
	local savedretry = HTTP.RetryCount
	local maxretry = savedretry
	if (maxretry > -1) and (maxretry < 3) then
		maxretry = 3
	end
	HTTP.RetryCount = 0

	while true do
		counter = counter + 1
		result = self:solveChallenge(URL)
		if result then
			HTTP.Reset()
			result = HTTP.Request(METHOD, URL)
			if result and ((HTTP.ResultCode == 403) or (HTTP.ResultCode == 429) or (HTTP.ResultCode == 503)) then
				result = false
			end
		end
		if result then break end
		if HTTP.Terminated then break end
		-- delay before retry
		self:sleepOrBreak(2000)
		if (maxretry > -1) and (maxretry <= counter) then break end
		HTTP.Reset()
		HTTP.Request('GET', URL)
	end

	HTTP.RetryCount = savedretry
	return result
end

return _m