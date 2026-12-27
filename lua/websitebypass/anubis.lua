local _m = {}

local json = require 'utils.json'
local crypto = require 'fmd.crypto'

local SHA_ALGORITHMS = {
	fast = true,
	slow = true,
	sha256 = true,
}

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

local function getEmbeddedJSON(body, id)
	local content = body:match('<script[^>]-id="' .. id .. '"[^>]->(.-)</script>')
	if not content then
		return nil
	end
	content = content:gsub('^%s+', ''):gsub('%s+$', '')
	local ok, data = pcall(json.decode, content)
	if not ok then
		return nil
	end
	return data
end

function _m.solveProofOfWork(self, randomData, difficulty)
	local zeros = string.rep('0', difficulty)
	local hash, nonce = '', 0
	while true do
		hash = crypto.SHA256Hex(randomData .. tostring(nonce))
		if hash:sub(1, difficulty) == zeros then
			return nonce, hash
		end
		nonce = nonce + 1
		if (nonce % 4096) == 0 then
			if HTTP.Terminated then
				return nil, nil
			end
		end
	end
end

function _m.solveChallenge(self, url)
	local body = HTTP.Document.ToString()
	if (not body:find('anubis_challenge', 1, true)) and (not body:find('/.within.website/x/cmd/anubis', 1, true)) then
		return true
	end

	local data = getEmbeddedJSON(body, 'anubis_challenge')
	if not data then
		LOGGER.SendWarning('WebsiteBypass[anubis]: No challenge found on the anubis page\r\n' .. url)
		return false
	end

	local challenge = data.challenge or {}
	local rules = data.rules or {}
	local algorithm = rules.algorithm or ''
	local difficulty = tonumber(rules.difficulty)
	local randomData = challenge.randomData or challenge.data
	local basePrefix = getEmbeddedJSON(body, 'anubis_base_prefix') or ''

	if (not randomData) or (not difficulty) or (not challenge.id) then
		LOGGER.SendError('WebsiteBypass[anubis]: Failed to parse the challenge\r\n' .. url)
		return false
	end
	if not SHA_ALGORITHMS[algorithm] then
		LOGGER.SendError('WebsiteBypass[anubis]: Unsupported proof-of-work algorithm "' .. algorithm .. '"\r\n' .. url)
		return false
	end
	if difficulty > 5 then
		LOGGER.SendWarning('WebsiteBypass[anubis]: Difficulty ' .. difficulty .. ', solving may take a while\r\n' .. url)
	end

	local starttime = os.clock()
	local nonce, hash = self:solveProofOfWork(randomData, difficulty)
	if not nonce then
		LOGGER.SendWarning('WebsiteBypass[anubis]: Proof of work aborted\r\n' .. url)
		return false
	end

	local rooturl = url:match('(https?://[^/]+)') or ''
	local elapsed = math.floor((os.clock() - starttime) * 1000)
	if elapsed < 0 then
		elapsed = 0
	end
	local passurl = rooturl .. basePrefix .. '/.within.website/x/cmd/anubis/api/pass-challenge' ..
		'?id=' .. crypto.EncodeURLElement(challenge.id) ..
		'&response=' .. hash ..
		'&nonce=' .. nonce ..
		'&redir=' .. crypto.EncodeURLElement(url) ..
		'&elapsedTime=' .. elapsed

	HTTP.FollowRedirection = true
	if HTTP.Request('GET', passurl) then
		return HTTP.ResultCode < 400
	end
	return false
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
			result = HTTP.Request(METHOD, URL)
			if result and ((HTTP.ResultCode == 401) or (HTTP.ResultCode == 403) or (HTTP.ResultCode == 429) or (HTTP.ResultCode == 503)) then
				result = false
			end
		end
		if result then break end
		if HTTP.Terminated then break end
		self:sleepOrBreak(2000)
		if (maxretry > -1) and (maxretry <= counter) then break end
		HTTP.Reset()
		HTTP.Request('GET', URL)
	end

	HTTP.RetryCount = savedretry
	return result
end

return _m