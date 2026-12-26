-- don't change the function name(hardcoded, case sensitive)
-- don't change the first 2 parameters method and url(hardcoded)
-- must return 1 boolean value
function ____WebsiteBypass(METHOD, URL)
	local server = HTTP.Headers.Values['Server']:lower()
	local body = HTTP.Document.ToString()
	local bypass
	if body:find('anubis_challenge', 1, true) or body:find('/.within.website/x/cmd/anubis', 1, true) then
		bypass = require 'websitebypass.anubis'
	elseif server:find('cloudflare') then
		bypass = require 'websitebypass.cloudflare'
	elseif server:find('ddos%-guard') then
		bypass = require 'websitebypass.ddos-guard'
	end
	if bypass then
		LOGGER = require 'fmd.logger'
		return bypass:bypass(METHOD, URL)
	end
	return false
end