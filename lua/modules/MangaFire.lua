----------------------------------------------------------------------------------------------------
-- Local Constants
----------------------------------------------------------------------------------------------------

local RootURL = 'https://mangafire.to'
local API_PREFIX = '/api/v2'
local DirectoryPagination = '/titles?limit=60&order%5Bcreated_at%5D=desc&with_total=1&page='
local VRF_TIME_STEP = 600
local DEFAULT_VRF_PREFIX = 'c73'
local DEFAULT_HMAC_KEY_HEX = '24e4974e56764a1320c9461fda6420c4148f2d8cd9c6485abd5f01bf030ca755'
local DEFAULT_AES_KEY_HEX = 'fa5bc870776521c5137b5235e36aebe06b6765d06be3ee42a0c188c956fe0a2e'
local KEY_REFRESH_COOLDOWN = 60
local json = require 'utils.json'

local Langs = {
	{   nil, 'All' },
	{  'en', 'English' },
	{  'fr', 'French' },
	{  'ja', 'Japanese' },
	{ 'pt-br', 'Portuguese (Br)' },
	{  'pt', 'Portuguese (Pt)' },
	{ 'es-la', 'Spanish (LATAM)' },
	{  'es', 'Spanish (Es)' },
	{  'ko', 'Korean' },
	{  'zh', 'Chinese' },
	{ 'zh-hk', 'Chinese (HK)' },
	{  'vi', 'Vietnamese' }
}

----------------------------------------------------------------------------------------------------
-- Helper Functions
----------------------------------------------------------------------------------------------------

local BASE36 = '0123456789abcdefghijklmnopqrstuvwxyz'
local BASE64 = 'ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/'

local function ToBase36(n)
	if n <= 0 then return '0' end
	local t = {}
	while n > 0 do
		local r = n % 36
		t[#t + 1] = BASE36:sub(r + 1, r + 1)
		n = math.floor(n / 36)
	end
	for i = 1, math.floor(#t / 2) do
		t[i], t[#t - i + 1] = t[#t - i + 1], t[i]
	end
	return table.concat(t)
end

-- Binary-safe pure-Lua HexToStr (avoids NUL-byte truncation in older fmd.crypto builds)
local function HexToStr(hex)
	return (hex:gsub('..', function(cc)
		return string.char(tonumber(cc, 16))
	end))
end

-- Binary-safe pure-Lua Base64 (avoids NUL-byte truncation in older fmd.crypto.EncodeBase64)
local function EncodeBase64(data)
	return ((data:gsub('.', function(x)
		local r, bits = '', x:byte()
		for i = 8, 1, -1 do
			r = r .. (bits % 2 ^ i - bits % 2 ^ (i - 1) > 0 and '1' or '0')
		end
		return r
	end) .. '0000'):gsub('%d%d%d?%d?%d?%d?', function(x)
		if (#x < 6) then return '' end
		local c = 0
		for i = 1, 6 do
			c = c + (x:sub(i, i) == '1' and 2 ^ (6 - i) or 0)
		end
		return BASE64:sub(c + 1, c + 1)
	end) .. ({ '', '==', '=' })[#data % 3 + 1])
end

local function EncodeBase64URL(data)
	local crypto = require 'fmd.crypto'
	if crypto.EncodeBase64URL then
		return crypto.EncodeBase64URL(data)
	end
	return EncodeBase64(data):gsub('%+', '-'):gsub('/', '_'):gsub('=+$', '')
end

local function RunNode(js_code)
	local nodejs = require 'utils.nodejs'
	if nodejs.run_script then
		return nodejs.run_script(js_code)
	end
	return nodejs.run_js(js_code)
end

local function GetActiveKeys()
	local hmac_hex = MODULE.Storage['mf_hmac_key']
	local aes_hex  = MODULE.Storage['mf_aes_key']
	local prefix   = MODULE.Storage['mf_vrf_prefix']
	if not hmac_hex or hmac_hex == '' then hmac_hex = DEFAULT_HMAC_KEY_HEX end
	if not aes_hex or aes_hex == '' then aes_hex = DEFAULT_AES_KEY_HEX end
	if not prefix or prefix == '' then prefix = DEFAULT_VRF_PREFIX end
	return hmac_hex, aes_hex, prefix
end

local function GenerateVRF(api_path, hmac_hex, prefix)
	local crypto = require 'fmd.crypto'
	local bucket = ToBase36(math.floor(os.time() / VRF_TIME_STEP))
	local msg = bucket .. '\n' .. api_path
	local key = HexToStr(hmac_hex)
	local mac
	if crypto.HMAC_SHA256 then
		mac = crypto.HMAC_SHA256(msg, key)
	else
		local sha256 = require 'utils.sha256'
		mac = HexToStr(sha256.hmac_sha256(key, msg))
	end
	return prefix .. '.' .. bucket .. '.' .. EncodeBase64URL(mac:sub(1, 12))
end

local function DecryptFile(bin_path, aes_hex)
	local js_code = string.format([[try { const req = typeof require !== 'undefined' ? require : (this.constructor.constructor('return process'))().mainModule.require; const fs = req('fs'); const c = req('crypto'); const z = req('zlib'); const B = typeof Buffer !== 'undefined' ? Buffer : this.constructor.constructor('return Buffer')(); const raw = fs.readFileSync('%s'); if (raw.length < 28) throw new Error('short body ' + raw.length); const d = c.createDecipheriv('aes-256-gcm', B.from('%s', 'hex'), raw.subarray(0, 12)); d.setAuthTag(raw.subarray(raw.length - 16)); const dec = B.concat([d.update(raw.subarray(12, raw.length - 16)), d.final()]); console.log(z.inflateRawSync(dec).toString('utf8')); } catch (e) { console.error('MANGAFIRE_DECRYPT_ERR: ' + e.message); }]], bin_path, aes_hex)

	local out = RunNode(js_code)
	if out and out ~= '' and out:sub(1, 6) ~= 'Error:' and not out:find('MANGAFIRE_DECRYPT_ERR:', 1, true) then
		return Trim(out)
	end

	print('MangaFire: failed to decrypt API response: ' .. tostring(out))
	return nil
end

local function DecryptDocument(aes_hex)
	-- Fast path for newer FMD2 builds with native AES-GCM and fmd.gzip
	local crypto = require 'fmd.crypto'
	local ok_gz, gzip = pcall(require, 'fmd.gzip')
	if crypto.AESDecryptGCM and ok_gz and gzip and gzip.Inflate then
		local body = HTTP.Document.ToString()
		if body and #body >= 28 then
			local plain = crypto.AESDecryptGCM(body:sub(13), HexToStr(aes_hex), body:sub(1, 12))
			if plain ~= '' then
				local inflated = gzip.Inflate(plain)
				if inflated and inflated ~= '' then
					return inflated, nil
				end
			end
		end
	end

	-- Binary-safe fallback: write raw TMemoryStream to disk so NUL bytes are never truncated
	local bin_path = string.format('lua/utils/npm/mf_enc_%d_%d_%d.bin', os.time(), math.floor(os.clock() * 1000000), math.random(100000, 999999))
	HTTP.Document.SaveToFile(bin_path)
	local out = DecryptFile(bin_path, aes_hex)
	return out, bin_path
end

-- Extract rotated HMAC/AES keys and VRF prefix from MangaFire's live frontend JS bundle.
local function RefreshKeys()
	local now = os.time()
	local last_ts = tonumber(MODULE.Storage['mf_key_refresh_ts']) or 0
	if now - last_ts < KEY_REFRESH_COOLDOWN then
		return false
	end
	MODULE.Storage['mf_key_refresh_ts'] = tostring(now)

	HTTP.Reset()
	if not HTTP.GET(MODULE.RootURL .. '/') then
		print('MangaFire: key refresh failed to load homepage (HTTP ' .. tostring(HTTP.ResultCode) .. ')')
		return false
	end

	local html = HTTP.Document.ToString()
	local poly_url = html:match('href="([^"]*/polyfill[^"]*%.js)"') or html:match('src="([^"]*/polyfill[^"]*%.js)"')
	if not poly_url then
		print('MangaFire: key refresh could not locate polyfill bundle URL')
		return false
	end
	poly_url = MaybeFillHost(MODULE.RootURL, poly_url)
	local base_dir = poly_url:match('^(https?://.*/)') or (MODULE.RootURL .. '/')

	HTTP.Reset()
	if not HTTP.GET(poly_url) then
		print('MangaFire: key refresh failed to fetch ' .. poly_url)
		return false
	end
	local poly_code = HTTP.Document.ToString()

	local tmp_dir = 'lua/utils/npm'
	local tag = string.format('mf_key_%d_%d', now, math.random(100000, 999999))
	local created_files = {}

	local function WriteTempFile(path, content)
		local f = io.open(path, 'wb')
		if not f then return false end
		f:write(content)
		f:close()
		created_files[#created_files + 1] = path
		return true
	end

	local function CleanupTempFiles()
		for _, p in ipairs(created_files) do
			os.remove(p)
		end
	end

	-- Download any relative JS imports referenced by the polyfill bundle (e.g. rolldown-runtime-*.js)
	local dep_map = {}
	for rel_name in poly_code:gmatch('from%s*["\']%./([^"\']+%.js)["\']') do
		if not dep_map[rel_name] then
			HTTP.Reset()
			if HTTP.GET(base_dir .. rel_name) then
				local dep_mjs = tag .. '_' .. rel_name:gsub('[^%w%._%-]', '_') .. '.mjs'
				if WriteTempFile(tmp_dir .. '/' .. dep_mjs, HTTP.Document.ToString()) then
					dep_map[rel_name] = './' .. dep_mjs
				end
			end
		end
	end
	for rel_name, local_rel in pairs(dep_map) do
		local escaped = rel_name:gsub('([%^%$%(%)%%%.%[%]%*%+%-%?])', '%%%1')
		poly_code = poly_code:gsub('%./' .. escaped, local_rel)
	end

	local poly_path = tmp_dir .. '/' .. tag .. '_polyfill.mjs'
	if not WriteTempFile(poly_path, poly_code) then
		CleanupTempFiles()
		print('MangaFire: key refresh failed to write temp polyfill')
		return false
	end

	local runner_path = tmp_dir .. '/' .. tag .. '_runner.mjs'
	local runner_code = string.format([[
import path from 'path';
import { pathToFileURL } from 'url';
globalThis.window = globalThis;
globalThis.XMLHttpRequest = function() {};
globalThis.location = new URL('%s/');
globalThis.document = {
  documentElement: { innerHTML: '' },
  createElement: () => ({ style: {}, setAttribute() {}, appendChild() {} }),
  getElementsByTagName: () => [],
  querySelector: () => null,
  querySelectorAll: () => [],
  addEventListener: () => {},
  cookie: ''
};
Object.defineProperty(globalThis, 'navigator', {
  value: { appCodeName: 'Mozilla', userAgent: 'Mozilla/5.0' },
  configurable: true
});
globalThis.localStorage = { getItem: () => null, setItem: () => {}, removeItem: () => {} };
globalThis.sessionStorage = { getItem: () => null, setItem: () => {}, removeItem: () => {} };
globalThis.__config = '';
globalThis.__build = '';
const out = {};
const origImportKey = globalThis.crypto.subtle.importKey.bind(globalThis.crypto.subtle);
globalThis.crypto.subtle.importKey = async (...args) => {
  const alg = args[2] && args[2].name;
  const raw = args[1] instanceof ArrayBuffer ? args[1] : args[1].buffer.slice(args[1].byteOffset, args[1].byteOffset + args[1].byteLength);
  const hex = Buffer.from(raw).toString('hex');
  if (alg === 'HMAC') out.hmac = hex;
  if (alg === 'AES-GCM') out.aes = hex;
  return origImportKey(...args);
};
const poly = await import(pathToFileURL(path.resolve('%s')).href);
const getUri = c => c.baseURL + c.url;
const fns = [];
if (typeof poly.a === 'function') fns.push(poly.a);
for (const [k, v] of Object.entries(poly)) {
  if (k !== 'a' && typeof v === 'function') fns.push(v);
}
for (const fn of fns) {
  try {
    const signed = await fn({ method: 'GET', url: '/titles/test', baseURL: '%s', params: {} }, getUri);
    const m = signed && String(signed.url || '').match(/[?&]vrf=([^.]+)\./);
    if (m) { out.prefix = m[1]; break; }
    if (out.hmac && out.aes) break;
  } catch (_) {}
}
console.log(JSON.stringify(out));
]], MODULE.RootURL, poly_path, API_PREFIX)

	if not WriteTempFile(runner_path, runner_code) then
		CleanupTempFiles()
		print('MangaFire: key refresh failed to write temp runner')
		return false
	end

	local js_code = string.format([[try { const proc = typeof process !== 'undefined' ? process : (this.constructor.constructor('return process'))(); const req = typeof require !== 'undefined' ? require : proc.mainModule.require; const cp = req('child_process'); const path = req('path'); const res = cp.execFileSync(proc.execPath, [path.resolve('%s')], { encoding: 'utf8', timeout: 15000 }); console.log(res.trim()); } catch (e) { console.error('MANGAFIRE_KEY_ERR: ' + e.message); }]], runner_path)

	local out = RunNode(js_code)
	CleanupTempFiles()

	if not out or out == '' or out:sub(1, 6) == 'Error:' or out:find('MANGAFIRE_KEY_ERR:', 1, true) then
		print('MangaFire: key refresh execution failed: ' .. tostring(out))
		return false
	end

	local ok, parsed = pcall(json.decode, Trim(out))
	if not ok or type(parsed) ~= 'table' or type(parsed.hmac) ~= 'string' or #parsed.hmac ~= 64 or type(parsed.aes) ~= 'string' or #parsed.aes ~= 64 then
		print('MangaFire: key refresh returned invalid keys: ' .. tostring(out))
		return false
	end

	MODULE.Storage['mf_hmac_key'] = parsed.hmac
	MODULE.Storage['mf_aes_key'] = parsed.aes
	if type(parsed.prefix) == 'string' and parsed.prefix ~= '' then
		MODULE.Storage['mf_vrf_prefix'] = parsed.prefix
	end
	print('MangaFire: refreshed API keys from live bundle (prefix=' .. tostring(parsed.prefix) .. ', hmac=' .. parsed.hmac:sub(1, 12) .. '..., aes=' .. parsed.aes:sub(1, 12) .. '...)')
	return true
end

local function ApiGet(path, retried)
	local hmac_hex, aes_hex, prefix = GetActiveKeys()
	local full_path = API_PREFIX .. path
	local vrf = GenerateVRF(full_path, hmac_hex, prefix)
	local sep = path:find('?', 1, true) and '&vrf=' or '?vrf='
	local u = RootURL .. full_path .. sep .. vrf

	HTTP.Reset()
	HTTP.Headers.Values['Accept'] = 'application/json'
	HTTP.Headers.Values['Referer'] = MODULE.RootURL .. '/'

	local ok_get = HTTP.GET(u)
	if HTTP.ResultCode == 403 or HTTP.ResultCode == 401 then
		print('MangaFire: HTTP ' .. tostring(HTTP.ResultCode) .. ' for ' .. path)
		if not retried and RefreshKeys() then
			return ApiGet(path, true)
		end
		return nil
	end
	if not ok_get then
		print('MangaFire: HTTP.GET failed (' .. tostring(HTTP.ResultCode) .. ') for ' .. path)
		return nil
	end

	local body
	if Trim(HTTP.Headers.Values['x-enc']) == '1' then
		local decrypted, bin_path = DecryptDocument(aes_hex)
		if not decrypted and not retried and RefreshKeys() then
			local _, new_aes_hex = GetActiveKeys()
			if bin_path then
				decrypted = DecryptFile(bin_path, new_aes_hex)
			end
			if bin_path then os.remove(bin_path) end
			if not decrypted then
				return ApiGet(path, true)
			end
		elseif bin_path then
			os.remove(bin_path)
		end
		if not decrypted then return nil end
		body = decrypted
	else
		body = HTTP.Document.ToString()
	end

	local ok, data = pcall(json.decode, body)
	if not ok or type(data) ~= 'table' then
		print('MangaFire: failed to decode API JSON for ' .. path)
		return nil
	end
	return data
end

local function JoinNames(list)
	if type(list) ~= 'table' then return '' end
	local t = {}
	for _, item in ipairs(list) do
		if type(item) == 'table' and type(item.name) == 'string' and item.name ~= '' then
			t[#t + 1] = item.name
		end
	end
	return table.concat(t, ', ')
end

local function BuildChapterQuery(hid, listtype, optlangid, page)
	local params = {
		'language=' .. (optlangid or 'all'),
		'limit=200',
		'order=desc',
		'page=' .. page,
		'with_total=1'
	}
	return '/titles/' .. hid .. '/' .. listtype .. '?' .. table.concat(params, '&')
end

local function AddChapterEntry(ch, listtype, optlangid, hid, slug)
	local chapter_name = (listtype == 'chapters') and ('Ch. ' .. ch.number) or ('Vol. ' .. ch.number)
	if ch.name ~= '' then
		chapter_name = chapter_name .. ' - ' .. ch.name
	end

	if ch.ctype == 'official' then
		chapter_name = chapter_name .. ' (Official)'
	end

	local lang_suffix = (not optlangid and ch.lang ~= '') and (' [' .. ch.lang .. ']') or ''
	local link_type = (listtype == 'chapters') and 'chapter' or 'volume'
	local title_part = (slug ~= '') and (hid .. '-' .. slug) or hid

	MANGAINFO.ChapterLinks.Add('/title/' .. title_part .. '/' .. link_type .. '/' .. ch.cid)
	MANGAINFO.ChapterNames.Add(chapter_name .. lang_suffix)
end

-- Return language names in defined order
local function GetLangList()
	local t = {}
	for _, v in ipairs(Langs) do
		table.insert(t, v[2])
	end
	return t
end

-- Return language key by index
local function FindLanguage(lang)
	local entry = Langs[(lang or 0) + 1]
	return entry and entry[1] or nil
end

----------------------------------------------------------------------------------------------------
-- Event Functions
----------------------------------------------------------------------------------------------------

-- Get the page count of the manga list of the current website.
function GetDirectoryPageNumber()
	local res = ApiGet(DirectoryPagination .. 1)
	if not res then return net_problem end

	PAGENUMBER = tonumber(res.meta and res.meta.last_page) or 1

	return no_error
end

-- Get links and names from the manga list of the current website.
function GetNameAndLink()
	local res = ApiGet(DirectoryPagination .. (URL + 1))
	if not res then return net_problem end

	for _, v in ipairs(res.data or {}) do
		if type(v.url) == 'string' and type(v.title) == 'string' then
			LINKS.Add(v.url)
			NAMES.Add(v.title)
		end
	end

	return no_error
end

-- Get info and chapter list for the current manga.
function GetInfo()
	local hid = URL:match('%.(%w+)/?$') or URL:match('/title/(%w+)') or URL:match('/(%w+)%-')
	if not hid or hid == '' then return information_not_found end

	local res = ApiGet('/titles/' .. hid)
	if not res then return net_problem end
	if type(res.data) ~= 'table' then return information_not_found end

	local info = res.data
	MANGAINFO.Title     = info.title or ''
	MANGAINFO.AltTitles = type(info.alt_titles) == 'table' and table.concat(info.alt_titles, ', ') or ''
	MANGAINFO.CoverLink = type(info.poster) == 'table' and (info.poster.large or info.poster.medium or '') or ''
	MANGAINFO.Authors   = JoinNames(info.authors)
	MANGAINFO.Artists   = JoinNames(info.artists)

	local genre_parts = {}
	for _, field in ipairs({'genres', 'themes', 'demographics'}) do
		local joined = JoinNames(info[field])
		if joined ~= '' then
			genre_parts[#genre_parts + 1] = joined
		end
	end
	MANGAINFO.Genres = table.concat(genre_parts, ', ')
	MANGAINFO.Status = MangaInfoStatusIfPos(info.status or '', 'releasing', 'finished', 'on_hiatus', 'discontinued')

	local synopsis = type(info.synopsis_html) == 'string' and info.synopsis_html or ''
	if synopsis ~= '' then
		MANGAINFO.Summary = CreateTXQuery(synopsis).XPathString('string-join(//text(), "\r\n")')
	end
	local slug = info.slug or ''

	local chaptertype = ({nil, 'official', 'unofficial'})[(MODULE.GetOption('chaptertype') or 0) + 1]
	local listtype    = ({'chapters', 'volumes'})[(MODULE.GetOption('listtype') or 0) + 1]
	MODULE.Storage['listtype'] = listtype
	local optlang     = MODULE.GetOption('lang')
	local optlangid   = FindLanguage(optlang)

	::fetch_start::

	local deduplicate  = MODULE.GetOption('deduplicatechapters')
	local chapter_map  = {}
	local chapter_list = {}
	local has_integer  = {}
	local raw_chapters = {}

	local page = 1
	local pages = nil
	while true do
		local cres = ApiGet(BuildChapterQuery(hid, listtype, optlangid, page))
		if not cres then return net_problem end

		for _, v in ipairs(cres.data or {}) do
			local cid    = tostring(v.id or '')
			local number = tostring(v.number or '')
			local name   = (type(v.name) == 'string') and v.name or ''
			local ctype  = (type(v.type) == 'string') and v.type or ''
			local lang   = (type(v.language) == 'string') and v.language or ''

			if optlangid and optlangid ~= lang then
				goto continue
			end

			if listtype == 'chapters' and chaptertype and chaptertype ~= ctype then
				goto continue
			end

			table.insert(raw_chapters, {
				cid = cid, number = number, name = name,
				ctype = ctype, lang = lang
			})

			::continue::
		end

		local meta = cres.meta or {}
		if not pages then
			pages = tonumber(meta.last_page) or 1
		end
		if page >= pages and not meta.has_more then break end
		page = page + 1
	end

	if deduplicate then
		for _, ch in ipairs(raw_chapters) do
			if not ch.number:find('%.') then
				has_integer[ch.number] = true
			end
		end

		for _, ch in ipairs(raw_chapters) do
			local base = ch.number:match('^(%d+)')
			local key = (ch.ctype ~= 'official' and base and has_integer[base]) and base or ch.number
			local current = chapter_map[key]

			if not current then
				chapter_map[key] = ch
				table.insert(chapter_list, key)
			elseif ch.ctype == 'official' and current.ctype ~= 'official' then
				chapter_map[key] = ch
			end
		end

		table.sort(chapter_list, function(a, b)
			local numA = tonumber(a) or 0
			local numB = tonumber(b) or 0
			if numA ~= numB then return numA < numB end
			return a < b
		end)

		for _, key in ipairs(chapter_list) do
			AddChapterEntry(chapter_map[key], listtype, optlangid, hid, slug)
		end
	else
		-- Group by publisher/type (official first, then unofficial), then by chapter number ascending
		table.sort(raw_chapters, function(a, b)
			if a.ctype ~= b.ctype then
				return a.ctype == 'official'
			end
			if a.lang ~= b.lang then
				return a.lang < b.lang
			end
			local numA = tonumber(a.number) or 0
			local numB = tonumber(b.number) or 0
			if numA ~= numB then
				return numA < numB
			end
			return a.cid < b.cid
		end)

		for _, ch in ipairs(raw_chapters) do
			AddChapterEntry(ch, listtype, optlangid, hid, slug)
		end
	end

	if MANGAINFO.ChapterLinks.Count == 0 and listtype == 'volumes' then
		listtype = 'chapters'
		MODULE.Storage['listtype'] = listtype
		goto fetch_start
	end

	return no_error
end

-- Get the page count and/or page links for the current chapter.
function GetPageNumber()
	local ltype, cid = URL:match('/(chapter)/([%w]+)$')
	if not ltype then
		ltype, cid = URL:match('/(volume)/([%w]+)$')
	end
	if ltype then
		ltype = ltype .. 's'
	else
		cid = URL:match('/([%w]+)$')
		ltype = MODULE.Storage['listtype']
		if ltype == '' then ltype = 'chapters' end
	end
	if not cid then
		print('MangaFire: failed to parse chapter id from ' .. tostring(URL))
		return false
	end

	local res = ApiGet('/' .. ltype .. '/' .. cid)
	if not res or type(res.data) ~= 'table' or type(res.data.pages) ~= 'table' or type(res.data.pages.items) ~= 'table' then
		return false
	end

	for _, item in ipairs(res.data.pages.items) do
		if type(item) == 'table' and type(item.url) == 'string' and item.url ~= '' then
			TASK.PageLinks.Add(item.url)
		end
	end

	return true
end

-- Prepare the URL, http header and/or http cookies before downloading an image.
function BeforeDownloadImage()
	HTTP.Headers.Values['Referer'] = MaybeFillHost(MODULE.RootURL, TASK.ChapterLinks[TASK.CurrentDownloadChapterPtr])

	return true
end

----------------------------------------------------------------------------------------------------
-- Module Initialization
----------------------------------------------------------------------------------------------------

function Init()
	local m = NewWebsiteModule()
	m.ID                       = '23eb3a472201427e8824ecdd5223bad7'
	m.Name                     = 'MangaFire'
	m.RootURL                  = RootURL
	m.Category                 = 'English'
	m.OnGetDirectoryPageNumber = 'GetDirectoryPageNumber'
	m.OnGetNameAndLink         = 'GetNameAndLink'
	m.OnGetInfo                = 'GetInfo'
	m.OnGetPageNumber          = 'GetPageNumber'
	m.OnBeforeDownloadImage    = 'BeforeDownloadImage'
	m.SortedList               = true

	local slang = require 'fmd.env'.SelectedLanguage
	local translations = {
		['en'] = {
			['lang'] = 'Language:',
			['listtype'] = 'List type:',
			['ltype'] = 'Chapter\nVolume',
			['chaptertype'] = 'Chapter type:',
			['ctype'] = 'All\nOfficial\nUnofficial',
			['deduplicatechapters'] = 'Deduplicate chapters (prefer official)'
		},
		['id_ID'] = {
			['lang'] = 'Bahasa:',
			['listtype'] = 'Tipe daftar:',
			['ltype'] = 'Bab\nJilid',
			['chaptertype'] = 'Tipe bab:',
			['ctype'] = 'Semua\nResmi\nTidak resmi',
			['deduplicatechapters'] = 'Hapus bab ganda (utamakan bab resmi)'
		}
	}
	local lang = translations[slang] or translations.en
	local items = table.concat(GetLangList(), '\r\n')
	m.AddOptionComboBox('lang', lang.lang, items, 1)
	m.AddOptionComboBox('listtype', lang.listtype, lang.ltype, 0)
	m.AddOptionComboBox('chaptertype', lang.chaptertype, lang.ctype, 0)
	m.AddOptionCheckBox('deduplicatechapters', lang.deduplicatechapters, false)
end
