----------------------------------------------------------------------------------------------------
-- Local Constants
----------------------------------------------------------------------------------------------------

local RootURL = 'https://mangafire.to'
local API_PATH = '/api/v2'
local DirectoryPagination = '/titles?limit=50&order[chapter_updated_at]=desc&page='
local VRFKeyHex = 'ab5fafa92a2fd78868564e96b5e8998c7e5c712456f877343b7ab2c4ea99e802'
local APIKeyHex = 'fd1e30c3f0f86c0abffaa9cbf6b438aba00cfaf91b35c9ea74121091f9f96211'
local crypto = require 'fmd.crypto'

local Langs = {
	{   nil, 'All' },
	{  'en', 'English' },
	{  'fr', 'French' },
	{  'ja', 'Japanese' },
	{ 'pt-br', 'Portuguese (Br)' },
	{  'pt', 'Portuguese (Pt)' },
	{ 'es-la', 'Spanish (LATAM)' },
	{  'es', 'Spanish (Es)' }
}

----------------------------------------------------------------------------------------------------
-- Helper Functions
----------------------------------------------------------------------------------------------------

local function ToBase36(n)
	local chars = '0123456789abcdefghijklmnopqrstuvwxyz'
	local s = ''
	repeat
		local d = n % 36
		s = chars:sub(d + 1, d + 1) .. s
		n = math.floor(n / 36)
	until n == 0
	return s
end

local function GenerateVRF(path)
	local segment = ToBase36(math.floor(os.time() / 600))
	local key = crypto.HexToStr(VRFKeyHex)
	local mac = crypto.HMAC_SHA256(segment .. '\n' .. path, key)
	return 'bss.' .. segment .. '.' .. crypto.EncodeBase64URL(mac:sub(1, 12))
end

local function RequestAPI(path)
	local fullpath = API_PATH .. path
	local vrf = GenerateVRF(fullpath)
	local u = RootURL .. fullpath .. (fullpath:find('?', 1, true) and '&' or '?') .. 'vrf=' .. vrf

	if not HTTP.GET(u) then return nil end

	local data = HTTP.Document.ToString()
	if data == '' or data:sub(1, 1) == '{' then return nil end

	local iv = data:sub(1, 12)
	local plain = crypto.AESDecryptGCM(data:sub(13), crypto.HexToStr(APIKeyHex), iv)
	if plain == '' then return nil end

	return require 'fmd.gzip'.Inflate(plain)
end

local function APIQuery(path)
	local rev = tonumber(require 'fmd.env'.Revision)
	if rev < 7052 then
		print('Require FMD2 revision 7052 and later')
		print('Revision ' .. rev .. ' detected')
		return nil
	end
	local json = RequestAPI(path)
	if not json then return nil end
	return CreateTXQuery(crypto.HTMLEncode(json))
end

local function BuildChapterQuery(hid, listtype, optlangid, page)
	local params = {}

	table.insert(params, 'language=' .. (optlangid or 'all'))
	table.insert(params, 'order=desc')
	table.insert(params, 'page=' .. page)
	table.insert(params, 'limit=200')
	table.insert(params, 'with_total=1')

	return '/titles/' .. hid .. '/' .. listtype .. '?' .. table.concat(params, '&')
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
	return Langs[lang + 1][1]
end

----------------------------------------------------------------------------------------------------
-- Event Functions
----------------------------------------------------------------------------------------------------

-- Get the page count of the manga list of the current website.
function GetDirectoryPageNumber()
	local x = APIQuery(DirectoryPagination .. 1 .. '&with_total=1')

	if not x then return net_problem end

	PAGENUMBER = tonumber(x.XPathString('json(*).meta.last_page')) or 1

	return no_error
end

-- Get links and names from the manga list of the current website.
function GetNameAndLink()
	local x = APIQuery(DirectoryPagination .. (URL + 1))

	if not x then return net_problem end

	for v in x.XPath('json(*).data()').Get() do
		LINKS.Add(v.GetProperty('url').ToString())
		NAMES.Add(v.GetProperty('title').ToString())
	end

	return no_error
end

-- Get info and chapter list for the current manga.
function GetInfo()
	local hid = URL:match('%.(%w+)$') or URL:match('/(%w+)%-')
	local x = APIQuery('/titles/' .. hid)

	if not x then return net_problem end

	local info = x.XPath('json(*).data')
	MANGAINFO.Title     = x.XPathString('title', info)
	MANGAINFO.AltTitles = x.XPathStringAll('alt_titles?*', ', ', info)
	MANGAINFO.CoverLink = x.XPathString('poster?large', info)
	MANGAINFO.Authors   = x.XPathStringAll('authors?*?name', ', ', info)
	MANGAINFO.Artists   = x.XPathStringAll('artists?*?name', ', ', info)
	MANGAINFO.Genres    = x.XPathStringAll('(genres?*?name, themes?*?name, demographics?*?name, upper-case(substring(type, 1, 1)) || lower-case(substring(type, 2)))', ', ', info)
	MANGAINFO.Status    = MangaInfoStatusIfPos(x.XPathString('status', info), 'releasing', 'finished', 'on_hiatus', 'discontinued')

	local synopsis = x.XPathString('synopsis_html', info)
	if synopsis ~= '' then
		MANGAINFO.Summary = CreateTXQuery(synopsis).XPathStringAll('//text()', '\r\n')
	end
	local slug = x.XPathString('slug', info)

	MODULE.Storage['chaptertype'] = ({nil, 'official', 'unofficial'})[(MODULE.GetOption('chaptertype') or 0) + 1]
	MODULE.Storage['listtype']    = ({'chapters', 'volumes'})[(MODULE.GetOption('listtype') or 0) + 1]
	local optlang                 = MODULE.GetOption('lang')
	local optlangid               = FindLanguage(optlang)

	::fetch_start::

	local deduplicate  = MODULE.GetOption('deduplicatechapters')
	local chapter_map  = {}
	local chapter_list = {}
	local has_integer  = {}
	local raw_chapters = {}

	local page = 1
	local pages = nil
	while true do
		local x = APIQuery(BuildChapterQuery(hid, MODULE.Storage['listtype'], optlangid, page))

		if not x then return net_problem end

		for v in x.XPath('parse-json(.).data?*').Get() do
			local cid    = v.GetProperty('id').ToString()
			local number = v.GetProperty('number').ToString()
			local name   = v.GetProperty('name').ToString()
			local ctype  = v.GetProperty('type').ToString()
			local lang   = v.GetProperty('language').ToString()

			if optlangid and optlangid ~= lang then
				goto continue
			end

			if MODULE.Storage['chaptertype'] ~= '' and MODULE.Storage['chaptertype'] ~= ctype then
				goto continue
			end

			table.insert(raw_chapters, {
				cid = cid, number = number, name = name,
				ctype = ctype, lang = lang
			})

			::continue::
		end

		if not pages then
			pages = tonumber(x.XPathString('json(*).meta.last_page')) or 1
		end
		if page >= pages then break end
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
			local ch = chapter_map[key]

			local chapter_name = (MODULE.Storage['listtype'] == 'chapters') and 'Ch. ' .. ch.number or 'Vol. ' .. ch.number
			if ch.name ~= '' then
				chapter_name = chapter_name .. ' - ' .. ch.name
			end

			if ch.ctype == 'official' then
				chapter_name = chapter_name .. ' (Official)'
			end

			local lang_suffix = not optlangid and ' [' .. ch.lang .. ']' or ''

			MANGAINFO.ChapterLinks.Add(hid .. '/' .. slug .. '/' .. ch.cid)
			MANGAINFO.ChapterNames.Add(chapter_name .. lang_suffix)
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
			local chapter_name = (MODULE.Storage['listtype'] == 'chapters') and 'Ch. ' .. ch.number or 'Vol. ' .. ch.number
			if ch.name ~= '' then
				chapter_name = chapter_name .. ' - ' .. ch.name
			end

			if ch.ctype == 'official' then
				chapter_name = chapter_name .. ' (Official)'
			end

			local lang_suffix = not optlangid and ' [' .. ch.lang .. ']' or ''

			MANGAINFO.ChapterLinks.Add(hid .. '/' .. slug .. '/' .. ch.cid)
			MANGAINFO.ChapterNames.Add(chapter_name .. lang_suffix)
		end
	end
	if MANGAINFO.ChapterLinks.Count == 0 and MODULE.Storage['listtype'] == 'volumes' then
		MODULE.Storage['listtype'] = 'chapters'
		goto fetch_start
	end

	return no_error
end

-- Get the page count and/or page links for the current chapter.
function GetPageNumber()
	local cid = URL:match('/(%w+)$')
	local x = APIQuery('/' .. MODULE.Storage['listtype'] .. '/' .. cid)

	if not x then return false end

	x.XPathStringAll('json(*).data.pages.items().url', TASK.PageLinks)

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
