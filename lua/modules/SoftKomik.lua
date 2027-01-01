----------------------------------------------------------------------------------------------------
-- Module Initialization
----------------------------------------------------------------------------------------------------

function Init()
	local m = NewWebsiteModule()
	m.ID                       = 'df01551e1739407a98669e37318842b0'
	m.Name                     = 'SoftKomik'
	m.RootURL                  = 'https://softkomik.app'
	m.Category                 = 'Indonesian'
	m.OnGetDirectoryPageNumber = 'GetDirectoryPageNumber'
	m.OnGetNameAndLink         = 'GetNameAndLink'
	m.OnGetInfo                = 'GetInfo'
	m.OnGetPageNumber          = 'GetPageNumber'
	m.OnBeforeDownloadImage    = 'BeforeDownloadImage'
	m.OnLogin                  = 'Login'
	m.OnAccountState           = 'AccountState'
	m.AccountSupport           = true
	m.SortedList               = true
end

----------------------------------------------------------------------------------------------------
-- Local Constants
----------------------------------------------------------------------------------------------------

local CDN_URL      = 'https://image.komik.im/softkomik/'
local COVER_URL    = 'https://cover.softdevices.my.id/softkomik-cover/'
local STK_PASSWORD = 'fc6574bd79486853ccd2ef42576fe4bdaab095a490a5675bf1efa902a18007ee'
local DirectoryPages = '/komik/list?page='

----------------------------------------------------------------------------------------------------
-- Helper Functions
----------------------------------------------------------------------------------------------------

-- Decrypt the `pageProps._stk` payload.
local function DecryptStk(stk)
	local crypto = require 'fmd.crypto'
	if stk == '' or not stk:match('^[A-Za-z0-9+/=]+$') then return nil end

	local data = crypto.DecodeBase64(stk)
	if #data < 28 then return nil end

	local dec = crypto.AESDecryptGCM(data:sub(13), crypto.SHA256(STK_PASSWORD), data:sub(1, 12), '')
	if dec == '' then return nil end

	return dec
end

-- Get a site page and return its decrypted `pageProps._stk` JSON string.
local function GetDecryptedPageProps()
	local stk = CreateTXQuery(HTTP.Document).XPathString('json(//script[@id="__NEXT_DATA__"]).props.pageProps._stk')
	return DecryptStk(stk)
end

function CheckAuth()
	if MODULE.Account.Enabled then
		if MODULE.Storage['Auth'] == '' then
			Login()
		end
		HTTP.Headers.Values['Authorization'] = MODULE.Storage['Auth']
	end
end

----------------------------------------------------------------------------------------------------
-- Event Functions
----------------------------------------------------------------------------------------------------

-- Sign in to the current website.
function Login()
	local json = require 'utils.json'
	if not MODULE.Account.Enabled then
		MODULE.Account.Status = asUnknown
		return false
	end
	MODULE.Account.Status = asChecking

	if MODULE.Storage['Auth'] ~= '' then
		HTTP.Cookies.Values['tokkey'] = MODULE.Storage['Auth']
		HTTP.GET(MODULE.RootURL .. '/api/bookmark')
		if HTTP.ResultCode == 200 then
			print('Already logged in')
			MODULE.Account.Status = asValid
			return true
		else
			HTTP.Reset()
		end
	end

	local u = MODULE.RootURL .. '/api/login'
	local t = {
		['email']    = MODULE.Account.Username,
		['password'] = MODULE.Account.Password,
	}
	local s = json.encode(t, -1)
	HTTP.MimeType = 'application/json'
	if not HTTP.POST(u, s) then
		MODULE.Account.Status = asUnknown
		return net_problem
	end
	if HTTP.ResultCode == 200 then
		MODULE.Account.Status = asValid
		MODULE.Storage['Auth'] = 'Bearer ' .. CreateTXQuery(HTTP.Document).XPathString('json(*).token')
	else
		MODULE.Account.Status = asInvalid
	end

	return true
end

--
function AccountState()
	if MODULE.Account.Enabled then
		if MODULE.Storage['Auth'] ~= nil then
			MODULE.AddServerCookies('tokkey=' .. MODULE.Storage['Auth'])
		end
	else
		MODULE.RemoveCookies()
	end
	return true
end

-- Get the page count of the manga list of the current website.
function GetDirectoryPageNumber()
	local u = MODULE.RootURL .. DirectoryPages .. 1

	if not HTTP.GET(u) then return net_problem end

	PAGENUMBER = tonumber(CreateTXQuery(HTTP.Document).XPathString('json(//script[@id="__NEXT_DATA__"]).props.pageProps.initialData.maxPage')) or 1

	return no_error
end

-- Get links and names from the manga list of the current website.
function GetNameAndLink()
	local u = MODULE.RootURL .. DirectoryPages .. (URL + 1)

	if not HTTP.GET(u) then return net_problem end

	for v in CreateTXQuery(HTTP.Document).XPath('json(//script[@id="__NEXT_DATA__"]).props.pageProps.initialData.data()').Get() do
		LINKS.Add(v.GetProperty('title_slug').ToString())
		NAMES.Add(v.GetProperty('title').ToString())
	end

	return no_error
end

-- Get info and chapter list for the current manga.
function GetInfo()
	local u = MaybeFillHost(MODULE.RootURL, URL)

	if not HTTP.GET(u) then return net_problem end

	local props = GetDecryptedPageProps()
	if not props then return net_problem end

	local x = CreateTXQuery(props)
	local data = x.XPath('parse-json(.)?data')
	MANGAINFO.Title     = x.XPathString('title', data)
	MANGAINFO.AltTitles = x.XPathString('title_alt', data)
	MANGAINFO.CoverLink = MaybeFillHost(COVER_URL, x.XPathString('gambar', data))
	MANGAINFO.Authors   = x.XPathString('author', data)
	MANGAINFO.Genres    = x.XPathStringAll('(Genre?*, upper-case(substring(type, 1, 1)) || lower-case(substring(type, 2)))', data)
	MANGAINFO.Status    = MangaInfoStatusIfPos(x.XPathString('status', data), 'ongoing', 'tamat')
	MANGAINFO.Summary   = x.XPathString('sinopsis', data)

	for v in x.XPath('json(*).chapterData.chapter().chapter').Get() do
		local ch = v.ToString()
		MANGAINFO.ChapterLinks.Add(URL .. '/chapter/' .. ch)
		MANGAINFO.ChapterNames.Add('Chapter ' .. ch)
	end
	MANGAINFO.ChapterLinks.Reverse(); MANGAINFO.ChapterNames.Reverse()

	return no_error
end

-- Get the page count and/or page links for the current chapter.
function GetPageNumber()
	local u = MaybeFillHost(MODULE.RootURL, URL)

	if not HTTP.GET(u) then return net_problem end

	local props = GetDecryptedPageProps()
	if not props then return false end

	for v in CreateTXQuery(props).XPath('json(*).imgList()').Get() do
		TASK.PageLinks.Add(CDN_URL .. v.ToString() .. '?id=T4Kmwztku')
	end

	return true
end

-- Prepare the URL, http header and/or http cookies before downloading an image.
function BeforeDownloadImage()
	HTTP.Headers.Values['Referer'] = MODULE.RootURL .. '/'

	return true
end