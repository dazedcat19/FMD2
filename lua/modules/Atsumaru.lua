----------------------------------------------------------------------------------------------------
-- Local Constants
----------------------------------------------------------------------------------------------------

local domain = 'atsu.moe'
local API_URL = 'https://' .. domain .. '/api'
local CDN_URL = 'https://cdn.' .. domain
local DirectoryPageLimit = 250
local DirectoryPages = '/collections/manga/documents/search?q=*&query_by=title&sort_by=dateAdded:asc&include_fields=id,title&per_page=' .. DirectoryPageLimit .. '&page='
local crypto = require 'fmd.crypto'

----------------------------------------------------------------------------------------------------
-- Event Functions
----------------------------------------------------------------------------------------------------

-- Get the page count of the manga list of the current website.
function GetDirectoryPageNumber()
	local u = MODULE.RootURL .. DirectoryPages .. 1

	if not HTTP.GET(u) then return net_problem end

	PAGENUMBER = math.ceil(CreateTXQuery(crypto.HTMLEncode(HTTP.Document.ToString())).XPathString('json(*).found') / DirectoryPageLimit) or 1

	return no_error
end

-- Get links and names from the manga list of the current website.
function GetNameAndLink()
	local u = MODULE.RootURL .. DirectoryPages .. (URL + 1)

	if not HTTP.GET(u) then return net_problem end

	for v in CreateTXQuery(crypto.HTMLEncode(HTTP.Document.ToString())).XPath('json(*).hits().document').Get() do
		LINKS.Add('manga/' .. v.GetProperty('id').ToString())
		NAMES.Add(v.GetProperty('title').ToString())
	end

	return no_error
end

-- Get info and chapter list for the current manga.
function GetInfo()
	local mid = URL:match('/([^/]+)$')
	local u = API_URL .. '/manga/page?id=' .. mid

	if not HTTP.GET(u) then return net_problem end

	local x = CreateTXQuery(crypto.HTMLEncode(HTTP.Document.ToString()))
	local info = x.XPath('json(*).mangaPage')
	MANGAINFO.Title     = x.XPathString('title', info)
	MANGAINFO.AltTitles = x.XPathStringAll('otherNames?*', ', ', info)
	MANGAINFO.CoverLink = MODULE.RootURL .. '/static/' .. x.XPathString('poster?image', info)
	MANGAINFO.Authors   = x.XPathStringAll('authors?*?name', ', ', info)
	MANGAINFO.Genres    = x.XPathStringAll('(genres?*?name, type)', ', ', info)
	MANGAINFO.Status    = MangaInfoStatusIfPos(x.XPathString('status', info))
	MANGAINFO.Summary   = x.XPathString('synopsis', info)

	local optgroup = MODULE.GetOption('showscangroup')
	local scanlator_map = {}

	if optgroup then
		for v in x.XPath('scanlators?*', info).Get() do
			local id   = v.GetProperty('id').ToString()
			local name = v.GetProperty('name').ToString()
			scanlator_map[id] = name
		end
	end

	if not HTTP.GET(API_URL .. '/manga/allChapters?mangaId=' .. mid) then return net_problem end

	for v in CreateTXQuery(HTTP.Document).XPath('json(*).chapters()').Get() do
		local scanlator = ''

		if optgroup then
			local scanlator_id = v.GetProperty('scanlationMangaId').ToString()
			local name = scanlator_map[scanlator_id]

			if name then
				scanlator = ' [' .. name .. ']'
			end
		end

		MANGAINFO.ChapterLinks.Add(mid .. '/' .. v.GetProperty('id').ToString())
		MANGAINFO.ChapterNames.Add(v.GetProperty('title').ToString() .. scanlator)
	end
	MANGAINFO.ChapterLinks.Reverse(); MANGAINFO.ChapterNames.Reverse()

	return no_error
end

-- Get the page count and/or page links for the current chapter.
function GetPageNumber()
	local mid, cid = URL:match('^/([^/]+)/([^/]+)$')
	local u = API_URL .. '/read/chapter?mangaId=' .. mid .. '&chapterId=' .. cid

	if not HTTP.GET(u) then return false end

	for v in CreateTXQuery(HTTP.Document).XPath('json(*).readChapter.pages()').Get() do
		TASK.PageLinks.Add(CDN_URL .. v.GetProperty('image').ToString())
	end

	return true
end

-- Verify the module's functionality by checking a specific manga and chapter.
function CheckSite()
	MANGACHECK.MangaURL     = '/manga/6rUzU'
	MANGACHECK.MangaTitle   = 'The Academy’s Sashimi Sword Master'
	MANGACHECK.ChapterURL   = '/6rUzU/pIEtz'
	MANGACHECK.ChapterTitle = 'Episode 74'
	MANGACHECK.ChapterURLAddRootHost = false
end

----------------------------------------------------------------------------------------------------
-- Module Initialization
----------------------------------------------------------------------------------------------------

function Init()
	local m = NewWebsiteModule()
	m.ID                       = '2da79eaeb73d4539ad47d4eeb9549415'
	m.Name                     = 'Atsumaru'
	m.RootURL                  = 'https://' .. domain
	m.Category                 = 'English'
	m.OnGetDirectoryPageNumber = 'GetDirectoryPageNumber'
	m.OnGetNameAndLink         = 'GetNameAndLink'
	m.OnGetInfo                = 'GetInfo'
	m.OnGetPageNumber          = 'GetPageNumber'
	m.OnCheckSite              = 'CheckSite'
	m.SortedList               = true

	local fmd = require 'fmd.env'
	local slang = fmd.SelectedLanguage
	local translations = {
		['en'] = {
			['showscangroup'] = 'Show scanlation group'
		},
		['id_ID'] = {
			['showscangroup'] = 'Tampilkan grup scanlation'
		}
	}
	local lang = translations[slang] or translations['en']
	m.AddOptionCheckBox('showscangroup', lang.showscangroup, false)
end