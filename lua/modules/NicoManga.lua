----------------------------------------------------------------------------------------------------
-- Module Constants
----------------------------------------------------------------------------------------------------

local DirectoryPages = '/manga-list.html?pr=new&p='

----------------------------------------------------------------------------------------------------
-- Helper Functions
----------------------------------------------------------------------------------------------------

local function DecodeChaoticPayload(payload)
	local key = 'NicoMangaX2'
	local keylen = #key
	local out = {}

	local i = 0
	for p = 1, #payload, 3 do
		local b1, b2, b3 = payload:byte(p, p + 2)
		local cp = ((b1 & 0x0F) << 12) | ((b2 & 0x3F) << 6) | (b3 & 0x3F)
		out[#out + 1] = string.char((cp - 19968) ~ key:byte((i % keylen) + 1))
		i = i + 1
	end

	return require 'utils.json'.decode(table.concat(out))
end

local function FetchChaoticData(html)
	local payload = nil

	if html:match('\\?"_deferred\\?":\\?"?true') then
		local key = html:match('payloadKey\\?":\\?"(%w+_%w+)')
		if key and HTTP.GET(MODULE.RootURL .. '/ad-frame/data?k=' .. key) then
			local data = require 'utils.json'.decode(HTTP.Document.ToString())
			if data then payload = data.chaotic_payload end
		end
	end

	if not payload then
		local ref = html:match('chaotic_payload\\?":\\?"%$(.-)\\?"')
		payload = html:match(ref .. ':T%x+,%"%]%)</script><script>self%.__next_f%.push%(%[1,%"([^"]+)')
	end

	if not payload then return nil end

	return DecodeChaoticPayload(payload)
end

----------------------------------------------------------------------------------------------------
-- Event Functions
----------------------------------------------------------------------------------------------------

-- Get the page count of the manga list of the current website.
function GetDirectoryPageNumber()
	local u = MODULE.RootURL .. DirectoryPages .. 1

	if not HTTP.GET(u) then return net_problem end

	PAGENUMBER = tonumber(HTTP.Document.ToString():match('\\?"last_page\\?":(%d+)')) or 1

	return no_error
end

-- Get links and names from the manga list of the current website.
function GetNameAndLink()
	local u = MODULE.RootURL .. DirectoryPages .. (URL + 1)

	if not HTTP.GET(u) then return net_problem end

	CreateTXQuery(HTTP.Document).XPathHREFAll('//nav[@aria-label="Manga list"]/a[not(contains(@href, "?"))]', LINKS, NAMES)

	return no_error
end

-- Get info and chapter list for the current manga.
function GetInfo()
	local u = MaybeFillHost(MODULE.RootURL, URL)

	if not HTTP.GET(u) then return net_problem end

	local info = FetchChaoticData(HTTP.Document.ToString())
	if not info then return net_problem end

	local manga = info.manga
	MANGAINFO.Title     = manga.n
	MANGAINFO.AltTitles = manga.other_name
	MANGAINFO.CoverLink = manga.c
	MANGAINFO.Status    = MangaInfoStatusIfPos(manga.status_text, 'On going', 'Completed')

	local authors = {}
	local genres = {}

	for _, author in ipairs(manga.authors_list or {}) do
		table.insert(authors, author.n)
	end
	MANGAINFO.Authors = table.concat(authors, ', ')

	for _, genre in ipairs(manga.genres_list or {}) do
		table.insert(genres, genre.n)
	end
	MANGAINFO.Genres = table.concat(genres, ', ')

	local summary = manga.description
	if summary ~= '' then
		MANGAINFO.Summary = CreateTXQuery(summary).XPathString('string-join(//text(), "\r\n")')
	end

	local chapters = info.chapters_list
	for _, v in ipairs(chapters or {}) do
		MANGAINFO.ChapterLinks.Add(v.ur:gsub('.html', ''))
		MANGAINFO.ChapterNames.Add(v.n)
	end
	MANGAINFO.ChapterLinks.Reverse(); MANGAINFO.ChapterNames.Reverse()

	return no_error
end

-- Get the page count and/or page links for the current chapter.
function GetPageNumber()
	local u = MaybeFillHost(MODULE.RootURL, URL) .. '.html'

	if not HTTP.GET(u) then return false end

	local info = FetchChaoticData(HTTP.Document.ToString())
	if not info then return false end

	local images = info.images

	for _, v in ipairs(images or {}) do
		TASK.PageLinks.Add(v)
	end

	return true
end

----------------------------------------------------------------------------------------------------
-- Module Initialization
----------------------------------------------------------------------------------------------------

function Init()
	local m = NewWebsiteModule()
	m.ID                       = 'cc9b87e0e2fe4da5b6e8eb7500c3f8c2'
	m.Name                     = 'NicoManga'
	m.RootURL                  = 'https://nicomanga.com'
	m.Category                 = 'Raw'
	m.OnGetDirectoryPageNumber = 'GetDirectoryPageNumber'
	m.OnGetNameAndLink         = 'GetNameAndLink'
	m.OnGetInfo                = 'GetInfo'
	m.OnGetPageNumber          = 'GetPageNumber'
	m.SortedList               = true
end