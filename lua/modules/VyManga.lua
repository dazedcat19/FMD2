----------------------------------------------------------------------------------------------------
-- Module Constants
----------------------------------------------------------------------------------------------------

local DirectoryPages = '/search?sort=created_at&sort_type=desc&page='

----------------------------------------------------------------------------------------------------
-- Helper Functions
----------------------------------------------------------------------------------------------------

local function ChapterStableId(title, occurrence)
	local key = title
	if occurrence > 1 then
		key = string.format('%s\x01%d', title, occurrence)
	end
	local hash = require 'fmd.crypto'.MD5(key)
	hash = hash:gsub('.', function(c) return string.format('%02x', c:byte()) end)
	return hash:lower():sub(-10)
end

----------------------------------------------------------------------------------------------------
-- Event Functions
----------------------------------------------------------------------------------------------------

-- Get the page count of the manga list of the current website.
function GetDirectoryPageNumber()
	local u = MODULE.RootURL .. DirectoryPages .. 1

	if not HTTP.GET(u) then return net_problem end

	PAGENUMBER = tonumber(CreateTXQuery(HTTP.Document).XPathString('//ul[@class="pagination"]/li[last()-1]/a')) or 1

	return no_error
end

-- Get links and names from the manga list of the current website.
function GetNameAndLink()
	local u = MODULE.RootURL .. DirectoryPages .. (URL + 1)

	if not HTTP.GET(u) then return net_problem end

	local x = CreateTXQuery(HTTP.Document)
	for v in x.XPath('//div[@class="row book-list"]//a').Get() do
		LINKS.Add(v.GetAttribute('href'))
		NAMES.Add(x.XPathString('h3', v))
	end

	return no_error
end

-- Get info and chapter list for the current manga.
function GetInfo()
	local u = MaybeFillHost(MODULE.RootURL, URL)

	if not HTTP.GET(u) then return net_problem end

	local x = CreateTXQuery(HTTP.Document)
	MANGAINFO.Title     = x.XPathString('//h1')
	MANGAINFO.AltTitles = x.XPathString('normalize-space(//h1/following-sibling::p[1])')
	MANGAINFO.CoverLink = x.XPathString('//img[contains(@class, "manga-cover-main")]/@src')
	MANGAINFO.Authors   = x.XPathStringAll('//dt[text()="Authors"]/following-sibling::dd[1]/a')
	MANGAINFO.Artists   = x.XPathStringAll('//dt[text()="Artists"]/following-sibling::dd[1]/a')
	MANGAINFO.Genres    = x.XPathStringAll('//dt[text()="Genres"]/following-sibling::dd[1]/a')
	MANGAINFO.Status    = MangaInfoStatusIfPos(x.XPathString('//div[contains(@class, "tw:mt-3 tw:flex")]/span[last()]'))
	MANGAINFO.Summary   = x.XPathString('//div[@class="summary"]/div[@class="content"]')

	local seen = {}
	for v in x.XPath('//div[@id="v2-ch-list"]/a').Get() do
		local title = x.XPathString('span[1]', v)
		local occurrence = (seen[title] or 0) + 1
		seen[title] = occurrence
		local id = ChapterStableId(URL .. '@' .. title, occurrence)
		MANGAINFO.ChapterLinks.Add(id)
		MANGAINFO.ChapterNames.Add(title)
		MODULE.Storage[id] = v.GetAttribute('href')
	end

	if MANGAINFO.ChapterLinks.Count == 0 then
		local title = x.XPathString('//div[contains(@class, "div-chapter")]//a/span')
		local id = ChapterStableId(URL .. '@' .. title, 1)
		MANGAINFO.ChapterLinks.Add(id)
		MANGAINFO.ChapterNames.Add(title)
		MODULE.Storage[id] = x.XPathString('//div[contains(@class, "div-chapter")]//a/@href')
	end

	MANGAINFO.ChapterLinks.Reverse(); MANGAINFO.ChapterNames.Reverse()

	return no_error
end

-- Get the page count and/or page links for the current chapter.
function GetPageNumber()
	local u = MODULE.Storage[URL:match('[^/]+$')]
	if u == '' then
		require 'fmd.logger'.SendWarning('VyManga: chapter URL is not cached, refresh the manga info and try again')
		return false
	end

	if not HTTP.GET(MaybeFillHost(MODULE.RootURL, u)) then return false end

	CreateTXQuery(HTTP.Document).XPathStringAll('//img[contains(@class, "d-block")]/@data-src', TASK.PageLinks)

	return true
end

-- Prepare the URL, http header and/or http cookies before downloading an image.
function BeforeDownloadImage()
	HTTP.Headers.Values['Referer'] = MODULE.RootURL .. '/'

	return true
end

----------------------------------------------------------------------------------------------------
-- Module Initialization
----------------------------------------------------------------------------------------------------

function Init()
	local m = NewWebsiteModule()
	m.ID                       = '4f4a3f7ae9c24a83a52fdcfd8b1f5c7d'
	m.Name                     = 'VyManga'
	m.RootURL                  = 'https://mangavyvy.com'
	m.Category                 = 'English'
	m.OnGetDirectoryPageNumber = 'GetDirectoryPageNumber'
	m.OnGetNameAndLink         = 'GetNameAndLink'
	m.OnGetInfo                = 'GetInfo'
	m.OnGetPageNumber          = 'GetPageNumber'
	m.OnBeforeDownloadImage    = 'BeforeDownloadImage'
	m.SortedList               = true
end