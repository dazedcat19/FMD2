----------------------------------------------------------------------------------------------------
-- Module Constants
----------------------------------------------------------------------------------------------------

local DirectoryPage = '/search-index.json'

----------------------------------------------------------------------------------------------------
-- Helper Functions
----------------------------------------------------------------------------------------------------

-- Get links and names from the manga list of the current website.
function GetNameAndLink()
	local u = MODULE.RootURL .. DirectoryPage

	if not HTTP.GET(u) then return net_problem end

	for v in CreateTXQuery(HTTP.Document).XPath('json(*)()').Get() do
		LINKS.Add('series/' .. v.GetProperty('slug').ToString())
		NAMES.Add(v.GetProperty('title').ToString())
	end
	return no_error
end

-- Get info and chapter list for the current manga.
function GetInfo()
	local u = MaybeFillHost(MODULE.RootURL, URL)

	if not HTTP.GET(u) then return net_problem end

	local x = CreateTXQuery(HTTP.Document)
	MANGAINFO.Title     = x.XPathString('//h1')
	MANGAINFO.AltTitles = x.XPathString('//p[contains(@class, "m-0 text-xl")]')
	MANGAINFO.CoverLink = MaybeFillHost(MODULE.RootURL, x.XPathString('//button[@data-cover-open]/img/@src'))
	MANGAINFO.Authors   = x.XPathString('//div[dt="Authors"]/dd')
	MANGAINFO.Artists   = x.XPathString('//div[dt="Artists"]/dd')
	MANGAINFO.Genres    = x.XPathStringAll('//ul[contains(@class, "m-0 flex")]/li')
	MANGAINFO.Status    = MangaInfoStatusIfPos(x.XPathString('//div[dt="Status"]/dd'))
	MANGAINFO.Summary   = x.XPathString('//p[@data-synopsis]')

	for v in x.XPath('//li[@data-chapter-number]').Get() do
		local number = v.GetAttribute('data-chapter-number')
		local title = v.GetAttribute('data-chapter-title')

		if not title:find('Chapter ', 1, true) then
			title = (title ~= '') and (' - ' .. title) or ''
			title = 'Chapter ' .. number .. title
		end

		MANGAINFO.ChapterLinks.Add(x.XPathString('a/@href', v))
		MANGAINFO.ChapterNames.Add(title)
	end

	return no_error
end

-- Get the page count and/or page links for the current chapter.
function GetPageNumber()
	local u = MaybeFillHost(MODULE.RootURL, URL)

	if not HTTP.GET(u) then return false end

	for v in CreateTXQuery(HTTP.Document).XPath('json(//astro-island[contains(@component-url, "/Reader.")]/@props)?chapter?2?pages?2?*?2').Get() do
		TASK.PageLinks.Add(MaybeFillHost(MODULE.RootURL, v.ToString()))
	end

	return true
end

----------------------------------------------------------------------------------------------------
-- Module Initialization
----------------------------------------------------------------------------------------------------

function Init()
	local m = NewWebsiteModule()
	m.ID                       = '5daa35010c5440eca68037db54c36809'
	m.Name                     = 'O Translations'
	m.RootURL                  = 'https://otl.moe'
	m.Category                 = 'English-Scanlation'
	m.OnGetNameAndLink         = 'GetNameAndLink'
	m.OnGetInfo                = 'GetInfo'
	m.OnGetPageNumber          = 'GetPageNumber'
end