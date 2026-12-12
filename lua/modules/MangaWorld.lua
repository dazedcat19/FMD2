----------------------------------------------------------------------------------------------------
-- Module Constants
----------------------------------------------------------------------------------------------------

local DirectoryPages = '/archive?sort=newest&page='

----------------------------------------------------------------------------------------------------
-- Event Functions
----------------------------------------------------------------------------------------------------

-- Get the page count of the manga list of the current website.
function GetDirectoryPageNumber()
	local u = MODULE.RootURL .. DirectoryPages .. 1

	if not HTTP.GET(u) then return net_problem end

	PAGENUMBER = tonumber(CreateTXQuery(HTTP.Document).XPathString('//nav[@class="pager"]//li[last()-1]/a')) or 1

	return no_error
end

-- Get links and names from the manga list of the current website.
function GetNameAndLink()
	local u = MODULE.RootURL .. DirectoryPages .. (URL + 1)

	if not HTTP.GET(u) then return net_problem end

	CreateTXQuery(HTTP.Document).XPathHREFTitleAll('//h3/a', LINKS, NAMES)

	return no_error
end

-- Get info and chapter list for the current manga.
function GetInfo()
	local u = MaybeFillHost(MODULE.RootURL, URL)

	if not HTTP.GET(u) then return net_problem end

	local x = CreateTXQuery(HTTP.Document)
	MANGAINFO.Title     = x.XPathString('//h1')
	MANGAINFO.AltTitles = x.XPathString('//p[@class="manga-alt"]/text()')
	MANGAINFO.CoverLink = x.XPathString('//div[@class="manga-cover"]/img/@src')
	MANGAINFO.Authors   = x.XPathStringAll('//div[dt=("Autore:","Autori:")]//a')
	MANGAINFO.Artists   = x.XPathStringAll('//div[dt=("Artista:","Artisti:")]//a')
	MANGAINFO.Genres    = x.XPathStringAll('(//ul[@class="hero-chips"]//a, //div[dt="Tipo:"]//a)')
	MANGAINFO.Status    = MangaInfoStatusIfPos(x.XPathString('//div[dt="Stato:"]//a'), 'In corso', 'Finito', 'In pausa', 'Cancellato|Droppato')
	MANGAINFO.Summary   = x.XPathString('//p[@class="manga-plot"]')

	for v in x.XPath('//li[@class="ch-row"]').Get() do
		local name = x.XPathString('a//span[@class="ch-name"]', v)
		local vol  = x.XPathString('ancestor::div[@class="volume"]//span[@class="volume-name"]', v)

		if vol ~= '' then name = vol .. ' - ' .. name end

		MANGAINFO.ChapterLinks.Add(x.XPathString('a/@href', v))
		MANGAINFO.ChapterNames.Add(name)
	end
	MANGAINFO.ChapterLinks.Reverse(); MANGAINFO.ChapterNames.Reverse()

	return no_error
end

-- Get the page count and/or page links for the current chapter.
function GetPageNumber()
	local u = MaybeFillHost(MODULE.RootURL, URL)
	if not u:find('style=list', 1, true) then u = u:gsub('?style=pages', '') .. '?style=list' end

	if not HTTP.GET(u) then return false end

	CreateTXQuery(HTTP.Document).XPathStringAll('//img[@class="reader-page"]/@src', TASK.PageLinks)

	return true
end

----------------------------------------------------------------------------------------------------
-- Module Initialization
----------------------------------------------------------------------------------------------------

function Init()
	local function AddWebsiteModule(id, name, url)
		local m = NewWebsiteModule()
		m.ID                       = id
		m.Name                     = name
		m.RootURL                  = url
		m.Category                 = 'Italian'
		m.OnGetDirectoryPageNumber = 'GetDirectoryPageNumber'
		m.OnGetNameAndLink         = 'GetNameAndLink'
		m.OnGetInfo                = 'GetInfo'
		m.OnGetPageNumber          = 'GetPageNumber'
		m.SortedList               = true
	end
	AddWebsiteModule('86c14ab2b8774fa8a8461e07c3688a27', 'MangaWorld', 'https://www.mangaworld.me')
	AddWebsiteModule('11da8e024adc483896d76c1ebd964473', 'MangaWorldAdult', 'https://www.mangaworldadult.org')
end