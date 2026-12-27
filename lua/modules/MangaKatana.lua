----------------------------------------------------------------------------------------------------
-- Module Constants
----------------------------------------------------------------------------------------------------

local DirectoryPages = '/manga/page/%s?filter=1&order=new'

----------------------------------------------------------------------------------------------------
-- Event Functions
----------------------------------------------------------------------------------------------------

-- Get the page count of the manga list of the current website.
function GetDirectoryPageNumber()
	local u = MODULE.RootURL .. DirectoryPages:format(1)

	if not HTTP.GET(u) then return net_problem end

	PAGENUMBER = tonumber(CreateTXQuery(HTTP.Document).XPathString('//ul[@class="uk-pagination"]/li[last()-1]/a/@href'):match('/(%d+)?')) or 1

	return no_error
end

-- Get links and names from the manga list of the current website.
function GetNameAndLink()
	local u = MODULE.RootURL .. DirectoryPages:format(URL + 1)

	if not HTTP.GET(u) then return net_problem end

	CreateTXQuery(HTTP.Document).XPathHREFAll('//div[@id="book_list"]//h3[@class="title"]/a', LINKS, NAMES)

	return no_error
end

-- Get info and chapter list for the current manga.
function GetInfo()
	local u = MaybeFillHost(MODULE.RootURL, URL)

	if not HTTP.GET(u) then return net_problem end

	local x = CreateTXQuery(HTTP.Document)
	MANGAINFO.Title     = x.XPathString('//h1')
	MANGAINFO.AltTitles = x.XPathString('//div[@class="alt_name"]')
	MANGAINFO.CoverLink = x.XPathString('//div[@class="cover"]//img/@src')
	MANGAINFO.Authors   = x.XPathStringAll('//ul[@class="meta d-table"]//a[@class="author"]')
	MANGAINFO.Genres    = x.XPathStringAll('//ul[@class="meta d-table"]//div[@class="genres"]/a')
	MANGAINFO.Status    = MangaInfoStatusIfPos(x.XPathString('//ul[@class="meta d-table"]/li[(./div="Status:")]'))
	MANGAINFO.Summary   = x.XPathString('//div[@class="summary"]/p')

	x.XPathHREFAll('//div[@class="chapters"]//a', MANGAINFO.ChapterLinks, MANGAINFO.ChapterNames)
	MANGAINFO.ChapterLinks.Reverse(); MANGAINFO.ChapterNames.Reverse()

	HTTP.Reset()
	HTTP.Headers.Values['Referer'] = MANGAINFO.URL

	return no_error
end

-- Get the page count and/or page links for the current chapter.
function GetPageNumber()
	local svrpref = {'', '?sv=mk', '?sv=3'}
	local sel_svrpref = (MODULE.GetOption('svrpref') or 0) + 1
	local u = MaybeFillHost(MODULE.RootURL, URL) .. svrpref[sel_svrpref]

	if not HTTP.GET(u) then return false end

	CreateTXQuery(HTTP.Document).XPathStringAll('json(//script[contains(., "thzq")]/substring-before(substring-after(., "var thzq="), ";function"))()', TASK.PageLinks)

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
	m.ID                       = '29826228ef9e4d1bad17f4c22e8d9951'
	m.Name                     = 'MangaKatana'
	m.RootURL                  = 'https://mangakatana.com'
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
			['svrpref'] = 'Server preference:',
			['server'] = 'Server 1\nServer 2\nServer 3'
		},
		['id_ID'] = {
			['svrpref'] = 'Peladen pilihan:',
			['server'] = 'Peladen 1\nPeladen 2\nPeladen 3'
		}
	}
	local lang = translations[slang] or translations.en
	m.AddOptionComboBox('svrpref', lang.svrpref, lang.server, 0)
end