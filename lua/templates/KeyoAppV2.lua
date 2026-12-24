----------------------------------------------------------------------------------------------------
-- Template Initialization
----------------------------------------------------------------------------------------------------

local _M = {}

----------------------------------------------------------------------------------------------------
-- Template Configuration
----------------------------------------------------------------------------------------------------

local DirectoryPages = '/?_ajax=search&sort=az&offset='
local DirectoryLimit = 20

function _M.AddOptions(m)
	local slang = require 'fmd.env'.SelectedLanguage
	local translations = {
		['en'] = {
			['showpaidchapters'] = 'Show paid chapters'
		},
		['id_ID'] = {
			['showpaidchapters'] = 'Tampilkan bab berbayar'
		}
	}
	local lang = translations[slang] or translations.en
	m.AddOptionCheckBox('showpaidchapters', lang.showpaidchapters, false)
end

----------------------------------------------------------------------------------------------------
-- Event Functions
----------------------------------------------------------------------------------------------------

-- Get the page count of the manga list of the current website.
function _M.GetDirectoryPageNumber()
	local u = MODULE.RootURL .. '/?browse=1&sort=az'

	if not HTTP.GET(u) then return net_problem end

	PAGENUMBER = math.ceil(CreateTXQuery(HTTP.Document).XPathString('//span[@class="text-white/50"]') / DirectoryLimit) or 1

	return no_error
end

-- Get links and names from the manga list of the current website.
function _M.GetNameAndLink()
	local u = MODULE.RootURL .. DirectoryPages .. (URL * DirectoryLimit)

	if not HTTP.GET(u) then return net_problem end

	local s = require 'utils.json'.decode(HTTP.Document.ToString()).html
	local x = CreateTXQuery(s)
	for v in x.XPath('//a').Get() do
		LINKS.Add(v.GetAttribute('href'))
		NAMES.Add(x.XPathString('.//h2', v))
	end

	return no_error
end

-- Get info and chapter list for the current manga.
function _M.GetInfo()
	local slug = URL:match('/([^/]+)$')
	local u = MaybeFillHost(MODULE.RootURL, URL)

	if not HTTP.GET(u) then return net_problem end

	local x = CreateTXQuery(HTTP.Document)
	MANGAINFO.Title     = x.XPathString('//h1')
	MANGAINFO.CoverLink = x.XPathString('//meta[@property="og:image"]/@content')
	MANGAINFO.Authors   = x.XPathString('substring-before((//div[div/span="Author"])[1]/span, ",")')
	MANGAINFO.Artists   = x.XPathString('replace(substring-after((//div[div/span="Artist"])[1]/span, ","), ",", ", ")')
	MANGAINFO.Genres    = x.XPathStringAll('(//p[contains(@class, "mt-1 text-sm")]/text(), upper-case(substring((//div[div="Type"])[1]/div[2]/span[2], 1, 1)) || lower-case(substring((//div[div="Type"])[1]/div[2]/span[2], 2)))')
	MANGAINFO.Status    = MangaInfoStatusIfPos(x.XPathString('(//div[div="Status"])[1]/div[2]/span[2]'), 'Ongoing', 'Completed', 'Hiatus|Paused', 'Dropped')
	MANGAINFO.Summary   = x.XPathString('//p[@id="series-desc"]')

	u = MODULE.RootURL .. '/?_chapters_html=1&series_slug=' .. slug

	if not HTTP.GET(u) then return net_problem end

	x.ParseHTML(require 'utils.json'.decode(HTTP.Document.ToString()).rows_html)
	local xpath = MODULE.GetOption('showpaidchapters') and '//a' or '//a[not(@data-ch-locked="1")]'
	for v in x.XPath(xpath).Get() do
		MANGAINFO.ChapterLinks.Add(v.GetAttribute('href'))
		MANGAINFO.ChapterNames.Add(v.GetAttribute('data-ch-label'))
	end
	MANGAINFO.ChapterLinks.Reverse(); MANGAINFO.ChapterNames.Reverse()

	return no_error
end

-- Get the page count and/or page links for the current chapter.
function _M.GetPageNumber()
	local u = MaybeFillHost(MODULE.RootURL, URL)

	if not HTTP.GET(u) then return false end

	CreateTXQuery(HTTP.Document).XPathStringAll('//img[@class="reader-page w-full block"]/@src', TASK.PageLinks)

	return true
end

----------------------------------------------------------------------------------------------------
-- Template After-Initialization
----------------------------------------------------------------------------------------------------

return _M