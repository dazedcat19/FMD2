----------------------------------------------------------------------------------------------------
-- Module Constants
----------------------------------------------------------------------------------------------------

local DirectoryPagination = '/series?page='
local NextJs = require 'utils.nextjs'

----------------------------------------------------------------------------------------------------
-- Event Functions
----------------------------------------------------------------------------------------------------

-- Get the page count of the manga list of the current website.
function GetDirectoryPageNumber()
	local u = MODULE.RootURL .. DirectoryPagination .. 1

	if not HTTP.GET(u) then return net_problem end

	local roots = NextJs.GetRootObjects(HTTP.Document.ToString())
	local data
	for _, root in ipairs(roots) do
		data = NextJs.FindObject(root, function(v)
			return type(v) == 'table'
				and v.mangas
				and v.total
		end)

		if data then
			break
		end
	end

	local total = tonumber(data and data.total)
	local page_size = tonumber(data and data.page_size) or 30
	PAGENUMBER = math.ceil(total / page_size) or 1

	return no_error
end

-- Get links and names from the manga list of the current website.
function GetNameAndLink()
	local u = MODULE.RootURL .. DirectoryPagination .. (URL + 1)

	if not HTTP.GET(u) then return net_problem end

	local roots = NextJs.GetRootObjects(HTTP.Document.ToString())
	local data
	for _, root in ipairs(roots) do
		data = NextJs.FindObject(root, function(v)
			return type(v) == 'table'
				and v.mangas
		end)

		if data then
			break
		end
	end

	if not data then return no_error end

	for _, manga in ipairs(data.mangas) do
		LINKS.Add('manga/' .. manga.slug)
		NAMES.Add(manga.title)
	end

	return no_error
end

-- Get info and chapter list for the current manga.
function GetInfo()
	local u = MaybeFillHost(MODULE.RootURL, URL)

	if not HTTP.GET(u) then return net_problem end

	local s = HTTP.Document.ToString()
	local x = CreateTXQuery(s)

	MANGAINFO.Title     = x.XPathString('//meta[@property="og:title"]/@content')
	MANGAINFO.AltTitles = x.XPathString('replace(//p[contains(@class, "alternatives")], " / ", ", ")')
	MANGAINFO.CoverLink = x.XPathString('//meta[@property="og:image"]/@content')
	MANGAINFO.Authors   = x.XPathString('//div[dt="Autor"]/dd')
	MANGAINFO.Genres    = x.XPathStringAll('(//a[starts-with(@href, "/genero/")], //div[dt="Demografía"]/dd, //div[dt="Tipo"]/dd)')
	MANGAINFO.Status    = MangaInfoStatusIfPos(x.XPathString('//div[dt="Estado"]/dd'), 'En emisión', 'Finalizado', 'Pausado')
	MANGAINFO.Summary   = x.XPathString('//meta[@name="description"]/@content')

	local data
	for _, root in ipairs(NextJs.GetRootObjects(s)) do
		data = NextJs.FindObject(root, function(v)
			return type(v) == 'table'
				and v.mangaId
				and v.chapters
		end)

		if data then
			break
		end
	end

	if data then
		local slug = data.slug
		for i = #data.chapters, 1, -1 do
			local ch = data.chapters[i]
			MANGAINFO.ChapterLinks.Add('manga/' .. slug .. '/' .. ch.slug)
			MANGAINFO.ChapterNames.Add('Capítulo ' .. ch.number)
		end
	end

	return no_error
end

-- Get the page count and/or page links for the current chapter.
function GetPageNumber()
	local u = MaybeFillHost(MODULE.RootURL, URL)

	if not HTTP.GET(u) then return false end

	local roots = NextJs.GetRootObjects(HTTP.Document.ToString())
	for _, root in ipairs(roots) do
		local chapter = NextJs.FindKey(root, 'chapter')
		if type(chapter) == 'table' and chapter.pages then
			for i = 1, #chapter.pages do
				TASK.PageLinks.Add(chapter.pages[i])
			end
			break
		end
	end

	return true
end

----------------------------------------------------------------------------------------------------
-- Module Initialization
----------------------------------------------------------------------------------------------------

function Init()
	local m = NewWebsiteModule()
	m.ID                       = '4b211a869f1048f7ab0dc6a9dad608e3'
	m.Name                     = 'Nanase Project'
	m.RootURL                  = 'https://nanaseproject.com'
	m.Category                 = 'Spanish'
	m.OnGetDirectoryPageNumber = 'GetDirectoryPageNumber'
	m.OnGetNameAndLink         = 'GetNameAndLink'
	m.OnGetInfo                = 'GetInfo'
	m.OnGetPageNumber          = 'GetPageNumber'
end