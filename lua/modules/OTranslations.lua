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

----------------------------------------------------------------------------------------------------
-- Event Functions
----------------------------------------------------------------------------------------------------

-- OTL publishes the complete series catalogue as a JSON array, without pagination.
-- Each entry contains a slug and title. Use the same relative series links as the website.
function GetNameAndLink()
	if not HTTP.GET(MODULE.RootURL .. '/search-index.json') then return net_problem end

	-- TXQuery parses HTML; encode the response to preserve characters such as < and & in JSON strings.
	local x = CreateTXQuery(require 'fmd.crypto'.HTMLEncode(HTTP.Document.ToString()))
	for v in x.XPath('parse-json(.)?*[?slug and ?title]').Get() do
		LINKS.Add('/series/' .. v.GetProperty('slug').ToString() .. '/')
		NAMES.Add(v.GetProperty('title').ToString())
	end

	return LINKS.Count > 0 and no_error or information_not_found
end

-- Get metadata and chapter links from the server-rendered series page.
function GetInfo()
	-- A series or reader URL identifies the same series by the slug after /series/ or /read/.
	local u = MaybeFillHost(MODULE.RootURL, URL)
	local slug = u:match('/series/([^/?#]+)') or u:match('/read/([^/?#]+)')
	if not slug then return information_not_found end

	local path = '/series/' .. slug .. '/'
	if not HTTP.GET(MODULE.RootURL .. path) then return net_problem end

	local x = CreateTXQuery(HTTP.Document)
	-- Metadata fields are definition-list entries: a label (dt) followed by its value (dd).
	-- Ignore the optional colon in field labels.
	local field = '//main//dl//dt[translate(normalize-space(.), ":", "") = "%s"]/following-sibling::dd[1]'
	MANGAINFO.Title     = x.XPathString('(//main//h1)[1]')
	if MANGAINFO.Title == '' then return information_not_found end
	MANGAINFO.Link      = path
	MANGAINFO.URL       = MODULE.RootURL .. path
	MANGAINFO.AltTitles = x.XPathString('((//main//h1)[1]/preceding-sibling::*[1])[1]')
	-- Cover URLs may be relative, absolute or protocol-relative.
	local cover = x.XPathString('(//*[@data-cover-open]//img/@src)[1]')
	MANGAINFO.CoverLink = cover ~= '' and MaybeFillHost(MODULE.RootURL, (cover:gsub('^//', 'https://'))) or ''
	MANGAINFO.Authors   = x.XPathString(field:format('Authors'))
	MANGAINFO.Artists   = x.XPathString(field:format('Artists'))
	-- Combine the series type, genre list next to the title and tags, omitting duplicates.
	MANGAINFO.Genres    = x.XPathStringAll('distinct-values((' .. field:format('Type') .. ', //main//h1/following-sibling::ul[1]/li[not(@data-chapter-number)], ' .. field:format('Tags') .. '//span))')
	MANGAINFO.Status    = MangaInfoStatusIfPos(x.XPathString(field:format('Status')), 'ongoing', 'completed', 'hiatus', 'cancelled|canceled|dropped')
	MANGAINFO.Summary   = x.XPathString('(//*[@data-synopsis])[1]')

	-- Chapter rows contain the number, optional title and reader link as HTML attributes.
	-- Preserve the site's ascending order, including decimal chapters.
	for v in x.XPath('//li[@data-chapter-number]').Get() do
		local link = x.XPathString('(.//a[contains(@href, "/read/")]/@href)[1]', v):match('(/read/[^?#]+)')
		-- Keep the canonical relative path, excluding queries, fragments and duplicate trailing slashes.
		link = link and link:gsub('/+$', '') .. '/'
		if link and link:match('^/read/([^/]+)/') == slug and MANGAINFO.ChapterLinks.IndexOf(link) == -1 then
			local number = v.GetAttribute('data-chapter-number')
			local title = v.GetAttribute('data-chapter-title')
			-- Prefix subtitles with the chapter number unless the title already starts with Chapter.
			if number ~= '' and not title:lower():match('^chapter%s') then
				title = 'Chapter ' .. number .. (title ~= '' and ': ' .. title or '')
			end
			MANGAINFO.ChapterLinks.Add(link)
			MANGAINFO.ChapterNames.Add(title ~= '' and title or x.XPathString('(.//a[@href])[1]', v))
		end
	end

	-- Allow a series without releases, but report an unexpected missing chapter list.
	if MANGAINFO.ChapterLinks.Count == 0 and tonumber(x.XPathString(field:format('Chapters'))) ~= 0 then return information_not_found end
	return no_error
end

-- Get the image URLs from the Reader component's server-rendered Astro island.
function GetPageNumber()
	if not HTTP.GET(MaybeFillHost(MODULE.RootURL, URL)) then return false end

	local x = CreateTXQuery(HTTP.Document)

	-- Astro serializes props as [type, value] pairs (0 = value, 1 = array).
	-- The chapter object and its pages array are therefore both accessed through ?2.
	-- Expand the page array with ?* in its original order, then extract each image URL.
	-- Return an empty string for invalid page values so missing pages cannot be skipped.
	local q = [[
		for $page in parse-json(string((//astro-island[contains(@component-url, "/Reader") and @props]/@props)[1]))?chapter?2?pages?2?*
		return if ($page?2 instance of xs:string) then $page?2 else ""
	]]
	for v in x.XPath(q).Get() do
		local url = v.ToString()
		if url == '' then
			TASK.PageLinks.Clear()
			return false
		end
		-- Resolve relative and protocol-relative URLs without changing page order or duplicates.
		TASK.PageLinks.Add(MaybeFillHost(MODULE.RootURL, (url:gsub('^//', 'https://'))))
	end

	return TASK.PageLinks.Count > 0
end
