----------------------------------------------------------------------------------------------------
-- O Translations (otl.moe) - local FMD2 website module
-- Version 1.0.0 | 2026-12-30
-- Uses public site HTML and Astro component data. No login, paywall or access-control bypass.
-- Keep the module ID unchanged when updating this file (favorites and history depend on it).
----------------------------------------------------------------------------------------------------

local ROOT = 'https://otl.moe'
local json = require 'utils.json'

local function clean(value)
    if type(value) ~= 'string' then return '' end
    return (value:gsub('^%s+', ''):gsub('%s+$', ''))
end

local function decode_json(value)
    if type(value) ~= 'string' or value == '' then return nil end
    value = value:gsub('^\239\187\191', '') -- optional UTF-8 BOM
    local ok, data = pcall(json.decode, value)
    if not ok or type(data) ~= 'table' then return nil end
    return data
end

-- Accept only links belonging to OTL for series and chapter requests.
local function site_path(value)
    value = clean(value)
    if value == '' then return nil end
    local host, path = value:match('^https?://([^/]+)(/.*)$')
    if not host then host, path = value:match('^//([^/]+)(/.*)$') end
    if host then
        host = host:lower()
        if host ~= 'otl.moe' and host ~= 'www.otl.moe' then return nil end
        value = path
    elseif value:match('^[%a][%w+%.%-]*:') or value:sub(1, 2) == '//' then
        return nil
    end
    value = value:gsub('[?#].*$', '')
    if value:sub(1, 1) ~= '/' then value = '/' .. value end
    if value:find('\\', 1, true) or value:find('%s') then return nil end
    for part in value:gmatch('[^/]+') do
        if part == '.' or part == '..' then return nil end
    end
    return value:gsub('/+$', '') .. '/'
end

local function series_slug(value)
    local path = site_path(value)
    if not path then return nil end
    return path:match('^/series/([^/]+)/') or path:match('^/read/([^/]+)/')
end

local function valid_slug(slug)
    return type(slug) == 'string' and slug ~= '' and slug ~= '.' and slug ~= '..'
        and not slug:find('[/\\?#%s]')
end

local function chapter_path(value, expected_slug)
    local path = site_path(value)
    if not path then return nil end
    local slug = path:match('^/read/([^/]+)/.+/$')
    if not slug or (expected_slug and slug ~= expected_slug) then return nil end
    return path
end

-- Relative assets are interpreted relative to OTL's root, as in its reader.
local function asset_url(value)
    value = clean(value)
    if value == '' or value:find('[%c%s]') then return nil end
    if value:match('^https?://[^/]+') then return value end
    if value:match('^//[^/]') then return 'https:' .. value end
    if value:match('^[%a][%w+%.%-]*:') then return nil end
    if value:sub(1, 1) == '/' then return ROOT .. value end
    return ROOT .. '/' .. value
end

-- Astro serializes ordinary values as [0, value] and arrays as [1, items].
-- The reader uses a nested chapter object and an ordered array of page paths.
-- Unwrap only the fields needed here; do not evaluate JavaScript.
local function astro_value(value)
    if type(value) == 'table' and (value[1] == 0 or value[1] == 1) then
        return value[2]
    end
    return value
end

local function reader_pages(props)
    local data = decode_json(props)
    if not data then return nil end
    local chapter = astro_value(data.chapter)
    if type(chapter) ~= 'table' then return nil end
    local pages = astro_value(chapter.pages)
    if type(pages) ~= 'table' or #pages == 0 then return nil end

    -- Reject a malformed/sparse array rather than silently dropping pages.
    local count, last = 0, 0
    for k in pairs(pages) do
        if type(k) ~= 'number' or k < 1 or k % 1 ~= 0 then return nil end
        count = count + 1
        if k > last then last = k end
    end
    if count ~= last then return nil end

    local result = {}
    for i = 1, last do
        local link = asset_url(astro_value(pages[i]))
        if not link then return nil end
        result[i] = link -- Preserve the original reading order and repeated URLs.
    end
    return result
end

----------------------------------------------------------------------------------------------------
-- FMD2 event handlers
----------------------------------------------------------------------------------------------------

-- The site's search index contains the complete series directory in one response.
function GetNameAndLink()
    if not HTTP.GET(ROOT .. '/search-index.json') then return net_problem end
    local data = decode_json(HTTP.Document.ToString())
    if not data then
        print('[O Translations] Catalogue JSON could not be decoded.')
        return information_not_found
    end

    local entries, seen = {}, {}
    for _, item in ipairs(data) do
        if type(item) == 'table' and valid_slug(item.slug) then
            local title = clean(item.title)
            if title ~= '' and not seen[item.slug] then
                seen[item.slug] = true
                entries[#entries + 1] = {slug = item.slug, title = title}
            end
        end
    end
    if #entries == 0 then return information_not_found end

    table.sort(entries, function(a, b)
        local at, bt = a.title:lower(), b.title:lower()
        if at == bt then return a.slug < b.slug end
        return at < bt
    end)
    for _, item in ipairs(entries) do
        LINKS.Add('/series/' .. item.slug .. '/')
        NAMES.Add(item.title)
    end
    return no_error
end

-- Import manga information and every chapter link present in the series HTML.
function GetInfo()
    local slug = series_slug(URL)
    if not valid_slug(slug) then return information_not_found end
    local path = '/series/' .. slug .. '/'
    if not HTTP.GET(ROOT .. path) then return net_problem end

    local x = CreateTXQuery(HTTP.Document)
    local title = clean(x.XPathString('(//main//h1)[1]'))
    if title == '' then return information_not_found end

    local function info(label)
        return clean(x.XPathString('(//main//dl//dt[translate(normalize-space(.), ":", "") = "' .. label .. '"]/following-sibling::dd[1])[1]'))
    end

    local genres, known = {}, {}
    local function add_genre(value)
        value = clean(value)
        local key = value:lower()
        if value ~= '' and not known[key] then
            known[key] = true
            genres[#genres + 1] = value
        end
    end
    add_genre(info('Type'))
    for v in x.XPath('//main//h1/following-sibling::ul/li').Get() do
        add_genre(v.ToString())
    end
    for v in x.XPath('//main//dl//dt[translate(normalize-space(.), ":", "") = "Tags"]/following-sibling::dd[1]//span').Get() do
        add_genre(v.ToString())
    end

    local chapters, seen = {}, {}
    local all_numeric = true
    for node in x.XPath('//li[@data-chapter-number]').Get() do
        local link = chapter_path(x.XPathString('(.//a[@href]/@href)[1]', node), slug)
        if link and not seen[link] then
            local number = clean(node.GetAttribute('data-chapter-number'))
            local subtitle = clean(node.GetAttribute('data-chapter-title'))
            local name = subtitle
            if number ~= '' then
                if subtitle == '' then
                    name = 'Chapter ' .. number
                elseif not subtitle:lower():match('^chapter%s') then
                    name = 'Chapter ' .. number .. ': ' .. subtitle
                end
            end
            if name == '' then name = clean(x.XPathString('(.//a[@href])[1]', node)) end
            if name ~= '' then
                local numeric = tonumber(number)
                if not numeric then all_numeric = false end
                chapters[#chapters + 1] = {link = link, name = name, number = numeric, index = #chapters + 1}
                seen[link] = true
            end
        end
    end

    -- A valid series with no releases is allowed, but do not report a
    -- successful empty chapter list when the page says releases exist.
    if #chapters == 0 and tonumber(info('Chapters')) ~= 0 then
        print('[O Translations] No valid chapter links found in series HTML.')
        return information_not_found
    end

    -- OTL normally presents chapters oldest first. Sort explicitly when all
    -- chapter numbers are numeric (including .5 chapters). Keep site order
    -- otherwise, so unnumbered notices are not misplaced.
    if all_numeric then
        table.sort(chapters, function(a, b)
            if a.number == b.number then return a.index < b.index end
            return a.number < b.number
        end)
    end

    MANGAINFO.Title = title
    MANGAINFO.Link = path
    MANGAINFO.URL = ROOT .. path
    MANGAINFO.AltTitles = clean(x.XPathString('((//main//h1)[1]/preceding-sibling::*[1])[1]'))
    MANGAINFO.CoverLink = asset_url(x.XPathString('(//*[@data-cover-open]//img/@src)[1]')) or ''
    MANGAINFO.Authors = info('Authors')
    MANGAINFO.Artists = info('Artists')
    MANGAINFO.Genres = table.concat(genres, ', ')
    MANGAINFO.Status = MangaInfoStatusIfPos(info('Status'), 'ongoing', 'completed', 'hiatus', 'cancelled|canceled|dropped')
    MANGAINFO.Summary = clean(x.XPathString('(//*[@data-synopsis])[1]'))

    MANGAINFO.ChapterLinks.Clear()
    MANGAINFO.ChapterNames.Clear()
    for _, chapter in ipairs(chapters) do
        MANGAINFO.ChapterLinks.Add(chapter.link)
        MANGAINFO.ChapterNames.Add(chapter.name)
    end
    return no_error
end

-- OTL's Reader stores the page list in the server-rendered Astro island props.
-- If ordinary public reader data is not present, stop instead of trying to bypass access controls.
function GetPageNumber()
    TASK.PageLinks.Clear()
    TASK.PageNumber = 0
    local path = chapter_path(URL)
    if not path then return false end
    if not HTTP.GET(ROOT .. path) then return false end

    local x = CreateTXQuery(HTTP.Document)
    local props = x.XPathString('(//astro-island[contains(@component-url,"/Reader") and @props]/@props)[1]')
    local pages = reader_pages(props)
    if not pages then
        print('[O Translations] Reader page list is missing or invalid.')
        return false
    end
    for _, link in ipairs(pages) do TASK.PageLinks.Add(link) end
    TASK.PageNumber = #pages
    return true
end

----------------------------------------------------------------------------------------------------
-- Register module in FMD2
----------------------------------------------------------------------------------------------------
function Init()
    local m = NewWebsiteModule()
    m.ID = '5daa35010c5440eca68037db54c36809'
    m.Name = 'O Translations'
    m.RootURL = ROOT
    m.Category = 'English-Scanlation'
    m.OnGetNameAndLink = 'GetNameAndLink'
    m.OnGetInfo = 'GetInfo'
    m.OnGetPageNumber = 'GetPageNumber'
end
