----------------------------------------------------------------------------------------------------
-- Module Constants
----------------------------------------------------------------------------------------------------

local API_URL            = 'https://api.pocket.shonenmagazine.com'
local SECURE_API_URL     = 'https://se-api.pocket.shonenmagazine.com'
local TITLE_BATCH_SIZE   = 500
local EPISODE_BATCH_SIZE = 50
local json   = require 'utils.json'
local crypto = require 'fmd.crypto'

----------------------------------------------------------------------------------------------------
-- Helper Functions
----------------------------------------------------------------------------------------------------

local CHARSET_EVEN = 'svdk0m7acl'
local CHARSET_ODD  = 'q6jtf2xnog'
local MULTIPLY     = 8
local DIVIDE_NUM   = 4

-- X-Manga-Hash over a table of string parameters.
local function MangaHash(params)
	local keys = {}
	for k in pairs(params) do
		keys[#keys + 1] = k
	end
	table.sort(keys)
	local parts = {}
	for _, k in ipairs(keys) do
		parts[#parts + 1] = crypto.SHA256Hex(k) .. '_' .. crypto.SHA512Hex(params[k])
	end
	local h1 = crypto.SHA256Hex(table.concat(parts, ','))
	local tail = crypto.SHA256Hex('') .. '_' .. crypto.SHA512Hex('')

	return crypto.SHA512Hex(h1 .. tail)
end

-- Send a hashed API request.
local function APIRequest(path, params, opts)
	local rev = tonumber(require 'fmd.env'.Revision)
	if rev < 7031 then
		print('Require FMD2 revision 7031 and later')
		print('Revision ' .. rev .. ' detected')
		return false
	end

	opts = opts or {}
	local base = (path == '/web/episode/viewer') and SECURE_API_URL or API_URL

	HTTP.Reset()
	HTTP.Headers.Values['X-Manga-Platform'] = '3'
	HTTP.Headers.Values['X-Manga-Is-Crawler'] = 'false'
	HTTP.Headers.Values['X-Manga-Hash'] = MangaHash(params)
	if opts.client_id then
		HTTP.Headers.Values['X-Manga-Client-Id'] = '0'
	end

	local ok
	if opts.form then
		HTTP.MimeType = 'application/x-www-form-urlencoded'
		local body = {}
		for k, v in pairs(params) do
			body[#body + 1] = k .. '=' .. v
		end
		ok = HTTP.POST(base .. path, table.concat(body, '&'))
	else
		local query = ''
		for k, v in pairs(params) do
			query = query .. (query == '' and '?' or '&') .. k .. '=' .. crypto.EncodeURLElement(v)
		end
		ok = HTTP.GET(base .. path .. query)
	end
	if not ok or HTTP.ResultCode ~= 200 then
		return nil
	end

	local okjson, response = pcall(json.decode, HTTP.Document.ToString())
	if not okjson or type(response) ~= 'table' or response.status ~= 'success' then
		return nil
	end

	return response
end

-- Build a directory item from a /title/list entry.
local function AddManga(items, t)
	local title_id = tonumber(t.title_id) or 0
	items[#items + 1] = {
		permalink = '/title/' .. string.format('%05d', title_id),
		title = t.title_name
	}
end

-- Names for a manga list.
local function FetchTitleNames(ids, items)
	for start = 1, #ids, TITLE_BATCH_SIZE do
		local batch = {}
		for i = start, math.min(start + TITLE_BATCH_SIZE - 1, #ids) do
			batch[#batch + 1] = ids[i]
		end
		local data = APIRequest('/title/list', { title_id_list = table.concat(batch, ',') })
		if not data then return nil end
		for _, t in ipairs(data.title_list or {}) do
			AddManga(items, t)
		end
		UPDATELIST.UpdateStatusText(string.format('マガポケ: %d / %d', math.min(start + TITLE_BATCH_SIZE - 1, #ids), #ids))
	end

	return items
end

-- The 4x4 permutation of one scrambled page as a source->destination matrix.
local function GetUnscrambleMatrix(seed, title_id, episode_id)
	local charset = (title_id % 2 == 0) and CHARSET_EVEN or CHARSET_ODD

	local parsed = 0
	for ch in seed:gmatch('.') do
		local index = charset:find(ch, 1, true)
		if not index then break end
		parsed = parsed * 10 + (index - 1)
	end

	local state = (parsed & 0xFFFFFFFF) ~ ((title_id + episode_id) & 0xFFFFFFFF)
	local pairs_ = {}
	for i = 0, DIVIDE_NUM * DIVIDE_NUM - 1 do
		state = (state ~ (state << 13)) & 0xFFFFFFFF
		state = state ~ (state >> 17)
		state = (state ~ (state << 5)) & 0xFFFFFFFF
		pairs_[#pairs_ + 1] = { state, i }
	end

	table.sort(pairs_, function(a, b)
		if a[1] ~= b[1] then return a[1] < b[1] end
		return a[2] < b[2]
	end)

	local sorted_val = {}
	for d, p in ipairs(pairs_) do
		sorted_val[d - 1] = p[2]
	end

	return sorted_val
end

----------------------------------------------------------------------------------------------------
-- Event Functions
----------------------------------------------------------------------------------------------------

-- Get links and names from the manga list of the current website.
function GetNameAndLink()
	local data = APIRequest('/ranking/all', { ranking_id = '30', offset = '0', limit = '99999' })
	if not data then return net_problem end

	local ids = {}
	for _, t in ipairs(data.ranking_title_list or {}) do
		if tonumber(t.id) then
			ids[#ids + 1] = string.format('%05d', tonumber(t.id))
		end
	end

	local items = {}
	if not FetchTitleNames(ids, items) then return net_problem end

	for _, item in ipairs(items) do
		LINKS.Add(item.permalink)
		NAMES.Add(item.title)
	end

	return no_error
end

-- Get info and chapter list for the current manga.
function GetInfo()
	local title_id = tonumber(URL:match('/title/(%d+)'))
	local data = APIRequest('/title/list', { title_id_list = title_id })

	if not data or not data.title_list then return net_problem end

	local t = data.title_list[1]
	MANGAINFO.Title     = t.title_name or ''
	MANGAINFO.CoverLink = t.thumbnail_image_url or t.banner_image_url or t.thumbnail_rect_image_url or ''
	MANGAINFO.Authors   = t.author_text or ''
	MANGAINFO.Summary   = t.introduction_text or ''

	if t.genre_id_list and #t.genre_id_list > 0 then
		local genre_data = APIRequest('/genre/list', { genre_id_list = table.concat(t.genre_id_list, ',') })
		local names = {}
		for _, g in ipairs(genre_data and genre_data.genre_list or {}) do
			names[#names + 1] = g.genre_name
		end
		MANGAINFO.Genres = table.concat(names, ', ')
	end

	if not t.episode_id_list or #t.episode_id_list == 0 then return no_error end

	local show_paid = MODULE.GetOption('showpaid')
	local episode_list = {}
	for start = 1, #t.episode_id_list, EPISODE_BATCH_SIZE do
		local batch = {}
		for i = start, math.min(start + EPISODE_BATCH_SIZE - 1, #t.episode_id_list) do
			batch[#batch + 1] = t.episode_id_list[i]
		end
		local episode_data = APIRequest('/episode/list', { episode_id_list = table.concat(batch, ',') }, { client_id = true, form = true })
		if not episode_data then return net_problem end
		for _, e in ipairs(episode_data.episode_list or {}) do
			episode_list[#episode_list + 1] = e
		end
	end

	for _, e in ipairs(episode_list) do
		local locked = (tonumber(e.point) or 0) > 0
			and (tonumber(e.badge) or 0) ~= 3
			and not e.rental_finish_time
		if show_paid or not locked then
			local prefix = locked and '🔒 ' or ''
			MANGAINFO.ChapterLinks.Add(e.episode_id)
			MANGAINFO.ChapterNames.Add(prefix .. (e.episode_name or ''))
		end
	end

	return no_error
end

-- Get the page count and/or page links for the current chapter.
function GetPageNumber()
	local episode_id = URL:match('[^/]+$')

	local data = APIRequest('/web/episode/viewer', { episode_id = episode_id }, { client_id = true })
	if not data or not data.page_list then
		print('This chapter is either unavailable or must be purchased/rented with a Magazine Pocket account.')
		return false
	end

	for _, u in ipairs(data.page_list) do
		if u ~= '' then
			TASK.PageLinks.Add(u .. '#' .. data.scramble_seed .. ':' .. data.title_id .. ':' .. data.episode_id)
		end
	end

	return true
end

-- Download, decrypt and/or descramble image given the image URL.
function DownloadImage()
	if not HTTP.GET(URL:match('^(.-)#')) then return false end

	local fragment = URL:match('#(.-)$')
	if not fragment then return true end

	local seed, title_id, episode_id = fragment:match('^(.-):(%d+):(%d+)$')
	if not seed then return true end

	local imagepuzzle = require 'fmd.imagepuzzle'
	local w, h = imagepuzzle.ImageSize(HTTP.Document)
	if not w then return false end

	local block_width = (w // (DIVIDE_NUM * MULTIPLY)) * MULTIPLY
	local block_height = (h // (DIVIDE_NUM * MULTIPLY)) * MULTIPLY
	if block_width <= 0 or block_height <= 0 then return true end

	local sorted_val = GetUnscrambleMatrix(seed, tonumber(title_id), tonumber(episode_id))

	local cols = { block_width, block_width, block_width, block_width }
	local rows = { block_height, block_height, block_height, block_height }
	if w > block_width * DIVIDE_NUM then cols[5] = w - block_width * DIVIDE_NUM end
	if h > block_height * DIVIDE_NUM then rows[5] = h - block_height * DIVIDE_NUM end

	local ncols, nrows = #cols, #rows
	local puzzle = imagepuzzle.Create(ncols, nrows)
	if ncols == DIVIDE_NUM and nrows == DIVIDE_NUM then
		puzzle.Multiply = MULTIPLY
		for d = 0, DIVIDE_NUM * DIVIDE_NUM - 1 do
			puzzle.Matrix[sorted_val[d]] = d
		end
	else
		puzzle.SetUnevenGrid(cols, rows)
		for dy = 0, nrows - 1 do
			for dx = 0, ncols - 1 do
				local d = dy * ncols + dx
				if dx < DIVIDE_NUM and dy < DIVIDE_NUM then
					local s = sorted_val[dy * DIVIDE_NUM + dx]
					puzzle.Matrix[(s // DIVIDE_NUM) * ncols + (s % DIVIDE_NUM)] = d
				else
					puzzle.Matrix[d] = d
				end
			end
		end
	end
	puzzle.DeScramble(HTTP.Document, HTTP.Document)

	return true
end

----------------------------------------------------------------------------------------------------
-- Module Initialization
----------------------------------------------------------------------------------------------------

function Init()
	local m = NewWebsiteModule()
	m.ID               = 'd0cfd5a50f26492bb7a44ed55428ec0b'
	m.Name             = 'マガポケ (Magazine Pocket)'
	m.RootURL          = 'https://pocket.shonenmagazine.com'
	m.Category         = 'Raw'
	m.OnGetNameAndLink = 'GetNameAndLink'
	m.OnGetInfo        = 'GetInfo'
	m.OnGetPageNumber  = 'GetPageNumber'
	m.OnDownloadImage  = 'DownloadImage'

	local translations = {
		['en'] = {
			['showpaid'] = 'Show paid chapters'
		},
		['id_ID'] = {
			['showpaid'] = 'Tampilkan bab berbayar'
		}
	}
	local slang = require 'fmd.env'.SelectedLanguage
	local lang = translations[slang] or translations['en']
	m.AddOptionCheckBox('showpaid', lang.showpaid, false)
end