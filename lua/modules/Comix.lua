----------------------------------------------------------------------------------------------------
-- Local Constants
----------------------------------------------------------------------------------------------------

local DOMAINS = {
	'https://comix.li',
	'https://comix.st',
	'https://comix.ws',
}

----------------------------------------------------------------------------------------------------
-- Helper Functions
----------------------------------------------------------------------------------------------------

local function GetMangaListFetchScript(page, is_headless)
	local headless_val = is_headless and 'true' or 'false'
	return [[
	const hookCode = `
		window.__comixBrowsePayloads = [];
		(() => {
			const originalParse = JSON.parse;
			JSON.parse = new Proxy(originalParse, {
				apply(target, thisArg, args) {
					const parsed = Reflect.apply(target, thisArg, args);
					try {
						if (parsed && typeof parsed === 'object') {
							const result = parsed.result || parsed;
							if (result && Array.isArray(result.items)) window.__comixBrowsePayloads.push(result);
						}
					} catch (e) {}
					return parsed;
				}
			});
		})();
	`;
	await page.evaluateOnNewDocument(hookCode);
	await page.reload({ waitUntil: 'domcontentloaded', timeout: 90000 });

	let resultJSON = null;
	for (let attempt = 0; attempt < 10; attempt++) {
		try {
			resultJSON = await page.evaluate(async (pageNumber, isHeadless) => {
				return await new Promise((resolve) => {
					let submitted = false;
					let watchdog = null;
					const finish = (data) => {
						if (submitted) return;
						submitted = true;
						if (watchdog) clearTimeout(watchdog);
						clearInterval(poll);
						resolve(data);
					};
					const maxWait = isHeadless ? 10000 : 45000;
					watchdog = setTimeout(() => finish({ error: 'Timed out waiting for browse data' }), maxWait);
					const isMangaItems = (items) => items.length > 0 && items.every((item) => item &&
						typeof item.title === 'string' &&
						(typeof item.hid === 'string' || typeof item.url === 'string'));
					const poll = setInterval(() => {
						if (isHeadless) {
							const hasWaf = document.querySelector('iframe[src*="@waf/challenge"], iframe[src*="challenges.cloudflare.com"], iframe[src*="turnstile"], div#cf-turnstile, .cf-turnstile, #challenge-stage, #challenge-form');
							const isCfTitle = /Just a moment|Attention Required|Cloudflare/i.test(document.title || '');
							if (hasWaf || isCfTitle) {
								finish({ error: 'Timed out waiting for browse data (Cloudflare challenge detected)' });
								return;
							}
						}
						const payloads = window.__comixBrowsePayloads || [];
						for (const result of payloads) {
							if (!isMangaItems(result.items)) continue;
							const meta = result.meta || {};
							if (typeof meta.page === 'number' && meta.page !== pageNumber) continue;
							const lastPage = (typeof meta.lastPage === 'number' && meta.lastPage) ||
								(typeof meta.last_page === 'number' && meta.last_page) || null;
							finish({
								items: result.items.map((m) => ({
									url: (typeof m.url === 'string' && m.url) || ('/title/' + m.hid),
									title: m.title
								})),
								lastPage: lastPage
							});
							return;
						}
					}, 100);
				});
			}, ]] .. page .. [[, ]] .. headless_val .. [[);
			break;
		} catch (e) {
			const msg = String(e.message || e);
			if (attempt < 9 && (msg.includes('Execution context was destroyed') || msg.includes('Cannot find context with specified id'))) {
				await new Promise((r) => setTimeout(r, 1500));
				continue;
			}
			throw e;
		}
	}

	console.log(JSON.stringify(resultJSON));
	]]
end

local function GetChapterFetchScript(mid, is_headless)
	local headless_val = is_headless and 'true' or 'false'
	return [[
	const hookCode = `
		window.__comixChapterPages = [];
		(() => {
			const defineProperty = Object.defineProperty;
			const consider = (holder) => setTimeout(() => {
				try {
					if (!holder.meta || !Array.isArray(holder.items)) return;
					window.__comixChapterPages.push({ items: holder.items, meta: holder.meta });
				} catch (e) {}
			});
			defineProperty(Object.prototype, 'items', {
				configurable: true,
				set(value) {
					defineProperty(this, 'items', {
						value: value,
						writable: true,
						enumerable: true,
						configurable: true
					});
					consider(this);
				}
			});
			Object.defineProperty = function (target, key, descriptor) {
				const result = defineProperty.apply(this, arguments);
				if (key === 'items' && descriptor && 'value' in descriptor) consider(target);
				return result;
			};
		})();
	`;
	await page.evaluateOnNewDocument(hookCode);
	await page.reload({ waitUntil: 'domcontentloaded', timeout: 90000 });

	let resultJSON = null;
	for (let attempt = 0; attempt < 10; attempt++) {
		try {
			resultJSON = await page.evaluate(async (mangaId, isHeadless) => {
				let info = null;
				const initialPages = [];
				try {
					const initialData = document.querySelector('script#initial-data');
					if (initialData) {
						const queries = JSON.parse(initialData.textContent).queries || {};
						for (const key of Object.keys(queries)) {
							if (key.includes('"detail"')) {
								info = queries[key];
							}
							if (key.includes('"chapters"') || key.includes('"chapter"')) {
								const holder = queries[key];
								if (holder && holder.items && holder.meta) {
									initialPages.push(holder);
								}
							}
						}
					}
				} catch (e) {}

				try {
					return await new Promise((resolve) => {
						let settled = false;
						let watchdog = null;
						const startTime = Date.now();

						const finish = (data) => {
							if (settled) return;
							settled = true;
							if (watchdog) clearTimeout(watchdog);
							clearInterval(poll);
							resolve(data);
						};
						const fail = (message) => finish({ error: String(message) });
						const resetWatchdog = () => {
							if (watchdog) clearTimeout(watchdog);
							watchdog = setTimeout(() => fail('Timed out waiting for chapter data'), isHeadless ? 20000 : 90000);
						};

						const maxPages = 1000;
						const pagesInFlight = 6;
						const chapters = [];
						const received = new Map();
						const isChapter = (item) => item &&
							(typeof item.id === 'number' || typeof item.id === 'string') &&
							typeof item.url === 'string';
						let lastPage = null;
						let nextToRead = 1;
						let nextToRequest = 2;
						let done = false;

						const navigateToPage = (page) => {
							const url = new URL(location.href);
							url.searchParams.set('page', String(page));
							history.pushState(history.state, '', url);
							dispatchEvent(new PopStateEvent('popstate', { state: history.state }));
						};

						const advance = () => {
							while (received.has(nextToRead)) {
								const pageData = received.get(nextToRead);
								received.delete(nextToRead);
								chapters.push(...pageData.items);
								const meta = pageData.meta;
								if (!meta.hasNext || nextToRead >= lastPage) {
									done = true;
									chapters.sort((a, b) => (parseFloat(a.number) || 0) - (parseFloat(b.number) || 0) || (a.id || 0) - (b.id || 0));
									finish({ items: chapters, info: info });
									return;
								}
								nextToRead++;
							}
							while (nextToRequest <= lastPage && nextToRequest < nextToRead + pagesInFlight) {
								const page = nextToRequest++;
								setTimeout(() => { try { navigateToPage(page); } catch (e) {} });
							}
						};

						const handle = (holder) => {
							if (done) return;
							const items = holder.items;
							const meta = holder.meta;
							if (!meta || !Array.isArray(items) || items.length === 0) return;
							if (!items.some(isChapter)) return;
							const pageNum = typeof meta.page === 'number' ? meta.page : (typeof meta.current_page === 'number' ? meta.current_page : null);
							if (pageNum === null) return;
							if (pageNum < nextToRead || received.has(pageNum)) return;
							if (lastPage === null) {
								const totalPages = (typeof meta.lastPage === 'number' && meta.lastPage) || (typeof meta.last_page === 'number' && meta.last_page) || 1;
								lastPage = Math.min(totalPages, maxPages);
							}
							received.set(pageNum, { items: items, meta: meta });
							resetWatchdog();
							advance();
						};

						for (const p of initialPages) {
							handle(p);
						}

						const poll = setInterval(() => {
							if (isHeadless && chapters.length === 0) {
								const isCf = /Just a moment|Attention Required|Cloudflare/i.test(document.title || '') ||
									document.querySelector('iframe[src*="@waf/challenge"], iframe[src*="challenges.cloudflare.com"], iframe[src*="turnstile"], div#cf-turnstile, .cf-turnstile, #challenge-stage, #challenge-form');
								if (isCf) {
									fail('Timed out waiting for chapter data (Cloudflare challenge detected)');
									return;
								}
							}

							const queue = window.__comixChapterPages || [];
							while (queue.length > 0) {
								handle(queue.shift());
								if (settled) return;
							}
						}, 100);
						resetWatchdog();

						if (!received.has(1)) {
							navigateToPage(1);
							setTimeout(() => { if (!received.has(1) && !done) navigateToPage(2); }, 1500);
							setTimeout(() => { if (!received.has(1) && !done) navigateToPage(1); }, 3000);
						} else {
							advance();
						}
					});
				} catch (e) {
					return { error: e.message || String(e) };
				}
			}, ]] .. string.format('%q', mid) .. [[, ]] .. headless_val .. [[);
			break;
		} catch (e) {
			const msg = String(e.message || e);
			if (attempt < 9 && (msg.includes('Execution context was destroyed') || msg.includes('Cannot find context with specified id'))) {
				await new Promise((r) => setTimeout(r, 1500));
				continue;
			}
			throw e;
		}
	}

	console.log(JSON.stringify(resultJSON));
	]]
end

local function GetPageFetchScript(is_headless)
	local headless_val = is_headless and 'true' or 'false'
	return [[
	const hookCode = `
		window.__comixPagesHolder = null;
		(() => {
			const defineProperty = Object.defineProperty;
			const consider = (holder) => setTimeout(() => {
				try {
					const items = holder.items;
					if (holder.meta || !Array.isArray(items) || items.length === 0) return;
					if (!items.every((item) => item && typeof item.url === 'string')) return;
					if (window.__comixPagesHolder) return;
					window.__comixPagesHolder = { baseUrl: holder.baseUrl, alt: holder.alt, node: holder.node, items: items };
				} catch (e) {}
			});
			defineProperty(Object.prototype, 'items', {
				configurable: true,
				set(value) {
					defineProperty(this, 'items', {
						value: value,
						writable: true,
						enumerable: true,
						configurable: true
					});
					consider(this);
				}
			});
			Object.defineProperty = function (target, key, descriptor) {
				const result = defineProperty.apply(this, arguments);
				if (key === 'items' && descriptor && 'value' in descriptor) consider(target);
				return result;
			};
		})();
	`;
	await page.evaluateOnNewDocument(hookCode);
	await page.reload({ waitUntil: 'domcontentloaded', timeout: 90000 });

	let resultJSON = null;
	for (let attempt = 0; attempt < 10; attempt++) {
		try {
			resultJSON = await page.evaluate(async (isHeadless) => {
				return await new Promise((resolve) => {
					let submitted = false;
					let watchdog = null;
					const finish = (data) => {
						if (submitted) return;
						submitted = true;
						if (watchdog) clearTimeout(watchdog);
						clearInterval(poll);
						resolve(data);
					};
					const maxWait = isHeadless ? 10000 : 60000;
					watchdog = setTimeout(() => finish({ error: 'Timed out waiting for chapter pages' }), maxWait);
					const poll = setInterval(() => {
						if (isHeadless) {
							const hasWaf = document.querySelector('iframe[src*="@waf/challenge"], iframe[src*="challenges.cloudflare.com"], iframe[src*="turnstile"], div#cf-turnstile, .cf-turnstile, #challenge-stage, #challenge-form');
							const isCfTitle = /Just a moment|Attention Required|Cloudflare/i.test(document.title || '');
							if (hasWaf || isCfTitle) {
								finish({ error: 'Timed out waiting for chapter pages (Cloudflare challenge detected)' });
								return;
							}
						}
						const holder = window.__comixPagesHolder;
						if (!holder) return;
						const base = String(holder.baseUrl || '').replace(/\/$/, '');
						const links = [];
						for (let i = 0; i < holder.items.length; i++) {
							const item = holder.items[i];
							let url = item.url.startsWith('http') ? item.url : base + '/' + item.url.replace(/^\//, '');
							const isV3 = (item.s === 1) || url.includes('?v3') || url.includes('&v3');
							const isLegacy = !isV3 && ((i + 1) % 4 === 0);
							if (isV3) {
								if (!url.includes('v3')) {
									url += (url.includes('?') ? '&' : '?') + 'v3';
								}
							} else if (isLegacy) {
								url += '#scrambled';
							}
							links.push(url);
						}
						finish({ links: links });
					}, 100);
				});
			}, ]] .. headless_val .. [[);
			break;
		} catch (e) {
			const msg = String(e.message || e);
			if (attempt < 9 && (msg.includes('Execution context was destroyed') || msg.includes('Cannot find context with specified id'))) {
				await new Promise((r) => setTimeout(r, 1500));
				continue;
			}
			throw e;
		}
	}

	console.log(JSON.stringify(resultJSON));
	]]
end

local function IsTimedOut(output)
	if output == '' then return true end
	return output:find('Timed out waiting', 1, true) ~= nil
end

-- Remembered working domain; reused only while the domain setting is unchanged.
local working_domain, working_opt

-- The domain requests should use right now.
local function GetDomain()
	local pinned = tonumber(MODULE.GetOption('domain')) or 0
	if pinned >= 1 and pinned <= #DOMAINS then
		return DOMAINS[pinned]
	end

	if working_domain then return working_domain end

	return DOMAINS[1]
end

-- Remember the working domain for the next requests.
local function SetDomain(d)
	working_domain = d
	working_opt = tonumber(MODULE.GetOption('domain')) or 0
end

-- Ordered list of domains to try for the next request.
local function GetDomainCandidates()
	local list, seen = {}, {}
	local function add(d)
		if d and d ~= '' and not seen[d] then
			list[#list + 1] = d
			seen[d] = true
		end
	end
	local pinned = tonumber(MODULE.GetOption('domain')) or 0
	if pinned >= 1 and pinned <= #DOMAINS then
		add(DOMAINS[pinned])
		return list
	end
	if working_domain and working_opt == pinned then
		add(working_domain)
	end
	for _, d in ipairs(DOMAINS) do add(d) end

	return list
end

local function RunBrowserScript(url, script_generator)
	local nodejs = require 'utils.nodejs'
	local flag_key = 'visible_' .. url
	local force_visible = MODULE.Storage[flag_key] ~= ''
	local show_browser = MODULE.GetOption('showbrowser')
	if show_browser == nil then show_browser = false end

	local headless_first = not (show_browser or force_visible)
	local js_code = type(script_generator) == 'function' and script_generator(headless_first) or script_generator

	local output = nodejs.run_html_load_with_js(url, js_code, {
		headless = headless_first
	})

	if IsTimedOut(output) and headless_first then
		print('Comix: headless attempt timed out/challenged (' .. tostring(output):gsub('[\r\n]+', ' ') .. '), retrying with visible browser...')
		MODULE.Storage[flag_key] = '1'
		local visible_js_code = type(script_generator) == 'function' and script_generator(false) or script_generator
		output = nodejs.run_html_load_with_js(url, visible_js_code, {
			headless = false
		})
	end

	if force_visible and not IsTimedOut(output) then
		MODULE.Storage[flag_key] = ''
	end

	return output
end

-- Load a page through the browser using the configured mirror fallback.
local function RequestPage(urlpath, script_generator)
	local json = require 'utils.json'
	local output = ''
	for _, d in ipairs(GetDomainCandidates()) do
		output = RunBrowserScript(d .. urlpath, script_generator)
		local ok, data = pcall(json.decode, output)
		if ok and type(data) == 'table' and not data.error then
			SetDomain(d)
			return output
		end
	end

	if not pcall(json.decode, output) then
		output = '{"error":"Failed to load data from all domains"}'
	end

	return output
end

local function GetDirectoryPage(page)
	local json = require 'utils.json'
	local now = os.time()
	local key = 'directory_' .. page
	local output = MODULE.Storage[key]
	local timestamp = tonumber(MODULE.Storage[key .. '_time']) or 0

	if output == '' or (now - timestamp) >= 900 then
		output = RequestPage('/browse?order%5Bcreated_at%5D=desc&page=' .. page, function(is_headless)
			return GetMangaListFetchScript(page, is_headless)
		end)

		if not json.decode(output).error then
			MODULE.Storage[key] = output
			MODULE.Storage[key .. '_time'] = now
		end
	end

	return output
end

local function GetPermutationMatrixLcg(seed, n)
	local arr = {}
	for i = 0, n - 1 do arr[i] = i end
	
	local state = seed
	local LCG_MULTIPLIER = 1664525
	local LCG_INCREMENT = 1013904223
	
	for i = n - 1, 1, -1 do
		state = (state * LCG_MULTIPLIER + LCG_INCREMENT) & 0xffffffff

		local j = state % (i + 1)

		local tmp = arr[i]
		arr[i] = arr[j]
		arr[j] = tmp
	end

	return arr
end

local function GetPermutationMatrixXorshift(seed, n)
	local arr = {}
	for i = 0, n - 1 do arr[i] = i end
	
	local state = seed | 1
	for i = n - 1, 1, -1 do
		state = (state ~ (state << 13)) & 0xffffffff
		state = (state ~ (state >> 17)) & 0xffffffff
		state = (state ~ (state << 5)) & 0xffffffff

		local j = state % (i + 1)

		local tmp = arr[i]
		arr[i] = arr[j]
		arr[j] = tmp
	end

	return arr
end

local function DecodeLcg(data, seed, length)
	local ENC_MULTIPLIER = 1000005
	local ENC_INCREMENT = 1234567891
	local state = seed & 0xffffffff
	local limit = math.min(length, #data)

	local decoded = {}
	for i = 1, limit do
		state = (state * ENC_MULTIPLIER + ENC_INCREMENT) & 0xffffffff
		local shift = (state >> 24) & 0xff
		local byte = string.byte(data, i)
		decoded[i] = string.char(byte ~ shift)
	end

	return table.concat(decoded) .. string.sub(data, limit + 1)
end

local function DecodeXorshift(data, seed, length, highByte)
	local state = seed & 0xffffffff
	local limit = math.min(length, #data)

	local decoded = {}
	for i = 1, limit do
		state = (state ~ (state << 13)) & 0xffffffff
		state = (state ~ (state >> 17)) & 0xffffffff
		state = (state ~ (state << 5)) & 0xffffffff
		
		local key = highByte and ((state >> 24) & 0xff) or (state & 0xff)
		local byte = string.byte(data, i)
		decoded[i] = string.char(byte ~ key)
	end

	return table.concat(decoded) .. string.sub(data, limit + 1)
end

local function HasImageSignature(data)
	if #data < 12 then return false end
	local b1, b2, b3, b4 = data:byte(1, 4)
	
	if b1 == 82 and b2 == 73 and b3 == 70 and b4 == 70 then -- RIFF
		local b9, b10, b11, b12 = data:byte(9, 12)
		if b9 == 87 and b10 == 69 and b11 == 66 and b12 == 80 then -- WEBP
			return true
		end
	end
	if b1 == 0xFF and b2 == 0xD8 then return true end -- JPEG
	if b1 == 0x89 and b2 == 80 and b3 == 78 and b4 == 71 then return true end -- PNG
	return false
end

local function DecodeEncodedBytes(data, seed, length)
	seed = seed & 0xffffffff
	
	local c1 = DecodeXorshift(data, seed, length, false)
	if HasImageSignature(c1) then return c1 end

	local c2 = DecodeXorshift(data, seed | 1, length, false)
	if HasImageSignature(c2) then return c2 end

	local c3 = DecodeXorshift(data, seed, length, true)
	if HasImageSignature(c3) then return c3 end

	local c4 = DecodeXorshift(data, seed | 1, length, true)
	if HasImageSignature(c4) then return c4 end

	local l1 = DecodeLcg(data, seed, length)
	if HasImageSignature(l1) then return l1 end
	
	local l2 = DecodeLcg(data, seed | 1, length)
	if HasImageSignature(l2) then return l2 end

	return c1
end

local function ParseGrid(header)
	if header == '' then return 5, 5 end

	local parts = {}
	for part in header:lower():gmatch('%d+') do
		table.insert(parts, tonumber(part))
	end
	
	if #parts == 1 and parts[1] > 1 then
		return parts[1], parts[1]
	elseif #parts >= 2 and parts[1] > 1 and parts[2] > 1 then
		return parts[1], parts[2]
	end
	
	return 5, 5
end

----------------------------------------------------------------------------------------------------
-- Event Functions
----------------------------------------------------------------------------------------------------

-- Get the page count of the manga list of the current website.
function GetDirectoryPageNumber()
	local json = require 'utils.json'
	local data = json.decode(GetDirectoryPage(1))

	if data.error then
		print('Error: ' .. data.error)
		return net_problem
	end

	PAGENUMBER = tonumber(data.lastPage) or 1

	return no_error
end

-- Get links and names from the manga list of the current website.
function GetNameAndLink()
	local json = require 'utils.json'
	local data = json.decode(GetDirectoryPage(URL + 1))

	if data.error then
		print('Error: ' .. data.error)
		return net_problem
	end

	for _, v in ipairs(data.items or {}) do
		LINKS.Add(v.url)
		NAMES.Add(v.title)
	end

	return no_error
end

-- Get info and chapter list for the current manga.
function GetInfo()
	local json = require 'utils.json'
	local mid = URL:match('/title/([^%-]+)%-')

	local now = os.time()
	local output = MODULE.Storage[mid]
	local timestamp = tonumber(MODULE.Storage[mid .. '_time']) or 0

	if output == '' or (now - timestamp) >= 900 then
		output = RequestPage(URL, function(is_headless)
			return GetChapterFetchScript(mid, is_headless)
		end)
		if not json.decode(output).error then
			MODULE.Storage[mid] = output
			MODULE.Storage[mid .. '_time'] = now
		end
	end

	local data = json.decode(output)
	if data.error then
		MANGAINFO.Title = data.error
		print(data.error)
		return no_error
	end

	MANGAINFO.URL = GetDomain() .. URL

	local info = data.info
	if not info then return no_error end

	local authors = {}
	for _, author in ipairs(info.authors or {}) do
		table.insert(authors, author.title)
	end

	local artists = {}
	for _, artist in ipairs(info.artists or {}) do
		table.insert(artists, artist.title)
	end

	local genres = {}
	for _, genre in ipairs(info.genres or {}) do
		table.insert(genres, genre.title)
	end
	for _, demo in ipairs(info.demographics or {}) do
		table.insert(genres, demo.title)
	end
	for _, theme in ipairs(info.theme or {}) do
		table.insert(genres, theme.title)
	end
	if info.type then
		local capitalized = info.type:sub(1, 1):upper() .. info.type:sub(2):lower()
		table.insert(genres, capitalized)
	end

	MANGAINFO.Title     = info.title
	MANGAINFO.AltTitles = table.concat(info.altTitles or {}, ', ')
	MANGAINFO.CoverLink = MaybeFillHost(GetDomain(), info.poster and info.poster.medium)
	MANGAINFO.Authors   = table.concat(authors, ', ')
	MANGAINFO.Artists   = table.concat(artists, ', ')
	MANGAINFO.Genres    = table.concat(genres, ', ')
	MANGAINFO.Status    = MangaInfoStatusIfPos(info.status, 'releasing', 'finished', 'on_hiatus', 'discontinued')
	MANGAINFO.Summary   = info.synopsis

	local deduplicate  = MODULE.GetOption('deduplicatechapters')
	local optgroup     = MODULE.GetOption('showscangroup')
	local chapter_map  = {}
	local chapter_list = {}
	local has_integer  = {}
	local raw_chapters = {}

	if not deduplicate then
		table.sort(data.items or {}, function(a, b)
			local aOff = (a.isOfficial or a.is_official or a.official) and 1 or 0
			local bOff = (b.isOfficial or b.is_official or b.official) and 1 or 0
			if aOff ~= bOff then
				return aOff > bOff
			end
			local gA = tostring((type(a.group) == 'table' and a.group.name) or a.group_name or ''):lower()
			local gB = tostring((type(b.group) == 'table' and b.group.name) or b.group_name or ''):lower()
			if gA ~= gB then
				return gA < gB
			end
			local numA = tonumber(a.number) or 0
			local numB = tonumber(b.number) or 0
			if numA ~= numB then
				return numA < numB
			end
			return (a.url or '') < (b.url or '')
		end)

		for _, v in ipairs(data.items or {}) do
			local number = tostring(v.number or '')
			local name = v.name or ''
			local vol_num = v.volume or 0
			local group = type(v.group) == 'table' and v.group or {}
			local scan_group_name = group.name or v.group_name
			local official = (v.isOfficial or v.is_official or v.official) and true or false
			local url = v.url

			local volume = (vol_num ~= 0) and ('Vol. ' .. vol_num .. ' ') or ''
			local chapter = number ~= '' and ('Ch. ' .. number) or ''
			local title = name ~= '' and (' - ' .. name) or ''
			local scanlator = ''
			if optgroup then
				if scan_group_name and scan_group_name ~= '' then
					scanlator = ' [' .. scan_group_name .. ']'
				elseif official then
					scanlator = ' [Official]'
				else
					scanlator = ' [Unknown]'
				end
			end

			MANGAINFO.ChapterLinks.Add(url)
			MANGAINFO.ChapterNames.Add(volume .. chapter .. title .. scanlator)
		end
	else
		for _, v in ipairs(data.items or {}) do
			local number = tostring(v.number)
			local id = v.id or 0
			local name = v.name or ''
			local vol_num = v.volume or 0
			local group = type(v.group) == 'table' and v.group or {}
			local scan_group_id = group.id or 0
			local scan_group_name = group.name
			local votes = v.votes or 0
			local official = v.isOfficial
			local url = v.url

			table.insert(raw_chapters, {
				id = id, name = name, vol_num = vol_num, number = number,
				scan_group_id = scan_group_id, scan_group_name = scan_group_name,
				votes = votes, official = official, url = url
			})
		end
	end

	if deduplicate then
		for _, ch in ipairs(raw_chapters) do
			if not ch.number:find('%.') then
				has_integer[ch.number] = true
			end
		end

		for _, ch in ipairs(raw_chapters) do
			local base = ch.number:match('^(%d+)')
			local key = (base and has_integer[base]) and base or ch.number
			local current = chapter_map[key]

			if not current then
				chapter_map[key] = ch
				table.insert(chapter_list, key)
			else
				local new_official = ch.official
				local cur_official = current.official
				local new_group = ch.scan_group_id == 10702
				local cur_group = current.scan_group_id == 10702
				local better = false

				if new_official ~= cur_official then
					better = new_official
				elseif new_group ~= cur_group then
					better = new_group
				elseif ch.votes ~= current.votes then
					better = ch.votes > current.votes
				else
					better = ch.id > current.id
				end

				if better then
					chapter_map[key] = ch
				end
			end
		end

		table.sort(chapter_list, function(a, b)
			local numA = tonumber(a) or 0
			local numB = tonumber(b) or 0
			if numA ~= numB then
				return numA < numB
			end
			return a < b
		end)

		for _, key in ipairs(chapter_list) do
			local ch = chapter_map[key]

			local volume = (ch.vol_num ~= 0) and ('Vol. ' .. ch.vol_num .. ' ') or ''
			local chapter = ch.number ~= '' and ('Ch. ' .. ch.number) or ''
			local title = ch.name ~= '' and (' - ' .. ch.name) or ''
			local scanlator = ''
			if optgroup then
				if ch.scan_group_name then
					scanlator = ' [' .. ch.scan_group_name .. ']'
				elseif ch.official then
					scanlator = ' [Official]'
				else
					scanlator = ' [Unknown]'
				end
			end

			MANGAINFO.ChapterLinks.Add(ch.url)
			MANGAINFO.ChapterNames.Add(volume .. chapter .. title .. scanlator)
		end
	end

	return no_error
end

-- Get the page count and/or page links for the current chapter.
function GetPageNumber()
	local json = require 'utils.json'
	local output = MODULE.Storage[URL]
	if output == '' then
		output = RequestPage(URL, function(is_headless)
			return GetPageFetchScript(is_headless)
		end)
		if not json.decode(output).error then
			MODULE.Storage[URL] = output
		end
	end

	local ok, decoded = pcall(json.decode, output)
	if not ok or type(decoded) ~= 'table' or decoded.error then
		local msg = (ok and type(decoded) == 'table' and decoded.error) or 'unexpected chapter page response'
		print('Error: ' .. msg)
		return false
	end

	CreateTXQuery(output).XPathStringAll('json(*).links()', TASK.PageLinks)

	return true
end

-- Download, decrypt and/or descramble image given the image URL.
function DownloadImage()
	if not HTTP.GET(URL) then return false end

	local enc_seed = tonumber(HTTP.Headers.Values['X-Enc-Seed'])
	local enc_len = tonumber(HTTP.Headers.Values['X-Enc-Len'])
	local enc_algo = HTTP.Headers.Values['X-Enc-Algo']

	if enc_seed and enc_seed ~= 0 and enc_len then
		local data = HTTP.Document.ToString()
		local decrypted_data = DecodeEncodedBytes(data, enc_seed, enc_len, enc_algo)
		HTTP.Document.WriteString(decrypted_data)
	end

	local seed = tonumber(HTTP.Headers.Values['X-Scramble-Seed'])
	local scramble_algo = tonumber(HTTP.Headers.Values['X-Scramble-Algo'])
	local raw_scramble_hash = tonumber(HTTP.Headers.Values['X-Scramble-Hash'])

	if seed and seed ~= 0 then
		local scramble_hash = 0
		if raw_scramble_hash == 03632 then
			scramble_hash = 58414
		elseif raw_scramble_hash == 02900 then
			scramble_hash = 117532
		end
		seed = seed ~ scramble_hash

		local grid_header = HTTP.Headers.Values['X-Scramble-Grid']
		local cols, rows = ParseGrid(grid_header)
		local grid_size = cols * rows

		local puzzle = require 'fmd.imagepuzzle'.Create(cols, rows)
		local matrix
		
		if scramble_algo == 3 then
			matrix = GetPermutationMatrixXorshift(seed, grid_size)
		else
			matrix = GetPermutationMatrixLcg(seed, grid_size)
		end

		for src_idx = 0, grid_size - 1 do
			puzzle.Matrix[src_idx] = matrix[src_idx]
		end

		puzzle.DeScramble(HTTP.Document, HTTP.Document)
	end

	return true
end

----------------------------------------------------------------------------------------------------
-- Module Initialization
----------------------------------------------------------------------------------------------------

function Init()
	local m = NewWebsiteModule()
	m.ID                       = '88a001d7619244ef98d13ecd869b8e64'
	m.Name                     = 'Comix'
	m.RootURL                  = table.concat(DOMAINS, ' ')
	m.Category                 = 'English'
	m.OnGetDirectoryPageNumber = 'GetDirectoryPageNumber'
	m.OnGetNameAndLink         = 'GetNameAndLink'
	m.OnGetInfo                = 'GetInfo'
	m.OnGetPageNumber          = 'GetPageNumber'
	m.OnDownloadImage          = 'DownloadImage'
	m.SortedList               = true
	m.MaxTaskLimit             = 2
	m.MaxConnectionLimit       = 4

	local fmd = require 'fmd.env'
	local slang = fmd.SelectedLanguage
	local translations = {
		['en'] = {
			['domain'] = 'Domain',
			['autodomain'] = 'Auto',
			['showbrowser'] = 'Show the browser window while loading pages',
			['showscangroup'] = 'Show scanlation group',
			['deduplicatechapters'] = 'Deduplicate chapters (prefer official chapters, followed by the highest-voted or most recent)'
		},
		['id_ID'] = {
			['domain'] = 'Domain',
			['autodomain'] = 'Otomatis',
			['showbrowser'] = 'Tampilkan jendela peramban saat memuat halaman',
			['showscangroup'] = 'Tampilkan grup scanlation',
			['deduplicatechapters'] = 'Hapus bab ganda (utamakan bab resmi, diikuti oleh yang paling banyak mendapat suara atau terbaru)'
		}
	}
	local lang = translations[slang] or translations['en']
	m.AddOptionCheckBox('showbrowser', lang.showbrowser, false)
	m.AddOptionCheckBox('showscangroup', lang.showscangroup, false)
	m.AddOptionCheckBox('deduplicatechapters', lang.deduplicatechapters, false)

	local domainitems = { lang.autodomain }
	for i = 1, #DOMAINS do
		domainitems[#domainitems + 1] = DOMAINS[i]:gsub('^https?://', '')
	end
	m.AddOptionComboBox('domain', lang.domain, table.concat(domainitems, '\r\n'), 0)
end
