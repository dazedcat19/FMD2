----------------------------------------------------------------------------------------------------
-- Module Constants
----------------------------------------------------------------------------------------------------

local API_PATH = '/api/v2'
local DirectoryPagination = '/titles?limit=50&order[chapter_updated_at]=desc&page='
local crypto = require 'fmd.crypto'

local Langs = {
	{   nil, 'All' },
	{  'en', 'English' },
	{  'fr', 'French' },
	{  'ja', 'Japanese' },
	{ 'pt-br', 'Portuguese (Br)' },
	{  'pt', 'Portuguese (Pt)' },
	{ 'es-la', 'Spanish (LATAM)' },
	{  'es', 'Spanish (Es)' }
}

----------------------------------------------------------------------------------------------------
-- Helper Functions
----------------------------------------------------------------------------------------------------

local function ToBase36(n)
	local chars = '0123456789abcdefghijklmnopqrstuvwxyz'
	local s = ''
	repeat
		local d = n % 36
		s = chars:sub(d + 1, d + 1) .. s
		n = math.floor(n / 36)
	until n == 0
	return s
end

local function HexValid(s)
	return s and #s == 64 and s:find('^%x+$')
end

local function TokenValid(s)
	return s and #s >= 1 and #s <= 16 and s:find('^%w+$')
end

local keys_loaded = false
local keys_failed = false
local reextract_done = false

local EXTRACT_JS = [[
'use strict';
const https = require('https');
const vm = require('vm');
const crypto = require('crypto');
const hex = (b) => Buffer.from(b).toString('hex');

const HOME = 'https://mangafire.to';
const UA = 'Mozilla/5.0 (Windows NT 10.0; Win64; x64) AppleWebKit/537.36 (KHTML, like Gecko) Chrome/159.0.0.0 Safari/537.36';
const WATCHDOG_MS = 45000;

function finish(payload) {
  console.log(payload.startsWith('MF') ? payload : 'MFERR:' + payload);
  process.exit(0);
}
setTimeout(() => { try { finish('MFERR:watchdog timeout'); } catch (e) { process.exit(0); } }, WATCHDOG_MS).unref();

function get(url, redirects, htmlMode) {
  return new Promise((resolve, reject) => {
    const headers = {
      'User-Agent': UA,
      Accept: htmlMode ? 'text/html,application/xhtml+xml,application/xml;q=0.9,image/avif,image/webp,*/*;q=0.8' : '*/*',
      'Accept-Language': 'en-US,en;q=0.9',
      'Sec-Fetch-Dest': htmlMode ? 'document' : 'script',
      'Sec-Fetch-Mode': htmlMode ? 'navigate' : 'no-cors',
      'Sec-Fetch-Site': htmlMode ? 'none' : 'cross-site',
    };
    if (htmlMode) headers['Upgrade-Insecure-Requests'] = '1';
    const req = https.get(url, { headers: headers }, (res) => {
      if ([301, 302, 303, 307, 308].includes(res.statusCode) && res.headers.location && (redirects || 0) < 4) {
        res.resume();
        const next = new URL(res.headers.location, url).href;
        return resolve(get(next, (redirects || 0) + 1));
      }
      if (res.statusCode !== 200) { res.resume(); return reject(new Error('HTTP ' + res.statusCode + ' for ' + url)); }
      const chunks = [];
      res.on('data', (d) => chunks.push(d));
      res.on('end', () => resolve(Buffer.concat(chunks).toString('utf8')));
      res.on('error', reject);
    });
    req.on('error', reject);
    req.setTimeout(20000, () => req.destroy(new Error('timeout ' + url)));
  });
}

// ---- sandbox mocks
const webcrypto = crypto.webcrypto;
const realSubtle = webcrypto.subtle;
const IMPORTS = [];
const subtle = {};
for (const k of ['importKey', 'sign', 'verify', 'digest', 'encrypt', 'decrypt', 'generateKey', 'deriveKey', 'deriveBits', 'exportKey', 'wrapKey', 'unwrapKey']) {
  if (typeof realSubtle[k] === 'function') subtle[k] = realSubtle[k].bind(realSubtle);
}
subtle.importKey = function (fmt, key, alg, ext, use) {
  let khex = '';
  try {
    if (key instanceof ArrayBuffer) khex = hex(key);
    else if (ArrayBuffer.isView(key)) khex = hex(key.buffer.slice(key.byteOffset, key.byteOffset + key.byteLength));
    else khex = String(key);
  } catch (e) {}
  IMPORTS.push({ fmt: String(fmt), alg: String((alg && alg.name) || ''), use: String(use || ''), khex });
  return realSubtle.importKey(fmt, key, alg, ext, use);
};
class TextEncoderC {
  encode(s = '') { return new Uint8Array(Buffer.from(String(s), 'utf8')); }
  encodeInto(s, u8) { const b = Buffer.from(String(s), 'utf8'); u8.set(b.subarray(0, u8.length)); return { read: b.length, written: Math.min(b.length, u8.length) }; }
}
class TextDecoderC {
  constructor(enc) { this.enc = enc || 'utf-8'; }
  decode(b) { return Buffer.from(b || []).toString(this.enc.startsWith('utf') ? 'utf8' : this.enc); }
}
class URLSearchParamsC {
  constructor(init) { this._m = new Map(); if (typeof init === 'string') { for (const part of String(init).replace(/^\?/, '').split('&')) { if (!part) continue; const i = part.indexOf('='); const k = i < 0 ? part : part.slice(0, i); const v = i < 0 ? '' : part.slice(i + 1); this._m.set(decodeURIComponent(k), decodeURIComponent(v.replace(/\+/g, ' '))); } } else if (init && typeof init === 'object') { for (const [k, v] of Object.entries(init)) this.set(k, v); } }
  get(k) { return this._m.has(String(k)) ? this._m.get(String(k)) : null; }
  set(k, v) { this._m.set(String(k), String(v)); }
  has(k) { return this._m.has(String(k)); }
  delete(k) { this._m.delete(String(k)); }
  append(k, v) { if (!this._m.has(String(k))) this._m.set(String(k), String(v)); }
  forEach(cb) { for (const [k, v] of this._m) cb(v, k, this); }
  toString() { return [...this._m].map(([k, v]) => encodeURIComponent(k) + '=' + encodeURIComponent(v)).join('&'); }
  [Symbol.iterator]() { return this._m[Symbol.iterator](); }
}
class URLC {
  constructor(u, base) {
    const full = base !== undefined ? new URL2base(u, base) : null;
    if (full) { Object.assign(this, { href: full.href, origin: full.origin, protocol: full.protocol, host: full.host, hostname: full.hostname, port: full.port, pathname: full.pathname, search: full.search, hash: full.hash }); }
    else { const s = String(u); const m = s.match(/^([a-z][a-z0-9+.-]*:)\/\/([^/?#]*)([^?#]*)(\?[^#]*)?(#.*)?$/i); if (!m) { this.href = s; return; } this.protocol = m[1]; this.host = m[2]; this.hostname = m[2].split(':')[0]; this.port = m[2].split(':')[1] || ''; this.pathname = m[3] || '/'; this.search = m[4] || ''; this.hash = m[5] || ''; this.origin = m[1] + '//' + m[2]; this.href = s; }
    this.searchParams = new URLSearchParamsC(this.search);
  }
  toString() { return this.href; }
  static createObjectURL() { return 'blob:stub'; }
  static revokeObjectURL() {}
}
function URL2base(u, base) { return new (require('url').URL)(u, base); }
class FormDataC { constructor() { this._e = []; } append(k, v) { this._e.push([k, v]); } get(k) { const e = this._e.find((x) => x[0] === k); return e ? e[1] : null; } has(k) { return this._e.some((x) => x[0] === k); } }
class BlobC { constructor(parts) { this._p = parts || []; } get size() { return this._p.reduce((a, p) => a + ((p && p.length) || 0), 0); } }
const mkStorage = () => { const s = Object.create(null); return { getItem: (k) => (k in s ? s[k] : null), setItem: (k, v) => { s[k] = String(v); }, removeItem: (k) => { delete s[k]; }, clear: () => { for (const k of Object.keys(s)) delete s[k]; }, get length() { return Object.keys(s).length; }, key: (i) => Object.keys(s)[i] ?? null }; };
const sandbox = {
  console: { log() {}, error() {}, warn() {}, info() {}, debug() {}, trace() {} },
  navigator: { appCodeName: 'Mozilla', userAgent: UA, platform: 'Win32', languages: ['en-US'], language: 'en-US', hardwareConcurrency: 8, cookieEnabled: true, onLine: true, webdriver: false, vendor: 'Google Inc.', productSub: '20030107' },
  crypto: { subtle, getRandomValues: (a) => webcrypto.getRandomValues(a), randomUUID: () => webcrypto.randomUUID() },
  document: (() => { const d = { createElement: () => ({ style: {}, setAttribute() {}, appendChild() {}, remove() {}, attachShadow: () => ({}) }), createDocumentFragment: () => ({ appendChild() {} }), getElementById: () => null, querySelector: () => null, querySelectorAll: () => [], getElementsByTagName: () => [], getElementsByClassName: () => [], addEventListener() {}, removeEventListener() {}, dispatchEvent: () => true, documentElement: { style: {}, setAttribute() {}, getAttribute: () => null }, head: { appendChild() {}, removeChild() {} }, body: { appendChild() {}, removeChild() {}, style: {} }, createEvent: () => ({ initEvent() {} }), currentScript: null, readyState: 'complete', visibilityState: 'visible', hidden: false, title: '', documentURI: HOME + '/' }; let ck = ''; Object.defineProperty(d, 'cookie', { get: () => ck, set: (v) => { ck = String(v); } }); return d; })(),
  localStorage: mkStorage(), sessionStorage: mkStorage(),
  location: { href: HOME + '/', protocol: 'https:', host: 'mangafire.to', hostname: 'mangafire.to', origin: HOME, pathname: '/', search: '', hash: '', port: '', assign() {}, replace() {}, reload() {} },
  screen: { width: 1920, height: 1080, availWidth: 1920, availHeight: 1040, colorDepth: 24, pixelDepth: 24 },
  history: { length: 1, state: null, pushState() {}, replaceState() {}, back() {}, forward() {}, go() {} },
  performance: { now: () => Date.now(), timeOrigin: Date.now(), getEntriesByType: () => [], getEntriesByName: () => [], mark() {}, measure() {}, clearMarks() {}, clearMeasures() {} },
  setTimeout: () => 0, clearTimeout() {}, setInterval: () => 0, clearInterval() {},
  requestAnimationFrame: () => 0, cancelAnimationFrame() {},
  alert() {}, confirm: () => false, prompt: () => null,
  atob: (s) => Buffer.from(String(s), 'base64').toString('binary'),
  btoa: (s) => Buffer.from(String(s), 'binary').toString('base64'),
  fetch: () => Promise.reject(new Error('fetch disabled')),
  XMLHttpRequest: function () { this.open = () => {}; this.send = () => {}; this.setRequestHeader = () => {}; this.addEventListener = () => {}; },
  WebSocket: function () {}, Worker: function () {}, Image: function () {},
  MutationObserver: function () { this.observe = () => {}; this.disconnect = () => {}; },
  IntersectionObserver: function () { this.observe = () => {}; this.disconnect = () => {}; },
  ResizeObserver: function () { this.observe = () => {}; this.disconnect = () => {}; },
  CustomEvent: function (t, o) { this.type = t; this.detail = o && o.detail; },
  Event: function (t) { this.type = t; },
  getComputedStyle: () => ({ getPropertyValue: () => '' }),
  matchMedia: () => ({ matches: false, addEventListener() {}, removeEventListener() {}, addListener() {}, removeListener() {} }),
  scroll() {}, scrollTo() {}, innerWidth: 1920, innerHeight: 1080, devicePixelRatio: 1,
  TextEncoder: TextEncoderC, TextDecoder: TextDecoderC, URLSearchParams: URLSearchParamsC, URL: URLC,
  Blob: BlobC, File: class {}, FormData: FormDataC,
  Headers: class { get() { return null; } set() {} has() { return false; } },
  Request: class {}, Response: class {},
  DOMParser: class { parseFromString() { return { querySelector: () => null, querySelectorAll: () => [] }; } },
  AbortController: class { constructor() { this.signal = {}; } abort() {} },
  structuredClone: (x) => JSON.parse(JSON.stringify(x)),
  queueMicrotask: (fn) => Promise.resolve().then(fn),
};
sandbox.window = sandbox; sandbox.self = sandbox; sandbox.globalThis = sandbox;

(async () => {
  try {
    // ---- locate the polyfill (VM) chunk: argv[2] overrides, else scan the homepage
    let polyUrl = process.argv[2] || '';
    if (!polyUrl) {
      const home = await get(HOME + '/', 0, true);
      const m = home.match(/(?:https?:\/\/[\w.-]+)?\/build\/[\w-]+\/assets\/polyfill-[\w-]+\.js/);
      if (!m) finish('MFERR:no polyfill chunk in homepage');
      polyUrl = m[0].startsWith('http') ? m[0] : HOME + m[0];
    }
    const polySrc = await get(polyUrl);

    // ---- resolve the runtime sibling from the import statement and fetch it
    const imp = polySrc.match(/import\{([^}]*)\}from"([^"]*)"/);
    if (!imp) finish('MFERR:no import statement in polyfill chunk');
    const runtimeUrl = new URL(imp[2], polyUrl).href;
    const runtimeSrc = await get(runtimeUrl);

    // ---- generic ESM -> plain-script transform
    const expRt = runtimeSrc.match(/;?export\{([^}]*)\};?/);
    if (!expRt) finish('MFERR:no export in runtime chunk');
    const rtMap = {}; // exported name -> source identifier
    for (const pair of expRt[1].split(',')) {
      const pm = pair.match(/^\s*([$\w]+)(?:\s+as\s+([$\w]+))?\s*$/);
      if (pm) { const srcName = pm[2] || pm[1]; rtMap[srcName] = pm[1]; }
    }
    const runtimeBody = runtimeSrc.replace(expRt[0], ';globalThis.__mfRuntime={' + Object.keys(rtMap).map((k) => JSON.stringify(k) + ':' + rtMap[k]).join(',') + '};');
    // import{src as local, src2 as local2, ...} from "..." -> bind each local from __mfRuntime
    const bindings = imp[1].split(',').map((p) => p.match(/^\s*([$\w]+)(?:\s+as\s+([$\w]+))?\s*$/)).filter(Boolean)
      .map((pm) => 'const ' + (pm[2] || pm[1]) + '=globalThis.__mfRuntime[' + JSON.stringify(pm[1]) + '];').join('');
    if (!bindings) finish('MFERR:unparsed import bindings');
    const expPf = polySrc.match(/;?export\{[^}]*\};?\s*$/) || polySrc.match(/;?export\{[^}]*\};?/);
    const polyBody = polySrc.replace(imp[0], () => '(function(){' + runtimeBody + '})();' + bindings)
      .replace(expPf ? expPf[0] : /;?export\{[^}]*\};?/, ';');

    // ---- run the VM chunk with ES module semantics (strict mode + undefined top-level this)
    vm.createContext(sandbox);
    vm.runInContext(`
      globalThis.__mfDPTargets = [];
      const __origDP = Object.defineProperty;
      Object.defineProperty = function (t, k, d) { try { globalThis.__mfDPTargets.push(t); } catch (e) {} return __origDP.call(Object, t, k, d); };
    `, sandbox);
    try { new vm.Script('"use strict";(function(){\n' + polyBody + '\n}).call(undefined);', { filename: 'polyfill.js' }).runInContext(sandbox); } catch (e) { console.error('body err:', e.message, ((e.stack || '').match(/polyfill\.js:\d+:\d+/g) || []).slice(0, 3).join(' ')); }

    // ---- find the VM registry
    const reg = vm.runInContext(`(function(){
      const seen = new Set();
      for (const t of (globalThis.__mfDPTargets || [])) {
        try { if (t && !seen.has(t)) { seen.add(t); if (typeof t._readKeys === 'function' && typeof t._signRequest === 'function') return t; } } catch (e) {}
      }
      for (const k of Object.getOwnPropertyNames(globalThis)) {
        try { const v = globalThis[k]; if (v && typeof v === 'object' && typeof v._readKeys === 'function' && typeof v._signRequest === 'function') return v; } catch (e) {}
      }
      return null;
    })()`, sandbox, { timeout: 15000 });
    if (!reg) finish('MFERR:VM registry not found');

    // ---- trigger key import; keys arrive via the hooked importKey
    if (typeof reg.init === 'function') { try { await reg.init(); } catch (e) {} }
    let read = null;
    for (let i = 0; i < 3 && !(read && read.ko); i++) {
      try { read = await reg._readKeys(); } catch (e) { read = null; }
      if (!(read && read.ko)) { try { await reg._signRequest({ url: '/api/v2/me', method: 'get', params: {}, headers: {} }, (c) => HOME + ((c && c.url) || '')); } catch (e) {} }
    }
    if (!IMPORTS.length) finish('MFERR:no importKey observed');

    // ---- pick the first raw 32-byte sign + decrypt keys
    let vrf = null, api = null;
    for (const im of IMPORTS) {
      if (im.fmt === 'raw' && /^[0-9a-f]{64}$/.test(im.khex)) {
        if (/HMAC/i.test(im.alg) && im.use === 'sign' && !vrf) vrf = im.khex;
        if (/AES-GCM/i.test(im.alg) && String(im.use).indexOf('decrypt') >= 0 && !api) api = im.khex;
      }
    }
    if (!vrf || !api) finish('MFERR:keys incomplete');

    const prefix = (read && typeof read.ko === 'string' && /^[a-z0-9]{1,8}$/i.test(read.ko)) ? read.ko.toLowerCase() : '';
    finish('MFKEYS:' + JSON.stringify({ vrf: vrf, api: api, prefix: prefix, gen: (read && read.ko) || '' }));
  } catch (e) {
    finish('MFERR:' + String((e && e.message) || e).slice(0, 200));
  }
})();
]]

local function FindPolyfillChunkURL()
	if not HTTP.GET(MODULE.RootURL) then return '' end
	local doc = HTTP.Document.ToString()
	local url = doc:match('(https?://[%w%.%-]+/build/[%w%-]+/assets/polyfill%-[%w%-]+%.js)')
	if not url then
		local rel = doc:match('(/build/[%w%-]+/assets/polyfill%-[%w%-]+%.js)')
		if rel then url = MODULE.RootURL .. rel end
	end
	if not url then return '' end
	return url
end

local function ExtractKeys(poly_url)
	local nodejs = require 'utils.nodejs'
	local out = nodejs.run_script(EXTRACT_JS, poly_url)
	if type(out) ~= 'string' then return false end

	local payload = out:match('MFKEYS:([^\r\n]+)')
	if not payload then
		local emsg = out:match('MFERR:([^\r\n]+)') or out:match('^Error:%s*(.+)')
		if emsg then print('Key extraction failed: ' .. emsg) end
		return false
	end
	local vrf = payload:match('"vrf"%s*:%s*"([%x]+)"')
	local api = payload:match('"api"%s*:%s*"([%x]+)"')
	local prefix = payload:match('"prefix"%s*:%s*"([%w]+)"')
	if not (HexValid(vrf) and HexValid(api)) then return false end
	MODULE.Storage['mf_vrf_key'] = vrf:lower()
	MODULE.Storage['mf_api_key'] = api:lower()
	if TokenValid(prefix) then
		MODULE.Storage['mf_vrf_prefix'] = prefix
	end
	return true
end

local function FetchKeysFromURL()
	local url = MODULE.Storage['mf_keys_url']
	if not url then return false end
	if not HTTP.GET(url) then return false end
	local body = HTTP.Document.ToString()
	local vrf = body:match('vrf_key%s*=%s*([%x]+)')
	local api = body:match('api_key%s*=%s*([%x]+)')
	if not (HexValid(vrf) and HexValid(api)) then return false end
	MODULE.Storage['mf_vrf_key'] = vrf:lower()
	MODULE.Storage['mf_api_key'] = api:lower()
	local prefix = body:match('prefix%s*=%s*([%w]+)')
	if TokenValid(prefix) then
		MODULE.Storage['mf_vrf_prefix'] = prefix
	end
	return true
end

local function LoadKeyOverrides()
	if keys_loaded and not keys_failed then return end
	keys_loaded = true

	local need_extract = false
	local drop_cache = false
	if keys_failed then
		keys_failed = false
		if not reextract_done then
			reextract_done = true
			if not FetchKeysFromURL() then
				need_extract = true
				drop_cache = true
			end
		end
	else
		if not FetchKeysFromURL() and (MODULE.Storage['mf_vrf_key'] == '' or MODULE.Storage['mf_api_key'] == '' or MODULE.Storage['mf_vrf_prefix'] == '') then
			need_extract = true
			drop_cache = true
		end
	end

	if need_extract then
		if ExtractKeys(FindPolyfillChunkURL()) then
			drop_cache = false
		else
			keys_loaded = false
		end
	end
	if drop_cache then
		MODULE.Storage['mf_vrf_key'] = ''
		MODULE.Storage['mf_api_key'] = ''
		MODULE.Storage['mf_vrf_prefix'] = ''
	end
end

local BASE64 = 'ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/'

local DECRYPT_JS = [[
'use strict';
const fs = require('fs');
const crypto = require('crypto');
const zlib = require('zlib');
try {
  const raw = fs.readFileSync(process.argv[2]);
  const d = crypto.createDecipheriv('aes-256-gcm', Buffer.from(process.argv[3], 'hex'), raw.subarray(0, 12));
  d.setAuthTag(raw.subarray(raw.length - 16));
  const dec = Buffer.concat([d.update(raw.subarray(12, raw.length - 16)), d.final()]);
  process.stdout.write(zlib.inflateRawSync(dec));
} catch (e) {
  process.stderr.write(e.message);
  process.exit(1);
}
]]

local function HexToStr(hex)
	return (hex:gsub('..', function(cc)
		return string.char(tonumber(cc, 16))
	end))
end

local function EncodeBase64URL(data)
	if crypto.EncodeBase64URL then
		return crypto.EncodeBase64URL(data)
	end
	return (((data:gsub('.', function(x)
		local r, bits = '', x:byte()
		for i = 8, 1, -1 do
			r = r .. (bits % 2 ^ i - bits % 2 ^ (i - 1) > 0 and '1' or '0')
		end
		return r
	end) .. '0000'):gsub('%d%d%d?%d?%d?%d?', function(x)
		if (#x < 6) then return '' end
		local c = 0
		for i = 1, 6 do
			c = c + (x:sub(i, i) == '1' and 2 ^ (6 - i) or 0)
		end
		return BASE64:sub(c + 1, c + 1)
	end) .. ({ '', '==', '=' })[#data % 3 + 1]):gsub('%+', '-'):gsub('/', '_'):gsub('=+$', ''))
end

local function GenerateVRF(path)
	local key_hex = MODULE.Storage['mf_vrf_key']
	local prefix = MODULE.Storage['mf_vrf_prefix']
	if key_hex == '' or prefix == '' then return nil end
	local segment = ToBase36(math.floor(os.time() / 600))
	local msg = segment .. '\n' .. path
	local mac
	if crypto.HMAC_SHA256 then
		mac = crypto.HMAC_SHA256(msg, crypto.HexToStr(key_hex))
	else
		mac = HexToStr(require 'utils.sha256'.hmac_sha256(HexToStr(key_hex), msg))
	end
	return prefix .. '.' .. segment .. '.' .. EncodeBase64URL(mac:sub(1, 12))
end

local function RequestAPI(path)
	local fullpath = API_PATH .. path
	LoadKeyOverrides()
	local vrf = GenerateVRF(fullpath)
	if not vrf then
		print('MangaFire: API keys extraction failed.')
		return nil
	end
	local u = MODULE.RootURL .. fullpath .. (fullpath:find('?', 1, true) and '&' or '?') .. 'vrf=' .. vrf

	if not HTTP.GET(u) then return nil end

	if HTTP.ResultCode == 403 or HTTP.ResultCode == 401 then
		keys_failed = true
		return nil
	end

	if Trim(HTTP.Headers.Values['x-enc']) ~= '1' then return HTTP.Document.ToString() end

	local api_key_hex = MODULE.Storage['mf_api_key']
	if api_key_hex == '' then
		keys_failed = true
		return nil
	end

	local ok_gz, gzip = pcall(require, 'fmd.gzip')
	if crypto.AESDecryptGCM and ok_gz and gzip and gzip.Inflate then
		local data = HTTP.Document.ToString()
		if data == '' or data:sub(1, 1) == '{' then
			keys_failed = true
			return nil
		end
		local iv = data:sub(1, 12)
		local plain = crypto.AESDecryptGCM(data:sub(13), crypto.HexToStr(api_key_hex), iv)
		if plain == '' then
			keys_failed = true
			return nil
		end
		return gzip.Inflate(plain)
	end

	local bin_path = string.format('lua/utils/npm/mf_enc_%d_%d_%d.bin', os.time(), math.floor(os.clock() * 1000000), math.random(100000, 999999))
	HTTP.Document.SaveToFile(bin_path)
	local out = require 'utils.nodejs'.run_script(DECRYPT_JS, bin_path, api_key_hex)
	os.remove(bin_path)
	if not out or out == '' or out:sub(1, 6) == 'Error:' then
		keys_failed = true
		return nil
	end
	return out
end

local function APIQuery(path)
	local json = RequestAPI(path)
	if not json and keys_failed then
		json = RequestAPI(path)
	end
	if not json then return nil end
	return CreateTXQuery(crypto.HTMLEncode(json))
end

-- Return language names in defined order
local function GetLangList()
	local t = {}
	for _, v in ipairs(Langs) do
		table.insert(t, v[2])
	end
	return t
end

-- Return language key by index
local function FindLanguage(lang)
	return Langs[lang + 1][1]
end

local function BuildChapterQuery(hid, listtype, optlangid, page)
	local params = {}

	table.insert(params, 'language=' .. (optlangid or 'all'))
	table.insert(params, 'order=desc')
	table.insert(params, 'page=' .. page)
	table.insert(params, 'limit=200')
	table.insert(params, 'with_total=1')

	return '/titles/' .. hid .. '/' .. listtype .. '?' .. table.concat(params, '&')
end

----------------------------------------------------------------------------------------------------
-- Event Functions
----------------------------------------------------------------------------------------------------

-- Get the page count of the manga list of the current website.
function GetDirectoryPageNumber()
	local x = APIQuery(DirectoryPagination .. 1 .. '&with_total=1')

	if not x then return net_problem end

	PAGENUMBER = tonumber(x.XPathString('json(*).meta.last_page')) or 1

	return no_error
end

-- Get links and names from the manga list of the current website.
function GetNameAndLink()
	local x = APIQuery(DirectoryPagination .. (URL + 1))

	if not x then return net_problem end

	for v in x.XPath('json(*).data()').Get() do
		LINKS.Add(v.GetProperty('url').ToString())
		NAMES.Add(v.GetProperty('title').ToString())
	end

	return no_error
end

-- Get info and chapter list for the current manga.
function GetInfo()
	local hid = URL:match('%.(%w+)$') or URL:match('/(%w+)%-')
	local x = APIQuery('/titles/' .. hid)

	if not x then return net_problem end

	local info = x.XPath('json(*).data')
	MANGAINFO.Title     = x.XPathString('title', info)
	MANGAINFO.AltTitles = x.XPathStringAll('alt_titles?*', ', ', info)
	MANGAINFO.CoverLink = x.XPathString('poster?large', info)
	MANGAINFO.Authors   = x.XPathStringAll('authors?*?name', ', ', info)
	MANGAINFO.Artists   = x.XPathStringAll('artists?*?name', ', ', info)
	MANGAINFO.Genres    = x.XPathStringAll('(genres?*?name, themes?*?name, demographics?*?name, upper-case(substring(type, 1, 1)) || lower-case(substring(type, 2)))', ', ', info)
	MANGAINFO.Status    = MangaInfoStatusIfPos(x.XPathString('status', info), 'releasing', 'finished', 'on_hiatus', 'discontinued')

	local synopsis = x.XPathString('synopsis_html', info)
	if synopsis ~= '' then
		MANGAINFO.Summary = CreateTXQuery(synopsis).XPathStringAll('//text()', '\r\n')
	end
	local slug = x.XPathString('slug', info)

	MODULE.Storage['chaptertype'] = ({nil, 'official', 'unofficial'})[(MODULE.GetOption('chaptertype') or 0) + 1]
	MODULE.Storage['listtype']    = ({'chapters', 'volumes'})[(MODULE.GetOption('listtype') or 0) + 1]
	local optlang                 = MODULE.GetOption('lang')
	local optlangid               = FindLanguage(optlang)

	::fetch_start::

	local deduplicate  = MODULE.GetOption('deduplicatechapters')
	local chapter_map  = {}
	local chapter_list = {}
	local has_integer  = {}
	local raw_chapters = {}

	local page = 1
	local pages = nil
	while true do
		local x = APIQuery(BuildChapterQuery(hid, MODULE.Storage['listtype'], optlangid, page))

		if not x then return net_problem end

		for v in x.XPath('parse-json(.).data?*').Get() do
			local cid    = v.GetProperty('id').ToString()
			local number = v.GetProperty('number').ToString()
			local name   = v.GetProperty('name').ToString()
			local ctype  = v.GetProperty('type').ToString()
			local lang   = v.GetProperty('language').ToString()

			if optlangid and optlangid ~= lang then
				goto continue
			end

			if MODULE.Storage['chaptertype'] ~= '' and MODULE.Storage['chaptertype'] ~= ctype then
				goto continue
			end

			table.insert(raw_chapters, {
				cid = cid, number = number, name = name,
				ctype = ctype, lang = lang
			})

			::continue::
		end

		if not pages then
			pages = tonumber(x.XPathString('json(*).meta.last_page')) or 1
		end
		if page >= pages then break end
		page = page + 1
	end

	if deduplicate then
		for _, ch in ipairs(raw_chapters) do
			if not ch.number:find('%.') then
				has_integer[ch.number] = true
			end
		end

		for _, ch in ipairs(raw_chapters) do
			local base = ch.number:match('^(%d+)')
			local key = (ch.ctype ~= 'official' and base and has_integer[base]) and base or ch.number
			local current = chapter_map[key]

			if not current then
				chapter_map[key] = ch
				table.insert(chapter_list, key)
			elseif ch.ctype == 'official' and current.ctype ~= 'official' then
				chapter_map[key] = ch
			end
		end

		table.sort(chapter_list, function(a, b)
			local numA = tonumber(a) or 0
			local numB = tonumber(b) or 0
			if numA ~= numB then return numA < numB end
			return a < b
		end)

		for _, key in ipairs(chapter_list) do
			local ch = chapter_map[key]

			local chapter_name = (MODULE.Storage['listtype'] == 'chapters') and 'Ch. ' .. ch.number or 'Vol. ' .. ch.number
			if ch.name ~= '' then
				chapter_name = chapter_name .. ' - ' .. ch.name
			end

			if ch.ctype == 'official' then
				chapter_name = chapter_name .. ' (Official)'
			end

			local lang_suffix = not optlangid and ' [' .. ch.lang .. ']' or ''

			MANGAINFO.ChapterLinks.Add(hid .. '/' .. slug .. '/' .. ch.cid)
			MANGAINFO.ChapterNames.Add(chapter_name .. lang_suffix)
		end
	else
		-- Group by publisher/type (official first, then unofficial), then by chapter number ascending
		table.sort(raw_chapters, function(a, b)
			if a.ctype ~= b.ctype then
				return a.ctype == 'official'
			end
			if a.lang ~= b.lang then
				return a.lang < b.lang
			end
			local numA = tonumber(a.number) or 0
			local numB = tonumber(b.number) or 0
			if numA ~= numB then
				return numA < numB
			end
			return a.cid < b.cid
		end)

		for _, ch in ipairs(raw_chapters) do
			local chapter_name = (MODULE.Storage['listtype'] == 'chapters') and 'Ch. ' .. ch.number or 'Vol. ' .. ch.number
			if ch.name ~= '' then
				chapter_name = chapter_name .. ' - ' .. ch.name
			end

			if ch.ctype == 'official' then
				chapter_name = chapter_name .. ' (Official)'
			end

			local lang_suffix = not optlangid and ' [' .. ch.lang .. ']' or ''

			MANGAINFO.ChapterLinks.Add(hid .. '/' .. slug .. '/' .. ch.cid)
			MANGAINFO.ChapterNames.Add(chapter_name .. lang_suffix)
		end
	end
	if MANGAINFO.ChapterLinks.Count == 0 and MODULE.Storage['listtype'] == 'volumes' then
		MODULE.Storage['listtype'] = 'chapters'
		goto fetch_start
	end

	return no_error
end

-- Get the page count and/or page links for the current chapter.
function GetPageNumber()
	local cid = URL:match('/(%w+)$')
	local x = APIQuery('/' .. MODULE.Storage['listtype'] .. '/' .. cid)

	if not x then return false end

	x.XPathStringAll('json(*).data.pages.items().url', TASK.PageLinks)

	return true
end

-- Prepare the URL, http header and/or http cookies before downloading an image.
function BeforeDownloadImage()
	HTTP.Headers.Values['Referer'] = MaybeFillHost(MODULE.RootURL, TASK.ChapterLinks[TASK.CurrentDownloadChapterPtr])

	return true
end

----------------------------------------------------------------------------------------------------
-- Module Initialization
----------------------------------------------------------------------------------------------------

function Init()
	local m = NewWebsiteModule()
	m.ID                       = '23eb3a472201427e8824ecdd5223bad7'
	m.Name                     = 'MangaFire'
	m.RootURL                  = 'https://mangafire.to'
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
			['lang'] = 'Language:',
			['listtype'] = 'List type:',
			['ltype'] = 'Chapter\nVolume',
			['chaptertype'] = 'Chapter type:',
			['ctype'] = 'All\nOfficial\nUnofficial',
			['deduplicatechapters'] = 'Deduplicate chapters (prefer official)'
		},
		['id_ID'] = {
			['lang'] = 'Bahasa:',
			['listtype'] = 'Tipe daftar:',
			['ltype'] = 'Bab\nJilid',
			['chaptertype'] = 'Tipe bab:',
			['ctype'] = 'Semua\nResmi\nTidak resmi',
			['deduplicatechapters'] = 'Hapus bab ganda (utamakan bab resmi)'
		}
	}
	local lang = translations[slang] or translations.en
	local items = table.concat(GetLangList(), '\r\n')
	m.AddOptionComboBox('lang', lang.lang, items, 1)
	m.AddOptionComboBox('listtype', lang.listtype, lang.ltype, 0)
	m.AddOptionComboBox('chaptertype', lang.chaptertype, lang.ctype, 0)
	m.AddOptionCheckBox('deduplicatechapters', lang.deduplicatechapters, false)
end
