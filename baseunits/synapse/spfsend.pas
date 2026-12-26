{==============================================================================|
| Project : Ararat Synapse                                       | 001.000.000 |
|==============================================================================|
| Content: SPF (Sender Policy Framework) record lookup and verification        |
|==============================================================================|
| Copyright (c) 2026, contributed to Synapse project                           |
| All rights reserved.                                                         |
|                                                                              |
| Redistribution and use in source and binary forms, with or without           |
| modification, are permitted provided that the following conditions are met:   |
|                                                                              |
| Redistributions of source code must retain the above copyright notice, this  |
| list of conditions and the following disclaimer.                             |
|                                                                              |
| Redistributions in binary form must reproduce the above copyright notice,    |
| this list of conditions and the following disclaimer in the documentation    |
| and/or other materials provided with the distribution.                       |
|                                                                              |
| THIS SOFTWARE IS PROVIDED BY THE COPYRIGHT HOLDERS AND CONTRIBUTORS "AS IS"  |
| AND ANY EXPRESS OR IMPLIED WARRANTIES, INCLUDING, BUT NOT LIMITED TO, THE    |
| IMPLIED WARRANTIES OF MERCHANTABILITY AND FITNESS FOR A PARTICULAR PURPOSE   |
| ARE DISCLAIMED. IN NO EVENT SHALL THE REGENTS OR CONTRIBUTORS BE LIABLE FOR  |
| ANY DIRECT, INDIRECT, INCIDENTAL, SPECIAL, EXEMPLARY, OR CONSEQUENTIAL      |
| DAMAGES (INCLUDING, BUT NOT LIMITED TO, PROCUREMENT OF SUBSTITUTE GOODS OR  |
| SERVICES; LOSS OF USE, DATA, OR PROFITS; OR BUSINESS INTERRUPTION) HOWEVER  |
| CAUSED AND ON ANY THEORY OF LIABILITY, WHETHER IN CONTRACT, STRICT          |
| LIABILITY, OR TORT (INCLUDING NEGLIGENCE OR OTHERWISE) ARISING IN ANY WAY   |
| OUT OF THE USE OF THIS SOFTWARE, EVEN IF ADVISED OF THE POSSIBILITY OF SUCH |
| DAMAGE.                                                                      |
|==============================================================================|
| The Initial Developer of the Original Code is Lukas Gebauer (Czech Republic).|
| Portions created by Lukas Gebauer are Copyright (c) 2026.                    |
| All Rights Reserved.                                                         |
|==============================================================================|
| Contributor(s):                                                              |
|   Claude (Anthropic) - AI-assisted implementation                            |
|==============================================================================|
| Used RFC: RFC-7208                                                           |
|==============================================================================}

{: @abstract(SPF record lookup and verification of client IP address)

Retrieves SPF record of a domain (TXT record, RFC 7208) and evaluates it
against a client IP address (IPv4 or IPv6). Supported mechanisms: all, include,
a, mx, ptr, ip4, ip6, exists and modifier redirect. Macros (s, l, o, d, i, v, h
letters in percent-brace form) are supported too. Modifier "exp" is parsed but ignored.

DNS limits from RFC 7208 are enforced (max. 10 DNS-querying terms, max. 10 MX
or PTR names per term, max. 2 void lookups).

Simplest use:
  @longcode(#
  if CheckSPF('', '203.0.113.5', 'example.com') = spfPass then ...
  #)

Detailed use:
  @longcode(#
  spf := TSPFSend.Create;
  try
    spf.TargetHost := '192.168.1.1';  // DNS server, empty = system DNS
    r := spf.Check('203.0.113.5', 'user@example.com');
    Writeln(SPFResultToStr(r), ' ', spf.SPFRecord, ' ', spf.MatchedTerm);
  finally
    spf.Free;
  end;
  #)
}

{$IFDEF FPC}
  {$MODE DELPHI}
{$ENDIF}
{$Q-}
{$H+}

{$IFDEF UNICODE}
  {$WARN IMPLICIT_STRING_CAST OFF}
  {$WARN IMPLICIT_STRING_CAST_LOSS OFF}
{$ENDIF}

unit spfsend;

interface

uses
  SysUtils, Classes,
  blcksock, synautil, synaip, synamisc, dnssend;

const
  {:Max. count of terms causing DNS query (include, a, mx, ptr, exists, redirect).}
  cSPFMaxLookups = 10;
  {:Max. count of DNS queries with empty answer.}
  cSPFMaxVoidLookups = 2;
  {:Max. count of names processed from one MX or PTR answer.}
  cSPFMaxNames = 10;

type
  {:Result of SPF evaluation (names correspond with RFC 7208 section 2.6).}
  TSPFResult = (
    spfNone,       // domain has no SPF record
    spfNeutral,    // "?"  - no statement about the IP
    spfPass,       // "+"  - IP is authorized
    spfFail,       // "-"  - IP is NOT authorized
    spfSoftFail,   // "~"  - IP probably is not authorized
    spfTempError,  // temporary (DNS) error
    spfPermError   // invalid SPF record or limits exceeded
    );

  {:Binary form of IP address. IPv4 (and IPv4-mapped IPv6) uses Bytes[0..3].}
  TSPFAddr = record
    IsV6: Boolean;
    Bytes: array[0..15] of Byte;
  end;

  {:Status of one DNS lookup.}
  TSPFDnsStatus = (dsOK, dsEmpty, dsTemp);

  {:@abstract(SPF verification)
   Note: DNS server is specified by @link(TSynaClient.TargetHost). If it is
   empty, then the first system DNS server is used.}
  TSPFSend = class(TSynaClient)
  private
    FClientIP: TSPFAddr;
    FClientIPStr: AnsiString;
    FSender: AnsiString;
    FHelo: AnsiString;
    FLookups: Integer;
    FVoids: Integer;
    FMaxLookups: Integer;
    FMaxVoids: Integer;
    FTrace: TStringList;
    FSPFRecord: AnsiString;
    FMatchedTerm: AnsiString;
    procedure AddTrace(Depth: Integer; const Msg: AnsiString);
    function Resolve(const Name: AnsiString; QType: Integer;
      const Reply: TStrings): TSPFDnsStatus;
    function VoidExceeded: Boolean;
    function FetchRecord(const Domain: AnsiString;
      var Rec: AnsiString): TSPFResult;
    function MacroValue(Letter: AnsiChar; const Domain: AnsiString;
      var Err: Boolean): AnsiString;
    function ExpandMacros(const Spec, Domain: AnsiString;
      var Err: Boolean): AnsiString;
    function MatchHost(const Host: AnsiString; C4, C6: Integer;
      CountVoid: Boolean; var Matched: Boolean): TSPFResult;
    function EvalTerm(const Domain, Term: AnsiString; var Qual: TSPFResult;
      var Matched: Boolean; Depth: Integer): TSPFResult;
    function Evaluate(const Domain: AnsiString; Depth: Integer): TSPFResult;
  protected
    {:Sends one DNS query. Returns @false on communication error, otherwise
     RCode contains DNS result code (0 = OK, 3 = NXDOMAIN). Override this
     method if you want to use own resolver, cache or testing data.}
    function DoQuery(const Name: AnsiString; QType: Integer;
      const Reply: TStrings; var RCode: Integer): Boolean; virtual;
  public
    constructor Create;
    destructor Destroy; override;

    {:Gets SPF record of @link(Domain). Result @link(spfPass) means "record
     found and returned in SPFRecord". Other values: spfNone (no record or no
     such domain), spfPermError (more than one SPF record), spfTempError (DNS
     failure).}
    function GetRecord(const Domain: AnsiString;
      var SPFRecord: AnsiString): TSPFResult;

    {:Checks if @link(IP) is authorized to send mail for @link(Domain).
     "Domain" may be plain domain name ('example.com') or full sender address
     ('user@example.com'); sender address is used for macros only.}
    function Check(const IP, Domain: AnsiString): TSPFResult;
  published
    {:Domain used for the HELO macro (h). If empty, domain from Check is used.}
    property HeloDomain: AnsiString read FHelo write FHelo;
    {:Limit of DNS-querying terms (default 10, see RFC 7208 section 4.6.4).}
    property MaxLookups: Integer read FMaxLookups write FMaxLookups;
    {:Limit of void lookups (default 2).}
    property MaxVoidLookups: Integer read FMaxVoids write FMaxVoids;
    {:SPF record of the checked domain (after Check or GetRecord).}
    property SPFRecord: AnsiString read FSPFRecord;
    {:Term which decided the result, e.g. '+ip4:203.0.113.0/24' (after Check).}
    property MatchedTerm: AnsiString read FMatchedTerm;
    {:Human readable log of last evaluation (included domains are indented).}
    property Trace: TStringList read FTrace;
  end;

{:Returns textual form of result as used in Received-SPF header:
 none, neutral, pass, fail, softfail, temperror, permerror.}
function SPFResultToStr(Value: TSPFResult): AnsiString;

{:Gets SPF record of domain. DNSHost can be empty (system DNS).
 Returns @true if the record was found.}
function GetSPFRecord(const DNSHost, Domain: AnsiString;
  var SPFRecord: AnsiString): Boolean;

{:Checks if IP is authorized to send mail for domain. DNSHost can be empty.}
function CheckSPF(const DNSHost, IP, Domain: AnsiString): TSPFResult;

implementation

{==============================================================================}
{ helpers }

function IsDigits(const S: AnsiString): Boolean;
var
  n: Integer;
begin
  Result := S <> '';
  for n := 1 to Length(S) do
    if not (S[n] in ['0'..'9']) then
    begin
      Result := False;
      Exit;
    end;
end;

function ParseIPv4(const S: AnsiString; var Addr: TSPFAddr): Boolean;
var
  v: Cardinal;
begin
  Result := IsIP(S);
  if Result then
  begin
    v := Cardinal(StrToIp(S)); // StrToIp returns signed value for first octet >= 128
    Addr.Bytes[0] := v shr 24;
    Addr.Bytes[1] := (v shr 16) and $FF;
    Addr.Bytes[2] := (v shr 8) and $FF;
    Addr.Bytes[3] := v and $FF;
  end;
end;

{ Parses IPv4 or IPv6. IPv4-mapped IPv6 (::ffff:a.b.c.d) is converted to IPv4. }
function ParseIP(const S: AnsiString; var Addr: TSPFAddr): Boolean;
var
  b6: TIp6Bytes;
  n: Integer;
  mapped: Boolean;
begin
  Result := False;
  FillChar(Addr, SizeOf(Addr), 0);
  if Pos(':', S) = 0 then
    Result := ParseIPv4(S, Addr)
  else
    if IsIP6(S) then
    begin
      b6 := StrToIp6(S);
      mapped := (b6[10] = $FF) and (b6[11] = $FF);
      for n := 0 to 9 do
        if b6[n] <> 0 then
          mapped := False;
      if mapped then
        for n := 0 to 3 do
          Addr.Bytes[n] := b6[12 + n]
      else
      begin
        Addr.IsV6 := True;
        for n := 0 to 15 do
          Addr.Bytes[n] := b6[n];
      end;
      Result := True;
    end;
end;

function AddrMatches(const Client, Net: TSPFAddr; Prefix: Integer): Boolean;
var
  full, rem, n: Integer;
  mask: Byte;
begin
  Result := False;
  if Client.IsV6 <> Net.IsV6 then
    Exit;
  full := Prefix div 8;
  rem := Prefix mod 8;
  for n := 0 to full - 1 do
    if Client.Bytes[n] <> Net.Bytes[n] then
      Exit;
  if rem > 0 then
  begin
    mask := ($FF shl (8 - rem)) and $FF;
    if (Client.Bytes[full] and mask) <> (Net.Bytes[full] and mask) then
      Exit;
  end;
  Result := True;
end;

procedure SplitTerms(const S: AnsiString; Terms: TStrings);
var
  n: Integer;
  cur: AnsiString;
begin
  cur := '';
  for n := 1 to Length(S) do
    if S[n] in [' ', #9] then
    begin
      if cur <> '' then
        Terms.Add(cur);
      cur := '';
    end
    else
      cur := cur + S[n];
  if cur <> '' then
    Terms.Add(cur);
end;

{ Modifier = name "=" value, where name = ALPHA *( ALPHA / DIGIT / "-" / "_" / "." ) }
function IsModifier(const Term: AnsiString; var Name, Value: AnsiString): Boolean;
var
  p, n: Integer;
begin
  Result := False;
  p := Pos('=', Term);
  if p < 2 then
    Exit;
  Name := LowerCase(Copy(Term, 1, p - 1));
  Value := Copy(Term, p + 1, MaxInt);
  if not (Name[1] in ['a'..'z']) then
    Exit;
  for n := 2 to Length(Name) do
    if not (Name[n] in ['a'..'z', '0'..'9', '-', '_', '.']) then
      Exit;
  Result := True;
end;

function IsSPFRecord(const S: AnsiString): Boolean;
begin
  Result := (LowerCase(Copy(S, 1, 6)) = 'v=spf1') and
    ((Length(S) = 6) or (S[7] in [' ', #9]));
end;

function CleanDomain(const S: AnsiString): AnsiString;
begin
  Result := LowerCase(Trim(S));
  while (Result <> '') and (Result[Length(Result)] = '.') do
    Delete(Result, Length(Result), 1);
end;

{ Splits "domain-spec [ "/" ip4-cidr ] [ "//" ip6-cidr ]". Slash inside of
  macro braces is not a separator. }
function SplitCidr(const S: AnsiString; var Dom: AnsiString;
  var C4, C6: Integer): Boolean;
var
  p, i, depth: Integer;
  rest, v4, v6: AnsiString;
begin
  Result := False;
  C4 := 32;
  C6 := 128;
  p := 0;
  depth := 0;
  for i := 1 to Length(S) do
  begin
    if S[i] = '{' then
      Inc(depth)
    else
      if S[i] = '}' then
        Dec(depth)
      else
        if (S[i] = '/') and (depth = 0) then
        begin
          p := i;
          Break;
        end;
  end;
  if p = 0 then
  begin
    Dom := S;
    Result := True;
    Exit;
  end;
  Dom := Copy(S, 1, p - 1);
  rest := Copy(S, p + 1, MaxInt);
  v4 := '';
  v6 := '';
  if Copy(rest, 1, 1) = '/' then
    v6 := Copy(rest, 2, MaxInt)
  else
  begin
    p := Pos('//', rest);
    if p > 0 then
    begin
      v4 := Copy(rest, 1, p - 1);
      v6 := Copy(rest, p + 2, MaxInt);
    end
    else
      v4 := rest;
  end;
  if (v4 = '') and (v6 = '') then // lone "/" without length
    Exit;
  if v4 <> '' then
  begin
    if (Length(v4) > 2) or not IsDigits(v4) then
      Exit;
    C4 := StrToInt(v4);
    if C4 > 32 then
      Exit;
  end;
  if v6 <> '' then
  begin
    if (Length(v6) > 3) or not IsDigits(v6) then
      Exit;
    C6 := StrToInt(v6);
    if C6 > 128 then
      Exit;
  end;
  Result := True;
end;

function UrlEscape(const S: AnsiString): AnsiString;
var
  n: Integer;
begin
  Result := '';
  for n := 1 to Length(S) do
    if S[n] in ['A'..'Z', 'a'..'z', '0'..'9', '-', '.', '_', '~'] then
      Result := Result + S[n]
    else
      Result := Result + '%' + IntToHex(Ord(S[n]), 2);
end;

function SPFResultToStr(Value: TSPFResult): AnsiString;
begin
  case Value of
    spfNone:      Result := 'none';
    spfNeutral:   Result := 'neutral';
    spfPass:      Result := 'pass';
    spfFail:      Result := 'fail';
    spfSoftFail:  Result := 'softfail';
    spfTempError: Result := 'temperror';
  else
    Result := 'permerror';
  end;
end;

{==============================================================================}

constructor TSPFSend.Create;
begin
  inherited Create;
  FTimeout := 5000;
  FTargetHost := '';
  FMaxLookups := cSPFMaxLookups;
  FMaxVoids := cSPFMaxVoidLookups;
  FTrace := TStringList.Create;
end;

destructor TSPFSend.Destroy;
begin
  FTrace.Free;
  inherited Destroy;
end;

procedure TSPFSend.AddTrace(Depth: Integer; const Msg: AnsiString);
begin
  FTrace.Add(StringOfChar(' ', Depth * 2) + Msg);
end;

function TSPFSend.DoQuery(const Name: AnsiString; QType: Integer;
  const Reply: TStrings; var RCode: Integer): Boolean;
var
  DNS: TDNSSend;
  host: string;
begin
  Result := False;
  RCode := 2;
  host := FTargetHost;
  if host = '' then
  begin
    host := GetDNS;
    host := Trim(Copy(host, 1, Pos(',', host + ',') - 1));
    FTargetHost := host;
  end;
  if host = '' then
    Exit;
  DNS := TDNSSend.Create;
  try
    DNS.TargetHost := host;
    DNS.Timeout := FTimeout;
    Result := DNS.DNSQuery(Name, QType, Reply);
    if Result and DNS.Truncated then
    begin
      DNS.UseTCP := True;
      Result := DNS.DNSQuery(Name, QType, Reply);
    end;
    RCode := DNS.RCode;
  finally
    DNS.Free;
  end;
end;

function TSPFSend.Resolve(const Name: AnsiString; QType: Integer;
  const Reply: TStrings): TSPFDnsStatus;
var
  rc: Integer;
begin
  Result := dsTemp;
  Reply.Clear;
  rc := 2;
  if DoQuery(CleanDomain(Name), QType, Reply, rc) then
    if (rc = 0) or (rc = 3) then // NOERROR or NXDOMAIN
    begin
      if Reply.Count > 0 then
        Result := dsOK
      else
        Result := dsEmpty;
    end;
end;

function TSPFSend.VoidExceeded: Boolean;
begin
  Inc(FVoids);
  Result := FVoids > FMaxVoids;
end;

{ Result spfPass = exactly one record found }
function TSPFSend.FetchRecord(const Domain: AnsiString;
  var Rec: AnsiString): TSPFResult;
var
  t: TStringList;
  n, cnt: Integer;
begin
  Rec := '';
  t := TStringList.Create;
  try
    case Resolve(Domain, QTYPE_TXT, t) of
      dsTemp:
        Result := spfTempError;
      dsEmpty:
        Result := spfNone;
    else
      begin
        cnt := 0;
        for n := 0 to t.Count - 1 do
          if IsSPFRecord(t[n]) then
          begin
            Inc(cnt);
            Rec := Trim(t[n]);
          end;
        if cnt = 0 then
          Result := spfNone
        else
          if cnt > 1 then
          begin
            Rec := '';
            Result := spfPermError;
          end
          else
            Result := spfPass;
      end;
    end;
  finally
    t.Free;
  end;
end;

function TSPFSend.GetRecord(const Domain: AnsiString;
  var SPFRecord: AnsiString): TSPFResult;
begin
  FTrace.Clear;
  Result := FetchRecord(CleanDomain(Domain), SPFRecord);
  FSPFRecord := SPFRecord;
end;

{==============================================================================}
{ macros, RFC 7208 section 7 }

function TSPFSend.MacroValue(Letter: AnsiChar; const Domain: AnsiString;
  var Err: Boolean): AnsiString;
var
  p, n: Integer;
begin
  Result := '';
  p := Pos('@', FSender);
  case Letter of
    's': Result := FSender;
    'l':
      begin
        Result := Copy(FSender, 1, p - 1);
        if Result = '' then
          Result := 'postmaster';
      end;
    'o': Result := Copy(FSender, p + 1, MaxInt);
    'd': Result := Domain;
    'i':
      if FClientIP.IsV6 then
      begin
        for n := 0 to 15 do
        begin
          if Result <> '' then
            Result := Result + '.';
          Result := Result + LowerCase(IntToHex(FClientIP.Bytes[n] shr 4, 1)) +
            '.' + LowerCase(IntToHex(FClientIP.Bytes[n] and $F, 1));
        end;
      end
      else
        Result := IntToStr(FClientIP.Bytes[0]) + '.' +
          IntToStr(FClientIP.Bytes[1]) + '.' + IntToStr(FClientIP.Bytes[2]) +
          '.' + IntToStr(FClientIP.Bytes[3]);
    'p': Result := 'unknown'; // %{p} is discouraged, no reverse lookup here
    'v':
      if FClientIP.IsV6 then
        Result := 'ip6'
      else
        Result := 'in-addr';
    'h': Result := FHelo;
  else
    Err := True; // c, r, t are allowed in "exp" only
  end;
end;

function TSPFSend.ExpandMacros(const Spec, Domain: AnsiString;
  var Err: Boolean): AnsiString;
var
  i, p, k, keep, n: Integer;
  body, delims, val, joined: AnsiString;
  letter: AnsiChar;
  upper, rev, hasKeep: Boolean;
  parts: TStringList;
  cur: AnsiString;
begin
  Result := '';
  i := 1;
  while i <= Length(Spec) do
  begin
    if Spec[i] <> '%' then
    begin
      Result := Result + Spec[i];
      Inc(i);
      Continue;
    end;
    Inc(i);
    if i > Length(Spec) then
    begin
      Err := True;
      Exit;
    end;
    case Spec[i] of
      '%': begin Result := Result + '%'; Inc(i); end;
      '_': begin Result := Result + ' '; Inc(i); end;
      '-': begin Result := Result + '%20'; Inc(i); end;
      '{':
        begin
          p := Pos('}', Copy(Spec, i, MaxInt));
          if p < 3 then
          begin
            Err := True;
            Exit;
          end;
          body := Copy(Spec, i + 1, p - 2);
          Inc(i, p);
          letter := body[1];
          upper := letter in ['A'..'Z'];
          if upper then
            letter := Chr(Ord(letter) + 32);
          k := 2;
          keep := 0;
          while (k <= Length(body)) and (body[k] in ['0'..'9']) do
          begin
            keep := keep * 10 + Ord(body[k]) - 48;
            if keep > 255 then
            begin
              Err := True;
              Exit;
            end;
            Inc(k);
          end;
          hasKeep := k > 2;
          rev := False;
          if (k <= Length(body)) and (body[k] in ['r', 'R']) then
          begin
            rev := True;
            Inc(k);
          end;
          delims := Copy(body, k, MaxInt);
          if delims = '' then
            delims := '.';
          for n := 1 to Length(delims) do
            if not (delims[n] in ['.', '-', '+', ',', '/', '_', '=']) then
            begin
              Err := True;
              Exit;
            end;
          val := MacroValue(letter, Domain, Err);
          if Err then
            Exit;
          parts := TStringList.Create;
          try
            cur := '';
            for n := 1 to Length(val) do
              if Pos(val[n], delims) > 0 then
              begin
                parts.Add(cur);
                cur := '';
              end
              else
                cur := cur + val[n];
            parts.Add(cur);
            if rev then
              for n := 0 to (parts.Count div 2) - 1 do
                parts.Exchange(n, parts.Count - 1 - n);
            if hasKeep then
            begin
              if keep = 0 then
              begin
                Err := True;
                Exit;
              end;
              while parts.Count > keep do
                parts.Delete(0);
            end;
            joined := '';
            for n := 0 to parts.Count - 1 do
            begin
              if n > 0 then
                joined := joined + '.';
              joined := joined + parts[n];
            end;
          finally
            parts.Free;
          end;
          if upper then
            joined := UrlEscape(joined);
          Result := Result + joined;
        end;
    else
      Err := True;
      Exit;
    end;
  end;
end;

{==============================================================================}
{ evaluation, RFC 7208 section 4 and 5 }

{ Looks up A/AAAA (by client IP family) of Host and compares addresses. }
function TSPFSend.MatchHost(const Host: AnsiString; C4, C6: Integer;
  CountVoid: Boolean; var Matched: Boolean): TSPFResult;
var
  t: TStringList;
  qt, prefix, n: Integer;
  a: TSPFAddr;
begin
  Result := spfNone;
  Matched := False;
  if FClientIP.IsV6 then
  begin
    qt := QTYPE_AAAA;
    prefix := C6;
  end
  else
  begin
    qt := QTYPE_A;
    prefix := C4;
  end;
  t := TStringList.Create;
  try
    case Resolve(Host, qt, t) of
      dsTemp:
        Result := spfTempError;
      dsEmpty:
        if CountVoid and VoidExceeded then
          Result := spfPermError;
      dsOK:
        for n := 0 to t.Count - 1 do
          if ParseIP(t[n], a) and AddrMatches(FClientIP, a, prefix) then
          begin
            Matched := True;
            Break;
          end;
    end;
  finally
    t.Free;
  end;
end;

{ Evaluates one directive. Result is spfNone when evaluation went well,
  otherwise spfTempError or spfPermError. Matched tells if the term matched,
  Qual contains result for the match. }
function TSPFSend.EvalTerm(const Domain, Term: AnsiString;
  var Qual: TSPFResult; var Matched: Boolean; Depth: Integer): TSPFResult;
var
  s, mech, tail, spec, target, dom, s2: AnsiString;
  p, c4, c6, prefix, n, maxp: Integer;
  hasArg, err: Boolean;
  t: TStringList;
  a: TSPFAddr;
  r: TSPFResult;
  m: Boolean;
begin
  Result := spfNone;
  Matched := False;
  Qual := spfPass;
  s := Term;
  case s[1] of
    '+': Qual := spfPass;
    '-': Qual := spfFail;
    '~': Qual := spfSoftFail;
    '?': Qual := spfNeutral;
  end;
  if s[1] in ['+', '-', '~', '?'] then
    Delete(s, 1, 1);

  p := 1;
  while (p <= Length(s)) and not (s[p] in [':', '/']) do
    Inc(p);
  mech := LowerCase(Copy(s, 1, p - 1));
  tail := Copy(s, p, MaxInt);
  hasArg := Copy(tail, 1, 1) = ':';
  if hasArg then
    spec := Copy(tail, 2, MaxInt)
  else
    spec := tail; // empty, or "/cidr" for a and mx

  if mech = 'all' then
  begin
    if tail <> '' then
      Result := spfPermError
    else
      Matched := True;
    Exit;
  end;

  if (mech = 'ip4') or (mech = 'ip6') then
  begin
    if (not hasArg) or (spec = '') then
    begin
      Result := spfPermError;
      Exit;
    end;
    if mech = 'ip4' then
      maxp := 32
    else
      maxp := 128;
    prefix := maxp;
    p := Pos('/', spec);
    if p > 0 then
    begin
      s2 := Copy(spec, p + 1, MaxInt);
      spec := Copy(spec, 1, p - 1);
      if (Length(s2) > 3) or not IsDigits(s2) then
      begin
        Result := spfPermError;
        Exit;
      end;
      prefix := StrToInt(s2);
    end;
    if (prefix > maxp) or not ParseIP(spec, a) or
      (a.IsV6 <> (mech = 'ip6')) then
    begin
      Result := spfPermError;
      Exit;
    end;
    Matched := AddrMatches(FClientIP, a, prefix);
    Exit;
  end;

  if (mech = 'a') or (mech = 'mx') or (mech = 'ptr') or
    (mech = 'include') or (mech = 'exists') then
  begin
    if ((mech = 'include') or (mech = 'exists')) and ((not hasArg) or (spec = '')) then
    begin
      Result := spfPermError;
      Exit;
    end;
    Inc(FLookups);
    if FLookups > FMaxLookups then
    begin
      AddTrace(Depth, '  too many DNS lookups');
      Result := spfPermError;
      Exit;
    end;
    c4 := 32;
    c6 := 128;
    dom := spec;
    if (mech = 'a') or (mech = 'mx') then
    begin
      if not SplitCidr(spec, dom, c4, c6) or (hasArg and (dom = '')) then
      begin
        Result := spfPermError;
        Exit;
      end;
    end
    else
      if mech = 'ptr' then
        if hasArg and (spec = '') then
        begin
          Result := spfPermError;
          Exit;
        end;
    if dom = '' then
      target := Domain
    else
    begin
      err := False;
      target := CleanDomain(ExpandMacros(dom, Domain, err));
      if err or (target = '') then
      begin
        Result := spfPermError;
        Exit;
      end;
    end;

    if mech = 'a' then
    begin
      Result := MatchHost(target, c4, c6, True, Matched);
      Exit;
    end;

    if mech = 'mx' then
    begin
      t := TStringList.Create;
      try
        case Resolve(target, QTYPE_MX, t) of
          dsTemp:
            Result := spfTempError;
          dsEmpty:
            if VoidExceeded then
              Result := spfPermError;
          dsOK:
            if t.Count > cSPFMaxNames then
              Result := spfPermError
            else
              for n := 0 to t.Count - 1 do
              begin
                s2 := Copy(t[n], Pos(',', t[n]) + 1, MaxInt);
                if CleanDomain(s2) = '' then // null MX
                  Continue;
                r := MatchHost(s2, c4, c6, True, m);
                if r <> spfNone then
                begin
                  Result := r;
                  Break;
                end;
                if m then
                begin
                  Matched := True;
                  Break;
                end;
              end;
        end;
      finally
        t.Free;
      end;
      Exit;
    end;

    if mech = 'ptr' then
    begin
      t := TStringList.Create;
      try
        // TDNSSend turns IP address into reverse form itself
        if Resolve(FClientIPStr, QTYPE_PTR, t) = dsOK then
          for n := 0 to t.Count - 1 do
          begin
            if n >= cSPFMaxNames then
              Break;
            s2 := CleanDomain(t[n]);
            // validated name must be target or its subdomain
            if (s2 <> target) and
              not ((Length(s2) > Length(target)) and
              (Copy(s2, Length(s2) - Length(target), MaxInt) = '.' + target)) then
              Continue;
            // forward-confirm; errors are ignored (RFC 7208 5.5)
            if (MatchHost(s2, 32, 128, False, m) = spfNone) and m then
            begin
              Matched := True;
              Break;
            end;
          end;
      finally
        t.Free;
      end;
      Exit;
    end;

    if mech = 'exists' then
    begin
      t := TStringList.Create;
      try
        // always A query, even for IPv6 client
        case Resolve(target, QTYPE_A, t) of
          dsTemp:
            Result := spfTempError;
          dsEmpty:
            if VoidExceeded then
              Result := spfPermError;
          dsOK:
            Matched := True;
        end;
      finally
        t.Free;
      end;
      Exit;
    end;

    // include
    AddTrace(Depth, '  include ' + target);
    r := Evaluate(target, Depth + 1);
    case r of
      spfPass:
        Matched := True;
      spfFail, spfSoftFail, spfNeutral:
        ;
      spfNone:
        Result := spfPermError; // included domain without SPF record
    else
      Result := r;
    end;
    Exit;
  end;

  Result := spfPermError; // unknown mechanism
end;

function TSPFSend.Evaluate(const Domain: AnsiString; Depth: Integer): TSPFResult;
var
  rec, name, value, redir, expanded: AnsiString;
  terms: TStringList;
  n: Integer;
  qual, r: TSPFResult;
  matched, err: Boolean;
begin
  Result := FetchRecord(Domain, rec);
  if Depth = 0 then
    FSPFRecord := rec;
  if Result <> spfPass then
  begin
    AddTrace(Depth, Domain + ': ' + SPFResultToStr(Result) + ' (no usable SPF record)');
    Exit;
  end;
  AddTrace(Depth, Domain + ': ' + rec);

  redir := '';
  terms := TStringList.Create;
  try
    SplitTerms(rec, terms);
    for n := 1 to terms.Count - 1 do // terms[0] is "v=spf1"
    begin
      if IsModifier(terms[n], name, value) then
      begin
        if (name = 'redirect') or (name = 'exp') then
        begin
          // each of them may appear once only
          if (name = 'redirect') and (redir <> '') then
          begin
            Result := spfPermError;
            Exit;
          end;
          if name = 'redirect' then
          begin
            redir := value;
            if redir = '' then
            begin
              Result := spfPermError;
              Exit;
            end;
          end;
        end;
        Continue; // unknown modifiers are ignored
      end;

      r := EvalTerm(Domain, terms[n], qual, matched, Depth);
      if r <> spfNone then
      begin
        AddTrace(Depth, '  ' + terms[n] + ' => ' + SPFResultToStr(r));
        Result := r;
        Exit;
      end;
      if matched then
      begin
        AddTrace(Depth, '  ' + terms[n] + ' => match');
        if Depth = 0 then
          FMatchedTerm := terms[n];
        Result := qual;
        Exit;
      end;
      AddTrace(Depth, '  ' + terms[n] + ' => no match');
    end;
  finally
    terms.Free;
  end;

  if redir <> '' then
  begin
    Inc(FLookups);
    if FLookups > FMaxLookups then
    begin
      Result := spfPermError;
      Exit;
    end;
    err := False;
    expanded := CleanDomain(ExpandMacros(redir, Domain, err));
    if err or (expanded = '') then
    begin
      Result := spfPermError;
      Exit;
    end;
    AddTrace(Depth, '  redirect ' + expanded);
    Result := Evaluate(expanded, Depth);
    if Result = spfNone then
      Result := spfPermError; // redirect target must have SPF record
    Exit;
  end;
  if Depth = 0 then
    FMatchedTerm := '';
  Result := spfNeutral;
end;

function TSPFSend.Check(const IP, Domain: AnsiString): TSPFResult;
var
  d, snd, local: AnsiString;
  p: Integer;
begin
  FTrace.Clear;
  FLookups := 0;
  FVoids := 0;
  FSPFRecord := '';
  FMatchedTerm := '';
  Result := spfPermError;

  FClientIPStr := Trim(IP);
  if not ParseIP(FClientIPStr, FClientIP) then
  begin
    AddTrace(0, 'invalid IP address: ' + FClientIPStr);
    Exit;
  end;
  if not FClientIP.IsV6 then // normalize (also IPv4-mapped IPv6)
    FClientIPStr := IntToStr(FClientIP.Bytes[0]) + '.' +
      IntToStr(FClientIP.Bytes[1]) + '.' + IntToStr(FClientIP.Bytes[2]) + '.' +
      IntToStr(FClientIP.Bytes[3]);

  snd := Trim(Domain);
  p := Pos('@', snd);
  if p > 0 then
  begin
    local := Copy(snd, 1, p - 1);
    d := CleanDomain(Copy(snd, p + 1, MaxInt));
  end
  else
  begin
    local := 'postmaster';
    d := CleanDomain(snd);
  end;
  if local = '' then
    local := 'postmaster';
  if d = '' then
  begin
    Result := spfNone;
    Exit;
  end;
  FSender := local + '@' + d;
  if FHelo = '' then
    FHelo := d;

  Result := Evaluate(d, 0);
end;

{==============================================================================}

function GetSPFRecord(const DNSHost, Domain: AnsiString;
  var SPFRecord: AnsiString): Boolean;
var
  spf: TSPFSend;
begin
  spf := TSPFSend.Create;
  try
    spf.TargetHost := DNSHost;
    Result := spf.GetRecord(Domain, SPFRecord) = spfPass;
  finally
    spf.Free;
  end;
end;

function CheckSPF(const DNSHost, IP, Domain: AnsiString): TSPFResult;
var
  spf: TSPFSend;
begin
  spf := TSPFSend.Create;
  try
    spf.TargetHost := DNSHost;
    Result := spf.Check(IP, Domain);
  finally
    spf.Free;
  end;
end;

end.
