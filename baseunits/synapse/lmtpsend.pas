{==============================================================================|
| Project : Ararat Synapse                                       | 001.000.000 |
|==============================================================================|
| Content: LMTP client                                                         |
|==============================================================================|
| Copyright (c)2026, Lukas Gebauer                                             |
| All rights reserved.                                                         |
|                                                                              |
| Redistribution and use in source and binary forms, with or without           |
| modification, are permitted provided that the following conditions are met:  |
|                                                                              |
| Redistributions of source code must retain the above copyright notice, this  |
| list of conditions and the following disclaimer.                             |
|                                                                              |
| Redistributions in binary form must reproduce the above copyright notice,    |
| this list of conditions and the following disclaimer in the documentation    |
| and/or other materials provided with the distribution.                       |
|                                                                              |
| Neither the name of Lukas Gebauer nor the names of its contributors may      |
| be used to endorse or promote products derived from this software without    |
| specific prior written permission.                                           |
|                                                                              |
| THIS SOFTWARE IS PROVIDED BY THE COPYRIGHT HOLDERS AND CONTRIBUTORS "AS IS"  |
| AND ANY EXPRESS OR IMPLIED WARRANTIES, INCLUDING, BUT NOT LIMITED TO, THE    |
| IMPLIED WARRANTIES OF MERCHANTABILITY AND FITNESS FOR A PARTICULAR PURPOSE   |
| ARE DISCLAIMED. IN NO EVENT SHALL THE REGENTS OR CONTRIBUTORS BE LIABLE FOR  |
| ANY DIRECT, INDIRECT, INCIDENTAL, SPECIAL, EXEMPLARY, OR CONSEQUENTIAL       |
| DAMAGES (INCLUDING, BUT NOT LIMITED TO, PROCUREMENT OF SUBSTITUTE GOODS OR   |
| SERVICES; LOSS OF USE, DATA, OR PROFITS; OR BUSINESS INTERRUPTION) HOWEVER   |
| CAUSED AND ON ANY THEORY OF LIABILITY, WHETHER IN CONTRACT, STRICT           |
| LIABILITY, OR TORT (INCLUDING NEGLIGENCE OR OTHERWISE) ARISING IN ANY WAY    |
| OUT OF THE USE OF THIS SOFTWARE, EVEN IF ADVISED OF THE POSSIBILITY OF SUCH  |
| DAMAGE.                                                                      |
|==============================================================================|
| The Initial Developer of the Original Code is Lukas Gebauer (Czech Republic).|
| Portions created by Lukas Gebauer are Copyright (c)2026.                     |
| All Rights Reserved.                                                         |
|==============================================================================|
| Contributor(s):                                                              |
|==============================================================================|
| History: see HISTORY.HTM from distribution package                           |
|          (Found at URL: http://www.ararat.cz/synapse/)                       |
|==============================================================================}

{:@abstract(LMTP client)

Used RFC: RFC-2033

LMTP is used for final delivery of messages from MTA into a mailbox store
(Dovecot, Cyrus, ...). Unlike SMTP, the LMTP server returns separate reply for
each recipient after DATA, and has no own mail queue.

@link(TLMTPSend.Recipients) and @link(TLMTPSend.RcptResults) have the same
index for the same recipient:

@longcode(#
  if LMTP.Login then
  begin
    LMTP.MailFrom('alice@example.org', 0);
    LMTP.MailTo('bob@example.com');
    LMTP.MailTo('carol@example.com');
    LMTP.MailData(Msg);
    LMTP.Logout;
  end;
  for n := 0 to LMTP.Recipients.Count - 1 do
    if LMTP.RcptResultCodes[n] div 100 <> 2 then
      Log(LMTP.Recipients[n] + ': ' + LMTP.RcptResults[n]);
#)

Note: Synapse does not support unix domain sockets, so LMTP server must
listen on TCP. (Dovecot: inet_listener lmtp in service lmtp.)
}

{$IFDEF FPC}
  {$MODE DELPHI}
{$ENDIF}
{$H+}

{$IFDEF UNICODE}
  {$WARN IMPLICIT_STRING_CAST OFF}
  {$WARN IMPLICIT_STRING_CAST_LOSS OFF}
{$ENDIF}

unit lmtpsend;

interface

uses
  SysUtils, Classes,
  blcksock, synautil, smtpsend;

const
  {:LMTP has no IANA assigned port and MUST NOT run on port 25. Port 24
   (private mail system) is commonly used.}
  cLmtpProtocol = '24';

type
  {:@abstract(Implementation of LMTP protocol (RFC-2033))

   Descendant of @link(TSMTPSend), so STARTTLS, AUTH, SIZE etc. works too.
   Greeting is LHLO (without fallback to HELO) and default port is
   @link(cLmtpProtocol).}
  TLMTPSend = class(TSMTPSend)
  private
    FRecipients: TStringList;
    FRcptResults: TStringList;
    function GetRcptResultCode(Index: Integer): Integer;
  protected
    function Helo: Boolean; override;
    function Ehlo: Boolean; override;
  public
    constructor Create;
    destructor Destroy; override;

    {:Send MAIL FROM command. Starts new transaction, so @link(Recipients) and
     @link(RcptResults) are cleared.}
    function MailFrom(const Value: string; Size: Integer): Boolean; override;

    {:Send RCPT TO command. Address is added to @link(Recipients) and server
     reply to @link(RcptResults). Rejected recipient does not abort the
     transaction, you can continue with next one.}
    function MailTo(const Value: string): Boolean; override;

    {:Send DATA command and message data, and read separate reply for each
     recipient accepted by RCPT TO. These replies replaces RCPT TO replies in
     @link(RcptResults).

     Result is @true when message was delivered to all recipients accepted by
     RCPT TO. When no recipient was accepted, DATA is not sent and result is
     @false.}
    function MailData(const Value: TStrings): Boolean; override;

    {:Send RSET command and clear @link(Recipients) and @link(RcptResults).}
    function Reset: Boolean; override;

    {:Reply code for recipient on the same index in @link(Recipients). It is
     numeric value of @link(RcptResults) item, like @link(TSMTPSend.ResultCode)
     is for @link(TSMTPSend.ResultString). 0 means no reply (connection was
     lost).}
    property RcptResultCodes[Index: Integer]: Integer read GetRcptResultCode;
  published
    {:Addresses of all recipients from @link(MailTo) calls in current (or last)
     transaction.}
    property Recipients: TStringList read FRecipients;

    {:Last server reply for recipient on the same index in @link(Recipients),
     in the same form as @link(TSMTPSend.ResultString). (i.e.
     '452 4.2.2 Mailbox full') It is reply to DATA for recipients accepted by
     RCPT TO, or reply to RCPT TO for rejected ones. Empty string means no reply
     (connection was lost).}
    property RcptResults: TStringList read FRcptResults;
  end;

implementation

constructor TLMTPSend.Create;
begin
  inherited Create;
  FRecipients := TStringList.Create;
  FRcptResults := TStringList.Create;
  TargetPort := cLmtpProtocol;
end;

destructor TLMTPSend.Destroy;
begin
  FRcptResults.Free;
  FRecipients.Free;
  inherited Destroy;
end;

function TLMTPSend.GetRcptResultCode(Index: Integer): Integer;
begin
  Result := StrToIntDef(Copy(FRcptResults[Index], 1, 3), 0);
end;

function TLMTPSend.Helo: Boolean;
begin
  // RFC-2033: LMTP has no HELO, only LHLO.
  Result := False;
end;

function TLMTPSend.Ehlo: Boolean;
var
  x: Integer;
begin
  Sock.SendString('LHLO ' + SystemName + CRLF);
  x := ReadResult;
  Result := (x >= 250) and (x <= 259);
end;

function TLMTPSend.MailFrom(const Value: string; Size: Integer): Boolean;
begin
  FRecipients.Clear;
  FRcptResults.Clear;
  Result := inherited MailFrom(Value, Size);
end;

function TLMTPSend.MailTo(const Value: string): Boolean;
begin
  Result := inherited MailTo(Value);
  FRecipients.Add(Value);
  FRcptResults.Add(ResultString);
end;

function TLMTPSend.MailData(const Value: TStrings): Boolean;
var
  n: Integer;
  Accepted: Boolean;
  DataOk: Boolean;
begin
  Result := False;
  Accepted := False;
  for n := 0 to FRcptResults.Count - 1 do
    if GetRcptResultCode(n) div 100 = 2 then
      Accepted := True;
  if not Accepted then
    Exit;
  DataOk := SendMailContent(Value);
  Result := DataOk;
  // RFC-2033: one reply for each accepted recipient, in RCPT TO order.
  // When DATA itself failed, its reply is used for all accepted recipients.
  for n := 0 to FRcptResults.Count - 1 do
    if GetRcptResultCode(n) div 100 = 2 then
    begin
      if DataOk then
        ReadResult;
      FRcptResults[n] := ResultString;
      if ResultCode div 100 <> 2 then
        Result := False;
    end;
end;

function TLMTPSend.Reset: Boolean;
begin
  FRecipients.Clear;
  FRcptResults.Clear;
  Result := inherited Reset;
end;

end.
