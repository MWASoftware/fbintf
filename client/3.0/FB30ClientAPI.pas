(*
 *  Firebird Interface (fbintf). The fbintf components provide a set of
 *  Pascal language bindings for the Firebird API.
 *
 *  The contents of this file are subject to the Initial Developer's
 *  Public License Version 1.0 (the "License"); you may not use this
 *  file except in compliance with the License. You may obtain a copy
 *  of the License here:
 *
 *    http://www.firebirdsql.org/index.php?op=doc&id=idpl
 *
 *  Software distributed under the License is distributed on an "AS
 *  IS" basis, WITHOUT WARRANTY OF ANY KIND, either express or
 *  implied. See the License for the specific language governing rights
 *  and limitations under the License.
 *
 *  The Initial Developer of the Original Code is Tony Whyman.
 *
 *  The Original Code is (C) 2016 Tony Whyman, MWA Software
 *  (http://www.mwasoftware.co.uk).
 *
 *  All Rights Reserved.
 *
 *  Contributor(s): ______________________________________.
 *
*)
unit FB30ClientAPI;
{$IFDEF MSWINDOWS}
{$DEFINE WINDOWS}
{$ENDIF}

{$IFDEF FPC}
{$mode delphi}
{$interfaces COM}
{$ENDIF}

interface

uses
  Classes, SysUtils, FBClientAPI, FirebirdOOAPI, IB, IBExternals, FmtBCD, FBClientLib,
  FBActivityMonitor;

type
  { TFB30Status }

  TFB30Status = class(TFBStatus,IStatus)
  protected
    FStatus: FirebirdOOAPI.IStatus;
    FDirty: boolean;
    function GetIBMessage(CodePage: TSystemCodePage): AnsiString; override;
  public
    constructor Create(aOwner: TFBClientAPI; prefix: AnsiString=''); overload;
    constructor Create(aOwner: TFBClientAPI; aStatus: FirebirdOOAPI.IStatus); overload;
    constructor Copy(src: TFB30Status);
    destructor Destroy; override;
    function Clone: IStatus; override;
    procedure Init;
    procedure FreeHandle;
    function InErrorState: boolean; override;
    function Warning: boolean;
    function GetStatus: FirebirdOOAPI.IStatus;
    function StatusVector: PStatusVector; override;
    property Dirty: boolean read FDirty;
  end;

  { TFB30ClientAPI }

  TFB30ClientAPI = class(TFBClientAPI,IFirebirdAPI,IFBIMasterProvider)
  private
    FMaster: FirebirdOOAPI.IMaster;
    FUtil: FirebirdOOAPI.IUtil;
    FProvider: FirebirdOOAPI.IProvider;
    FConfigManager: FirebirdOOAPI.IConfigManager;
    FStatus: TFB30Status;
    FIsEmbeddedServer: boolean;
    FStatusIntf: IStatus;   {Keep a reference to the interface - automatic destroy
                             when this class is freed and last reference to IStatus
                             goes out of scope.}
    procedure CheckPlugins;
  public
    constructor Create(aFBLibrary: TFBLibrary); overload;
    constructor Create(aMaster: FirebirdOOAPI.IMaster); overload;
    destructor Destroy; override;

    function StatusIntf: FirebirdOOAPI.IStatus;
    procedure Check4DataBaseError(CodePage: TSystemCodePage=cp_acp); overload;
    procedure Check4DataBaseError(st: FirebirdOOAPI.IStatus; CodePage: TSystemCodePage=cp_acp); overload;
    function FormatStatus(Status: FirebirdOOAPI.IStatus;
      ConnectionCodePage: TSystemCodePage): AnsiString;
    function InErrorState: boolean;
    function LoadInterface: boolean; override;
    procedure FBShutdown; override;
    function GetAPI: IFirebirdAPI; override;
    function Firebird4orLater: boolean;
    {$IFDEF UNIX}
    function GetFirebirdLibList: string; override;
    {$ENDIF}

  public
    {IFirebirdAPI}
    function GetStatus: IStatus; override;
    function AllocateDPB: IDPB;
    function AllocateTPB: ITPB;

    {Database connections}
    function OpenDatabase(DatabaseName: AnsiString; DPB: IDPB; RaiseExceptionOnConnectError: boolean=true): IAttachment;
    function CreateDatabase(DatabaseName: AnsiString; DPB: IDPB; RaiseExceptionOnError: boolean=true): IAttachment; overload;
    function CreateDatabase(sql: AnsiString; aSQLDialect: integer; RaiseExceptionOnError: boolean=true): IAttachment; overload;
    {Start Transaction against multiple databases}
    function StartTransaction(Attachments: array of IAttachment;
             TPB: array of byte; DefaultCompletion: TTransactionCompletion; aName: AnsiString=''): ITransaction; overload;
    function StartTransaction(Attachments: array of IAttachment;
             TPB: ITPB; DefaultCompletion: TTransactionCompletion; aName: AnsiString=''): ITransaction; overload;

    {Service Manager}
    function AllocateSPB: ISPB;
    function GetServiceManager(ServerName: AnsiString; Protocol: TProtocol; SPB: ISPB): IServiceManager; overload;
    function GetServiceManager(ServerName: AnsiString; Port: Ansistring; Protocol: TProtocol; SPB: ISPB): IServiceManager; overload;

    {Information}
    function HasServiceAPI: boolean;
    function HasRollbackRetaining: boolean;
    function IsEmbeddedServer: boolean; override;
    function GetClientMajor: integer; override;
    function GetClientMinor: integer; override;
    function HasLocalTZDB: boolean; override;
    function HasTimeZoneSupport: boolean; override;
    function HasExtendedTZSupport: boolean; override;
    function HasInt128Support: boolean; override;
    function HasScollableCursors: boolean;

    {Firebird 3 API}
    function HasMasterIntf: boolean;

    {IFBIMasterProvider}
    function GetIMasterIntf: FirebirdOOAPI.IMaster;

    {Encode/Decode}
    procedure SQLEncodeDate(aDate: TDateTime; bufptr: PByte); override;
    function SQLDecodeDate(bufptr: PByte): TDateTime; override;
    procedure SQLEncodeTime(aTime: TDateTime; bufptr: PByte); override;
    function SQLDecodeTime(bufptr: PByte): TDateTime;  override;
    procedure SQLEncodeDateTime(aDateTime: TDateTime; bufptr: PByte); override;
    function SQLDecodeDateTime(bufptr: PByte): TDateTime; override;

    {Firebird 4 Extensions}
    procedure SQLDecFloatEncode(aValue: tBCD; SQLType: cardinal; bufptr: PByte);
      override;
    function SQLDecFloatDecode(SQLType: cardinal; bufptr: PByte): tBCD; override;
    function Int128ToStr(bufptr: PByte; scale: integer): AnsiString; override;
    procedure StrToInt128(scale: integer; aValue: AnsiString; bufptr: PByte); override;

    {Firebird Interfaces}
    property MasterIntf: FirebirdOOAPI.IMaster read FMaster;
    property UtilIntf: FirebirdOOAPI.IUtil read FUtil;
    property ProviderIntf: FirebirdOOAPI.IProvider read FProvider;

  end;

  { TXPBParameterBlock }

  TXPBParameterBlock = class(TFBInterfacedObject)
  private
    FBuilder: FirebirdOOAPI.IXpbBuilder;
    FFirebird30ClientAPI: TFB30ClientAPI;
  public
    constructor Create(api: TFB30ClientAPI; kind: cardinal);
    destructor Destroy; override;
    function getBuffer: PByte;
    function getDataLength: cardinal;
    procedure insertInt(tag: Byte; value: Integer);
    property Builder: FirebirdOOAPI.IXpbBuilder read FBuilder;
  public
    procedure PrintBuf;
  end;

implementation

uses FB30Attachment, {$IFDEF FPC}dynlibs{$ELSE} windows{$ENDIF},
     FBMessages, FB30Services, FB30Transaction, IBUtils, DateUtils,
     FBAttachment, FBTransaction, FBServices;

type
  PISC_DATE = ^ISC_DATE;
  PISC_TIME = ^ISC_TIME;

{ TXPBParameterBlock }

constructor TXPBParameterBlock.Create(api: TFB30ClientAPI; kind: cardinal);
begin
  inherited Create;
  FFirebird30ClientAPI := api;
  with FFirebird30ClientAPI do
  begin
    FBuilder := UtilIntf.getXpbBuilder(StatusIntf,kind,nil,0);
    Check4DataBaseError;
  end;
end;

destructor TXPBParameterBlock.Destroy;
begin
  if FBuilder <> nil then
  begin
    FBuilder.dispose;
    FBuilder := nil;
  end;
  inherited Destroy;
end;

function TXPBParameterBlock.getBuffer: PByte;
begin
  with FFirebird30ClientAPI do
  begin
    Result := PByte(FBuilder.getBuffer(StatusIntf));
    Check4DataBaseError;
  end;
end;

function TXPBParameterBlock.getDataLength: cardinal;
begin
  with FFirebird30ClientAPI do
  begin
    Result := FBuilder.getBufferLength(StatusIntf);
    Check4DataBaseError;
  end;
end;

procedure TXPBParameterBlock.insertInt(tag: Byte; value: Integer);
begin
  with FFirebird30ClientAPI do
  begin
    Builder.insertInt(StatusIntf,tag,value);
    Check4DataBaseError;
  end;
end;

procedure TXPBParameterBlock.PrintBuf;
var i: integer;
    buffer: PByte;
begin
  write(ClassName,': (',getDataLength,') ');
  buffer := getBuffer;
  for i := 0 to getDataLength - 1 do
  begin
    write(Format('%x ',[buffer^]));
    Inc(buffer);
  end;
  writeln
end;

{ TFB30StatusObject }

threadvar
  PerThreadFirebirdStatusIntf: FirebirdOOAPI.IStatus;
  StatusIntfRefCount: integer;

{ TFB30Status }

function TFB30Status.GetIBMessage(CodePage: TSystemCodePage): AnsiString;
begin
  Result := TransliterateToCodePage((FOwner as TFB30ClientAPI).FormatStatus(GetStatus,Codepage),CP_ACP);
end;

constructor TFB30Status.Create(aOwner: TFBClientAPI; prefix: AnsiString);
begin
  inherited Create(aOwner,prefix);
  if aOwner <> nil then
  begin
    Inc(StatusIntfRefCount);
  end;
end;

constructor TFB30Status.Create(aOwner: TFBClientAPI; aStatus: FirebirdOOAPI.IStatus);
begin
  inherited Create(aOwner);
  FStatus := aStatus.clone;
end;

constructor TFB30Status.Copy(src: TFB30Status);
begin
  inherited Copy(src);
  FStatus := src.GetStatus.clone;
end;

destructor TFB30Status.Destroy;
begin
  FreeHandle;
  inherited Destroy;
end;

function TFB30Status.Clone: IStatus;
begin
  Result := TFB30Status.Copy(self);
end;

procedure TFB30Status.Init;
begin
  if (GetStatus <> nil) and Dirty then
  begin
    GetStatus.Init;
    FDirty := false;
  end;
end;

procedure TFB30Status.FreeHandle;
begin
  if FStatus <> nil then
  begin
    FStatus.dispose;
    FStatus := nil
  end
  else
  begin
    Dec(StatusIntfRefCount);
    if (StatusIntfRefCount = 0) and (PerThreadFirebirdStatusIntf <> nil) then
    begin
      PerThreadFirebirdStatusIntf.dispose();
      PerThreadFirebirdStatusIntf := nil;
    end;
  end;
end;

function TFB30Status.InErrorState: boolean;
begin
  with GetStatus^ do
    Result := ((getState and STATE_ERRORS) <> 0);
  if Result then
    FDirty := true;
end;

function TFB30Status.Warning: boolean;
begin
  with GetStatus^ do
    Result := ((getState and STATE_WARNINGS) <> 0);
  if Result then
    FDirty := true;
end;

function TFB30Status.GetStatus: FirebirdOOAPI.IStatus;
begin
  if FStatus <> nil then
    Result := FStatus
  else
  begin
    {Create the FStatus per thread}
    if PerThreadFirebirdStatusIntf = nil then
    begin
      with FOwner do
        PerThreadFirebirdStatusIntf :=  (FOwner as TFB30ClientAPI).GetIMasterIntf.getStatus();
    end;
    Result := PerThreadFirebirdStatusIntf;
  end;
end;

function TFB30Status.StatusVector: PStatusVector;
begin
  Result := PStatusVector(GetStatus.getErrors);
end;

{ TFB30ClientAPI }

procedure TFB30ClientAPI.CheckPlugins;
var FBConf: FirebirdOOAPI.IFirebirdConf;
    Plugins: AnsiString;
    PluginsList: TStringList;
begin
  FIsEmbeddedServer := false;
  FBConf := FConfigManager.getFirebirdConf;
  try
    Plugins := FBConf.asString(FBConf.getKey('Providers'));
  finally
    FBConf.release;
  end;
  if Plugins = '' then Exit;

  PluginsList := TStringList.Create;
  try
    PluginsList.CommaText := Plugins;
    FIsEmbeddedServer := (PluginsList.IndexOf('Engine12') <> -1) or {Firebird 3}
                         (PluginsList.IndexOf('Engine13') <> -1) or {Firebird 4}
                         (PluginsList.IndexOf('Engine14') <> -1);   {Firebird 5}
  finally
    PluginsList.Free;
  end;
end;

function TFB30ClientAPI.Firebird4orLater: boolean;
begin
  Result :=  (GetClientMajor > 4) or (
    (GetClientMajor = 4) and (UtilIntf.vTable.version >= 4)
    and (UtilIntf.vTable.version <> 21) {ignore FB4 Beta1}
    and (UtilIntf.vTable.version <> 24)) {ignore FB4 Beta2}
end;

{$IFDEF UNIX}
function TFB30ClientAPI.GetFirebirdLibList: string;
begin
  Result := 'libfbclient.so:libfbclient.so.2';
end;
{$ENDIF}

function TFB30ClientAPI.LoadInterface: boolean;
var
  fb_get_master_interface: Tfb_get_master_interface;
begin
  Result := inherited LoadInterface;
  if (FMaster = nil) and (GetFBLibrary <> nil) then {get from library}
  begin
    fb_get_master_interface := GetProcAddress(GetFBLibrary.GetHandle, 'fb_get_master_interface'); {do not localize}
    if assigned(fb_get_master_interface) then
      FMaster := fb_get_master_interface;
  end;
  if FMaster <> nil then
  begin
    FUtil := FMaster.getUtilInterface;
    FProvider := FMaster.getDispatcher;
    FConfigManager := FMaster.getConfigManager;
    CheckPlugins;
  end;
  Result := Result and HasMasterIntf;
end;

procedure TFB30ClientAPI.FBShutdown;
begin
  if assigned(fb_shutdown) then
  begin
    FStatus.FreeHandle;
    if FProvider <> nil then
    begin
      FProvider.release;
      FProvider := nil;
    end;
  end;
  inherited;
end;

function TFB30ClientAPI.GetAPI: IFirebirdAPI;
begin
  Result := self;
end;

constructor TFB30ClientAPI.Create(aFBLibrary: TFBLibrary);
begin
  inherited Create(aFBLibrary);
  FStatus := TFB30Status.Create(self);
  FStatusIntf := FStatus;
end;

constructor TFB30ClientAPI.Create(aMaster: FirebirdOOAPI.IMaster);
begin
  inherited Create(nil);
  FMaster := aMaster;
  FStatus := TFB30Status.Create(self);
  FStatusIntf := FStatus;
  if FMaster <> nil then
  begin
    FUtil := FMaster.getUtilInterface;
    FProvider := FMaster.getDispatcher;
    FConfigManager := FMaster.getConfigManager;
    CheckPlugins;
  end;
end;

destructor TFB30ClientAPI.Destroy;
begin
  FStatus.FreeHandle;
  if FProvider <> nil then
    FProvider.release;
  inherited Destroy;
end;

function TFB30ClientAPI.StatusIntf: FirebirdOOAPI.IStatus;
begin
  Result := FStatus.GetStatus;
  Result.Init;
end;

procedure TFB30ClientAPI.Check4DataBaseError(CodePage: TSystemCodePage);
begin
  if FStatus.InErrorState then
    raise EIBInterBaseError.Create(GetStatus,CodePage);
end;

procedure TFB30ClientAPI.Check4DataBaseError(st: FirebirdOOAPI.IStatus;
  CodePage: TSystemCodePage);
var aStatus: IStatus;
begin
  aStatus := TFB30Status.Create(self,st);
  if aStatus.InErrorState then
    raise EIBInterBaseError.Create(aStatus,CodePage);
end;

function TFB30ClientAPI.FormatStatus(Status: FirebirdOOAPI.IStatus;
  ConnectionCodePage: TSystemCodePage): AnsiString;
var local_buffer: array[0..IBHugeLocalBufferLength - 1] of AnsiChar;
    CodePage: TSystemCodePage;
begin
  Result := '';
  if UtilIntf.formatStatus(@local_buffer,sizeof(local_buffer) - 1,Status) > 0 then
  begin
    if ConnectionCodePage = CP_NONE then
      CodePage := GuessCodePage(@local_buffer,CP_ACP)
    else
      CodePage := ConnectionCodePage;

    Result := PCharToAnsiString(local_buffer,CodePage);
  end;
end;

function TFB30ClientAPI.InErrorState: boolean;
begin
  Result := FStatus.InErrorState;
end;

function TFB30ClientAPI.GetStatus: IStatus;
begin
  Result := FStatusIntf;
end;

function TFB30ClientAPI.AllocateDPB: IDPB;
begin
  Result := TDPB.Create(self);
end;

function TFB30ClientAPI.AllocateTPB: ITPB;
begin
  Result := TTPB.Create(self);
end;

function TFB30ClientAPI.OpenDatabase(DatabaseName: AnsiString; DPB: IDPB;
  RaiseExceptionOnConnectError: boolean): IAttachment;
begin
  Result := TFB30Attachment.Create(self,DatabaseName, DPB, RaiseExceptionOnConnectError);
  if not Result.IsConnected then
    Result := nil;
end;

function TFB30ClientAPI.CreateDatabase(DatabaseName: AnsiString; DPB: IDPB;
  RaiseExceptionOnError: boolean): IAttachment;
begin
  Result := TFB30Attachment.CreateDatabase(self,DatabaseName,DPB, RaiseExceptionOnError);
  if not Result.IsConnected then
    Result := nil;
end;

function TFB30ClientAPI.CreateDatabase(sql: AnsiString; aSQLDialect: integer;
  RaiseExceptionOnError: boolean): IAttachment;
begin
  Result := TFB30Attachment.CreateDatabase(self,sql,aSQLDialect, RaiseExceptionOnError);
  if not Result.IsConnected then
    Result := nil;
end;

function TFB30ClientAPI.StartTransaction(Attachments: array of IAttachment;
  TPB: array of byte; DefaultCompletion: TTransactionCompletion; aName: AnsiString): ITransaction;
begin
  Result := TFB30Transaction.Create(self,Attachments,TPB,DefaultCompletion,aName);
end;

function TFB30ClientAPI.StartTransaction(Attachments: array of IAttachment;
  TPB: ITPB; DefaultCompletion: TTransactionCompletion; aName: AnsiString): ITransaction;
begin
  Result := TFB30Transaction.Create(self,Attachments,TPB,DefaultCompletion,aName);
end;

function TFB30ClientAPI.AllocateSPB: ISPB;
begin
  Result := TSPB.Create(self);
end;

function TFB30ClientAPI.GetServiceManager(ServerName: AnsiString;
  Protocol: TProtocol; SPB: ISPB): IServiceManager;
begin
  Result := TFB30ServiceManager.Create(self,ServerName,Protocol,SPB);
end;

function TFB30ClientAPI.GetServiceManager(ServerName: AnsiString;
  Port: Ansistring; Protocol: TProtocol; SPB: ISPB): IServiceManager;
begin
  Result := TFB30ServiceManager.Create(self,ServerName,Protocol,SPB,Port);
end;

function TFB30ClientAPI.HasServiceAPI: boolean;
begin
  Result := true;
end;

function TFB30ClientAPI.HasMasterIntf: boolean;
begin
  Result := MasterIntf <> nil;
end;

function TFB30ClientAPI.GetIMasterIntf: FirebirdOOAPI.IMaster;
begin
  Result := FMaster;
end;

function TFB30ClientAPI.HasRollbackRetaining: boolean;
begin
  Result := true;
end;

function TFB30ClientAPI.IsEmbeddedServer: boolean;
begin
  Result := FIsEmbeddedServer;
end;

function TFB30ClientAPI.GetClientMajor: integer;
begin
  Result := UtilIntf.GetClientVersion div 256;
end;

function TFB30ClientAPI.GetClientMinor: integer;
begin
  Result := UtilIntf.GetClientVersion mod 256;
end;

procedure TFB30ClientAPI.SQLEncodeDate(aDate: TDateTime; bufptr: PByte);
var
  Yr, Mn, Dy: Word;
begin
   DecodeDate(aDate, Yr, Mn, Dy);
   PISC_Date(Bufptr)^ := UtilIntf.encodeDate(Yr, Mn, Dy);
end;

function TFB30ClientAPI.SQLDecodeDate(bufptr: PByte): TDateTime;
var
  Yr, Mn, Dy: cardinal;
begin
  UtilIntf.decodeDate(PISC_DATE(bufptr)^,@Yr, @Mn, @Dy);
  try
    result := EncodeDate(Yr, Mn,Dy);
  except
    on E: EConvertError do begin
      IBError(ibxeInvalidDataConversion, [nil]);
    end;
  end;
end;

procedure TFB30ClientAPI.SQLEncodeTime(aTime: TDateTime; bufptr: PByte);
var
  Hr, Mt, S: word;
  DMs: cardinal;
begin
  FBDecodeTime(aTime,Hr, Mt, S, DMs);
  PISC_TIME(bufptr)^ :=  UtilIntf.encodeTime(Hr, Mt, S, DMs);
end;

function TFB30ClientAPI.SQLDecodeTime(bufptr: PByte): TDateTime;
var
  Hr, Mt, S, DMs: cardinal;
begin
  UtilIntf.decodeTime(PISC_TIME(bufptr)^,@Hr, @Mt, @S, @DMs);
  try
    Result := FBEncodeTime(Hr, Mt, S, DMs);
  except
    on E: EConvertError do begin
      IBError(ibxeInvalidDataConversion, [nil]);
    end;
  end;
end;

procedure TFB30ClientAPI.SQLEncodeDateTime(aDateTime: TDateTime; bufptr: PByte);
begin
  SQLEncodeDate(aDateTime,bufPtr);
  Inc(bufptr,sizeof(ISC_DATE));
  SQLEncodeTime(aDateTime,bufPtr);
end;

function TFB30ClientAPI.SQLDecodeDateTime(bufptr: PByte): TDateTime;
begin
  Result := SQLDecodeDate(bufPtr);
  Inc(bufptr,sizeof(ISC_DATE));
  Result := Result + SQLDecodeTime(bufPtr);
end;

procedure TFB30ClientAPI.SQLDecFloatEncode(aValue: tBCD; SQLType: cardinal;
  bufptr: PByte);
var DecFloat16: IDecFloat16;
    DecFloat34: IDecFloat34;
    sign: integer;
    exp: integer;
    buffer: array [1..34] of byte;

    function BCDDigit(index: integer): byte;
    begin
      if odd(index) then
        Result := aValue.Fraction[index div 2] and $0f
      else
        Result := (aValue.Fraction[index div 2] and $f0) shr 4;
    end;

    {Count the significant digits: under Delphi, BCDPrecision returns the number of
     digits before the decimal point only. Leading zeroes are skipped and, when
     space is needed, trailing zeroes are dropped from the decimal places.}
    procedure UnpackBuffer(width: integer);
    var i: integer;
        first, last: integer;
    begin
      Fillchar(buffer,sizeof(buffer),0);
      first := 0;
      last := aValue.Precision - 1;
      while (first <= last) and (BCDDigit(first) = 0) do
        Inc(first);
      while (last - first + 1 > width) and (exp < 0) and (BCDDigit(last) = 0) do
      begin
        Dec(last);
        Inc(exp);
      end;
      if last - first + 1 > width then
        IBError(ibxeBCDTooBig,[last - first + 1,width]);
      for i := first to last do
        buffer[width - (last - i)] := BCDDigit(i);
      {writeln('Precision = ',aValue.Precision,' Places = ',aValue.SignSpecialPlaces and $2f);
      write('BCD Buffer = ');
      for i := 1 to 34 do
        write(buffer[i],' ');
      writeln; }
    end;

begin
  inherited SQLDecFloatEncode(aValue, SQLType, bufptr);
  sign := (aValue.SignSpecialPlaces and $80) shr 7;
  exp := -(aValue.SignSpecialPlaces and $3f);

  case SQLType of
  SQL_DEC16:
    begin
      UnPackbuffer(16);
      DecFloat16 := UtilIntf.getDecFloat16(StatusIntf);
      Check4DataBaseError;
      DecFloat16.fromBcd(sign,@buffer,exp,FB_DEC16Ptr(bufptr));
      Check4DataBaseError;
    end;

  SQL_DEC34:
    begin
      UnPackbuffer(34);
      DecFloat34 := UtilIntf.getDecFloat34(StatusIntf);
      Check4DataBaseError;
      DecFloat34.fromBcd(sign,@buffer,exp,FB_DEC34Ptr(bufptr));
      Check4DataBaseError;
    end;

  else
    IBError(ibxeInvalidDataConversion,[]);
  end;
end;

function TFB30ClientAPI.SQLDecFloatDecode(SQLType: cardinal; bufptr: PByte): tBCD;

var DecFloat16: IDecFloat16;
    DecFloat34: IDecFloat34;
    sign: integer;
    exp: integer;
    buffer: array [1..38] of byte;

  {A TBCD has 0 to 63 decimal places and no positive exponent. Hence, a positive
   exponent is expanded to trailing zeroes and a small one to leading zeroes. A value
   that does not fit into a TBCD raises an exception.}
  procedure packbuffer(buflen: integer);
  const
    MaxBCDDigits    = 64;
    MaxBCDPlaces    = 63;
    SpecialExponent = $78000000; {Infinity and NaN}
  var i,j: integer;
      first, last: integer;
      digits: integer;
      leading: integer;

    procedure Overflow;
    var s: string;
        k: integer;
    begin
      if exp >= SpecialExponent then
        s := 'NaN/Infinity'
      else
      begin
        s := '';
        if sign <> 0 then
          s := '-';
        for k := first to last do
          s := s + IntToStr(buffer[k] and $0f);
        s := s + 'E' + IntToStr(exp);
      end;
      IBError(ibxeBCDOverflow,[s]);
    end;

  begin
{    write('Decode: BCD Buffer = ');
    for i := 1 to 34 do
      write(buffer[i],' ');
    writeln; }
    {pack buffer}
    first := 1;
    last := buflen;
    if exp >= SpecialExponent then
      Overflow;

    while (first <= last) and (buffer[first] = 0) do  {skip leading zeroes}
      inc(first);

    if first > last then {zero}
    begin
      exp := 0;
      Exit;
    end;

    while (exp < -MaxBCDPlaces) and (buffer[last] = 0) do {drop trailing zeroes}
    begin
      dec(last);
      inc(exp);
    end;

    digits := last - first + 1;
    leading := 0;
    if -exp > digits then
      leading := -exp - digits; {zeroes between decimal point and first digit}

    if (exp < -MaxBCDPlaces) or (digits + exp > MaxBCDDigits) then
      Overflow;

    {Result.Fraction has already been filled with zeroes}
    for i := first to last do
    begin
      j := leading + i - first;
      if odd(j) then
        Result.Fraction[j div 2] := Result.Fraction[j div 2] or (buffer[i] and $0f)
      else
        Result.Fraction[j div 2] := (buffer[i] and $0f) shl 4;
    end;

    Result.Precision := leading + digits;
    if exp > 0 then
    begin
      Result.Precision := Result.Precision + exp;
      exp := 0;
    end;
  end;

begin
  Result := inherited SQLDecFloatDecode(SQLType, bufptr);
  FillChar(Result, sizeof(tBCD),0);
  case SQLType of
  SQL_DEC16:
    begin
      DecFloat16 := UtilIntf.getDecFloat16(StatusIntf);
      Check4DataBaseError;
      DecFloat16.toBcd(FB_DEC16Ptr(bufptr),@sign,@buffer,@exp);
      Check4DataBaseError;
      packbuffer(16);
    end;

  SQL_DEC34:
    begin
      DecFloat34 := UtilIntf.getDecFloat34(StatusIntf);
      Check4DataBaseError;
      DecFloat34.toBcd(FB_DEC34Ptr(bufptr),@sign,@buffer,@exp);
      Check4DataBaseError;
      packbuffer(34);
    end;

  else
    IBError(ibxeInvalidDataConversion,[]);
  end;
  Result.SignSpecialPlaces :=  (-exp and $3f);
  if sign <> 0 then
    Result.SignSpecialPlaces := Result.SignSpecialPlaces or $80;
end;

procedure TFB30ClientAPI.StrToInt128(scale: integer; aValue: AnsiString;
  bufptr: PByte);
var int128: IInt128;
    index: integer;
    dp: integer;
    TruncateBy: integer;
begin
  inherited StrToInt128(scale,aValue,bufPtr);

  int128 := UtilIntf.getInt128(StatusIntf);

  {Unable to trust that the Firebird Client Library using the
   decimal separator defined for the locale. Thus we remove it
   and adjust the decimal string appropriately.}

  {$IF declared(DefaultFormatSettings)}
  with DefaultFormatSettings do
  {$ELSE}
  {$IF declared(FormatSettings)}
  with FormatSettings do
  {$IFEND}
  {$IFEND}
  index := Pos(DecimalSeparator,aValue);
  {an integer value also has to be aligned with the field scale}
  dp := 0;
  if index > 0 then
  begin
    dp := Length(aValue) - index; {Number of decimal places}
    system.Delete(aValue,index,1);{remove decimal separator}
  end;
  if dp > -scale then
  begin
    {Truncate to remove any dp greater than field scale}
    TruncateBy :=  dp + scale;
    system.Delete(aValue,Length(aValue) - TruncateBy +1,TruncateBy);
  end
  else
  while dp < -scale do
  {Add trailing zeroes to align with field scale}
  begin
    aValue := aValue + '0';
    Inc(dp);
  end;
  {Note 'fromstring' is independent of the actual field scale. Thus we can
   set a scale of zero provided the number of "decimal places" in the string
   matches the field scale.}

  int128.fromString(StatusIntf,0,PAnsiChar(aValue),FB_I128Ptr(bufptr));
  Check4DatabaseError;
end;

function TFB30ClientAPI.Int128ToStr(bufptr: PByte; scale: integer
  ): AnsiString;
const
  bufLength = 64;
var Buffer: array[ 0.. bufLength] of AnsiChar;
   int128: IInt128;
begin
  Result := inherited Int128ToStr(bufPtr,scale);

  int128 := UtilIntf.getInt128(StatusIntf);

  {Unable to trust that the Firebird Client Library using the
   decimal separator defined for the locale. Thus we
   set the scale to zero to avoid decimal separator formatting issues}

  int128.toString(StatusIntf,FB_I128Ptr(bufptr),0,buflength,PAnsiChar(@Buffer));
  Check4DatabaseError;
  Result := strpas(PAnsiChar(@Buffer));

  {Now insert decimal separator from current locale as given by the field scale}
  if scale < 0 then
  begin
    {if string is shorter than the field scale left pad with zeroes}
    while Length(Result) + scale < 1 do
      if (Length(Result) > 0) and (Result[1] = '-') then
        system.insert('0',Result,2)
      else
        Result := '0' + Result;

    {Insert locale's decimal separator in position given by field scale}
    {$IF declared(DefaultFormatSettings)}
    with DefaultFormatSettings do
    {$ELSE}
    {$IF declared(FormatSettings)}
    with FormatSettings do
    {$IFEND}
    {$IFEND}
    system.insert(DecimalSeparator,Result,Length(Result) + scale + 1);
  end;
end;

function TFB30ClientAPI.HasLocalTZDB: boolean;
const
  bufLength = 128;
var Buffer: ISC_TIME_TZ;
    Hr, Mt, S, DMs: cardinal;
    tzBuffer: array[ 0.. bufLength] of AnsiChar;
begin
  Result := HasTimeZoneSupport;
  if Result then
  begin
    Buffer.utc_time := 0;
    Buffer.time_zone := TimeZoneID_GMT;
    UtilIntf.decodeTimeTz(StatusIntf, ISC_TIME_TZPtr(@Buffer),@Hr, @Mt, @S, @DMs,bufLength,PAnsiChar(@tzBuffer));
    Check4DataBaseError;
    Result := strpas(PAnsiChar(@tzBuffer)) <> 'GMT*';
  end;
end;

function TFB30ClientAPI.HasTimeZoneSupport: boolean;
begin
  Result := Firebird4orLater;
end;

function TFB30ClientAPI.HasExtendedTZSupport: boolean;
begin
  Result := Firebird4orLater;
end;

function TFB30ClientAPI.HasInt128Support: boolean;
begin
  Result := Firebird4orLater;
end;

function TFB30ClientAPI.HasScollableCursors: boolean;
begin
  Result := true;
end;

initialization
  PerThreadFirebirdStatusIntf := nil;
  StatusIntfRefCount := 0;
end.



