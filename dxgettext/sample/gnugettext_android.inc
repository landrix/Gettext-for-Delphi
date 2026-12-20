
interface

uses
  System.Classes;

type
  TGnuGettextInstance = class
  private
    FCurrentLanguage: string;
    FCurrentDomain: string;
    FDomainDirs: TObject;
    FCatalogs: TObject;
    FIgnoredObjects: TObject;
    FIgnoredClasses: TObject;
    FIgnoredClassProps: TObject;
    FOriginalProps: TObject;
    FNotifier: TComponent;
    FLock: TObject;
    function NormalizeLang(const ALanguageCode: string): string;
    function ResolveMoPath(const ADomain, ALang: string): string;
    function GetCatalog(const ADomain: string): TObject;
    function IsObjectIgnored(const AObj: TObject): Boolean;
    function IsClassIgnored(const AObj: TObject): Boolean;
    function IsPropertyIgnored(const AObj: TObject; const APropName: string): Boolean;
    procedure TranslateObjectTree(const ARoot: TObject; const ADomain: string;
      const ARecapture: Boolean; const AVisited: TObject);
    procedure RemoveTrackedObject(const AComp: TComponent);
  public
    constructor Create;
    destructor Destroy; override;
    procedure BindTextDomain(const szDomain, szDirectory: string);
    procedure TextDomain(const szDomain: string);
    procedure UseLanguage(const LanguageCode: string);
    function GetCurrentLanguage: string;
    function GetCurrentLanguageCode: string;
    function Translate(const ADomain, szMsgId: string): string;
    function TranslateContext(const ADomain, szMsgCtxt, szMsgId: string): string;
    function TranslatePlural(const ADomain, singular, plural: string; Number: LongInt): string;
    procedure TranslateComponent(AnObject: TComponent; const ATextDomain: string = '');
    procedure RetranslateComponent(AnObject: TComponent; const ATextDomain: string = '');
    procedure TP_Ignore(AnObject: TObject; const Name: string);
    procedure TP_GlobalIgnoreClassProperty(IgnClass: TClass; const PropertyName: string);
    procedure TP_GlobalIgnoreClass(IgnClass: TClass);
  end;

var
  DefaultInstance: TGnuGettextInstance;

function _(const szMsgId: string): string;
function gettext(const szMsgId: string): string;
function dgettext(const szDomain, szMsgId: string): string;
function ngettext(const singular, plural: string; Number: LongInt): string;
function dngettext(const szDomain, singular, plural: string; Number: LongInt): string;
function pgettext(const szMsgCtxt, szMsgId: string): string;
function dpgettext(const szDomain, szMsgCtxt, szMsgId: string): string;
procedure BindTextDomain(const szDomain, szDirectory: string);
procedure TextDomain(const szDomain: string);
procedure UseLanguage(const LanguageCode: string);
function GetCurrentLanguage: string;
function GetCurrentLanguageCode: string;
procedure TranslateComponent(AnObject: TComponent; const ATextDomain: string = '');
procedure RetranslateComponent(AnObject: TComponent; const ATextDomain: string = '');
procedure TP_Ignore(AnObject: TObject; const Name: string);
procedure TP_GlobalIgnoreClassProperty(IgnClass: TClass; const PropertyName: string);
procedure TP_GlobalIgnoreClass(IgnClass: TClass);
procedure AddDomainForResourceString(const Domain: string);

implementation

uses
  System.SysUtils,
  System.IOUtils,
  System.TypInfo,
  System.SyncObjs,
  System.Generics.Collections,
  FMX.Types;

const
  MO_MAGIC_LE: Cardinal = $950412DE;
  MO_MAGIC_BE: Cardinal = $DE120495;
  TRANSLATABLE_PROPS: array[0..3] of string = ('Text', 'Title', 'Caption', 'Hint');

type
  TMoCatalog = class
  private
    FEntries: TDictionary<string, string>;
    function ReadUInt32(const ABytes: TBytes; AOffset: Integer; ABigEndian: Boolean): Cardinal;
    function ReadUtf8(const ABytes: TBytes; AOffset, ALen: Integer): string;
  public
    constructor Create;
    destructor Destroy; override;
    function LoadFromFile(const AFileName: string): Boolean;
    function Lookup(const AKey: string; out AValue: string): Boolean;
  end;

  TOrigPropMap = TDictionary<string, string>;

  TTrackNotifier = class(TComponent)
  private
    FOwnerInstance: TGnuGettextInstance;
  protected
    procedure Notification(AComponent: TComponent; Operation: TOperation); override;
  public
    constructor Create(AOwnerInstance: TGnuGettextInstance); reintroduce;
  end;

  TIgnoredClassProp = record
    IgnClass: TClass;
    PropName: string;
  end;

{ TMoCatalog }

constructor TMoCatalog.Create;
begin
  inherited Create;
  FEntries := TDictionary<string, string>.Create;
end;

destructor TMoCatalog.Destroy;
begin
  FEntries.Free;
  inherited Destroy;
end;

function TMoCatalog.ReadUInt32(const ABytes: TBytes; AOffset: Integer; ABigEndian: Boolean): Cardinal;
begin
  if ABigEndian then
    Result := (Cardinal(ABytes[AOffset]) shl 24) or
              (Cardinal(ABytes[AOffset + 1]) shl 16) or
              (Cardinal(ABytes[AOffset + 2]) shl 8) or
              Cardinal(ABytes[AOffset + 3])
  else
    Result := Cardinal(ABytes[AOffset]) or
              (Cardinal(ABytes[AOffset + 1]) shl 8) or
              (Cardinal(ABytes[AOffset + 2]) shl 16) or
              (Cardinal(ABytes[AOffset + 3]) shl 24);
end;

function TMoCatalog.ReadUtf8(const ABytes: TBytes; AOffset, ALen: Integer): string;
begin
  if (ALen <= 0) or (AOffset < 0) or (Int64(AOffset) + Int64(ALen) > Length(ABytes)) then
    Exit('');
  Result := TEncoding.UTF8.GetString(ABytes, AOffset, ALen);
end;

function TMoCatalog.LoadFromFile(const AFileName: string): Boolean;
var
  LBytes: TBytes;
  LMagic, LCount, LOrigTable, LTransTable: Cardinal;
  LBigEndian: Boolean;
  I: Cardinal;
  LOrigLen, LOrigOff, LTransLen, LTransOff: Cardinal;
  LOrigStr, LTransStr: string;
  LByteLen: Int64;
begin
  Result := False;
  FEntries.Clear;
  if (AFileName = '') or (not TFile.Exists(AFileName)) then
    Exit;

  LBytes := TFile.ReadAllBytes(AFileName);
  LByteLen := Length(LBytes);
  if LByteLen < 28 then
    Exit;

  LMagic := ReadUInt32(LBytes, 0, False);
  if LMagic = MO_MAGIC_LE then
    LBigEndian := False
  else if LMagic = MO_MAGIC_BE then
    LBigEndian := True
  else
    Exit;

  LCount := ReadUInt32(LBytes, 8, LBigEndian);
  LOrigTable := ReadUInt32(LBytes, 12, LBigEndian);
  LTransTable := ReadUInt32(LBytes, 16, LBigEndian);

  if (Int64(LOrigTable) + Int64(LCount) * 8 > LByteLen) or
     (Int64(LTransTable) + Int64(LCount) * 8 > LByteLen) then
    Exit;

  FEntries.Capacity := Integer(LCount);
  if LCount > 0 then
    for I := 0 to LCount - 1 do
    begin
      LOrigLen := ReadUInt32(LBytes, Integer(LOrigTable + I * 8), LBigEndian);
      LOrigOff := ReadUInt32(LBytes, Integer(LOrigTable + I * 8 + 4), LBigEndian);
      LTransLen := ReadUInt32(LBytes, Integer(LTransTable + I * 8), LBigEndian);
      LTransOff := ReadUInt32(LBytes, Integer(LTransTable + I * 8 + 4), LBigEndian);
      LOrigStr := ReadUtf8(LBytes, Integer(LOrigOff), Integer(LOrigLen));
      LTransStr := ReadUtf8(LBytes, Integer(LTransOff), Integer(LTransLen));
      if (LOrigStr <> '') and (LTransStr <> '') then
        FEntries.AddOrSetValue(LOrigStr, LTransStr);
    end;
  Result := True;
end;

function TMoCatalog.Lookup(const AKey: string; out AValue: string): Boolean;
begin
  Result := FEntries.TryGetValue(AKey, AValue);
end;

{ TTrackNotifier }

constructor TTrackNotifier.Create(AOwnerInstance: TGnuGettextInstance);
begin
  inherited Create(nil);
  FOwnerInstance := AOwnerInstance;
end;

procedure TTrackNotifier.Notification(AComponent: TComponent; Operation: TOperation);
begin
  inherited Notification(AComponent, Operation);
  if (Operation = opRemove) and (FOwnerInstance <> nil) and (AComponent <> nil) then
    FOwnerInstance.RemoveTrackedObject(AComponent);
end;

{ TGnuGettextInstance }

constructor TGnuGettextInstance.Create;
begin
  inherited Create;
  FCurrentDomain := 'default';
  FCurrentLanguage := '';
  FLock := TCriticalSection.Create;
  FDomainDirs := TDictionary<string, string>.Create;
  FCatalogs := TObjectDictionary<string, TMoCatalog>.Create([doOwnsValues]);
  FIgnoredObjects := TDictionary<TObject, Byte>.Create;
  FIgnoredClasses := TList<TClass>.Create;
  FIgnoredClassProps := TList<TIgnoredClassProp>.Create;
  FOriginalProps := TObjectDictionary<TObject, TOrigPropMap>.Create([doOwnsValues]);
  FNotifier := TTrackNotifier.Create(Self);
end;

destructor TGnuGettextInstance.Destroy;
begin
  FNotifier.Free;
  FOriginalProps.Free;
  FIgnoredClassProps.Free;
  FIgnoredClasses.Free;
  FIgnoredObjects.Free;
  FCatalogs.Free;
  FDomainDirs.Free;
  FLock.Free;
  inherited Destroy;
end;

function TGnuGettextInstance.NormalizeLang(const ALanguageCode: string): string;
begin
  Result := StringReplace(Trim(ALanguageCode), '-', '_', [rfReplaceAll]);
end;

procedure TGnuGettextInstance.BindTextDomain(const szDomain, szDirectory: string);
var
  LDomain: string;
begin
  LDomain := Trim(szDomain);
  if LDomain = '' then
    Exit;
  TCriticalSection(FLock).Enter;
  try
    TDictionary<string, string>(FDomainDirs).AddOrSetValue(LDomain, ExcludeTrailingPathDelimiter(Trim(szDirectory)));
    TObjectDictionary<string, TMoCatalog>(FCatalogs).Clear;
  finally
    TCriticalSection(FLock).Leave;
  end;
end;

procedure TGnuGettextInstance.TextDomain(const szDomain: string);
begin
  TCriticalSection(FLock).Enter;
  try
    FCurrentDomain := Trim(szDomain);
  finally
    TCriticalSection(FLock).Leave;
  end;
end;

procedure TGnuGettextInstance.UseLanguage(const LanguageCode: string);
begin
  TCriticalSection(FLock).Enter;
  try
    FCurrentLanguage := NormalizeLang(LanguageCode);
  finally
    TCriticalSection(FLock).Leave;
  end;
end;

function TGnuGettextInstance.GetCurrentLanguage: string;
begin
  TCriticalSection(FLock).Enter;
  try
    Result := FCurrentLanguage;
  finally
    TCriticalSection(FLock).Leave;
  end;
end;

function TGnuGettextInstance.GetCurrentLanguageCode: string;
var
  LPos: Integer;
begin
  Result := GetCurrentLanguage;
  LPos := Pos('_', Result);
  if LPos > 0 then
    Result := Copy(Result, 1, LPos - 1);
  if Result = '' then
    Result := 'en';
end;

function TGnuGettextInstance.ResolveMoPath(const ADomain, ALang: string): string;
var
  LDir, LBase, LCandidate: string;
  LPos: Integer;
begin
  Result := '';
  if (ADomain = '') or (ALang = '') then
    Exit;
  if not TDictionary<string, string>(FDomainDirs).TryGetValue(ADomain, LDir) then
    Exit;
  if LDir = '' then
    Exit;

  LCandidate := TPath.Combine(TPath.Combine(TPath.Combine(LDir, ALang), 'LC_MESSAGES'), ADomain + '.mo');
  if TFile.Exists(LCandidate) then
    Exit(LCandidate);

  LPos := Pos('_', ALang);
  if LPos > 0 then
  begin
    LBase := Copy(ALang, 1, LPos - 1);
    LCandidate := TPath.Combine(TPath.Combine(TPath.Combine(LDir, LBase), 'LC_MESSAGES'), ADomain + '.mo');
    if TFile.Exists(LCandidate) then
      Exit(LCandidate);
  end;
end;

function TGnuGettextInstance.GetCatalog(const ADomain: string): TObject;
var
  LDomain, LKey, LPath: string;
  LCatalog: TMoCatalog;
begin
  LDomain := Trim(ADomain);
  if LDomain = '' then
    LDomain := FCurrentDomain;
  if (LDomain = '') or (FCurrentLanguage = '') then
    Exit(nil);

  LKey := LDomain + '|' + FCurrentLanguage;
  if TObjectDictionary<string, TMoCatalog>(FCatalogs).TryGetValue(LKey, LCatalog) then
    Exit(LCatalog);

  LCatalog := TMoCatalog.Create;
  LPath := ResolveMoPath(LDomain, FCurrentLanguage);
  if LPath <> '' then
    LCatalog.LoadFromFile(LPath);
  TObjectDictionary<string, TMoCatalog>(FCatalogs).AddOrSetValue(LKey, LCatalog);
  Result := LCatalog;
end;

function TGnuGettextInstance.Translate(const ADomain, szMsgId: string): string;
var
  LCatalog: TMoCatalog;
begin
  Result := szMsgId;
  if szMsgId = '' then
    Exit;
  TCriticalSection(FLock).Enter;
  try
    LCatalog := TMoCatalog(GetCatalog(ADomain));
    if (LCatalog <> nil) and LCatalog.Lookup(szMsgId, Result) then
      Exit;
    Result := szMsgId;
  finally
    TCriticalSection(FLock).Leave;
  end;
end;

function TGnuGettextInstance.TranslateContext(const ADomain, szMsgCtxt, szMsgId: string): string;
var
  LCatalog: TMoCatalog;
  LKey: string;
begin
  Result := szMsgId;
  if szMsgId = '' then
    Exit;
  LKey := szMsgCtxt + #4 + szMsgId;
  TCriticalSection(FLock).Enter;
  try
    LCatalog := TMoCatalog(GetCatalog(ADomain));
    if (LCatalog <> nil) and LCatalog.Lookup(LKey, Result) then
      Exit;
    Result := szMsgId;
  finally
    TCriticalSection(FLock).Leave;
  end;
end;

function TGnuGettextInstance.TranslatePlural(const ADomain, singular, plural: string; Number: LongInt): string;
var
  LCatalog: TMoCatalog;
  LKey, LVal: string;
  LParts: TArray<string>;
begin
  if Number = 1 then
    Result := singular
  else
    Result := plural;
  LKey := singular + #0 + plural;
  TCriticalSection(FLock).Enter;
  try
    LCatalog := TMoCatalog(GetCatalog(ADomain));
    if (LCatalog <> nil) and LCatalog.Lookup(LKey, LVal) and (LVal <> '') then
    begin
      LParts := LVal.Split([#0]);
      if Length(LParts) = 1 then
        Result := LParts[0]
      else if (Number = 1) and (Length(LParts) > 0) then
        Result := LParts[0]
      else if Length(LParts) > 1 then
        Result := LParts[1];
    end;
  finally
    TCriticalSection(FLock).Leave;
  end;
end;

function TGnuGettextInstance.IsObjectIgnored(const AObj: TObject): Boolean;
begin
  Result := TDictionary<TObject, Byte>(FIgnoredObjects).ContainsKey(AObj);
end;

function TGnuGettextInstance.IsClassIgnored(const AObj: TObject): Boolean;
var
  I: Integer;
  LList: TList<TClass>;
begin
  Result := False;
  LList := TList<TClass>(FIgnoredClasses);
  for I := 0 to LList.Count - 1 do
    if AObj.InheritsFrom(LList[I]) then
      Exit(True);
end;

function TGnuGettextInstance.IsPropertyIgnored(const AObj: TObject; const APropName: string): Boolean;
var
  I: Integer;
  LList: TList<TIgnoredClassProp>;
begin
  Result := False;
  LList := TList<TIgnoredClassProp>(FIgnoredClassProps);
  for I := 0 to LList.Count - 1 do
    if AObj.InheritsFrom(LList[I].IgnClass) and SameText(LList[I].PropName, APropName) then
      Exit(True);
end;

procedure TGnuGettextInstance.RemoveTrackedObject(const AComp: TComponent);
begin
  TCriticalSection(FLock).Enter;
  try
    TDictionary<TObject, Byte>(FIgnoredObjects).Remove(AComp);
    TObjectDictionary<TObject, TOrigPropMap>(FOriginalProps).Remove(AComp);
  finally
    TCriticalSection(FLock).Leave;
  end;
end;

procedure TGnuGettextInstance.TranslateObjectTree(const ARoot: TObject; const ADomain: string;
  const ARecapture: Boolean; const AVisited: TObject);
var
  LVisited: TDictionary<TObject, Byte>;
  LPropMap: TOrigPropMap;
  LPropInfo: PPropInfo;
  LPropName, LOrigVal, LTransVal: string;
  I: Integer;
  LComp: TComponent;
  LFmxObj: TFmxObject;
begin
  if ARoot = nil then
    Exit;
  LVisited := TDictionary<TObject, Byte>(AVisited);
  if LVisited.ContainsKey(ARoot) then
    Exit;
  LVisited.Add(ARoot, 1);

  if IsObjectIgnored(ARoot) or IsClassIgnored(ARoot) then
    Exit;

  if ARoot is TComponent then
    TComponent(ARoot).FreeNotification(FNotifier);

  LPropMap := nil;
  TObjectDictionary<TObject, TOrigPropMap>(FOriginalProps).TryGetValue(ARoot, LPropMap);

  for I := Low(TRANSLATABLE_PROPS) to High(TRANSLATABLE_PROPS) do
  begin
    LPropName := TRANSLATABLE_PROPS[I];
    if IsPropertyIgnored(ARoot, LPropName) then
      Continue;
    LPropInfo := GetPropInfo(ARoot.ClassInfo, LPropName);
    if (LPropInfo = nil) or (LPropInfo^.PropType = nil) then
      Continue;
    if not (LPropInfo^.PropType^.Kind in [tkUString, tkLString, tkWString, tkString]) then
      Continue;
    if LPropInfo^.SetProc = nil then
      Continue;

    if (LPropMap <> nil) and LPropMap.TryGetValue(LPropName, LOrigVal) then
    begin
      // Always translate from the originally captured string so language switching is reversible.
    end
    else
    begin
      if (not ARecapture) and (LPropMap <> nil) then
        Continue;
      LOrigVal := GetStrProp(ARoot, LPropInfo);
      if LOrigVal = '' then
        Continue;
      if LPropMap = nil then
      begin
        LPropMap := TOrigPropMap.Create;
        TObjectDictionary<TObject, TOrigPropMap>(FOriginalProps).Add(ARoot, LPropMap);
      end;
      LPropMap.AddOrSetValue(LPropName, LOrigVal);
    end;

    if LOrigVal <> '' then
    begin
      LTransVal := Translate(ADomain, LOrigVal);
      if GetStrProp(ARoot, LPropInfo) <> LTransVal then
        SetStrProp(ARoot, LPropInfo, LTransVal);
    end;
  end;

  if ARoot is TComponent then
  begin
    LComp := TComponent(ARoot);
    for I := 0 to LComp.ComponentCount - 1 do
      TranslateObjectTree(LComp.Components[I], ADomain, ARecapture, AVisited);
  end;

  if ARoot is TFmxObject then
  begin
    LFmxObj := TFmxObject(ARoot);
    for I := 0 to LFmxObj.ChildrenCount - 1 do
      TranslateObjectTree(LFmxObj.Children[I], ADomain, ARecapture, AVisited);
  end;
end;

procedure TGnuGettextInstance.TranslateComponent(AnObject: TComponent; const ATextDomain: string);
var
  LVisited: TDictionary<TObject, Byte>;
begin
  if AnObject = nil then
    Exit;
  LVisited := TDictionary<TObject, Byte>.Create;
  try
    TranslateObjectTree(AnObject, ATextDomain, True, LVisited);
  finally
    LVisited.Free;
  end;
end;

procedure TGnuGettextInstance.RetranslateComponent(AnObject: TComponent; const ATextDomain: string);
var
  LVisited: TDictionary<TObject, Byte>;
begin
  if AnObject = nil then
    Exit;
  LVisited := TDictionary<TObject, Byte>.Create;
  try
    TranslateObjectTree(AnObject, ATextDomain, True, LVisited);
  finally
    LVisited.Free;
  end;
end;

procedure TGnuGettextInstance.TP_Ignore(AnObject: TObject; const Name: string);
begin
  if AnObject = nil then
    Exit;
  TCriticalSection(FLock).Enter;
  try
    TDictionary<TObject, Byte>(FIgnoredObjects).AddOrSetValue(AnObject, 1);
  finally
    TCriticalSection(FLock).Leave;
  end;
  if AnObject is TComponent then
    TComponent(AnObject).FreeNotification(FNotifier);
end;

procedure TGnuGettextInstance.TP_GlobalIgnoreClassProperty(IgnClass: TClass; const PropertyName: string);
var
  LItem: TIgnoredClassProp;
begin
  if (IgnClass = nil) or (Trim(PropertyName) = '') then
    Exit;
  LItem.IgnClass := IgnClass;
  LItem.PropName := Trim(PropertyName);
  TCriticalSection(FLock).Enter;
  try
    TList<TIgnoredClassProp>(FIgnoredClassProps).Add(LItem);
  finally
    TCriticalSection(FLock).Leave;
  end;
end;

procedure TGnuGettextInstance.TP_GlobalIgnoreClass(IgnClass: TClass);
begin
  if IgnClass = nil then
    Exit;
  TCriticalSection(FLock).Enter;
  try
    if TList<TClass>(FIgnoredClasses).IndexOf(IgnClass) < 0 then
      TList<TClass>(FIgnoredClasses).Add(IgnClass);
  finally
    TCriticalSection(FLock).Leave;
  end;
end;

function _(const szMsgId: string): string;
begin
  Result := DefaultInstance.Translate('', szMsgId);
end;

function gettext(const szMsgId: string): string;
begin
  Result := DefaultInstance.Translate('', szMsgId);
end;

function dgettext(const szDomain, szMsgId: string): string;
begin
  Result := DefaultInstance.Translate(szDomain, szMsgId);
end;

function ngettext(const singular, plural: string; Number: LongInt): string;
begin
  Result := DefaultInstance.TranslatePlural('', singular, plural, Number);
end;

function dngettext(const szDomain, singular, plural: string; Number: LongInt): string;
begin
  Result := DefaultInstance.TranslatePlural(szDomain, singular, plural, Number);
end;

function pgettext(const szMsgCtxt, szMsgId: string): string;
begin
  Result := DefaultInstance.TranslateContext('', szMsgCtxt, szMsgId);
end;

function dpgettext(const szDomain, szMsgCtxt, szMsgId: string): string;
begin
  Result := DefaultInstance.TranslateContext(szDomain, szMsgCtxt, szMsgId);
end;

procedure BindTextDomain(const szDomain, szDirectory: string);
begin
  DefaultInstance.BindTextDomain(szDomain, szDirectory);
end;

procedure TextDomain(const szDomain: string);
begin
  DefaultInstance.TextDomain(szDomain);
end;

procedure UseLanguage(const LanguageCode: string);
begin
  DefaultInstance.UseLanguage(LanguageCode);
end;

function GetCurrentLanguage: string;
begin
  Result := DefaultInstance.GetCurrentLanguage;
end;

function GetCurrentLanguageCode: string;
begin
  Result := DefaultInstance.GetCurrentLanguageCode;
end;

procedure TranslateComponent(AnObject: TComponent; const ATextDomain: string);
begin
  DefaultInstance.TranslateComponent(AnObject, ATextDomain);
end;

procedure RetranslateComponent(AnObject: TComponent; const ATextDomain: string);
begin
  DefaultInstance.RetranslateComponent(AnObject, ATextDomain);
end;

procedure TP_Ignore(AnObject: TObject; const Name: string);
begin
  DefaultInstance.TP_Ignore(AnObject, Name);
end;

procedure TP_GlobalIgnoreClassProperty(IgnClass: TClass; const PropertyName: string);
begin
  DefaultInstance.TP_GlobalIgnoreClassProperty(IgnClass, PropertyName);
end;

procedure TP_GlobalIgnoreClass(IgnClass: TClass);
begin
  DefaultInstance.TP_GlobalIgnoreClass(IgnClass);
end;

procedure AddDomainForResourceString(const Domain: string);
begin
end;

initialization
  DefaultInstance := TGnuGettextInstance.Create;

finalization
  DefaultInstance.Free;

