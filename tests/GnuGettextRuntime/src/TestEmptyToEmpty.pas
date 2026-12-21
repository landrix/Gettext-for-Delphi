unit TestEmptyToEmpty;

{ Unit tests for EmptyToEmpty and SearchAllDomains of TGnuGettextInstance.

  The translation of the empty string is the header of the mo file, unless EmptyToEmpty is set.
  SearchAllDomains makes gettext also look in the other known text domains: "Hello" is only
  translated in the domain bla (locale\de\LC_MESSAGES\bla.po); default.po of the same language
  only has "hello" in lower case.

  Each test uses an instance of its own, in German, with the domain bla bound to the locale
  directory next to the exe. }

interface

uses
  SysUtils,
  TestFramework,
  gnugettext;

type
  TTestEmptyToEmpty = class(TTestCase)
  private
    FInstance: TGnuGettextInstance;
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    procedure TestEmptyIsHeader;
    procedure TestEmptyToEmpty;
    procedure TestEmptyToEmptyWithSearchAllDomains;
    procedure TestOnlyCurrentDomain;
    procedure TestSearchAllDomains;
    procedure TestSearchAllDomainsFromOtherDomain;
  end;

function LocaleDir: string;

implementation

function LocaleDir: string;
begin
  Result := ExtractFilePath(ParamStr(0)) + 'locale';
end;

{ TTestEmptyToEmpty }

procedure TTestEmptyToEmpty.SetUp;
begin
  inherited;
  FInstance := TGnuGettextInstance.Create('de');
  FInstance.bindtextdomain('bla', LocaleDir);
end;

procedure TTestEmptyToEmpty.TearDown;
begin
  FreeAndNil(FInstance);
  inherited;
end;

procedure TTestEmptyToEmpty.TestEmptyIsHeader;
var
  Header: string;
begin
  FInstance.EmptyToEmpty := False;
  Header := FInstance.gettext('');
  CheckTrue(Pos('Project-Id-Version: GnuGettextRuntimeTest', Header) > 0, Header);
  CheckTrue(Pos('Content-Type: text/plain; charset=UTF-8', Header) > 0, Header);
end;

procedure TTestEmptyToEmpty.TestEmptyToEmpty;
begin
  FInstance.EmptyToEmpty := True;
  CheckEquals('', FInstance.gettext(''));
  // switched off again, the header comes back
  FInstance.EmptyToEmpty := False;
  CheckNotEquals('', FInstance.gettext(''));
end;

procedure TTestEmptyToEmpty.TestEmptyToEmptyWithSearchAllDomains;
begin
  FInstance.SearchAllDomains := True;
  FInstance.EmptyToEmpty := True;
  CheckEquals('', FInstance.gettext(''));
  FInstance.EmptyToEmpty := False;
  CheckNotEquals('', FInstance.gettext(''));
end;

procedure TTestEmptyToEmpty.TestOnlyCurrentDomain;
begin
  FInstance.SearchAllDomains := False;
  // the lookup is case sensitive: default.po has only "hello"
  CheckEquals('Hello', FInstance.gettext('Hello'));
  CheckEquals('Hallo', FInstance.gettext('hello'));
end;

procedure TTestEmptyToEmpty.TestSearchAllDomains;
begin
  FInstance.SearchAllDomains := True;
  CheckEquals('Hallo', FInstance.gettext('Hello'));
  // switched off again, only the current domain is searched
  FInstance.SearchAllDomains := False;
  CheckEquals('Hello', FInstance.gettext('Hello'));
end;

procedure TTestEmptyToEmpty.TestSearchAllDomainsFromOtherDomain;
begin
  // with bla as the current domain, "hello" is only found in default
  FInstance.SearchAllDomains := True;
  FInstance.textdomain('bla');
  CheckEquals('Hallo', FInstance.gettext('Hello'));
  CheckEquals('Hallo', FInstance.gettext('hello'));
end;

initialization
  RegisterTest(TTestEmptyToEmpty.Suite);
end.
