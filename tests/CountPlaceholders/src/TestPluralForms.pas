unit TestPluralForms;

{ Unit tests for gorm's u_PluralForms (the plural= expression of the Plural-Forms header, the
  table per language, the parts of a msgstr with plural forms) and for the warnings that
  PoTools.FindWarnings gives for the plural forms of an entry. }

interface

uses
  SysUtils,
  TestFramework,
  poparser,
  u_PluralForms;

type
  TTestPluralForms = class(TTestCase)
  private
    function Eval(const _Expression: string; _n: Int64): Int64;
    function FormsFor(const _Language: string): TPluralForms;
  published
    procedure TestOperators;
    procedure TestPrecedence;
    procedure TestDivisionByZero;
    procedure TestSyntaxErrors;
    procedure TestParse;
    procedure TestParseInvalid;
    procedure TestIndexForRussian;
    procedure TestIndexOutOfRange;
    procedure TestExamples;
    procedure TestLanguageTable;
    procedure TestTableEntriesValid;
    procedure TestPluralParts;
    procedure TestSetPluralPart;
    procedure TestWarningsPerForm;
  end;

implementation

uses
  PoTools;

{ TTestPluralForms }

function TTestPluralForms.Eval(const _Expression: string; _n: Int64): Int64;
begin
  CheckTrue(EvaluatePluralExpression(_Expression, _n, Result), 'syntax error in ' + _Expression);
end;

function TTestPluralForms.FormsFor(const _Language: string): TPluralForms;
var
  Value: string;
begin
  CheckTrue(TryGetPluralFormsForLanguage(_Language, Value), _Language + ' not in the table');
  Result := TPluralForms.Create;
  CheckTrue(Result.Parse(Value), 'invalid: ' + Value);
end;

procedure TTestPluralForms.TestOperators;
begin
  CheckEquals(0, Eval('0', 5));
  CheckEquals(5, Eval('n', 5));
  CheckEquals(1, Eval('n != 1', 5));
  CheckEquals(0, Eval('n != 1', 1));
  CheckEquals(1, Eval('n == 1', 1));
  CheckEquals(1, Eval('n > 1', 2));
  CheckEquals(0, Eval('n > 1', 1));
  CheckEquals(1, Eval('n >= 2', 2));
  CheckEquals(1, Eval('n < 2', 1));
  CheckEquals(1, Eval('n <= 2', 2));
  CheckEquals(3, Eval('n % 10', 23));
  CheckEquals(2, Eval('n / 10', 23));
  CheckEquals(26, Eval('n + 3', 23));
  CheckEquals(20, Eval('n - 3', 23));
  CheckEquals(46, Eval('n * 2', 23));
  CheckEquals(1, Eval('!0', 0));
  CheckEquals(0, Eval('!n', 3));
  CheckEquals(1, Eval('n && 1', 3));
  CheckEquals(0, Eval('n && 0', 3));
  CheckEquals(1, Eval('0 || n', 3));
  CheckEquals(7, Eval('n ? 7 : 8', 1));
  CheckEquals(8, Eval('n ? 7 : 8', 0));
end;

procedure TTestPluralForms.TestPrecedence;
begin
  CheckEquals(7, Eval('1 + 2 * 3', 0));
  CheckEquals(9, Eval('(1 + 2) * 3', 0));
  // ?: is right associative
  CheckEquals(0, Eval('n==1 ? 0 : n==2 ? 1 : 2', 1));
  CheckEquals(1, Eval('n==1 ? 0 : n==2 ? 1 : 2', 2));
  CheckEquals(2, Eval('n==1 ? 0 : n==2 ? 1 : 2', 3));
  // && binds closer than ||, == closer than &&
  CheckEquals(1, Eval('1 || 0 && 0', 0));
  CheckEquals(1, Eval('n%10==1 && n%100!=11', 21));
  CheckEquals(0, Eval('n%10==1 && n%100!=11', 11));
  CheckEquals(1, Eval('n < 10 == 1', 5));
end;

procedure TTestPluralForms.TestDivisionByZero;
begin
  CheckEquals(0, Eval('n / 0', 5));
  CheckEquals(0, Eval('n % 0', 5));
  // in the branch that is not taken
  CheckEquals(0, Eval('n == 0 ? 0 : 100 / n', 0));
end;

procedure TTestPluralForms.TestSyntaxErrors;
var
  Value: Int64;
begin
  CheckFalse(EvaluatePluralExpression('', 1, Value), 'empty');
  CheckFalse(EvaluatePluralExpression('n ==', 1, Value), 'n ==');
  CheckFalse(EvaluatePluralExpression('(n', 1, Value), '(n');
  CheckFalse(EvaluatePluralExpression('x', 1, Value), 'x');
  CheckFalse(EvaluatePluralExpression('n ? 1', 1, Value), 'n ? 1');
  CheckFalse(EvaluatePluralExpression('n 1', 1, Value), 'n 1');
end;

procedure TTestPluralForms.TestParse;
var
  pf: TPluralForms;
begin
  pf := TPluralForms.Create;
  try
    CheckTrue(pf.Parse('nplurals=2; plural=(n != 1);'));
    CheckEquals(2, pf.Count);
    CheckEquals('(n != 1)', pf.Expression);
    CheckEquals(0, pf.IndexFor(1));
    CheckEquals(1, pf.IndexFor(2));
    // spaces, upper case, no final semicolon
    CheckTrue(pf.Parse('NPlurals = 3 ; Plural = n==1 ? 0 : n==2 ? 1 : 2'));
    CheckEquals(3, pf.Count);
    CheckEquals(2, pf.IndexFor(5));
  finally
    pf.Free;
  end;
end;

procedure TTestPluralForms.TestParseInvalid;
var
  pf: TPluralForms;
begin
  pf := TPluralForms.Create;
  try
    CheckFalse(pf.Parse(''), 'empty');
    CheckFalse(pf.Parse('nplurals=0; plural=0;'), 'nplurals=0');
    CheckFalse(pf.Parse('nplurals=x; plural=0;'), 'nplurals=x');
    CheckFalse(pf.Parse('nplurals=2;'), 'no plural=');
    CheckFalse(pf.Parse('nplurals=2; plural=(n !=;'), 'broken expression');
    CheckFalse(pf.Valid);
    CheckEquals(0, pf.Count);
    CheckEquals(0, pf.IndexFor(5));
    CheckEquals('', pf.Examples(0));
  finally
    pf.Free;
  end;
end;

procedure TTestPluralForms.TestIndexForRussian;
var
  pf: TPluralForms;
begin
  pf := FormsFor('ru');
  try
    CheckEquals(3, pf.Count);
    CheckEquals(0, pf.IndexFor(1));
    CheckEquals(1, pf.IndexFor(2));
    CheckEquals(1, pf.IndexFor(4));
    CheckEquals(2, pf.IndexFor(5));
    CheckEquals(2, pf.IndexFor(11));
    CheckEquals(2, pf.IndexFor(12));
    CheckEquals(0, pf.IndexFor(21));
    CheckEquals(1, pf.IndexFor(22));
    CheckEquals(2, pf.IndexFor(111));
    CheckEquals(2, pf.IndexFor(0));
  finally
    pf.Free;
  end;
end;

procedure TTestPluralForms.TestIndexOutOfRange;
var
  pf: TPluralForms;
begin
  pf := TPluralForms.Create;
  try
    CheckTrue(pf.Parse('nplurals=2; plural=n;'));
    CheckEquals(1, pf.IndexFor(1));
    CheckEquals(0, pf.IndexFor(2), 'out of range');
  finally
    pf.Free;
  end;
end;

procedure TTestPluralForms.TestExamples;
var
  pf: TPluralForms;
begin
  pf := FormsFor('ru');
  try
    CheckEquals('1, 21, 31, 41, 51, 61, ...', pf.Examples(0));
    CheckEquals('2, 3, 4, 22, 23, 24, ...', pf.Examples(1));
    CheckEquals('0, 5, 6, 7, 8, 9, ...', pf.Examples(2));
    CheckEquals('1, 21, ...', pf.Examples(0, 2), 'MaxNumbers');
  finally
    pf.Free;
  end;
  pf := FormsFor('en');
  try
    CheckEquals('1', pf.Examples(0));
    CheckEquals('0, 2, 3, 4, 5, 6, ...', pf.Examples(1));
  finally
    pf.Free;
  end;
  pf := TPluralForms.Create;
  try
    // a form that no number uses
    CheckTrue(pf.Parse('nplurals=3; plural=n==1 ? 0 : 1;'));
    CheckEquals('', pf.Examples(2));
  finally
    pf.Free;
  end;
end;

procedure TTestPluralForms.TestLanguageTable;
var
  Value: string;
begin
  CheckTrue(TryGetPluralFormsForLanguage('de', Value));
  CheckEquals('nplurals=2; plural=(n != 1);', Value);
  CheckTrue(TryGetPluralFormsForLanguage('de_DE', Value));
  CheckEquals('nplurals=2; plural=(n != 1);', Value);
  CheckTrue(TryGetPluralFormsForLanguage('pt', Value));
  CheckEquals('nplurals=2; plural=(n != 1);', Value);
  CheckTrue(TryGetPluralFormsForLanguage('pt_BR', Value));
  CheckEquals('nplurals=2; plural=(n > 1);', Value);
  CheckTrue(TryGetPluralFormsForLanguage('FR', Value));
  CheckEquals('nplurals=2; plural=(n > 1);', Value);
  CheckTrue(TryGetPluralFormsForLanguage('sr@latin', Value));
  CheckTrue(Pos('nplurals=3', Value) = 1, Value);
  CheckTrue(TryGetPluralFormsForLanguage('zh_CN.UTF-8', Value));
  CheckEquals('nplurals=1; plural=0;', Value);
  CheckTrue(TryGetPluralFormsForLanguage('de-AT', Value));
  CheckFalse(TryGetPluralFormsForLanguage('xx', Value), 'xx');
  CheckEquals('', Value);
  CheckFalse(TryGetPluralFormsForLanguage('', Value), 'empty');
  // 'p' alone must not match 'pt' or 'pl'
  CheckFalse(TryGetPluralFormsForLanguage('p', Value), 'p');
end;

procedure TTestPluralForms.TestTableEntriesValid;
const
  Languages: array[0..10] of string = ('ja', 'en', 'fr', 'lv', 'ga', 'ro', 'lt', 'ru', 'cs', 'pl', 'sl');
var
  i, Form: Integer;
  pf: TPluralForms;
begin
  // every entry parses, and every form is used by a number up to 1000
  for i := Low(Languages) to High(Languages) do begin
    pf := FormsFor(Languages[i]);
    try
      for Form := 0 to pf.Count - 1 do
        CheckNotEquals('', pf.Examples(Form), Languages[i] + ' form ' + IntToStr(Form));
    finally
      pf.Free;
    end;
  end;
end;

procedure TTestPluralForms.TestPluralParts;
begin
  CheckEquals(1, CountPluralParts(''));
  CheckEquals(1, CountPluralParts('file'));
  CheckEquals(2, CountPluralParts('file' + PluralSplitter + 'files'));
  CheckEquals(3, CountPluralParts('a' + PluralSplitter + PluralSplitter + 'c'));
  CheckEquals('file', GetPluralPart('file' + PluralSplitter + 'files', 0));
  CheckEquals('files', GetPluralPart('file' + PluralSplitter + 'files', 1));
  CheckEquals('', GetPluralPart('file' + PluralSplitter + 'files', 2));
  CheckEquals('', GetPluralPart('a' + PluralSplitter + PluralSplitter + 'c', 1));
  CheckEquals('c', GetPluralPart('a' + PluralSplitter + PluralSplitter + 'c', 2));
  CheckEquals('x', GetPluralPart('x', 0));
end;

procedure TTestPluralForms.TestSetPluralPart;
begin
  // an untranslated entry gets all forms
  CheckEquals('a' + PluralSplitter + PluralSplitter, SetPluralPart('', 0, 3, 'a'));
  CheckEquals(PluralSplitter + 'b' + PluralSplitter, SetPluralPart('', 1, 3, 'b'));
  CheckEquals('a' + PluralSplitter + 'B', SetPluralPart('a' + PluralSplitter + 'b', 1, 2, 'B'));
  // forms beyond Count are kept
  CheckEquals('a' + PluralSplitter + 'b' + PluralSplitter + 'C',
    SetPluralPart('a' + PluralSplitter + 'b' + PluralSplitter + 'c', 2, 2, 'C'));
  // all forms empty: untranslated
  CheckEquals('', SetPluralPart('a' + PluralSplitter, 0, 2, ''));
  CheckEquals('', SetPluralPart('', 0, 2, ''));
end;

procedure TTestPluralForms.TestWarningsPerForm;
var
  Item: TPoEntry;
begin
  Item := TPoEntry.Create;
  try
    Item.MsgId := 'One file' + PluralSplitter + '%d files';
    // form 0 with %d (Russian 1, 21, 31, ...) matches the plural: no warning
    Item.MsgStr := '%d fajl' + PluralSplitter + '%d fajla' + PluralSplitter + '%d fajlov';
    CheckEquals('', FindWarnings(Item));
    // form 0 like the singular: no warning either
    Item.MsgStr := 'Odin fajl' + PluralSplitter + '%d fajla' + PluralSplitter + '%d fajlov';
    CheckEquals('', FindWarnings(Item));
    // form 2 without %d
    Item.MsgStr := '%d fajl' + PluralSplitter + '%d fajla' + PluralSplitter + 'fajlov';
    CheckTrue(Pos('Plural form 2:', FindWarnings(Item)) > 0, FindWarnings(Item));
    CheckTrue(Pos('Plural form 0:', FindWarnings(Item)) = 0, FindWarnings(Item));
    CheckTrue(Pos('%d', FindWarnings(Item)) > 0, FindWarnings(Item));
    // empty forms give no warning
    Item.MsgStr := '%d fajl' + PluralSplitter + PluralSplitter;
    CheckEquals('', FindWarnings(Item));
    // a form with a %s instead of %d
    Item.MsgStr := '%d fajl' + PluralSplitter + '%s fajla' + PluralSplitter + '%d fajlov';
    CheckNotEquals('', FindWarnings(Item));
  finally
    Item.Free;
  end;
end;

initialization
  RegisterTest(TTestPluralForms.Suite);
end.
