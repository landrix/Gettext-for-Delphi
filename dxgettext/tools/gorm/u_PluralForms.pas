unit u_PluralForms;

{ The plural forms of a language, as given by the header line of a .po file

    Plural-Forms: nplurals=3; plural=(n%10==1 && n%100!=11 ? 0 : n%10>=2 && n%10<=4 && (n%100<10 || n%100>=20) ? 1 : 2);

  TPluralForms reads such a value and tells which form is used for a number.
  TryGetPluralFormsForLanguage gives the value for the languages of the table in the GNU gettext
  manual, for files whose header has no such line. }

interface

type
  TPluralForms = class
  private
    FCount: Integer;
    FExpression: string;
    FValid: Boolean;
  public
    ///<summary>
    /// Reads the value of a Plural-Forms header line, e.g. 'nplurals=2; plural=(n != 1);'.
    /// @param Value is the value, without 'Plural-Forms:'
    /// @returns True if it is valid: nplurals is at least 1 and the expression can be
    ///          evaluated </summary>
    function Parse(const _Value: string): Boolean;
    ///<summary>
    /// @returns the index of the plural form used for the number n, 0 if the forms are not
    ///          valid or the expression gives an index out of range </summary>
    function IndexFor(_n: Integer): Integer;
    ///<summary>
    /// Lists the first numbers from 0 on that use a plural form, e.g. '1, 21, 31, 41, 51, ...'.
    /// @param Index is the index of the plural form
    /// @param MaxNumbers is the number of numbers to list before '...'
    /// @returns the numbers separated by ', ', '' if no number up to 1000 uses the form or the
    ///          forms are not valid </summary>
    function Examples(_Index: Integer; _MaxNumbers: Integer = 6): string;
    ///<summary> The number of plural forms (nplurals), 0 if not valid </summary>
    property Count: Integer read FCount;
    ///<summary> The plural= expression </summary>
    property Expression: string read FExpression;
    property Valid: Boolean read FValid;
  end;

///<summary>
/// Evaluates a plural= expression, the C subset GNU gettext allows: the variable n, decimal
/// numbers, ! * / % + - < > <= >= == != && || ?: and parentheses. A division by zero gives 0.
/// @param Expression is the expression
/// @param n is the value of n
/// @param Value returns the result
/// @returns True if the expression could be evaluated, False on a syntax error </summary>
function EvaluatePluralExpression(const _Expression: string; _n: Int64; out _Value: Int64): Boolean;

///<summary>
/// Gives the value of the Plural-Forms header line for a language, from the table in the GNU
/// gettext manual.
/// @param Language is the language code of the file, e.g. 'de', 'pt_BR', 'sr@latin'
/// @param Value returns the value, e.g. 'nplurals=2; plural=(n != 1);'
/// @returns True if the language is in the table </summary>
function TryGetPluralFormsForLanguage(const _Language: string; out _Value: string): Boolean;

///<summary>
/// @returns the number of parts of a msgid or msgstr with plural forms (singular and plural, or
///          the translations of the forms), which TPoEntry keeps separated by PluralSplitter;
///          1 for a text without plural forms </summary>
function CountPluralParts(const _s: string): Integer;

///<summary>
/// @param s is a msgid or msgstr with parts separated by PluralSplitter
/// @param Index is the index of the part, from 0 on
/// @returns that part, '' if there are fewer parts </summary>
function GetPluralPart(const _s: string; _Index: Integer): string;

///<summary>
/// Replaces a part of a msgstr with plural forms.
/// @param s is the msgstr, its parts separated by PluralSplitter
/// @param Index is the index of the part to replace, from 0 on
/// @param Count is the number of parts the result has at least (nplurals)
/// @param Value is the new text of the part
/// @returns the new msgstr, '' if all its parts are empty (an untranslated entry) </summary>
function SetPluralPart(const _s: string; _Index, _Count: Integer; const _Value: string): string;

implementation

uses
  SysUtils,
  poparser;

type
  EPluralSyntax = class(Exception);

  // A recursive descent evaluator; it evaluates while it parses, both branches of ?:
  // included, which has no side effects.
  TPluralEvaluator = class
  private
    FText: string;
    FPos: Integer;
    FN: Int64;
    procedure SkipSpaces;
    function Peek(const _Token: string): Boolean;
    function Take(const _Token: string): Boolean;
    function Ternary: Int64;
    function LogicalOr: Int64;
    function LogicalAnd: Int64;
    function Equality: Int64;
    function Relation: Int64;
    function Additive: Int64;
    function Multiplicative: Int64;
    function Unary: Int64;
    function Primary: Int64;
  public
    function Evaluate(const _Text: string; _n: Int64): Int64;
  end;

function BoolToInt(_b: Boolean): Int64;
begin
  if _b then
    Result := 1
  else
    Result := 0;
end;

procedure TPluralEvaluator.SkipSpaces;
begin
  while (FPos <= Length(FText)) and ((FText[FPos] = ' ') or (FText[FPos] = #9)
    or (FText[FPos] = #10) or (FText[FPos] = #13)) do
    Inc(FPos);
end;

function TPluralEvaluator.Peek(const _Token: string): Boolean;
begin
  SkipSpaces;
  Result := Copy(FText, FPos, Length(_Token)) = _Token;
end;

function TPluralEvaluator.Take(const _Token: string): Boolean;
begin
  Result := Peek(_Token);
  if Result then
    Inc(FPos, Length(_Token));
end;

function TPluralEvaluator.Evaluate(const _Text: string; _n: Int64): Int64;
begin
  FText := _Text;
  FPos := 1;
  FN := _n;
  Result := Ternary;
  SkipSpaces;
  if FPos <= Length(FText) then
    raise EPluralSyntax.Create('unexpected text');
end;

function TPluralEvaluator.Ternary: Int64;
var
  Cond, a, b: Int64;
begin
  Cond := LogicalOr;
  if Take('?') then begin
    a := Ternary;
    if not Take(':') then
      raise EPluralSyntax.Create('":" expected');
    b := Ternary;
    if Cond <> 0 then
      Result := a
    else
      Result := b;
  end else
    Result := Cond;
end;

function TPluralEvaluator.LogicalOr: Int64;
var
  b: Int64;
begin
  Result := LogicalAnd;
  while Take('||') do begin
    b := LogicalAnd;
    Result := BoolToInt((Result <> 0) or (b <> 0));
  end;
end;

function TPluralEvaluator.LogicalAnd: Int64;
var
  b: Int64;
begin
  Result := Equality;
  while Take('&&') do begin
    b := Equality;
    Result := BoolToInt((Result <> 0) and (b <> 0));
  end;
end;

function TPluralEvaluator.Equality: Int64;
begin
  Result := Relation;
  while True do begin
    if Take('==') then
      Result := BoolToInt(Result = Relation)
    else if Take('!=') then
      Result := BoolToInt(Result <> Relation)
    else
      Break;
  end;
end;

function TPluralEvaluator.Relation: Int64;
begin
  Result := Additive;
  while True do begin
    // the two character operators first
    if Take('<=') then
      Result := BoolToInt(Result <= Additive)
    else if Take('>=') then
      Result := BoolToInt(Result >= Additive)
    else if Take('<') then
      Result := BoolToInt(Result < Additive)
    else if Take('>') then
      Result := BoolToInt(Result > Additive)
    else
      Break;
  end;
end;

function TPluralEvaluator.Additive: Int64;
begin
  Result := Multiplicative;
  while True do begin
    if Take('+') then
      Result := Result + Multiplicative
    else if Take('-') then
      Result := Result - Multiplicative
    else
      Break;
  end;
end;

function TPluralEvaluator.Multiplicative: Int64;
var
  b: Int64;
begin
  Result := Unary;
  while True do begin
    if Take('*') then
      Result := Result * Unary
    else if Take('/') then begin
      b := Unary;
      if b = 0 then
        Result := 0
      else
        Result := Result div b;
    end else if Take('%') then begin
      b := Unary;
      if b = 0 then
        Result := 0
      else
        Result := Result mod b;
    end else
      Break;
  end;
end;

function TPluralEvaluator.Unary: Int64;
begin
  // '!=' is not a negation
  if Peek('!') and not Peek('!=') then begin
    Take('!');
    Result := BoolToInt(Unary = 0);
  end else
    Result := Primary;
end;

function TPluralEvaluator.Primary: Int64;
var
  Start: Integer;
begin
  SkipSpaces;
  if Take('(') then begin
    Result := Ternary;
    if not Take(')') then
      raise EPluralSyntax.Create('")" expected');
  end else if Take('n') then
    Result := FN
  else if (FPos <= Length(FText)) and (FText[FPos] >= '0') and (FText[FPos] <= '9') then begin
    Start := FPos;
    while (FPos <= Length(FText)) and (FText[FPos] >= '0') and (FText[FPos] <= '9') do
      Inc(FPos);
    if not TryStrToInt64(Copy(FText, Start, FPos - Start), Result) then
      raise EPluralSyntax.Create('number too large');
  end else
    raise EPluralSyntax.Create('operand expected');
end;

function EvaluatePluralExpression(const _Expression: string; _n: Int64; out _Value: Int64): Boolean;
var
  Evaluator: TPluralEvaluator;
begin
  _Value := 0;
  Evaluator := TPluralEvaluator.Create;
  try
    try
      _Value := Evaluator.Evaluate(_Expression, _n);
      Result := True;
    except
      on EPluralSyntax do
        Result := False;
    end;
  finally
    FreeAndNil(Evaluator);
  end;
end;

{ TPluralForms }

function TPluralForms.Parse(const _Value: string): Boolean;
var
  s: string;
  p, q: Integer;
  Value: Int64;
begin
  FCount := 0;
  FExpression := '';
  FValid := False;
  s := LowerCase(_Value);

  p := Pos('nplurals', s);
  if p = 0 then
    Exit(False);
  Inc(p, Length('nplurals'));
  while (p <= Length(s)) and (s[p] = ' ') do
    Inc(p);
  if (p > Length(s)) or (s[p] <> '=') then
    Exit(False);
  Inc(p);
  q := p;
  while (q <= Length(s)) and (s[q] <> ';') do
    Inc(q);
  if not TryStrToInt(Trim(Copy(s, p, q - p)), FCount) or (FCount < 1) then begin
    FCount := 0;
    Exit(False);
  end;

  // 'plural' followed by '=', not the 'plural' in 'nplurals'
  p := q;
  while True do begin
    q := Pos('plural', Copy(s, p, MaxInt));
    if q = 0 then begin
      FCount := 0;
      Exit(False);
    end;
    p := p + q - 1 + Length('plural');
    while (p <= Length(s)) and (s[p] = ' ') do
      Inc(p);
    if (p <= Length(s)) and (s[p] = '=') then
      Break;
  end;
  // the expression itself contains no ';'
  FExpression := Copy(_Value, p + 1, MaxInt);
  q := Pos(';', FExpression);
  if q > 0 then
    FExpression := Copy(FExpression, 1, q - 1);
  FExpression := Trim(FExpression);

  FValid := (FExpression <> '') and EvaluatePluralExpression(FExpression, 1, Value);
  if not FValid then
    FCount := 0;
  Result := FValid;
end;

function TPluralForms.IndexFor(_n: Integer): Integer;
var
  Value: Int64;
begin
  Result := 0;
  if FValid and EvaluatePluralExpression(FExpression, _n, Value)
    and (Value >= 0) and (Value < FCount) then
    Result := Value;
end;

function TPluralForms.Examples(_Index: Integer; _MaxNumbers: Integer = 6): string;
var
  n, Found: Integer;
begin
  Result := '';
  if not FValid then
    Exit;
  Found := 0;
  for n := 0 to 1000 do begin
    if IndexFor(n) = _Index then begin
      if Found = _MaxNumbers then begin
        Result := Result + ', ...';
        Exit;
      end;
      if Result <> '' then
        Result := Result + ', ';
      Result := Result + IntToStr(n);
      Inc(Found);
    end;
  end;
end;

type
  TLanguagePlurals = record
    Languages: string; // space separated, lower case
    Value: string;
  end;

const
  // the table "Plural forms" in the GNU gettext manual, section "Additional functions for
  // plural forms"
  LanguagePlurals: array[0..10] of TLanguagePlurals = (
    (Languages: 'ja ko vi zh th';
     Value: 'nplurals=1; plural=0;'),
    (Languages: 'en de nl sv da no nb nn fo es pt it bg el fi et he eo hu tr ca';
     Value: 'nplurals=2; plural=(n != 1);'),
    (Languages: 'pt_br fr';
     Value: 'nplurals=2; plural=(n > 1);'),
    (Languages: 'lv';
     Value: 'nplurals=3; plural=(n%10==1 && n%100!=11 ? 0 : n != 0 ? 1 : 2);'),
    (Languages: 'ga';
     Value: 'nplurals=3; plural=n==1 ? 0 : n==2 ? 1 : 2;'),
    (Languages: 'ro';
     Value: 'nplurals=3; plural=n==1 ? 0 : (n==0 || (n%100 > 0 && n%100 < 20)) ? 1 : 2;'),
    (Languages: 'lt';
     Value: 'nplurals=3; plural=(n%10==1 && n%100!=11 ? 0 : n%10>=2 && (n%100<10 || n%100>=20) ? 1 : 2);'),
    (Languages: 'ru uk be sr hr bs';
     Value: 'nplurals=3; plural=(n%10==1 && n%100!=11 ? 0 : n%10>=2 && n%10<=4 && (n%100<10 || n%100>=20) ? 1 : 2);'),
    (Languages: 'cs sk';
     Value: 'nplurals=3; plural=(n==1) ? 0 : (n>=2 && n<=4) ? 1 : 2;'),
    (Languages: 'pl';
     Value: 'nplurals=3; plural=(n==1 ? 0 : n%10>=2 && n%10<=4 && (n%100<10 || n%100>=20) ? 1 : 2);'),
    (Languages: 'sl';
     Value: 'nplurals=4; plural=(n%100==1 ? 0 : n%100==2 ? 1 : n%100==3 || n%100==4 ? 2 : 3);')
  );

function TryGetPluralFormsForLanguage(const _Language: string; out _Value: string): Boolean;

  function TryFind(const _Code: string): Boolean;
  var
    i: Integer;
  begin
    for i := Low(LanguagePlurals) to High(LanguagePlurals) do
      if Pos(' ' + _Code + ' ', ' ' + LanguagePlurals[i].Languages + ' ') > 0 then begin
        _Value := LanguagePlurals[i].Value;
        Exit(True);
      end;
    Result := False;
  end;

var
  Code: string;
  p: Integer;
begin
  _Value := '';
  Code := LowerCase(Trim(_Language));
  // without the modifier and the codeset: 'sr@latin', 'de_DE.UTF-8'
  p := Pos('@', Code);
  if p > 0 then
    Code := Copy(Code, 1, p - 1);
  p := Pos('.', Code);
  if p > 0 then
    Code := Copy(Code, 1, p - 1);
  Code := StringReplace(Code, '-', '_', [rfReplaceAll]);
  if Code = '' then
    Exit(False);
  // the full code first (pt_BR), then the language alone
  if TryFind(Code) then
    Exit(True);
  p := Pos('_', Code);
  Result := (p > 0) and TryFind(Copy(Code, 1, p - 1));
end;

function CountPluralParts(const _s: string): Integer;
var
  i: Integer;
begin
  Result := 1;
  for i := 1 to Length(_s) do
    if _s[i] = PluralSplitter then
      Inc(Result);
end;

function GetPluralPart(const _s: string; _Index: Integer): string;
var
  i, Part, Start: Integer;
begin
  Result := '';
  Part := 0;
  Start := 1;
  for i := 1 to Length(_s) + 1 do begin
    if (i > Length(_s)) or (_s[i] = PluralSplitter) then begin
      if Part = _Index then begin
        Result := Copy(_s, Start, i - Start);
        Exit;
      end;
      Inc(Part);
      Start := i + 1;
    end;
  end;
end;

function SetPluralPart(const _s: string; _Index, _Count: Integer; const _Value: string): string;
var
  i, n: Integer;
  AllEmpty: Boolean;
  Part: string;
begin
  n := CountPluralParts(_s);
  if n < _Count then
    n := _Count;
  if n <= _Index then
    n := _Index + 1;
  Result := '';
  AllEmpty := True;
  for i := 0 to n - 1 do begin
    if i = _Index then
      Part := _Value
    else
      Part := GetPluralPart(_s, i);
    if Part <> '' then
      AllEmpty := False;
    if i > 0 then
      Result := Result + PluralSplitter;
    Result := Result + Part;
  end;
  if AllEmpty then
    Result := '';
end;

end.
