{*------------------------------------------------------------------------------
  GNU gettext translation system for Delphi, Kylix, C++ Builder and others.
  All parts of the translation system are kept in this unit.

  @author Lars B. Dybdahl and others
  @version $LastChangedRevision: 220 $
  @see http://dxgettext.po.dk/
-------------------------------------------------------------------------------}
unit gnugettext;

{$IFDEF ANDROID}
{$I gnugettext_android.inc}
{$ELSE}
(**************************************************************)
(*                                                            *)
(*  (C) Copyright by Lars B. Dybdahl and others               *)
(*  E-mail: Lars@dybdahl.dk, phone +45 70201241               *)
(*                                                            *)
(*  Contributors: Peter Thornqvist, Troy Wolbrink,            *)
(*                Frank Andreas de Groot, Igor Siticov,       *)
(*                Jacques Garcia Vazquez, Igor Gitman,        *)
(*                Arvid Winkelsdorf, Andreas Hausladen,       *)
(*                Thomas Mueller (dummzeuch)                  *)
(*                Olivier Sannier (obones)                    *)
(*                Luebbe Onken (LO)                           *)
(*                                                            *)
(*  See http://dxgettext.po.dk/ for more information          *)
(*                                                            *)
(**************************************************************)

// $HeadURL: https://svn.code.sf.net/p/dxgettext/code/trunk/dxgettext/sample/gnugettext.pas $

// Redistribution and use in source and binary forms, with or without
// modification, are permitted provided that the following conditions are met:
//
// The names of any contributor may not be used to endorse or promote
// products derived from this software without specific prior written permission.
//
// THIS SOFTWARE IS PROVIDED BY THE COPYRIGHT HOLDERS AND CONTRIBUTORS "AS IS"
// AND ANY EXPRESS OR IMPLIED WARRANTIES, INCLUDING, BUT NOT LIMITED TO, THE
// IMPLIED WARRANTIES OF MERCHANTABILITY AND FITNESS FOR A PARTICULAR PURPOSE
// ARE DISCLAIMED. IN NO EVENT SHALL THE COPYRIGHT OWNER OR CONTRIBUTORS BE
// LIABLE FOR ANY DIRECT, INDIRECT, INCIDENTAL, SPECIAL, EXEMPLARY, OR CONSEQUENTIAL
// DAMAGES (INCLUDING, BUT NOT LIMITED TO, PROCUREMENT OF SUBSTITUTE GOODS OR
// SERVICES; LOSS OF USE, DATA, OR PROFITS; OR BUSINESS INTERRUPTION) HOWEVER
// CAUSED AND ON ANY THEORY OF LIABILITY, WHETHER IN CONTRACT, STRICT LIABILITY,
// OR TORT (INCLUDING NEGLIGENCE OR OTHERWISE) ARISING IN ANY WAY OUT OF THE USE
// OF THIS SOFTWARE, EVEN IF ADVISED OF THE POSSIBILITY OF SUCH DAMAGE.

interface

// Choosing the language: unless the program calls UseLanguage with a language, this unit uses
// the LANG environment variable or else, on Windows, the user's Regional format (the format of
// dates and numbers), which is not necessarily the language Windows displays. A program that
// calls UseWindowsLanguageList at its start uses the first language of the user's Windows
// language list (Settings, Language) that it has a translation for instead, as Windows itself
// does. This is not the default, so that existing programs keep their behaviour.

// If the conditional define DXGETTEXTDEBUG is defined, debugging log is activated.
// Use DefaultInstance.DebugLogToFile() to write the log to a file.
{.$define DXGETTEXTDEBUG}

// If the conditional define dx_ChangeProxyClassname is defined, THookedObjects.Proxify adds '!dx'
// to the class name. Default: off
{.$define dx_ChangeProxyClassname}

// If the conditional dx_EMPTY_TO_EMPTY is defined translating an empty string results in an
// empty string.
// This can also be set at runtime by setting the EmptyToEmpty field of a TGnuGettextInstance
// (e.g. the defaultInstance).
// The default behaviour is to return the header entry as per
// https://www.gnu.org/software/gettext/manual/html_node/PO-Files.html
{.$define dx_EMPTY_TO_EMPTY}

// Programs that are compiled with German Delphi will always show the German shortcut
// keys in menus and hints because the German RTL resourcestrings are not translated.
// This results in German menu shortcuts 'Strg+<X>', 'Umsch+<X>' to be shown instead of
// 'Ctrl+<X>', 'Shift+<X>', even if the applications language is not German.
//
// This function hooks into Vcl.Menus.ShortCutToText and replaces the German consts with
// their English counterparts if the current application language is *not* German.
// Tested with Rad Studio 10.2 Tokyo and 10.3.1 Rio
{.$define dx_German_Delphi_fix}

// If the conditional define dx_SupportsResources is defined, the .mo files can also be linked
// into the executable as Windows resources. The resource type is GNUGETTEXT_ followed by the
// domain, the resource name is the language, with '__' for '@' (brcc32 allows only letters,
// digits and '_' in names), e.g. in a .rc file compiled with brcc32 or rc.exe:
//   DE           GNUGETTEXT_DEFAULT "locale\de\LC_MESSAGES\default.mo"
//   PT_BR        GNUGETTEXT_DEFAULT "locale\pt_BR\LC_MESSAGES\default.mo"
//   SR_RS__LATIN GNUGETTEXT_DELPHI  "locale\sr_RS@latin\LC_MESSAGES\delphi.mo"
// Such a resource is used for its domain and language whatever directory the domain is bound
// to, and GetListOfLanguages lists it.
// Older versions of this unit used RCDATA resources named after the path of the file below the
// directory of the executable, e.g. LOCALE_DE_DEFAULT for locale\de\LC_MESSAGES\default.mo.
// They are still found, after the new names, unless dx_NEW_RESOURCE_NAME_ONLY is defined; the
// compiler warns as long as it is not. GetListOfLanguages lists such a resource only if the part
// between directory and domain has the form ll or ll_CC, since the name does not show where the
// directory ends and the language begins (LOCALE_DE_X_DEFAULT could be de_X of the domain
// default or de of the domain x_default).
// Be warned: This has not been thoroughly tested.
// Default is turned off.
{.$define dx_SupportsResources}
{.$define dx_NEW_RESOURCE_NAME_ONLY}
{$IFDEF dx_SupportsResources}
  {$IFNDEF dx_NEW_RESOURCE_NAME_ONLY}
    {$MESSAGE WARN 'gnugettext: dx_SupportsResources still looks for resources with the old names (e.g. LOCALE_DE_DEFAULT). Rename them (e.g. DE GNUGETTEXT_DEFAULT) and define dx_NEW_RESOURCE_NAME_ONLY.'}
  {$ENDIF}
{$ENDIF}

// With Delphi XE2 to XE7, this unit uses Vcl.Themes, so that translated controls keep their VCL
// style hooks. That links every program that uses it against a large part of the VCL, even a
// console program. If the conditional define dx_CONSOLE is defined, Vcl.Themes is left out.
// Define it for a console program, e.g. in the conditional defines of its project options, and
// build the project afterwards: a changed define does not recompile an existing gnugettext.dcu.
// Do not define it for a program that uses VCL styles: a translated control could then get the
// style hook of an ancestor class (e.g. a TMemo that of TCustomEdit) and be drawn wrongly.
// Delphi 6 to XE do not use the VCL anyway, and from Delphi XE8 on the style engine finds the
// style hooks itself, so this unit never uses Vcl.Themes there; dx_CONSOLE changes nothing for
// them. dx_German_Delphi_fix uses the VCL (Vcl.Menus) regardless.
// Default is turned off.
{.$define dx_CONSOLE}

{$ifdef VER140}
  // Delphi 6
  {$DEFINE dx_Hinstance_is_Integer}
  {$DEFINE dx_NativeInt_is_Integer}
  {$DEFINE dx_NativeUInt_is_Cardinal}
{$endif}
{$ifdef VER150}
  // Delphi 7
  {$DEFINE dx_has_Unsafe_Warnings}
  {$DEFINE dx_Hinstance_is_Integer}
  {$DEFINE dx_NativeInt_is_Integer}
  {$DEFINE dx_NativeUInt_is_Cardinal}
{$endif}
{$ifdef VER160}
  // Delphi 8
  {$DEFINE dx_has_Unsafe_Warnings}
  {$DEFINE dx_has_WideStrings}
  {$DEFINE dx_Hinstance_is_Integer}
  {$DEFINE dx_NativeInt_is_Integer}
  {$DEFINE dx_NativeUInt_is_Cardinal}
{$endif}
{$ifdef VER170}
  // Delphi 2005
  {$DEFINE dx_has_Unsafe_Warnings}
  {$DEFINE dx_has_WideStrings}
  {$DEFINE dx_Hinstance_is_Integer}
  {$DEFINE dx_NativeInt_is_Integer}
  {$DEFINE dx_NativeUInt_is_Cardinal}
{$endif}
{$ifdef VER180}
  {$ifndef VER185}
  // Delphi 2006
  {$DEFINE dx_has_Unsafe_Warnings}
  {$DEFINE dx_has_WideStrings}
  {$DEFINE dx_Hinstance_is_Integer}
  {$DEFINE dx_NativeInt_is_Integer}
  {$DEFINE dx_NativeUInt_is_Cardinal}
  {$DEFINE dx_has_Inline}
  {$endif}
{$endif}
{$ifdef VER185}
  // Delphi 2007
  {$DEFINE dx_has_Unsafe_Warnings}
  {$DEFINE dx_has_WideStrings}
  {$DEFINE dx_Hinstance_is_Integer}
  {$DEFINE dx_NativeInt_is_Integer}
  {$DEFINE dx_NativeUInt_is_Cardinal}
  {$DEFINE dx_has_Inline}
{$endif}
// there was no VER190 ??
{$ifdef VER200}
  // Delphi 2009, first version with Unicode
  {$DEFINE dx_has_Unsafe_Warnings}
  {$DEFINE dx_has_WideStrings}
  {$DEFINE dx_Hinstance_is_Integer}
  {$DEFINE dx_NativeInt_is_Integer}
  {$DEFINE dx_NativeUInt_is_Cardinal}
  {$DEFINE dx_has_Inline}
  {$DEFINE dx_StringList_has_OwnsObjects}
  {$DEFINE dx_has_LpVoid}
  {$DEFINE dx_has_StringBuilder}
{$endif}
{$ifdef VER210}
  // Delphi 2010
  {$DEFINE dx_has_Unsafe_Warnings}
  {$DEFINE dx_has_WideStrings}
  {$DEFINE dx_Hinstance_is_Integer}
  {$DEFINE dx_NativeInt_is_Integer}
  {$DEFINE dx_NativeUInt_is_Cardinal}
  {$DEFINE dx_has_Inline}
  {$DEFINE dx_StringList_has_OwnsObjects}
  {$DEFINE dx_has_LpVoid}
  {$DEFINE dx_has_StringBuilder}
{$endif}
{$ifdef VER220}
  // Delphi 2011/XE
  {$DEFINE dx_has_Unsafe_Warnings}
  {$DEFINE dx_has_WideStrings}
  {$DEFINE dx_Hinstance_is_Integer}
  {$DEFINE dx_NativeInt_is_Integer}
  {$DEFINE dx_NativeUInt_is_Cardinal}
  {$DEFINE dx_has_Inline}
  {$DEFINE dx_has_LpVoid}
  {$DEFINE dx_StringList_has_OwnsObjects}
  {$DEFINE dx_has_StringBuilder}
{$endif}
{$ifdef VER230}
  // Delphi 2012/XE2
  {$DEFINE dx_has_Unsafe_Warnings}
  {$DEFINE dx_has_WideStrings}
  {$DEFINE dx_StringList_has_OwnsObjects}
  {$DEFINE dx_has_Inline}
  {$DEFINE dx_has_LpVoid}
  {$DEFINE dx_has_VclThemes}
  {$DEFINE dx_has_StringBuilder}
  {$DEFINE dx_has_dotted_unitnames}
{$endif}
{$ifdef VER240}
  // Delphi 2013/XE3
  {$DEFINE dx_has_Unsafe_Warnings}
  {$DEFINE dx_has_WideStrings}
  {$DEFINE dx_StringList_has_OwnsObjects}
  {$DEFINE dx_GetStrProp_reads_unicode}
  {$DEFINE dx_has_Inline}
  {$DEFINE dx_has_LpVoid}
  {$DEFINE dx_has_VclThemes}
  {$DEFINE dx_has_StringBuilder}
  {$DEFINE dx_has_dotted_unitnames}
{$endif}
{$if CompilerVersion >= 25}
  // Delphi XE4 and up
  {$DEFINE dx_has_Unsafe_Warnings}
  {$DEFINE dx_has_WideStrings}
  {$DEFINE dx_StringList_has_OwnsObjects}
  {$DEFINE dx_GetStrProp_reads_unicode}
  {$DEFINE dx_has_Inline}
  {$DEFINE dx_has_LpVoid}
  // Up to Delphi XE7, the style engine looks up the style hook of a control by its exact class,
  // or else takes any registered ancestor, so Proxify registers the hook of the original class
  // for the proxy class. From XE8 on, it walks up the class parents and finds that hook itself;
  // Vcl.Themes is then not needed, and a console program is not linked against the VCL.
  {$if CompilerVersion < 29}
    {$DEFINE dx_has_VclThemes}
  {$ifend}
  {$DEFINE dx_midstr_in_AnsiStrings}
  {$DEFINE dx_has_StringBuilder}
  {$DEFINE dx_has_dotted_unitnames}
{$ifend}

{$ifdef dx_CONSOLE}
  // a console program: no VCL style hooks to register, see above
  {$UNDEF dx_has_VclThemes}
{$endif dx_CONSOLE}

{$ifdef dx_has_Unsafe_Warnings}
  {$WARN UNSAFE_TYPE OFF}
  {$WARN UNSAFE_CODE OFF}
  {$WARN UNSAFE_CAST OFF}
{$endif dx_has_Unsafe_Warnings}

// this unit does not compile if extended runtime type information is enabled
{$M-}

uses
{$ifdef MSWINDOWS}
  Windows,
{$else}
  Libc,
{$ifdef FPC}
  CWString,
{$endif}
{$endif}
{$IFDEF dx_midstr_in_AnsiStrings}
  System.AnsiStrings,
{$ENDIF dx_midstr_in_AnsiStrings}
{$IFDEF dx_has_WideStrings}
  WideStrings,
{$ENDIF dx_has_WideStrings}
  Types, Classes, StrUtils, SysUtils, TypInfo;

(*****************************************************************************)
(*                                                                           *)
(*  MAIN API                                                                 *)
(*                                                                           *)
(*****************************************************************************)

type
  {$IFNDEF UNICODE}
  UnicodeString=WideString;
  RawUtf8String=AnsiString;
  RawByteString=AnsiString;
  {$ELSE}
  RawUtf8String=RawByteString;
  {$ENDIF}
  DomainString=string;
  LanguageString=string;
  ComponentNameString=string;
  FilenameString=string;
  MsgIdString=UnicodeString;
  TranslatedUnicodeString=UnicodeString;

// Main GNU gettext functions. See documentation for instructions on how to use them.
function _(const szMsgId: MsgIdString): TranslatedUnicodeString;
function gettext(const szMsgId: MsgIdString): TranslatedUnicodeString;
function gettext_NoExtract(const szMsgId: MsgIdString): TranslatedUnicodeString;
function gettext_NoOp(const szMsgId: MsgIdString): TranslatedUnicodeString;
function gettext_AllDomains(const szMsgId: MsgIdString): TranslatedUnicodeString;
function dgettext(const szDomain: DomainString; const szMsgId: MsgIdString): TranslatedUnicodeString;
function dgettext_NoExtract(const szDomain: DomainString; const szMsgId: MsgIdString): TranslatedUnicodeString;
function dgettext_NoOp(const szDomain: DomainString; const szMsgId: MsgIdString): TranslatedUnicodeString;
function dngettext(const szDomain: DomainString; const singular,plural: MsgIdString; Number:longint): TranslatedUnicodeString;
function ngettext(const singular,plural: MsgIdString; Number:longint): TranslatedUnicodeString;
function ngettext_NoExtract(const singular,plural: MsgIdString; Number:longint): TranslatedUnicodeString;
function pgettext(const szMsgCtxt,szMsgId: MsgIdString): TranslatedUnicodeString;
function pdgettext(const szDomain: DomainString; const szMsgCtxt,szMsgId: MsgIdString): TranslatedUnicodeString;
function pngettext(const szMsgCtxt,singular,plural: MsgIdString; Number:longint): TranslatedUnicodeString;
function pdngettext(const szDomain: DomainString; const szMsgCtxt,singular,plural: MsgIdString; Number:longint): TranslatedUnicodeString;
procedure textdomain(const szDomain: DomainString);
function getcurrenttextdomain: DomainString;
procedure bindtextdomain(const szDomain: DomainString; const szDirectory: FilenameString);

// Set language to use
///<summary>
/// A LocaleName usually has the form ll_CC. Where ll is an ISO 639 two-letter language code,
/// and CC is an ISO 3166 two-letter country code.
/// For example, for German in Germany, ll is de, and CC is DE which results in de_DE
/// @param LocaleName is the language to use. '' means the one given by the LANG environment
///                   variable or else, on Windows, the user's Regional format (the format of
///                   dates and numbers), not the language Windows displays. This is also the
///                   language that is used when the program does not call UseLanguage.
/// @NOTE: UseWindowsLanguageList chooses from the user's Windows language list instead. </summary>
procedure UseLanguage(LocaleName: LanguageString);
///<summary>
/// Uses the first language of the user's Windows language list (Settings, Language, preferred
/// languages; Windows 8 and later) that has a translation in the current text domain or is
/// SourceLanguage, as Windows itself chooses the display language of a program. A translation
/// counts if it is found for ll_CC@modifier, ll@modifier, ll_CC or ll of an entry ll-CC (as a
/// directory, embedded with assemble or as a resource). The language set keeps the user's
/// region (pt_BR with a translation pt) unless the translation is only found under a name that
/// UseLanguage would not fall back to (sr@latin, fil). Without a match, the first entry of the
/// list is used (and so the untranslated texts, as far as this domain is concerned). Before
/// Windows 8, the list is replaced by the display language of Windows and the Regional format,
/// in this order. If the LANG environment variable is set, it is used, as by UseLanguage('').
/// On other systems this is UseLanguage('').
/// Call it after bindtextdomain and textdomain, since it looks for the translations where they
/// say, e.g. at the start of the program, before the first form is created. The language that is
/// used without such a call is that of UseLanguage('') (the Regional format); this function has
/// to be called explicitly, so that existing programs keep their behaviour.
/// Do not call it from the initialization of a DLL (its .dpr block or a unit's initialization
/// section), which runs under the loader lock: it starts the Windows Runtime, which may hang
/// there. Call it later, e.g. from a function the host calls after loading the DLL.
/// @param SourceLanguage is the language of the untranslated texts (the msgids), which needs
///                       no translation, e.g. 'en': if it comes first in the list, the texts
///                       stay untranslated, even if a translation into a later language
///                       exists. </summary>
procedure UseWindowsLanguageList(const SourceLanguage: LanguageString = 'en');
function GetCurrentLanguage:LanguageString; deprecated; // use GetCurrentLocaleName instead
///<summary>
/// @Returns the full locale name in the form ll_CC </summary>
function GetCurrentLocaleName: LanguageString;
///<summary>
/// @Returns the two letter language code of the current LocaleName </summary>
function GetCurrentLanguageCode: LanguageString;
///<summary>
/// @Returns the two letter language code of the given LocaleName </summary>
function LocaleNameToLanguageCode(const ALocaleName: LanguageString): LanguageString;

// Translates a component (form, frame etc.) to the currently selected language.
// Put TranslateComponent(self) in the OnCreate event of all your forms.
// See the manual for documentation on these functions
// These functions are not thread-safe: translate, retranslate and free translated objects in
// one thread only, normally the main thread. TranslateComponent remembers the original values
// and hooks the translated objects so it notices when they are freed; neither that nor the
// state of the TGnuGettextInstance it uses is protected against other threads.
type
  TTranslator=procedure (obj:TObject) of object;

procedure TP_Ignore(AnObject:TObject; const name:ComponentNameString);
procedure TP_IgnoreClass (IgnClass:TClass);
procedure TP_IgnoreClassProperty (IgnClass:TClass;const propertyname:ComponentNameString);
procedure TP_GlobalIgnoreClass (IgnClass:TClass);
function TP_TryGlobalIgnoreClass (IgnClass:TClass): boolean;
procedure TP_GlobalIgnoreClassProperty (IgnClass:TClass;const propertyname:ComponentNameString);
procedure TP_GlobalHandleClass (HClass:TClass;Handler:TTranslator);
procedure TP_Remember(AnObject: TObject; PropName:ComponentNameString; OldValue:TranslatedUnicodeString);
///<summary>
/// Translates the published string properties of a component, of the components it owns and
/// their TStrings properties into the current language, and remembers the original values, so
/// that RetranslateComponent can translate them again after the language has changed. The lines
/// of a list box, combo box or memo that cannot create its window, because it has no parent
/// window, are left untranslated.
/// @param AnObject is the component, usually a form, frame or data module
/// @param TextDomain is the text domain to translate with, '' for the current one (see the
///                   function TextDomain). It is kept for all later retranslations of the
///                   component. </summary>
procedure TranslateComponent(AnObject: TComponent; const TextDomain:DomainString='');
///<summary>
/// Translates a component again into the current language, from the original values that
/// TranslateComponent remembered, if the language has changed since the component was last
/// translated (or always, if RetranslateOnSameLanguage is set).
/// @param AnObject is the component, which TranslateComponent must have translated before
/// @param TextDomain is ignored: the component is translated again with the text domain that
///                   TranslateComponent used for it. Changing the domain alone does not
///                   retranslate anything. The parameter remains so that existing calls still
///                   compile.
/// @raises EGGProgrammingError if TranslateComponent has not translated AnObject before </summary>
procedure RetranslateComponent(AnObject: TComponent; const TextDomain:DomainString='');

// Add more domains that resourcestrings can be extracted from. If a translation
// is not found in the default domain, this domain will be searched, too.
// This is useful for adding mo files for certain runtime libraries and 3rd
// party component libraries
procedure AddDomainForResourceString (const domain:DomainString);
procedure RemoveDomainForResourceString (const domain:DomainString);

// Add more domains that component strings can be extracted from. If a translation
// is not found in the default domain, this domain will be searched, too.
// This is useful when an application inherits components from a 3rd
// party component libraries
procedure AddDomainForComponent (const domain:DomainString);
procedure RemoveDomainForComponent (const domain:DomainString);

// Unicode-enabled way to get resourcestrings, automatically translated
// Use like this: ws:=LoadResStringW(@NameOfResourceString);
function LoadResString(ResStringRec: PResStringRec): widestring;
function LoadResStringW(ResStringRec: PResStringRec): UnicodeString;
function PLoadResString(const szMsgCtxt: MsgIdString; ResStringRec: PResStringRec): widestring;
function PLoadResStringW(const szMsgCtxt: MsgIdString; ResStringRec: PResStringRec): UnicodeString;

// This returns an empty string if not translated or translator name is not specified.
function GetTranslatorNameAndEmail:TranslatedUnicodeString;


(*****************************************************************************)
(*                                                                           *)
(*  ADVANCED FUNCTIONALITY                                                   *)
(*                                                                           *)
(*****************************************************************************)

const
  DefaultTextDomain = 'default';

var
  ExecutableFilename: FilenameString; // This is set to paramstr(0) or the name of the DLL you are creating.

const
  PreferExternal             = False;       // Set to true, to prefer external *.mo over embedded translation
  UseMemoryMappedFiles       = True;        // Set to False, to use the mo-file as independent copy in memory (you can update the file while it is in use)
  ReReadMoFileOnSameLanguage = False;       // Set to True, to reread mo-file if the current language is selected again

const
  // Subversion source code version control version information
  VCSVersion='$LastChangedRevision: 220 $';

type
  ///<summary>
  /// The order in which gettext and ngettext search the text domains when SearchAllDomains of the
  /// TGnuGettextInstance is True. The known domains are those bound with bindtextdomain or looked
  /// up before, in the order in which that first happened.
  /// sadoError: not meant to be set; searches the known domains only.
  /// sadoCurrentFirst: the current domain, then the known domains (the default).
  /// sadoOtherCurrentDefault: the known domains other than the current and the default domain,
  ///                          then the current domain, then the default domain. This lets
  ///                          another domain override the translations of these two. </summary>
  TSearchAllDomainsOrder = ( sadoError,
                             sadoCurrentFirst,
                             sadoOtherCurrentDefault);

const
  // The former, misspelled name of sadoOtherCurrentDefault, kept so that existing code compiles
  sadoOtherCurentDefault = sadoOtherCurrentDefault deprecated;

type
  EGnuGettext=class(Exception);
  EGGProgrammingError=class(EGnuGettext);
  EGGComponentError=class(EGnuGettext);
  EGGIOError=class(EGnuGettext);
  EGGAnsi2WideConvError=class(EGnuGettext);

// This function will turn resourcestring hooks on or off, eventually with BPL file support.
// Please do not activate BPL file support when the package is in design mode.
const AutoCreateHooks=true;
procedure HookIntoResourceStrings (enabled:boolean=true; SupportPackages:boolean=false);




(*****************************************************************************)
(*                                                                           *)
(*  CLASS based implementation.                                              *)
(*  Use TGnuGettextInstance to have more than one language                   *)
(*  in your application at the same time                                     *)
(*                                                                           *)
(*****************************************************************************)

type
  TOnDebugLine = Procedure (Sender: TObject; const Line: String; var Discard: Boolean) of Object;  // Set Discard to false if output should still go to ordinary debug log
  TGetPluralForm=function (Number:Longint):Integer;
  TDebugLogger=procedure (line: string) of object;

{*------------------------------------------------------------------------------
  Handles .mo files, in separate files or inside the exe file.
  Don't use this class. It's for internal use.
-------------------------------------------------------------------------------}
  TMoFile=
    class /// Threadsafe. Only constructor and destructor are writing to memory
    private
      doswap: boolean;
      FPluralRule:TObject;
    public
      Users:Integer; /// Reference count. If it reaches zero, this object should be destroyed.
      constructor Create (const filename: FilenameString;
                          const Offset: int64; Size: int64;
                          const xUseMemoryMappedFiles: Boolean;
                          const ResName, ResType: string);
      destructor Destroy; override;
      function gettext(const msgid: RawUtf8String;var found:boolean): RawUtf8String; // uses mo file and utf-8
      property isSwappedArchitecture:boolean read doswap;
      // The plural rule of the Plural-Forms header (a TPluralRule, declared in the
      // implementation), nil if the catalogue has none or it cannot be parsed.
      property PluralRule:TObject read FPluralRule;
    private
      N, O, T: Cardinal; /// Values defined at http://www.linuxselfhelp.com/gnu/gettext/html_chapter/gettext_6.html
      startindex,startstep:integer;
      FUseMemoryMappedFiles: Boolean;
      mo: THandle;
      momapping: THandle;
      momemoryHandle:PAnsiChar;
      momemory: PAnsiChar;
      function autoswap32(i: cardinal): cardinal;
      function CardinalInMem(baseptr: PAnsiChar; Offset: Cardinal): Cardinal;
    end;

{*------------------------------------------------------------------------------
  Handles all issues regarding a specific domain.
  Don't use this class. It's for internal use.
-------------------------------------------------------------------------------}
  TDomain=
    class
    private
      Enabled:boolean;
      vDirectory: FilenameString;
      FUseMemoryMappedFiles: Boolean;
      procedure setDirectory(const dir: FilenameString);
      function getUseMemoryMappedFiles: Boolean;
      procedure setUseMemoryMappedFiles( const Value: Boolean);
    public
      DebugLogger:TDebugLogger;
      Domain: DomainString;
      property Directory: FilenameString read vDirectory write setDirectory;
      property UseMemoryMappedFiles: Boolean read getUseMemoryMappedFiles write setUseMemoryMappedFiles;
      constructor Create;
      destructor Destroy; override;
      // Set parameters
      procedure SetLanguageCode (const langcode:LanguageString);
      procedure SetFilename (const filename:FilenameString); // Bind this domain to a specific file
      // Get information
      procedure GetListOfLanguages(list:TStrings);
      // True if the domain has a translation for exactly langcode (no fallback to the language
      // part), found where OpenMoFile looks: in the directory, embedded or as a resource. Always
      // True if the domain is bound to a specific file.
      function HasTranslation(const langcode:LanguageString):boolean;
      // Returns in Index the plural form for Number by the Plural-Forms header of the catalogue;
      // False if there is no catalogue or it has no usable Plural-Forms header.
      function GetPluralIndex(Number:Integer; out Index:Integer):boolean;
      function GetTranslationProperty( const xPropertyname: ComponentNameString): TranslatedUnicodeString;
      function gettext( const msgid: RawUtf8String): RawUtf8String; // uses mo file and utf-8
    private
      mofile:TMoFile;
      SpecificFilename:FilenameString;
      curlang: LanguageString;
      OpenHasFailedBefore: boolean;
      procedure OpenMoFile;
      procedure CloseMoFile;
    end;

{*------------------------------------------------------------------------------
  Helper class for invoking events.
-------------------------------------------------------------------------------}
  TExecutable=
    class
      procedure Execute; virtual; abstract;
    end;

{*------------------------------------------------------------------------------
  Interface to implement if you want to register as a language change listener
-------------------------------------------------------------------------------}
  IGnuGettextInstanceWhenNewLanguageListener = interface
    procedure WhenNewLanguage (const LanguageID:LanguageString);
  end;

{*------------------------------------------------------------------------------
  The main translation engine.
-------------------------------------------------------------------------------}
  TGnuGettextInstance=
    class
    private
      fOnDebugLine:TOnDebugLine;
      FUseMemoryMappedFiles,
      FRetranslateOnSameLanguage: Boolean;
      function getUseMemoryMappedFiles: Boolean;
      function getRetranslateOnSameLanguage: Boolean;
      procedure setUseMemoryMappedFiles( const Value: Boolean);
      procedure setRetranslateOnSameLanguage(const Value: Boolean);
    public
      Enabled:Boolean;      /// Set this to false to disable translations
      ///<summary>
      /// Set this to true, if you want the empty string to be "translated" to an empty string.
      /// The default behaviour is to return the po file header.
      /// https://www.gnu.org/software/gettext/manual/html_node/PO-Files.html
      /// "An empty untranslated-string is reserved to contain the header entry with the meta
      ///  information (see Header Entry). This header entry should be the first entry of the file.
      ///  The empty untranslated-string is reserved for this purpose and must not be
      ///  used anywhere else. </summary>
      EmptyToEmpty: Boolean;
      DesignTimeCodePage:Integer;  /// See MultiByteToWideChar() in Win32 API for documentation
      SearchAllDomains: Boolean;  /// Should gettext and ngettext also look in all other known domains
      SearchAllDomainsOrder: TSearchAllDomainsOrder;  /// The order of that search, see TSearchAllDomainsOrder

      ///<summary>
      /// If LocaleName is not '', the instance will be initialized for the given language / locale </summary>
      constructor Create(LocaleName: LanguageString = '');
      destructor Destroy; override;
      procedure UseLanguage(LocaleName: LanguageString);
      ///<summary>
      /// See the global function UseWindowsLanguageList. </summary>
      procedure UseWindowsLanguageList(const SourceLanguage: LanguageString = 'en');
      procedure GetListOfLanguages (const domain:DomainString; list:TStrings); // Puts list of language codes, for which there are translations in the specified domain, into list
      {$ifndef UNICODE}
      function gettext(const szMsgId: ansistring): TranslatedUnicodeString; overload; virtual;
      function ngettext( const singular,
                               plural: ansistring;
                         const Number: longint):TranslatedUnicodeString; overload; virtual;
      {$endif}
      function gettext( const szMsgId: MsgIdString): TranslatedUnicodeString; overload; virtual;
      function gettext_NoExtract(const szMsgId: MsgIdString): TranslatedUnicodeString;
      function gettext_NoOp(const szMsgId: MsgIdString): TranslatedUnicodeString;
      function gettext_AllDomains(const szMsgId: MsgIdString): TranslatedUnicodeString;
      function ngettext( const singular,
                               plural: MsgIdString;
                         const Number: longint):TranslatedUnicodeString; overload; virtual;
      function ngettext_AllDomains( const xSingular,
                                          xPlural: MsgIdString;
                                    const xNumber: Integer): TranslatedUnicodeString;
      function ngettext_NoExtract(const singular,plural:MsgIdString;Number:longint):TranslatedUnicodeString;
      function GetCurrentLanguage:LanguageString; deprecated; // use GetCurentLocaleName instead
      function GetCurrentLanguageCode:LanguageString;
      function GetCurrentLocaleName:LanguageString;
      function GetTranslationProperty (const Propertyname:ComponentNameString):TranslatedUnicodeString;
      function GetTranslatorNameAndEmail:TranslatedUnicodeString;

      // Form translation tools, these are not threadsafe. All TP_ procs must be called just before TranslateProperites()
      procedure TP_Ignore(AnObject:TObject; const name:ComponentNameString);
      procedure TP_IgnoreClass (IgnClass:TClass);
      procedure TP_IgnoreClassProperty (IgnClass:TClass;propertyname:ComponentNameString);
      function TP_TryGlobalIgnoreClass (IgnClass:TClass): boolean;
      procedure TP_GlobalIgnoreClass (IgnClass:TClass);
      procedure TP_GlobalIgnoreClassProperty (IgnClass:TClass;propertyname:ComponentNameString);
      procedure TP_GlobalHandleClass (HClass:TClass;Handler:TTranslator);
      procedure TP_Remember(AnObject: TObject; PropName:ComponentNameString; OldValue:TranslatedUnicodeString);
      procedure TranslateProperties(AnObject: TObject; textdomain:DomainString='');
      procedure TranslateComponent(AnObject: TComponent; const TextDomain:DomainString='');
      procedure RetranslateComponent(AnObject: TComponent; const TextDomain:DomainString='');

      // Multi-domain functions
      {$ifndef UNICODE}
      function dgettext(const szDomain: DomainString; const szMsgId: ansistring): TranslatedUnicodeString; overload; virtual;
      function dngettext(const szDomain: DomainString; const singular,plural:ansistring;Number:longint):TranslatedUnicodeString; overload; virtual;
      {$endif}
      function dgettext(const szDomain: DomainString; const szMsgId: MsgIdString): TranslatedUnicodeString; overload; virtual;
      function dgettext_NoExtract(const szDomain: DomainString; const szMsgId: MsgIdString): TranslatedUnicodeString;
      function dgettext_NoOp(const szDomain: DomainString; const szMsgId: MsgIdString): TranslatedUnicodeString;
      function dngettext(const szDomain: DomainString; const singular,plural:MsgIdString;Number:longint):TranslatedUnicodeString; overload; virtual;
      function dngettext_NoExtract(const szDomain: DomainString; const singular,plural:MsgIdString;Number:longint):TranslatedUnicodeString;
      procedure textdomain(const szDomain: DomainString);
      function getcurrenttextdomain: DomainString;
      procedure bindtextdomain(const szDomain: DomainString; const szDirectory: FilenameString);
      procedure bindtextdomainToFile (const szDomain: DomainString; const filename: FilenameString); // Also works with files embedded in exe file

      // particular translations (context parameter)
      function pgettext(const szMsgCtxt,szMsgId: MsgIdString): TranslatedUnicodeString;
      function pdgettext(const szDomain: DomainString; const szMsgCtxt,szMsgId: MsgIdString): TranslatedUnicodeString;
      function pngettext(const szMsgCtxt,singular,plural: MsgIdString; Number:longint): TranslatedUnicodeString;
      function pdngettext(const szDomain: DomainString; const szMsgCtxt,singular,plural: MsgIdString; Number:longint): TranslatedUnicodeString;

      // Windows API functions
      function LoadResString(ResStringRec: PResStringRec): UnicodeString;
      function PLoadResString(const szMsgCtxt: MsgIdString; ResStringRec: PResStringRec): UnicodeString;

      // Output all log info to this file. This may only be called once.
      procedure DebugLogToFile (const filename:FilenameString; append:boolean=false);
      procedure DebugLogPause (PauseEnabled:boolean);
      // Writes Line to the debug log (see DebugLogToFile and OnDebugLine). Does nothing unless
      // DXGETTEXTDEBUG is defined, like the two methods above.
      procedure DebugWriteln(Line: string);
      property  OnDebugLine: TOnDebugLine read fOnDebugLine write fOnDebugLine; // If set, all debug output goes here
      {$ifndef UNICODE}
      // Conversion according to design-time character set
      function ansi2wideDTCP (const s:AnsiString):MsgIdString;  // Convert using Design Time Code Page
      {$endif}

      procedure RegisterWhenNewLanguageListener(Listener: IGnuGettextInstanceWhenNewLanguageListener);
      procedure UnregisterWhenNewLanguageListener(Listener: IGnuGettextInstanceWhenNewLanguageListener);
      property UseMemoryMappedFiles: Boolean read getUseMemoryMappedFiles write setUseMemoryMappedFiles;
      property RetranslateOnSameLanguage: Boolean read getRetranslateOnSameLanguage write setRetranslateOnSameLanguage;
    protected
      // ControlSorted is True if sl belongs to a sorted list box or combo box.
      procedure TranslateStrings (sl:TStrings;const TextDomain:DomainString;
        ControlSorted:Boolean=False);
      {$IFDEF dx_has_WideStrings}
      procedure TranslateWideStrings (sl: TWideStrings;const TextDomain:DomainString);
      {$ENDIF dx_has_WideStrings}

      // Override these three, if you want to inherited from this class
      // to create a new class that handles other domain and language dependent
      // issues
      procedure WhenNewLanguage (const LanguageID:LanguageString); virtual;         // Override to know when language changes
      procedure WhenNewDomain (const TextDomain:DomainString); virtual; // Override to know when text domain changes. Directory is purely informational
      procedure WhenNewDomainDirectory (const TextDomain:DomainString;const Directory:FilenameString); virtual; // Override to know when any text domain's directory changes. It won't be called if a domain is fixed to a specific file.
    private
      curlang: LanguageString;
      curGetPluralForm:TGetPluralForm;
      curmsgdomain: DomainString;
      savefileCS: TMultiReadExclusiveWriteSynchronizer;
      savefile: TextFile;
      savememory: TStringList;
      DefaultDomainDirectory:FilenameString;
      domainlist: TStringList;     /// List of domain names. Objects are TDomain.
      TP_IgnoreList:TStringList;   /// Temporary list, reset each time TranslateProperties is called
      TP_ClassHandling:TList;      /// Items are TClassMode. If a is derived from b, a comes first
      TP_GlobalClassHandling:TList;      /// Items are TClassMode. If a is derived from b, a comes first
      TP_Retranslator:TExecutable; /// Cast this to TTP_Retranslator
      fWhenNewLanguageListeners: TInterfaceList;  /// List of all registered WhenNewLanguage listeners
      {$ifdef DXGETTEXTDEBUG}
      DebugLogCS:TMultiReadExclusiveWriteSynchronizer;
      DebugLog:TStream;
      DebugLogOutputPaused:Boolean;
      {$endif}
      function TP_CreateRetranslator:TExecutable;  // Must be freed by caller!
      procedure FreeTP_ClassHandlingItems;
      function ClassIsIgnored(AClass:TClass): Boolean;
      // Reads a single property of an object: returns True if it is to be changed from OldValue
      // to NewValue
      function TranslateProperty(AnObject: TObject; PropInfo: PPropInfo;
        TodoList: TStrings; const TextDomain:DomainString;
        var OldValue,NewValue:TranslatedUnicodeString):Boolean;
      function TranslatePropertyValue(const Value:TranslatedUnicodeString;
        const TextDomain:DomainString):TranslatedUnicodeString;
      function Getdomain( const domain: DomainString;
                          const DefaultDomainDirectory: FilenameString;
                          const LocaleName: LanguageString): TDomain;

      function GetResString(ResStringRec: PResStringRec): UnicodeString;
      function ResourceStringGettext(MsgId: MsgIdString): TranslatedUnicodeString;
      procedure pgettext_fixup(const szLookup,szMsgId: MsgIdString; var szTranslation: MsgIdString); {$ifdef dx_has_Inline}inline;{$endif}
    end;

const
  LOCALE_SISO639LANGNAME = $59;    // Used by Lazarus software development tool
  {$EXTERNALSYM LOCALE_SISO639LANGNAME}
  LOCALE_SISO3166CTRYNAME = $5A;   // Used by Lazarus software development tool
  {$EXTERNALSYM LOCALE_SISO3166CTRYNAME}
  GETTEXT_CONTEXT_GLUE = #4;

var
  DefaultInstance:TGnuGettextInstance;  /// Default instance of the main API for singlethreaded applications.

implementation

{$IFDEF dx_has_dotted_unitnames}
// $ifdef tests only one symbol, so the uses clause gets a define of its own when either is set.
{$ifdef dx_has_VclThemes}
  {$DEFINE dx_uses_Vcl}
{$endif dx_has_VclThemes}
{$ifdef dx_German_Delphi_fix}
  {$DEFINE dx_uses_Vcl}
{$endif dx_German_Delphi_fix}
{$ifdef dx_uses_Vcl}
uses
{$ifdef dx_has_VclThemes}
  Vcl.Themes{$ifdef dx_German_Delphi_fix},{$endif}
{$endif}
{$ifdef dx_German_Delphi_fix}
  Vcl.Consts,
  Vcl.Menus
{$endif dx_German_Delphi_fix}
  ;
{$endif dx_uses_Vcl}
{$ELSE ~dx_has_dotted_unitnames}
{$ifdef dx_German_Delphi_fix}
uses
  Consts,
  Menus;
{$endif dx_German_Delphi_fix}
{$ENDIF dx_has_dotted_unitnames}

{$ifndef MSWINDOWS}
{$ifndef LINUX}
  'This version of gnugettext.pas is only meant to be compiled with Kylix 3,'
  'Delphi 6, Delphi 7 and later versions. If you use other versions, please'
  'get the gnugettext.pas version from the Delphi 5 directory.'
{$endif}
{$endif}

{$ifdef dx_NativeUInt_is_Cardinal}
type
  NativeUInt = cardinal;
{$endif}

(**************************************************************************)
// Some comments on the implementation:
// This unit should be independent of other units where possible.
// It should have a small footprint in any way.
(**************************************************************************)
// TMultiReadExclusiveWriteSynchronizer is used instead of TCriticalSection
// because it makes this unit independent of the SyncObjs unit
(**************************************************************************)

{$B-,R+,I+,Q+}

type
  TTP_RetranslatorItem=
    class
      obj:TObject;
      Propname:ComponentNameString;
      OldValue:TranslatedUnicodeString;
      // For a TStrings: its Text after it was last translated, so that a retranslation can see
      // whether the application has changed the lines since.
      TranslatedText:string;
      // For a TStrings: True if it belongs to a sorted list box or combo box (IsSortedControl).
      ControlSorted:Boolean;
    end;
  TTP_Retranslator=
    class (TExecutable)
      TextDomain:DomainString;
      Instance:TGnuGettextInstance;
      constructor Create;
      destructor Destroy; override;
      procedure Remember (obj:TObject; PropName:ComponentNameString; OldValue:TranslatedUnicodeString;
        ControlSorted:Boolean=False);
      // Stores the Text of strs, which has just been translated, in its item.
      procedure StringsTranslated(strs:TStrings);
      procedure Execute; override;
    private
      list:TList;
      // The items of list that have not been released, sorted by the address of obj, so that
      // ReleaseItemsOf finds the items of an object without scanning the whole list.
      byObj:TList;
      // The number of released items (obj set to nil) still in list. They are removed in one
      // pass by RemoveReleasedItems, but not while Execute runs (executing>0), because a property
      // setter may free a hooked object while Execute iterates over list.
      released:Integer;
      executing:Integer;
      // Set by FreeWhenDone while Execute runs: Retranslate frees the retranslator once it has
      // finished.
      freeRequested:Boolean;
      // Set when a setter has freed the component during its first translation (see
      // TGnuGettextComponentMarker.Notification): TranslateComponent then frees the marker
      // instead of inserting it.
      componentFreed:Boolean;
      // Adds item to list and byObj and hooks its object.
      procedure Add(item:TTP_RetranslatorItem);
      function FirstItemIndexOf(obj:TObject):Integer;
      procedure ReleaseItemsOf(obj:TObject);
      procedure RetranslateItems;
      procedure RemoveReleasedItems;
      // Sets the remembered properties again (Execute calls it). Returns False if a setter has
      // freed the translated component, and with its marker this retranslator (see
      // FreeWhenDone); the caller must then touch neither of them.
      function Retranslate:Boolean;
      // Frees the retranslator, or, while Execute runs, lets Retranslate free it when it has
      // finished.
      procedure FreeWhenDone;
    end;
  // What TranslateProperties does to an object after its walk: set a property to NewValue (if it
  // still has the value OldValue that the walk read), translate the lines of a TStrings or
  // TWideStrings, or call the special handler of its class.
  TTP_PendingKind=(pkProperty, pkStrings, pkWideStrings, pkHandler);
  TTP_PendingItem=
    class (TTP_RetranslatorItem)
      Kind:TTP_PendingKind;
      NewValue:TranslatedUnicodeString;
      Handler:TTranslator;
    end;
  // The changes that the walk of TranslateProperties has found, made after it. A setter may free
  // objects that are still to do; since every object here is hooked, its items are then released
  // like those of a retranslator, and skipped. It is never executed.
  TTP_PendingChanges=
    class (TTP_Retranslator)
      constructor Create;
      // Unhooks the objects that no retranslator remembers.
      destructor Destroy; override;
      // Raises EGGProgrammingError: the items hold new values, not values to retranslate.
      procedure Execute; override;
      procedure AddChange(obj:TObject; Kind:TTP_PendingKind; const PropName:ComponentNameString;
        const OldValue,NewValue:TranslatedUnicodeString; Handler:TTranslator;
        ControlSorted:Boolean=False);
      // Releases the items of obj and unhooks it, unless a retranslator remembers it.
      procedure Forget(obj:TObject);
    private
      function HasItemsElsewhere(obj:TObject):Boolean;
      procedure UnhookUnremembered(obj:TObject);
    end;
  TEmbeddedFileInfo=
    class
      offset,size:int64;
    end;
{$IFDEF dx_SupportsResources}
  TResourceFileInfo = class
  public
    ResourceName: string;
    ResourceType: string; // '' for RT_RCDATA
    constructor Create(const _ResourceName, _ResourceType: string);
  end;
{$ENDIF dx_SupportsResources}

  TFileLocator=
    class // This class finds files even when embedded inside executable
      constructor Create;
      destructor Destroy; override;
      function FindSignaturePos(const signature: RawByteString; str: TFileStream): Int64;
      procedure Analyze;  // List files embedded inside executable
      function FileExists (filename:FilenameString):boolean;
      function GetMoFile( filename: FilenameString;
                          DebugLogger: TDebugLogger;
                          const xUseMemoryMappedFiles: Boolean): TMoFile;
      procedure ReleaseMoFile (mofile:TMoFile);
{$IFDEF dx_SupportsResources}
      // Adds the languages that the domain Domain in the directory Directory has as resources
      // (see dx_SupportsResources) to list, as language codes (ll_CC).
      procedure GetResourceLanguages(const Directory: FilenameString; const Domain: DomainString;
        list: TStrings);
{$ENDIF dx_SupportsResources}
    private
      basedirectory:FilenameString;
      filelist:TStringList; //Objects are TEmbeddedFileInfo. Filenames are relative to .exe file
{$IFDEF dx_SupportsResources}
      FResourceList: TStringList; // Objects are TResourceFileInfo, Filenames are relative to .exe file
{$ENDIF dx_SupportsResources}
      MoFilesCS:TMultiReadExclusiveWriteSynchronizer;
      MoFiles:TStringList; // Objects are filenames+offset, objects are TMoFile
      function ReadInt64 (str:TStream):int64;
{$IFDEF dx_SupportsResources}
      function NewResourceNameOf(const filename: FilenameString;
        out ResType, ResName: string): Boolean;
{$IFNDEF dx_NEW_RESOURCE_NAME_ONLY}
      function ResourceNameOf(const filename: FilenameString): string;
{$ENDIF dx_NEW_RESOURCE_NAME_ONLY}
{$ENDIF dx_SupportsResources}
    end;

  TGnuGettextComponentMarker=
    class (TComponent)
    protected
      procedure Notification(AComponent:TComponent; Operation:TOperation); override;
    public
      LastLanguage:LanguageString;
      Retranslator:TExecutable;
      // The component that TranslateComponent translates for the first time, while it does;
      // the marker is not yet owned by it then, so it watches it with FreeNotification.
      Translating:TComponent;
      destructor Destroy; override;
    end;
  TClassMode=
    class
      HClass:TClass;
      SpecialHandler:TTranslator;
      PropertiesToIgnore:TStringList; // This is ignored if Handler is set
      constructor Create;
      destructor Destroy; override;
    end;
  TRStrinfo = record
    strlength, stroffset: cardinal;
  end;
  TStrInfoArr = array[0..10000000] of TRStrinfo;
  PStrInfoArr = ^TStrInfoArr;
  TCharArray5=array[0..4] of ansichar;
  THook=  // Replaces a runtime library procedure with a custom procedure
    class
    public
      constructor Create (OldProcedure, NewProcedure: pointer; FollowJump:boolean=false);
      destructor Destroy; override;  // Restores unhooked state
      procedure Reset (FollowJump:boolean=false); // Disables and picks up patch points again
      procedure Disable;
      procedure Enable;
    private
      oldproc,newproc:Pointer;
      Patch:TCharArray5;
      Original:TCharArray5;
      PatchPosition:PAnsiChar;
      procedure Shutdown; // Same as destroy, except that object is not destroyed
    end;

  PProxyClassData = ^TProxyClassData;
  TProxyClassData = record
    SelfPtr: TClass;
    IntfTable: Pointer;
    AutoTable: Pointer;
    InitTable: Pointer;
    TypeInfo: PTypeInfo;
    FieldTable: Pointer;
    MethodTable: Pointer;
    DynamicTable: Pointer;
    ClassName: PShortString;
    InstanceSize: Integer;
    Parent: ^TClass;
  end;

  // The list is kept sorted by address, so Find can do a binary search. Change it only through
  // Find, Insert and Delete as Proxify and ReleaseDestroyedHookedObject do: the inherited Add,
  // Remove, Sort, Exchange or Items[]:= would break the order, and Find would then miss objects.
  THookedObjects=
    class(TList)
    private
      interceptorClassDatas:TList;

      function findInterceptorClassData(aClass:TClass):Pointer;

      procedure BeforeDestructionHook;
      function GetBeforeDestructionHookAddress: Pointer;
      procedure FreeInstanceHook;
      function GetFreeInstanceHookAddress: Pointer;
    public
      constructor Create;
      destructor Destroy; override;

      function Find(obj:TObject; var Index:Integer):Boolean;
      // Returns the class obj was created as, also while it is hooked.
      function OriginalClass(obj:TObject):TClass;
      procedure Proxify(obj:TObject);
      procedure Unproxify(obj:TObject);
    end;

var
  // System information
  Win32PlatformIsUnicode:boolean=False;

  // Information about files embedded inside .exe file
  FileLocator:TFileLocator;

  // Hooks into runtime library functions
  ResourceStringDomainListCS:TMultiReadExclusiveWriteSynchronizer;
  ResourceStringDomainList:TStringList;
  ComponentDomainListCS:TMultiReadExclusiveWriteSynchronizer;
  ComponentDomainList:TStringList;
  HookLoadResString:THook;
  HookLoadStr:THook;
  HookFmtLoadStr:THook;
{$ifdef dx_German_Delphi_fix}
  HookShortCutToText:THook;
{$endif dx_German_Delphi_fix}
  HookedObjects:THookedObjects;
  KnownRetranslators:TList;

type
  // An object that TranslateStrings works on while its setters may free it (e.g. TMemo.Lines,
  // whose OnChange handler may free the memo's form). Only the freeing of a hooked object is
  // noticed: ReleaseDestroyedHookedObject sets freed when it happens.
  // Checking afterwards whether the address is still hooked would not do, since a new object
  // may get the same address at once and be hooked in turn.
  PFreeWatch=^TFreeWatch;
  TFreeWatch=record
    obj:TObject;
    freed:Boolean;
    next:PFreeWatch;
  end;

var
  // The watches of the running TranslateStrings and TranslateWideStrings calls, innermost first.
  FreeWatches:PFreeWatch=nil;

// Adds watch (a local variable of the caller) to FreeWatches. The caller must remove it with
// UnwatchFree in a finally block, so that FreeWatches never holds a watch of a finished call.
procedure WatchFree(var watch:TFreeWatch; obj:TObject);
begin
  watch.obj:=obj;
  watch.freed:=False;
  watch.next:=FreeWatches;
  FreeWatches:=@watch;
end;

procedure UnwatchFree(var watch:TFreeWatch);
begin
  FreeWatches:=watch.next;
end;

function LinesAreSorted(sl:TStrings):Boolean;
var
  i:Integer;
begin
  for i:=1 to sl.Count-1 do
    if AnsiCompareText(sl[i-1],sl[i])>0 then begin
      Result:=False;
      Exit;
    end;
  Result:=True;
end;

// Returns True if obj has a published Boolean property Sorted that is True, as a sorted TListBox
// or TComboBox (VCL or FireMonkey) has: it keeps the lines of its TStrings sorted, but does not
// sort a line that is replaced.
function IsSortedControl(obj:TObject):Boolean;
var
  PropInfo:PPropInfo;
begin
  PropInfo:=GetPropInfo(obj, 'Sorted', [tkEnumeration]);
  Result:=(PropInfo<>nil) and (PropInfo^.PropType^.Name='Boolean') and (GetOrdProp(obj, PropInfo)<>0);
end;

// Replaces the lines of strs with those of NewLines one by one, so that they keep their
// .Objects[], in a VCL list box or combo box also their data, and in a FireMonkey list box or
// combo box their list items. The caller watches strs with watch, since a setter may free it.
// ControlSorted is True if strs belongs to a sorted list box or combo box (IsSortedControl).
// Returns False if strs must be replaced as a whole instead (and has not been freed), because:
// - strs has not as many lines as NewLines
// - strs is a sorted TStringList, which cannot replace a line
// - strs belongs to a sorted list box or combo box, and the new lines are not sorted: it does
//   not sort a replaced line
// - its line count changes on the way, or its lines are not those of NewLines afterwards: the
//   lines of a word-wrapped TMemo are the wrapped ones, and a setter may change the lines
function ReplaceLines(strs,NewLines:TStrings; ControlSorted:Boolean; var watch:TFreeWatch):Boolean;
var
  i:Integer;
begin
  Result:=False;
  if (strs.Count<>NewLines.Count) or ((strs is TStringList) and TStringList(strs).Sorted) then
    Exit;
  if ControlSorted and not LinesAreSorted(NewLines) then
    Exit;
  for i:=0 to NewLines.Count-1 do begin
    if strs.Count<>NewLines.Count then
      Exit;
    if strs[i]<>NewLines[i] then begin
      strs[i]:=NewLines[i];
      if watch.freed then begin
        Result:=True;
        Exit;
      end;
    end;
  end;
  if strs.Count<>NewLines.Count then
    Exit;
  for i:=0 to NewLines.Count-1 do
    if strs[i]<>NewLines[i] then
      Exit;
  Result:=True;
end;

// Helper functions to make the ugly ifdefs more readable
function doGetWideStrProp(AnObject:TObject; Propname:ComponentNameString):TranslatedUnicodeString;
begin
{$IFDEF dx_GetStrProp_reads_unicode}
  Result := GetStrProp(AnObject, PropName);
{$ELSE}
  Result := GetWideStrProp(AnObject, PropName)
{$ENDIF}
end;

{$IFDEF UNICODE}
function doGetUnicodeStrProp(AnObject:TObject; Propname:ComponentNameString):TranslatedUnicodeString;
begin
{$IFDEF dx_GetStrProp_reads_unicode}
  Result := GetStrProp(AnObject, PropName);
{$ELSE}
  Result := GetUnicodeStrProp(AnObject, PropName)
{$ENDIF}
end;
{$ENDIF UNICODE}

function GGGetEnvironmentVariable(const Name:widestring):widestring;
var
  Len: integer;
  W : WideString;
begin
  Result := '';
  SetLength(W,1);
  Len := Windows.GetEnvironmentVariableW(PWideChar(Name), PWideChar(W), 1);
  if Len > 0 then begin
    SetLength(Result, Len - 1);
    Windows.GetEnvironmentVariableW(PWideChar(Name), PWideChar(Result), Len);
  end;
end;

function StripCRRawMsgId (s:RawUtf8String):RawUtf8String;
var
  i:integer;
begin
  i:=1;
  while i<=length(s) do begin
    if s[i]=#13 then delete (s,i,1) else inc (i);
  end;
  Result:=s;
end;

{$ifdef dx_midstr_in_AnsiStrings}
function MidStr(const AText: RawUtf8String; const AStart, ACount: Integer): RawUtf8String; overload; inline;
begin
  Result := System.AnsiStrings.MidStr(AText, AStart, ACount);
end;
{$endif dx_midstr_in_AnsiStrings}

function EnsureLineBreakInTranslatedString (s:RawUtf8String):RawUtf8String;
{$ifdef MSWINDOWS}
var
  i:integer;
{$endif}
begin
  {$ifdef MSWINDOWS}
  Assert (sLinebreak=ansistring(#13#10));
  i:=1;
  while i<=length(s) do begin
    if (s[i]=#10) and (MidStr(s,i-1,1)<>#13) then begin
      insert (#13,s,i);
      inc (i,2);
    end else
      inc (i);
  end;
  {$endif}
  Result:=s;
end;

function IsWriteProp(Info: PPropInfo): Boolean;
begin
  Result := Assigned(Info) and (Info^.SetProc <> nil);
end;

function ResourceStringGettext(MsgId: MsgIdString): TranslatedUnicodeString;
begin
  Result := DefaultInstance.ResourceStringGettext(MsgId);
end;

function ComponentGettext(MsgId: MsgIdString; Instance: TGnuGettextInstance = nil): TranslatedUnicodeString;
var
  i:integer;
begin
  if (MsgID='') or (ComponentDomainListCS=nil) then begin
    // This only happens during very complicated program startups that fail,
    // or when Msgid=''
    Result:=MsgId;
    exit;
  end;

  // First, get the value from the default domain
  if Assigned(Instance) then
    Result:=Instance.dgettext(Instance.curmsgdomain, MsgId)
  else
    Result:=dgettext(DefaultInstance.curmsgdomain, MsgId);
  if Result<>MsgId then
    exit;

  // If it was not in the default domain, then go through the others
  ComponentDomainListCS.BeginRead;
  try
    for i:=0 to ComponentDomainList.Count-1 do begin
      if Assigned(Instance) then
        Result:=Instance.dgettext(ComponentDomainList.Strings[i], MsgId)
      else
        Result:=dgettext(ComponentDomainList.Strings[i], MsgId);
      if Result<>MsgId then
        break;
    end;
  finally
    ComponentDomainListCS.EndRead;
  end;
end;

function gettext(const szMsgId: MsgIdString): TranslatedUnicodeString;
begin
  Result := DefaultInstance.gettext(szMsgId);
end;

function gettext_NoExtract(const szMsgId: MsgIdString): TranslatedUnicodeString;
begin
  // This one is very useful for translating text in variables.
  // This can sometimes be necessary, and by using this function,
  // the source code scanner will not trigger warnings.
  Result := gettext(szMsgId);
end;

function gettext_NoOp(const szMsgId: MsgIdString): TranslatedUnicodeString;
begin
  //*** With this function Strings can be added to the po-file without beeing
  //    ResourceStrings (dxgettext will add the string and this function will
  //    return it without a change)
  //    see gettext manual
  //      4.7 - Special Cases of Translatable Strings
  //      http://www.gnu.org/software/hello/manual/gettext/Special-cases.html#Special-cases
  Result := DefaultInstance.gettext_NoOp(szMsgId);
end;

function gettext_AllDomains(const szMsgId: MsgIdString): TranslatedUnicodeString;
begin
  Result := DefaultInstance.gettext_AllDomains(szMsgId);
end;

{*------------------------------------------------------------------------------
  This is the main translation procedure used in programs. It takes a parameter,
  looks it up in the translation dictionary, and returns the translation.
  If no translation is found, the parameter is returned.

  @param szMsgId The text, that should be displayed if no translation is found.
-------------------------------------------------------------------------------}
function _(const szMsgId: MsgIdString): TranslatedUnicodeString;
begin
  Result:=DefaultInstance.gettext(szMsgId);
end;

{*------------------------------------------------------------------------------
  Translates a text, using a specified translation domain.
  If no translation is found, the parameter is returned.

  @param szDomain Which translation domain that should be searched for a translation.
  @param szMsgId The text, that should be displayed if no translation is found.
-------------------------------------------------------------------------------}
function dgettext(const szDomain: DomainString; const szMsgId: MsgIdString): TranslatedUnicodeString;
begin
  Result:=DefaultInstance.dgettext(szDomain, szMsgId);
end;

function dgettext_NoExtract(const szDomain: DomainString; const szMsgId: MsgIdString): TranslatedUnicodeString;
begin
  // This one is very useful for translating text in variables.
  // This can sometimes be necessary, and by using this function,
  // the source code scanner will not trigger warnings.
  Result := dgettext(szDomain, szMsgId);
end;

function dgettext_NoOp(const szDomain: DomainString; const szMsgId: MsgIdString): TranslatedUnicodeString;
begin
  //*** With this function Strings can be added to the po-file without being
  //    ResourceStrings (dxgettext will add the string and this function will
  //    return it without a change)
  //    see gettext manual
  //      4.7 - Special Cases of Translatable Strings
  //      http://www.gnu.org/software/hello/manual/gettext/Special-cases.html#Special-cases
  Result := DefaultInstance.dgettext_NoOp(szDomain, szMsgId);
end;

function dngettext(const szDomain: DomainString; const singular,plural: MsgIdString; Number:longint): TranslatedUnicodeString;
begin
  Result:=DefaultInstance.dngettext(szDomain,singular,plural,Number);
end;

function ngettext(const singular,plural: MsgIdString; Number:longint): TranslatedUnicodeString;
begin
  Result:=DefaultInstance.ngettext(singular,plural,Number);
end;

function ngettext_NoExtract(const singular,plural: MsgIdString; Number:longint): TranslatedUnicodeString;
begin
  // This one is very useful for translating text in variables.
  // This can sometimes be necessary, and by using this function,
  // the source code scanner will not trigger warnings.
  Result := ngettext(singular, plural, Number);
end;

function pgettext(const szMsgCtxt,szMsgId: MsgIdString): TranslatedUnicodeString;
begin
  Result:=DefaultInstance.pgettext(szMsgCtxt,szMsgId);
end;

function pdgettext(const szDomain: DomainString; const szMsgCtxt,szMsgId: MsgIdString): TranslatedUnicodeString;
begin
  Result:=DefaultInstance.pdgettext(szDomain,szMsgCtxt,szMsgId);
end;

function pngettext(const szMsgCtxt,singular,plural: MsgIdString; Number:longint): TranslatedUnicodeString;
begin
  Result:=DefaultInstance.pngettext(szMsgCtxt,singular,plural,Number);
end;

function pdngettext(const szDomain: DomainString; const szMsgCtxt,singular,plural: MsgIdString; Number:longint): TranslatedUnicodeString;
begin
  Result:=DefaultInstance.pdngettext(szDomain,szMsgCtxt,singular,plural,Number);
end;

procedure textdomain(const szDomain: Domainstring);
begin
  DefaultInstance.textdomain(szDomain);
end;

procedure SetGettextEnabled (enabled:boolean);
begin
  DefaultInstance.Enabled:=enabled;
end;

function getcurrenttextdomain: DomainString;
begin
  Result:=DefaultInstance.getcurrenttextdomain;
end;

procedure bindtextdomain(const szDomain: DomainString; const szDirectory: FilenameString);
begin
  DefaultInstance.bindtextdomain(szDomain, szDirectory);
end;

procedure TP_Ignore(AnObject:TObject; const name:FilenameString);
begin
  DefaultInstance.TP_Ignore(AnObject, name);
end;

procedure TP_GlobalIgnoreClass (IgnClass:TClass);
begin
  DefaultInstance.TP_GlobalIgnoreClass(IgnClass);
end;

function TP_TryGlobalIgnoreClass (IgnClass:TClass): boolean;
begin
  Result := DefaultInstance.TP_TryGlobalIgnoreClass (IgnClass);
end;

procedure TP_IgnoreClass (IgnClass:TClass);
begin
  DefaultInstance.TP_IgnoreClass(IgnClass);
end;

procedure TP_IgnoreClassProperty (IgnClass:TClass;const propertyname:ComponentNameString);
begin
  DefaultInstance.TP_IgnoreClassProperty(IgnClass,propertyname);
end;

procedure TP_GlobalIgnoreClassProperty (IgnClass:TClass;const propertyname:ComponentNameString);
begin
  DefaultInstance.TP_GlobalIgnoreClassProperty(IgnClass,propertyname);
end;

procedure TP_GlobalHandleClass (HClass:TClass;Handler:TTranslator);
begin
  DefaultInstance.TP_GlobalHandleClass (HClass, Handler);
end;

procedure TP_Remember(AnObject: TObject; PropName:ComponentNameString; OldValue:TranslatedUnicodeString);
begin
  DefaultInstance.TP_Remember(AnObject, PropName, OldValue);
end;

procedure TranslateComponent(AnObject: TComponent; const TextDomain:DomainString='');
begin
  DefaultInstance.TranslateComponent(AnObject, TextDomain);
end;

procedure RetranslateComponent(AnObject: TComponent; const TextDomain:DomainString='');
begin
  DefaultInstance.RetranslateComponent(AnObject, TextDomain);
end;

{$ifdef MSWINDOWS}

// These constants are only used in Windows 95
// Thanks to Frank Andreas de Groot for this table
const
  IDAfrikaans                 = $0436;  IDAlbanian                  = $041C;
  IDArabicAlgeria             = $1401;  IDArabicBahrain             = $3C01;
  IDArabicEgypt               = $0C01;  IDArabicIraq                = $0801;
  IDArabicJordan              = $2C01;  IDArabicKuwait              = $3401;
  IDArabicLebanon             = $3001;  IDArabicLibya               = $1001;
  IDArabicMorocco             = $1801;  IDArabicOman                = $2001;
  IDArabicQatar               = $4001;  IDArabic                    = $0401;
  IDArabicSyria               = $2801;  IDArabicTunisia             = $1C01;
  IDArabicUAE                 = $3801;  IDArabicYemen               = $2401;
  IDArmenian                  = $042B;  IDAssamese                  = $044D;
  IDAzeriCyrillic             = $082C;  IDAzeriLatin                = $042C;
  IDBasque                    = $042D;  IDByelorussian              = $0423;
  IDBengali                   = $0445;  IDBulgarian                 = $0402;
  IDBurmese                   = $0455;  IDCatalan                   = $0403;
  IDChineseHongKong           = $0C04;  IDChineseMacao              = $1404;
  IDSimplifiedChinese         = $0804;  IDChineseSingapore          = $1004;
  IDTraditionalChinese        = $0404;  IDCroatian                  = $041A;
  IDCzech                     = $0405;  IDDanish                    = $0406;
  IDBelgianDutch              = $0813;  IDDutch                     = $0413;
  IDEnglishAUS                = $0C09;  IDEnglishBelize             = $2809;
  IDEnglishCanadian           = $1009;  IDEnglishCaribbean          = $2409;
  IDEnglishIreland            = $1809;  IDEnglishJamaica            = $2009;
  IDEnglishNewZealand         = $1409;  IDEnglishPhilippines        = $3409;
  IDEnglishSouthAfrica        = $1C09;  IDEnglishTrinidad           = $2C09;
  IDEnglishUK                 = $0809;  IDEnglishUS                 = $0409;
  IDEnglishZimbabwe           = $3009;  IDEstonian                  = $0425;
  IDFaeroese                  = $0438;  IDFarsi                     = $0429;
  IDFinnish                   = $040B;  IDBelgianFrench             = $080C;
  IDFrenchCameroon            = $2C0C;  IDFrenchCanadian            = $0C0C;
  IDFrenchCotedIvoire         = $300C;  IDFrench                    = $040C;
  IDFrenchLuxembourg          = $140C;  IDFrenchMali                = $340C;
  IDFrenchMonaco              = $180C;  IDFrenchReunion             = $200C;
  IDFrenchSenegal             = $280C;  IDSwissFrench               = $100C;
  IDFrenchWestIndies          = $1C0C;  IDFrenchZaire               = $240C;
  IDFrisianNetherlands        = $0462;  IDGaelicIreland             = $083C;
  IDGaelicScotland            = $043C;  IDGalician                  = $0456;
  IDGeorgian                  = $0437;  IDGermanAustria             = $0C07;
  IDGerman                    = $0407;  IDGermanLiechtenstein       = $1407;
  IDGermanLuxembourg          = $1007;  IDSwissGerman               = $0807;
  IDGreek                     = $0408;  IDGujarati                  = $0447;
  IDHebrew                    = $040D;  IDHindi                     = $0439;
  IDHungarian                 = $040E;  IDIcelandic                 = $040F;
  IDIndonesian                = $0421;  IDItalian                   = $0410;
  IDSwissItalian              = $0810;  IDJapanese                  = $0411;
  IDKannada                   = $044B;  IDKashmiri                  = $0460;
  IDKazakh                    = $043F;  IDKhmer                     = $0453;
  IDKirghiz                   = $0440;  IDKonkani                   = $0457;
  IDKorean                    = $0412;  IDLao                       = $0454;
  IDLatvian                   = $0426;  IDLithuanian                = $0427;
  IDMacedonian                = $042F;  IDMalaysian                 = $043E;
  IDMalayBruneiDarussalam     = $083E;  IDMalayalam                 = $044C;
  IDMaltese                   = $043A;  IDManipuri                  = $0458;
  IDMarathi                   = $044E;  IDMongolian                 = $0450;
  IDNepali                    = $0461;  IDNorwegianBokmol           = $0414;
  IDNorwegianNynorsk          = $0814;  IDOriya                     = $0448;
  IDPolish                    = $0415;  IDBrazilianPortuguese       = $0416;
  IDPortuguese                = $0816;  IDPunjabi                   = $0446;
  IDRhaetoRomanic             = $0417;  IDRomanianMoldova           = $0818;
  IDRomanian                  = $0418;  IDRussianMoldova            = $0819;
  IDRussian                   = $0419;  IDSamiLappish               = $043B;
  IDSanskrit                  = $044F;  IDSerbianCyrillic           = $0C1A;
  IDSerbianLatin              = $081A;  IDSesotho                   = $0430;
  IDSindhi                    = $0459;  IDSlovak                    = $041B;
  IDSlovenian                 = $0424;  IDSorbian                   = $042E;
  IDSpanishArgentina          = $2C0A;  IDSpanishBolivia            = $400A;
  IDSpanishChile              = $340A;  IDSpanishColombia           = $240A;
  IDSpanishCostaRica          = $140A;  IDSpanishDominicanRepublic  = $1C0A;
  IDSpanishEcuador            = $300A;  IDSpanishElSalvador         = $440A;
  IDSpanishGuatemala          = $100A;  IDSpanishHonduras           = $480A;
  IDMexicanSpanish            = $080A;  IDSpanishNicaragua          = $4C0A;
  IDSpanishPanama             = $180A;  IDSpanishParaguay           = $3C0A;
  IDSpanishPeru               = $280A;  IDSpanishPuertoRico         = $500A;
  IDSpanishModernSort         = $0C0A;  IDSpanish                   = $040A;
  IDSpanishUruguay            = $380A;  IDSpanishVenezuela          = $200A;
  IDSutu                      = $0430;  IDSwahili                   = $0441;
  IDSwedishFinland            = $081D;  IDSwedish                   = $041D;
  IDTajik                     = $0428;  IDTamil                     = $0449;
  IDTatar                     = $0444;  IDTelugu                    = $044A;
  IDThai                      = $041E;  IDTibetan                   = $0451;
  IDTsonga                    = $0431;  IDTswana                    = $0432;
  IDTurkish                   = $041F;  IDTurkmen                   = $0442;
  IDUkrainian                 = $0422;  IDUrdu                      = $0420;
  IDUzbekCyrillic             = $0843;  IDUzbekLatin                = $0443;
  IDVenda                     = $0433;  IDVietnamese                = $042A;
  IDWelsh                     = $0452;  IDXhosa                     = $0434;
  IDZulu                      = $0435;

// Returns the language code (ll_CC) of the locale lcid. LOCALE_USER_DEFAULT is the user's
// Regional format (the format of dates and numbers), not the language Windows displays.
function GetWindowsLanguage(lcid: Cardinal): WideString;
var
  langid: Cardinal;
  langcode: WideString;
  // at most 9 characters each, including the #0
  CountryName: array[0..9] of widechar;
  LanguageName: array[0..9] of widechar;
  works: boolean;
begin
  // GetLocaleInfoW takes the size in characters and returns the number of characters including
  // the #0, 0 if it fails. The names have 2 or 3 characters (ISO 639: de, fil; ISO 3166 or
  // UN M.49: DE, 419).
  works := GetLocaleInfoW(lcid, LOCALE_SISO639LANGNAME, LanguageName,
    Length(LanguageName)) > 1;
  works := works and (GetLocaleInfoW(lcid, LOCALE_SISO3166CTRYNAME, CountryName,
    Length(CountryName)) > 1);
  if works then begin
    // Windows 98, Me, NT4, 2000, XP and newer
    LangCode := PWideChar(@(LanguageName[0]));
    if lowercase(LangCode)='no' then LangCode:='nb';
    LangCode:=LangCode + '_' + PWideChar(@CountryName[0]);
  end else begin
    // This part should only happen on Windows 95.
    if lcid=LOCALE_USER_DEFAULT then
      langid := GetThreadLocale
    else
      langid := lcid;
    case langid of
      IDBelgianDutch: langcode := 'nl_BE';
      IDBelgianFrench: langcode := 'fr_BE';
      IDBrazilianPortuguese: langcode := 'pt_BR';
      IDDanish: langcode := 'da_DK';
      IDDutch: langcode := 'nl_NL';
      IDEnglishUK: langcode := 'en_GB';
      IDEnglishUS: langcode := 'en_US';
      IDFinnish: langcode := 'fi_FI';
      IDFrench: langcode := 'fr_FR';
      IDFrenchCanadian: langcode := 'fr_CA';
      IDGerman: langcode := 'de_DE';
      IDGermanLuxembourg: langcode := 'de_LU';
      IDGreek: langcode := 'el_GR';
      IDIcelandic: langcode := 'is_IS';
      IDItalian: langcode := 'it_IT';
      IDKorean: langcode := 'ko_KO';
      IDNorwegianBokmol: langcode := 'nb_NO';
      IDNorwegianNynorsk: langcode := 'nn_NO';
      IDPolish: langcode := 'pl_PL';
      IDPortuguese: langcode := 'pt_PT';
      IDRussian: langcode := 'ru_RU';
      IDSpanish, IDSpanishModernSort: langcode := 'es_ES';
      IDSwedish: langcode := 'sv_SE';
      IDSwedishFinland: langcode := 'sv_FI';
    else
      langcode := 'C';
    end;
  end;
  Result := langcode;
end;

// Returns the language Windows displays for the user (ll_CC), '' if it cannot be determined.
function GetWindowsDisplayLanguage: WideString;
type
  TGetUserDefaultUILanguage = function: Word; stdcall;
var
  GetUserDefaultUILanguage: TGetUserDefaultUILanguage;
begin
  Result := '';
  // Windows 2000 and later
  @GetUserDefaultUILanguage := GetProcAddress(GetModuleHandle(kernel32),
    'GetUserDefaultUILanguage');
  if Assigned(GetUserDefaultUILanguage) then begin
    Result := GetWindowsLanguage(GetUserDefaultUILanguage);
    if Result = 'C' then
      Result := '';
  end;
end;

type
  // An HSTRING of the Windows Runtime
  TWinRtString = Pointer;

  // Windows.Foundation.Collections.IVectorView<String>, up to the last method used. It is only
  // received, never queried, so its IID is only given for completeness.
  IWinRtStringVectorView = interface(IUnknown)
    ['{2F13C006-A03A-5F69-B090-75A43E33423E}']
    // IInspectable
    function GetIids(out IidCount: Cardinal; out Iids: Pointer): HResult; stdcall;
    function GetRuntimeClassName(out ClassName: TWinRtString): HResult; stdcall;
    function GetTrustLevel(out TrustLevel: Integer): HResult; stdcall;
    // IVectorView<String>
    function GetAt(Index: Cardinal; out Item: TWinRtString): HResult; stdcall;
    function get_Size(out Size: Cardinal): HResult; stdcall;
  end;

  // Windows.System.UserProfile.IGlobalizationPreferencesStatics, up to the last method used
  IWinRtGlobalizationPreferencesStatics = interface(IUnknown)
    ['{01BF4326-ED37-4E96-B0E9-C1340D1EA158}']
    // IInspectable
    function GetIids(out IidCount: Cardinal; out Iids: Pointer): HResult; stdcall;
    function GetRuntimeClassName(out ClassName: TWinRtString): HResult; stdcall;
    function GetTrustLevel(out TrustLevel: Integer): HResult; stdcall;
    // IGlobalizationPreferencesStatics
    function get_Calendars(out Value: IWinRtStringVectorView): HResult; stdcall;
    function get_Clocks(out Value: IWinRtStringVectorView): HResult; stdcall;
    function get_Currencies(out Value: IWinRtStringVectorView): HResult; stdcall;
    function get_Languages(out Value: IWinRtStringVectorView): HResult; stdcall;
  end;

// Adds the user's Windows language list (Settings, Language, preferred languages) as Windows
// language tags (e.g. 'de-DE', 'sr-Latn-RS') to list, in the user's order. It is read from
// Windows.System.UserProfile.GlobalizationPreferences.Languages of the Windows Runtime, which
// exists from Windows 8 on; combase.dll is loaded at runtime, so the program still runs on older
// Windows versions, where the function returns False.
function GetWindowsLanguageList(list: TStrings): Boolean;
type
  TRoInitialize = function(InitType: Integer): HResult; stdcall;
  TRoUninitialize = procedure; stdcall;
  TRoGetActivationFactory = function(ActivatableClassId: TWinRtString; const Iid: TGUID;
    out Factory): HResult; stdcall;
  TWindowsCreateString = function(Source: PWideChar; Length: Cardinal;
    out Str: TWinRtString): HResult; stdcall;
  TWindowsDeleteString = function(Str: TWinRtString): HResult; stdcall;
  TWindowsGetStringRawBuffer = function(Str: TWinRtString;
    var Length: Cardinal): PWideChar; stdcall;
const
  RO_INIT_MULTITHREADED = 1;
  RPC_E_CHANGED_MODE = HResult($80010106);
  ClassName: WideString = 'Windows.System.UserProfile.GlobalizationPreferences';
var
  SysDir: array[0..MAX_PATH] of WideChar;
  Lib: HMODULE;
  RoInitialize: TRoInitialize;
  RoUninitialize: TRoUninitialize;
  RoGetActivationFactory: TRoGetActivationFactory;
  WindowsCreateString: TWindowsCreateString;
  WindowsDeleteString: TWindowsDeleteString;
  WindowsGetStringRawBuffer: TWindowsGetStringRawBuffer;
  InitResult: HResult;
  ClassId, Item: TWinRtString;
  Statics: IWinRtGlobalizationPreferencesStatics;
  Languages: IWinRtStringVectorView;
  Count, i, Len: Cardinal;
  Buf: PWideChar;
  Tag: WideString;
begin
  Result := False;
  // From the system directory only: on Windows versions without combase.dll, a search by name
  // would also load a file of that name from the program's directory.
  i := GetSystemDirectoryW(SysDir, MAX_PATH);
  if (i = 0) or (i >= MAX_PATH) then
    Exit;
  Lib := LoadLibraryW(PWideChar(WideString(SysDir) + '\combase.dll'));
  if Lib = 0 then
    Exit;
  try
    @RoInitialize := GetProcAddress(Lib, 'RoInitialize');
    @RoUninitialize := GetProcAddress(Lib, 'RoUninitialize');
    @RoGetActivationFactory := GetProcAddress(Lib, 'RoGetActivationFactory');
    @WindowsCreateString := GetProcAddress(Lib, 'WindowsCreateString');
    @WindowsDeleteString := GetProcAddress(Lib, 'WindowsDeleteString');
    @WindowsGetStringRawBuffer := GetProcAddress(Lib, 'WindowsGetStringRawBuffer');
    if not Assigned(RoInitialize) or not Assigned(RoUninitialize)
      or not Assigned(RoGetActivationFactory) or not Assigned(WindowsCreateString)
      or not Assigned(WindowsDeleteString) or not Assigned(WindowsGetStringRawBuffer) then
      Exit;
    // S_OK or S_FALSE: this call initialized the thread for the Windows Runtime (or counted it
    // once more) and must be undone. RPC_E_CHANGED_MODE: the thread already uses COM in a
    // single-threaded apartment, which works too. Anything else: no Windows Runtime.
    InitResult := RoInitialize(RO_INIT_MULTITHREADED);
    if (InitResult < 0) and (InitResult <> RPC_E_CHANGED_MODE) then
      Exit;
    try
      if WindowsCreateString(PWideChar(ClassName), Length(ClassName), ClassId) < 0 then
        Exit;
      try
        if RoGetActivationFactory(ClassId, IWinRtGlobalizationPreferencesStatics, Statics) < 0 then
          Exit;
      finally
        WindowsDeleteString(ClassId);
      end;
      try
        if Statics.get_Languages(Languages) < 0 then
          Exit;
        if Languages.get_Size(Count) < 0 then
          Exit;
        i := 0;
        while i < Count do begin
          if Languages.GetAt(i, Item) >= 0 then
            try
              Len := 0;
              Buf := WindowsGetStringRawBuffer(Item, Len);
              SetLength(Tag, Len);
              if Len > 0 then
                Move(Buf^, Tag[1], Len * SizeOf(WideChar));
              if Tag <> '' then
                list.Add(Tag);
            finally
              WindowsDeleteString(Item);
            end;
          Inc(i);
        end;
        Result := True;
      finally
        // released before the Windows Runtime is uninitialized
        Languages := nil;
        Statics := nil;
      end;
    finally
      if InitResult >= 0 then
        RoUninitialize;
    end;
  finally
    FreeLibrary(Lib);
  end;
end;

// Returns the gettext form (ll_CC, ll_CC@modifier) of a Windows language tag (BCP 47, e.g.
// 'de-DE', 'sr-Latn-RS', 'zh-Hans-CN'): the script Latn becomes the modifier @latin and Cyrl
// @cyrillic, as in sr_RS@latin; zh-Hans and zh-Hant without a region become zh_CN and zh_TW;
// other scripts, variants and extensions are dropped.
function LanguageTagToCode(const Tag: WideString): LanguageString;
var
  rest, part, lang, script, region: string;
  p: Integer;
begin
  rest := Tag;
  lang := '';
  script := '';
  region := '';
  while rest <> '' do begin
    p := Pos('-', rest);
    if p = 0 then begin
      part := rest;
      rest := '';
    end else begin
      part := Copy(rest, 1, p - 1);
      Delete(rest, 1, p);
    end;
    if lang = '' then
      lang := LowerCase(part)
    else if Length(part) = 1 then
      // an extension (-u-..., -x-...) follows
      Break
    else if (Length(part) = 4) and (script = '') and (region = '') then
      script := LowerCase(part)
    else if (region = '') and ((Length(part) = 2)
      or ((Length(part) = 3) and (part[1] >= '0') and (part[1] <= '9'))) then
      region := UpperCase(part);
    // anything else is a variant, which is ignored
  end;
  if lang = 'no' then
    lang := 'nb';
  if (lang = 'zh') and (region = '') then begin
    if script = 'hans' then
      region := 'CN'
    else if script = 'hant' then
      region := 'TW';
  end;
  Result := lang;
  if region <> '' then
    Result := Result + '_' + region;
  if script = 'latn' then
    Result := Result + '@latin'
  else if script = 'cyrl' then
    Result := Result + '@cyrillic';
end;

// Returns the language part of a language code (ll of ll_CC.codeset@modifier).
function LanguagePart(const code: LanguageString): LanguageString;
var
  i: Integer;
begin
  Result := code;
  for i := 1 to Length(Result) do
    if (Result[i] = '_') or (Result[i] = '.') or (Result[i] = '@') then begin
      Result := Copy(Result, 1, i - 1);
      Break;
    end;
end;

type
  // Returns True if there is a translation for exactly langcode, see TDomain.HasTranslation.
  TTranslationExistsFunc = function(const langcode: LanguageString): Boolean of object;

// Returns the language to pass to UseLanguage for the language code (ll_CC@modifier) of the user,
// if there is a translation for it: HasTranslation is asked for ll_CC@modifier, ll@modifier,
// ll_CC and ll, in the order of GNU gettext. Returns code itself if the translation found is
// code or the two-letter ll, which TDomain.OpenMoFile falls back to by itself, so that the
// user's region (e.g. pt_BR with a translation pt) is kept; otherwise the name of the translation
// found (sr@latin, fil). Returns code also if there is no translation but code is the language
// of the untranslated texts (SourceLanguage), and '' if neither.
function FindTranslationFor(const code, SourceLanguage: LanguageString;
  HasTranslation: TTranslationExistsFunc): LanguageString;
var
  lang, modifier, withoutModifier: LanguageString;
  p: Integer;
  procedure Check(const name: LanguageString);
  begin
    if (Result = '') and HasTranslation(name) then
      Result := name;
  end;
begin
  Result := '';
  lang := LanguagePart(code);
  p := Pos('@', code);
  if p > 0 then begin
    modifier := Copy(code, p, MaxInt);
    withoutModifier := Copy(code, 1, p - 1);
  end else begin
    modifier := '';
    withoutModifier := code;
  end;
  Check(code);
  if modifier <> '' then begin
    Check(lang + modifier);
    Check(withoutModifier);
  end;
  Check(lang);
  if Result = '' then begin
    if SameText(lang, LanguagePart(SourceLanguage)) then
      Result := code;
  end else if (Result = lang) and (Length(lang) = 2) then
    Result := code;
end;
{$endif}

{$ifndef UNICODE}
function LoadResStringA(ResStringRec: PResStringRec): ansistring;
begin
  Result:=DefaultInstance.LoadResString(ResStringRec);
end;
{$endif}

function GetTranslatorNameAndEmail:TranslatedUnicodeString;
begin
  Result:=DefaultInstance.GetTranslatorNameAndEmail;
end;

procedure UseWindowsLanguageList(const SourceLanguage: LanguageString);
begin
  DefaultInstance.UseWindowsLanguageList(SourceLanguage);
end;

procedure UseLanguage(LocaleName: LanguageString);
begin
  DefaultInstance.UseLanguage(LocaleName);
end;

type
{$ifdef dx_Hinstance_is_Integer}
  THInstanceType = Integer;
{$else dx_Hinstance_is_Integer}
  THInstanceType = NativeInt;
{$endif dx_Hinstance_is_Integer}

{$ifdef dx_NativeInt_is_Integer}
  TNativeInt = Integer;
{$else dx_NativeInt_is_Integer}
  TNativeInt = NativeInt;
{$endif dx_NativeInt_is_Integer}

type
  PStrData = ^TStrData;
  TStrData = record
    Ident: TNativeInt;
    Str: String;
  end;

function SysUtilsEnumStringModules(Instance: THInstanceType; Data: Pointer): Boolean;
{$IFDEF MSWINDOWS}
var
  Buffer: array [0..1023] of Char; // WideChar in Delphi 2009, AnsiChar before that
begin
  with PStrData(Data)^ do begin
    SetString(Str, Buffer,
      LoadString(Instance, Ident, @Buffer[0], Length(Buffer)));
    Result := Str = '';
  end;
end;
{$ENDIF}
{$IFDEF LINUX}
var
  rs:TResStringRec;
  Module:HModule;
begin
  Module:=Instance;
  rs.Module:=@Module;
  with PStrData(Data)^ do begin
    rs.Identifier:=Ident;
    Str:=System.LoadResString(@rs);
    Result:=Str='';
  end;
end;
{$ENDIF}

function SysUtilsFindStringResource(Ident: TNativeInt): string;
var
  StrData: TStrData;
begin
  StrData.Ident := Ident;
  StrData.Str := '';
  EnumResourceModules(SysUtilsEnumStringModules, @StrData);
  Result := StrData.Str;
end;

function SysUtilsLoadStr(Ident: Integer): string;
begin
  {$ifdef DXGETTEXTDEBUG}
  DefaultInstance.DebugWriteln ('Sysutils.LoadRes('+IntToStr(ident)+') called');
  {$endif}
  Result := ResourceStringGettext(SysUtilsFindStringResource(Ident));
end;

function SysUtilsFmtLoadStr(Ident: Integer; const Args: array of const): string;
begin
  {$ifdef DXGETTEXTDEBUG}
  DefaultInstance.DebugWriteln ('Sysutils.FmtLoadRes('+IntToStr(ident)+',Args) called');
  {$endif}
  FmtStr(Result, ResourceStringGettext(SysUtilsFindStringResource(Ident)),Args);
end;

function LoadResString(ResStringRec: PResStringRec): widestring;
begin
  Result:=DefaultInstance.LoadResString(ResStringRec);
end;

function LoadResStringW(ResStringRec: PResStringRec): UnicodeString;
begin
  Result:=DefaultInstance.LoadResString(ResStringRec);
end;

function PLoadResString(const szMsgCtxt: MsgIdString; ResStringRec: PResStringRec): widestring;
begin
  Result:=DefaultInstance.PLoadResString(szMsgCtxt,ResStringRec);
end;

function PLoadResStringW(const szMsgCtxt: MsgIdString; ResStringRec: PResStringRec): UnicodeString;
begin
  Result:=DefaultInstance.PLoadResString(szMsgCtxt,ResStringRec);
end;

function GetCurrentLanguage:LanguageString;
begin
  Result:=GetCurrentLocaleName;
end;

function GetCurrentLocaleName: LanguageString;
begin
  Result:=DefaultInstance.GetCurrentLocaleName;
end;

function GetCurrentLanguageCode: LanguageString;
begin
  Result := LocaleNameToLanguageCode(GetCurrentLocaleName);
end;

function LocaleNameToLanguageCode(const ALocaleName: LanguageString): LanguageString;
begin
  Result := LowerCase(LeftStr(ALocaleName, 2));
end;

{ TDomain }

(*****************************************************************************)
(*                                                                           *)
(*  PLURAL-FORMS                                                             *)
(*                                                                           *)
(*****************************************************************************)

// The Plural-Forms header of a catalogue, e.g. for Romanian
//   Plural-Forms: nplurals=3; plural=(n==1 ? 0 : (n==0 || (n%100>0 && n%100<20)) ? 1 : 2);
// gives the number of plural forms and a C expression in n that selects the msgstr[] for a
// number. The expression is compiled once into a tree of TPluralNode, as GNU gettext does,
// with its operators: ?:, ||, &&, == !=, < > <= >=, + -, * / %, ! and parentheses.

type
  TPluralOp=(poNumber, poN, poNot, poMul, poDiv, poMod, poAdd, poSub, poLess, poGreater,
    poLessEqual, poGreaterEqual, poEqual, poNotEqual, poAnd, poOr, poCondition);

  TPluralNode=
    class
      Op:TPluralOp;
      Value:Int64; // for poNumber
      Args:array[0..2] of TPluralNode;
      destructor Destroy; override;
      // Returns the value of the expression for n. Sets DivByZero on a division by zero.
      function Eval(n:Int64; var DivByZero:boolean):Int64;
    end;

  TPluralRule=
    class
      NPlurals:integer;
      Root:TPluralNode;
      destructor Destroy; override;
      // Returns the index of the plural form for Number, 0 if the expression gives an index
      // that does not exist or divides by zero (as GNU gettext does).
      function Index(Number:Integer):Integer;
    end;

destructor TPluralNode.Destroy;
var
  i:integer;
begin
  for i:=0 to 2 do
    Args[i].Free;
  inherited;
end;

// The values are computed as GNU gettext does on Windows, as unsigned long of 32 bits: every
// result is reduced to 32 bits, so that n-1 for n=0 is 4294967295, comparisons are unsigned, and
// a multiplication wraps instead of raising EIntOverflow (this unit is compiled with {$Q+}).
{$Q-,R-}
function TPluralNode.Eval(n:Int64; var DivByZero:boolean):Int64;
var
  r:Int64;
begin
  case Op of
    poNumber: Result:=Value;
    poN: Result:=n;
    poNot: Result:=Ord(Args[0].Eval(n,DivByZero)=0);
    poAnd: Result:=Ord((Args[0].Eval(n,DivByZero)<>0) and (Args[1].Eval(n,DivByZero)<>0));
    poOr: Result:=Ord((Args[0].Eval(n,DivByZero)<>0) or (Args[1].Eval(n,DivByZero)<>0));
    poCondition:
      if Args[0].Eval(n,DivByZero)<>0 then
        Result:=Args[1].Eval(n,DivByZero)
      else
        Result:=Args[2].Eval(n,DivByZero);
  else
    // both operands are in 0..$FFFFFFFF, so their product fits into an Int64 only as long as it
    // stays below 2^63; the low 32 bits are right either way
    Result:=Args[0].Eval(n,DivByZero);
    r:=Args[1].Eval(n,DivByZero);
    case Op of
      poMul: Result:=(Result*r) and $FFFFFFFF;
      poDiv, poMod:
        if r=0 then begin
          DivByZero:=True;
          Result:=0;
        end else if Op=poDiv then
          Result:=Result div r
        else
          Result:=Result mod r;
      poAdd: Result:=(Result+r) and $FFFFFFFF;
      poSub: Result:=(Result-r) and $FFFFFFFF;
      poLess: Result:=Ord(Result<r);
      poGreater: Result:=Ord(Result>r);
      poLessEqual: Result:=Ord(Result<=r);
      poGreaterEqual: Result:=Ord(Result>=r);
      poEqual: Result:=Ord(Result=r);
      poNotEqual: Result:=Ord(Result<>r);
    end;
  end;
end;
{$Q+,R+}

destructor TPluralRule.Destroy;
begin
  Root.Free;
  inherited;
end;

function TPluralRule.Index(Number:Integer):Integer;
var
  DivByZero:boolean;
  r:Int64;
begin
  DivByZero:=False;
  // as the plural form functions of the table, which use abs(); at most 2^31, so it is a
  // value of 32 bits, see TPluralNode.Eval
  r:=Root.Eval(abs(Int64(Number)),DivByZero);
  if DivByZero or (r>=NPlurals) then
    Result:=0
  else
    Result:=Integer(r);
end;

type
  // Recursive descent parser for the plural expression. It does not raise exceptions (a
  // translator's typo must not stop the program in the debugger): on an error, Failed is set and
  // the functions return nil.
  TPluralParser=
    class
      s:RawUtf8String;
      p:integer;
      Failed:boolean;
      procedure SkipSpaces;
      // True and skips Token if it comes next
      function Take(const Token:RawUtf8String):boolean;
      function NewNode(Op:TPluralOp; a0,a1,a2:TPluralNode):TPluralNode;
      function ParseCondition:TPluralNode;
      function TakeOperator(Level:integer; out Op:TPluralOp):boolean;
      function ParseBinary(Level:integer):TPluralNode;
      function ParseUnary:TPluralNode;
    end;

procedure TPluralParser.SkipSpaces;
begin
  while (p<=Length(s)) and (s[p] in [' ',#9,#10,#13]) do
    Inc(p);
end;

function TPluralParser.Take(const Token:RawUtf8String):boolean;
begin
  SkipSpaces;
  Result:=Copy(s,p,Length(Token))=Token;
  if Result then
    Inc(p,Length(Token));
end;

function TPluralParser.NewNode(Op:TPluralOp; a0,a1,a2:TPluralNode):TPluralNode;
begin
  if Failed or ((Op>=poMul) and ((a0=nil) or (a1=nil))) or ((Op=poNot) and (a0=nil))
    or ((Op=poCondition) and (a2=nil)) then begin
    Failed:=True;
    a0.Free;
    a1.Free;
    a2.Free;
    Result:=nil;
  end else begin
    Result:=TPluralNode.Create;
    Result.Op:=Op;
    Result.Args[0]:=a0;
    Result.Args[1]:=a1;
    Result.Args[2]:=a2;
  end;
end;

function TPluralParser.ParseCondition:TPluralNode;
var
  c,a,b:TPluralNode;
begin
  c:=ParseBinary(0);
  if Failed or not Take('?') then begin
    Result:=c;
    exit;
  end;
  a:=ParseCondition;
  if not Take(':') then
    Failed:=True;
  b:=ParseCondition;
  Result:=NewNode(poCondition,c,a,b);
end;

// The binary operators by level, from the lowest precedence: || && == != relational + - * / %
// Returns True and the operator in Op if one of level Level comes next, and skips it.
function TPluralParser.TakeOperator(Level:integer; out Op:TPluralOp):boolean;
begin
  Result:=True;
  Op:=poOr;
  case Level of
    0: Result:=Take('||');
    1: begin Op:=poAnd; Result:=Take('&&'); end;
    2: if Take('==') then Op:=poEqual else if Take('!=') then Op:=poNotEqual else Result:=False;
    3: if Take('<=') then Op:=poLessEqual else if Take('>=') then Op:=poGreaterEqual
       else if Take('<') then Op:=poLess else if Take('>') then Op:=poGreater else Result:=False;
    4: if Take('+') then Op:=poAdd else if Take('-') then Op:=poSub else Result:=False;
  else
    if Take('*') then Op:=poMul else if Take('/') then Op:=poDiv
    else if Take('%') then Op:=poMod else Result:=False;
  end;
end;

function TPluralParser.ParseBinary(Level:integer):TPluralNode;
var
  r:TPluralNode;
  Op:TPluralOp;
begin
  if Level>5 then begin
    Result:=ParseUnary;
    exit;
  end;
  Result:=ParseBinary(Level+1);
  while (not Failed) and TakeOperator(Level,Op) do begin
    r:=ParseBinary(Level+1);
    Result:=NewNode(Op,Result,r,nil);
  end;
end;

function TPluralParser.ParseUnary:TPluralNode;
var
  v:Int64;
begin
  Result:=nil;
  if Take('!') then
    Result:=NewNode(poNot,ParseUnary,nil,nil)
  else if Take('(') then begin
    Result:=ParseCondition;
    if not Take(')') then begin
      Failed:=True;
      FreeAndNil(Result);
    end;
  end else if Take('n') then
    Result:=NewNode(poN,nil,nil,nil)
  else if (p<=Length(s)) and (s[p] in ['0'..'9']) then begin
    v:=0;
    while (p<=Length(s)) and (s[p] in ['0'..'9']) and (v<100000000) do begin
      v:=v*10+Ord(s[p])-Ord('0');
      Inc(p);
    end;
    if (p<=Length(s)) and (s[p] in ['0'..'9']) then
      Failed:=True
    else begin
      Result:=NewNode(poNumber,nil,nil,nil);
      if Result<>nil then
        Result.Value:=v;
    end;
  end else
    Failed:=True;
end;

// Returns s with the ASCII letters in upper case, byte by byte: s is UTF-8, which uppercase would
// convert to and from UTF-16 in Unicode Delphi versions, so that the byte positions changed.
function AsciiUpperCase(const s:RawUtf8String):RawUtf8String;
var
  i:integer;
begin
  Result:=s;
  for i:=1 to Length(Result) do
    if Result[i] in ['a'..'z'] then
      Result[i]:=AnsiChar(Ord(Result[i])-32);
end;

// Returns the byte position of Sub in s, 0 if it is not there (Pos would convert UTF-8 strings,
// see AsciiUpperCase).
function BytePos(const Sub,s:RawUtf8String):integer;
var
  i:integer;
begin
  for i:=1 to Length(s)-Length(Sub)+1 do
    if Copy(s,i,Length(Sub))=Sub then begin
      Result:=i;
      exit;
    end;
  Result:=0;
end;

// Returns the plural rule of the Plural-Forms entry in Header (the msgstr of the empty msgid of
// a catalogue), nil if there is none or it cannot be parsed.
function ParsePluralForms(const Header:RawUtf8String):TPluralRule;
var
  line,u:RawUtf8String;
  i,np:integer;
  parser:TPluralParser;
  root:TPluralNode;
begin
  Result:=nil;
  // the line with the entry
  u:=AsciiUpperCase(Header);
  i:=BytePos('PLURAL-FORMS:',u);
  if (i=0) or ((i>1) and (Header[i-1]<>#10)) then
    exit;
  line:=Copy(Header,i+13,maxint);
  i:=BytePos(#10,line);
  if i>0 then
    line:=Copy(line,1,i-1);
  u:=AsciiUpperCase(line);
  // nplurals=<number>
  i:=BytePos('NPLURALS',u);
  if i=0 then
    exit;
  Inc(i,8);
  while (i<=Length(line)) and (line[i] in [' ',#9]) do
    Inc(i);
  if (i>Length(line)) or (line[i]<>'=') then
    exit;
  Inc(i);
  while (i<=Length(line)) and (line[i] in [' ',#9]) do
    Inc(i);
  np:=0;
  while (i<=Length(line)) and (line[i] in ['0'..'9']) and (np<1000) do begin
    np:=np*10+Ord(line[i])-Ord('0');
    Inc(i);
  end;
  if np<1 then
    exit;
  // plural=<expression>[;]
  i:=BytePos('PLURAL=',u);
  if i=0 then
    exit;
  parser:=TPluralParser.Create;
  try
    parser.s:=line;
    parser.p:=i+7;
    root:=parser.ParseCondition;
    parser.SkipSpaces;
    if (not parser.Failed) and (parser.p<=Length(line)) and (line[parser.p]=';') then
      Inc(parser.p);
    parser.SkipSpaces;
    if parser.Failed or (root=nil) or (parser.p<=Length(line)) then
      root.Free
    else begin
      Result:=TPluralRule.Create;
      Result.NPlurals:=np;
      Result.Root:=root;
    end;
  finally
    parser.Free;
  end;
end;

function TDomain.GetPluralIndex(Number: Integer; out Index: Integer): boolean;
begin
  Index := 0;
  if Enabled and (mofile=nil) and (not OpenHasFailedBefore) then
    OpenMoFile;
  Result := (mofile<>nil) and (mofile.PluralRule<>nil);
  if Result then
    Index := TPluralRule(mofile.PluralRule).Index(Number);
end;

procedure TDomain.CloseMoFile;
begin
  if mofile<>nil then begin
    FileLocator.ReleaseMoFile(mofile);
    mofile:=nil;
  end;
  OpenHasFailedBefore:=False;
end;

destructor TDomain.Destroy;
begin
  CloseMoFile;
  inherited;
end;

{$ifdef mswindows}
function GetLastWinError:widestring;
var
  errcode:Cardinal;
begin
  SetLength (Result,2000);
  errcode:=GetLastError();
  Windows.FormatMessageW(FORMAT_MESSAGE_FROM_SYSTEM,nil,errcode,0,PWideChar(Result),2000,nil);
  Result:=PWideChar(Result);
end;
{$endif}

procedure TDomain.OpenMoFile;
var
  filename: FilenameString;
begin
  // Check if it is already open
  if mofile<>nil then
    exit;

  // Check if it has been attempted to open the file before
  if OpenHasFailedBefore then
    exit;

  if SpecificFilename<>'' then begin
    filename:=SpecificFilename;
    {$ifdef DXGETTEXTDEBUG}
    DebugLogger ('Domain '+domain+' is bound to specific file '+filename);
    {$endif}
  end else begin
    filename := Directory + curlang + PathDelim + 'LC_MESSAGES' + PathDelim + domain + '.mo';
    if (not FileLocator.FileExists(filename)) and (not fileexists(filename)) then begin
      {$ifdef DXGETTEXTDEBUG}
      DebugLogger ('Domain '+domain+': File does not exist, neither embedded or in file system: '+filename);
      {$endif}
      filename := Directory + MidStr(curlang, 1, 2) + PathDelim + 'LC_MESSAGES' + PathDelim + domain + '.mo';
      {$ifdef DXGETTEXTDEBUG}
      DebugLogger ('Domain '+domain+' will attempt to use this file: '+filename);
      {$endif}
    end else begin
      {$ifdef DXGETTEXTDEBUG}
      if FileLocator.FileExists(filename) then
        DebugLogger ('Domain '+domain+' will attempt to use this embedded file: '+filename)
      else
        DebugLogger ('Domain '+domain+' will attempt to use this file that was found on the file system: '+filename);
      {$endif}
    end;
  end;
  if (not FileLocator.FileExists(filename)) and (not fileexists(filename)) then begin
    {$ifdef DXGETTEXTDEBUG}
    DebugLogger ('Domain '+domain+' failed to locate the file: '+filename);
    {$endif}
    OpenHasFailedBefore:=True;
    exit;
  end;
  {$ifdef DXGETTEXTDEBUG}
  DebugLogger ('Domain '+domain+' now accesses the file.');
  {$endif}
  mofile := FileLocator.GetMoFile( filename,
                                   DebugLogger,
                                   FUseMemoryMappedFiles);

  {$ifdef DXGETTEXTDEBUG}
  if mofile.isSwappedArchitecture then
    DebugLogger ('.mo file is swapped (comes from another CPU architecture)');
  {$endif}

  // Check, that the contents of the file is utf-8
  if pos( 'CHARSET=UTF-8',
          uppercase( GetTranslationProperty('Content-Type')))=0 then
  begin
    CloseMoFile;
    {$ifdef DXGETTEXTDEBUG}
    DebugLogger ('The translation for the language code '+curlang+' (in '+filename+') does not have charset=utf-8 in its Content-Type. Translations are turned off.');
    {$endif}
    {$ifdef MSWINDOWS}
    MessageBoxW(0,PWideChar(widestring('The translation for the language code '+curlang+' (in '+filename+') does not have charset=utf-8 in its Content-Type. Translations are turned off.')),'Localization problem',MB_OK);
    {$else}
    writeln (stderr,'The translation for the language code '+curlang+' (in '+filename+') does not have charset=utf-8 in its Content-Type. Translations are turned off.');
    {$endif}
    Enabled:=False;
  end;
end;

{$IFDEF UNICODE}
function utf8decode (s:RawByteString):UnicodeString; {$ifdef dx_has_Inline}inline;{$endif}
begin
  Result:=UTF8ToUnicodeString(s);
end;
{$endif}

function TDomain.GetTranslationProperty( const xPropertyName: ComponentNameString): TranslatedUnicodeString;
var
  sl: TStringList;
  i: integer;
  lPropertyName,
  s: string;
begin
  lPropertyName := UpperCase( xPropertyName) + ': ';

  sl := TStringList.Create;
  try
    sl.Text:=utf8decode( gettext( ''));

    for i := 0 to sl.Count - 1 do
    begin
      s := sl.Strings[ i];

      if uppercase( MidStr( s,
                            1,
                            length( lPropertyName))) = lPropertyName then
      begin
        Result := trim( MidStr( s,
                                length( lPropertyName) + 1,
                                maxint));

        {$ifdef DXGETTEXTDEBUG}
        DebugLogger( 'GetTranslationProperty(' + lPropertyName + ') returns ''' + Result + '''.');
        {$endif}

        exit;
      end;
    end;
  finally
    FreeAndNil (sl);
  end;

  Result:='';

  {$ifdef DXGETTEXTDEBUG}
  DebugLogger( 'GetTranslationProperty(' + lPropertyName + ') did not find any value. An empty string is returned.');
  {$endif}
end;

function TDomain.getUseMemoryMappedFiles: Boolean;
begin
  Result := FUseMemoryMappedFiles;
end;

procedure TDomain.setDirectory(const dir: FilenameString);
begin
  vDirectory := IncludeTrailingPathDelimiter(dir);
  SpecificFilename:='';
  CloseMoFile;
end;

procedure AddDomainForResourceString (const domain:DomainString);
begin
  {$ifdef DXGETTEXTDEBUG}
  DefaultInstance.DebugWriteln ('Extra domain for resourcestring: '+domain);
  {$endif}
  ResourceStringDomainListCS.BeginWrite;
  try
    if ResourceStringDomainList.IndexOf(domain)=-1 then
      ResourceStringDomainList.Add (domain);
  finally
    ResourceStringDomainListCS.EndWrite;
  end;
end;

procedure RemoveDomainForResourceString (const domain:DomainString);
var
  i:integer;
begin
  {$ifdef DXGETTEXTDEBUG}
  DefaultInstance.DebugWriteln ('Remove domain for resourcestring: '+domain);
  {$endif}
  ResourceStringDomainListCS.BeginWrite;
  try
    i:=ResourceStringDomainList.IndexOf(domain);
    if i<>-1 then
      ResourceStringDomainList.Delete (i);
  finally
    ResourceStringDomainListCS.EndWrite;
  end;
end;

procedure AddDomainForComponent (const domain:DomainString);
begin
  {$ifdef DXGETTEXTDEBUG}
  DefaultInstance.DebugWriteln ('Extra domain for component: '+domain);
  {$endif}
  ComponentDomainListCS.BeginWrite;
  try
    if ComponentDomainList.IndexOf(domain)=-1 then
      ComponentDomainList.Add (domain);
  finally
    ComponentDomainListCS.EndWrite;
  end;
end;

procedure RemoveDomainForComponent (const domain:DomainString);
var
  i:integer;
begin
  {$ifdef DXGETTEXTDEBUG}
  DefaultInstance.DebugWriteln ('Remove domain for component: '+domain);
  {$endif}
  ComponentDomainListCS.BeginWrite;
  try
    i:=ComponentDomainList.IndexOf(domain);
    if i<>-1 then
      ComponentDomainList.Delete (i);
  finally
    ComponentDomainListCS.EndWrite;
  end;
end;

procedure TDomain.SetLanguageCode(const langcode: LanguageString);
begin
  CloseMoFile;
  curlang:=langcode;
end;

procedure TDomain.setUseMemoryMappedFiles( const Value: Boolean);
begin
  FUseMemoryMappedFiles := Value;
end;

function GetPluralForm2EN(Number: Integer): Integer;
begin
  Number:=abs(Number);
  if Number=1 then Result:=0 else Result:=1;
end;

function GetPluralForm1(Number: Integer): Integer;
begin
  Result:=0;
end;

function GetPluralForm2FR(Number: Integer): Integer;
begin
  Number:=abs(Number);
  if (Number=1) or (Number=0) then Result:=0 else Result:=1;
end;

function GetPluralForm3LV(Number: Integer): Integer;
begin
  Number:=abs(Number);
  if (Number mod 10=1) and (Number mod 100<>11) then
    Result:=0
  else
    if Number<>0 then Result:=1
                 else Result:=2;
end;

function GetPluralForm3GA(Number: Integer): Integer;
begin
  Number:=abs(Number);
  if Number=1 then Result:=0
  else if Number=2 then Result:=1
  else Result:=2;
end;

function GetPluralForm3LT(Number: Integer): Integer;
var
  n1,n2:byte;
begin
  Number:=abs(Number);
  n1:=Number mod 10;
  n2:=Number mod 100;
  if (n1=1) and (n2<>11) then
    Result:=0
  else
    if (n1>=2) and ((n2<10) or (n2>=20)) then Result:=1
    else Result:=2;
end;

function GetPluralForm3PL(Number: Integer): Integer;
var
  n1,n2:byte;
begin
  Number:=abs(Number);
  n1:=Number mod 10;
  n2:=Number mod 100;

  if Number=1 then Result:=0
  else if (n1>=2) and (n1<=4) and ((n2<10) or (n2>=20)) then Result:=1
  else Result:=2;
end;

function GetPluralForm3RU(Number: Integer): Integer;
var
  n1,n2:byte;
begin
  Number:=abs(Number);
  n1:=Number mod 10;
  n2:=Number mod 100;
  if (n1=1) and (n2<>11) then
    Result:=0
  else
    if (n1>=2) and (n1<=4) and ((n2<10) or (n2>=20)) then Result:=1
    else Result:=2;
end;

function GetPluralForm3SK(Number: Integer): Integer;
begin
  Number:=abs(Number);
  if number=1 then Result:=0
  else if (number<5) and (number<>0) then Result:=1
  else Result:=2;
end;

function GetPluralForm4SL(Number: Integer): Integer;
var
  n2:byte;
begin
  Number:=abs(Number);
  n2:=Number mod 100;
  if n2=1 then Result:=0
  else
  if n2=2 then Result:=1
  else
  if (n2=3) or (n2=4) then Result:=2
  else
    Result:=3;
end;

// Returns langcode, the name of a language directory, in the usual form of gettext: the language
// in lower case and the territory after '_' in upper case, e.g. 'pt_BR', as getlanguagename in
// languagecodes.pas expects it. A codeset after '.' or a modifier after '@' stays as it is.
function NormalizeLanguageCode(const langcode:LanguageString):LanguageString;
var
  i:integer;
  territory:boolean;
begin
  Result:=langcode;
  territory:=false;
  for i:=1 to Length(Result) do
    case Result[i] of
      '.', '@':
        Break;
      '_':
        territory:=true;
      'A'..'Z':
        if not territory then
          Result[i]:=Chr(Ord(Result[i])+Ord('a')-Ord('A'));
      'a'..'z':
        if territory then
          Result[i]:=Chr(Ord(Result[i])-Ord('a')+Ord('A'));
    end;
end;

procedure TDomain.GetListOfLanguages(list: TStrings);
var
  sr:TSearchRec;
  more:boolean;
  filename, origname, path:FilenameString;
  langcode:LanguageString;
  i, j:integer;
begin
  list.Clear;

  // Iterate through filesystem
  more:=FindFirst (Directory+'*',faAnyFile,sr)=0;
  try
    while more do begin
      if (sr.Attr and faDirectory<>0) and (sr.name<>'.') and (sr.name<>'..') then begin
        filename := Directory + sr.Name + PathDelim + 'LC_MESSAGES' + PathDelim + domain + '.mo';
        if fileexists(filename) then begin
          langcode:=NormalizeLanguageCode(sr.name);
          if list.IndexOf(langcode)=-1 then
            list.Add(langcode);
        end;
      end;
      more:=FindNext (sr)=0;
    end;
  finally
    FindClose (sr);
  end;

  // Iterate through embedded files
  for i:=0 to FileLocator.filelist.Count-1 do begin
    origname:=FileLocator.basedirectory+FileLocator.filelist.Strings[i];
    filename:=origname;
    path:=Directory;
    {$ifdef MSWINDOWS}
    path:=uppercase(path);
    filename:=uppercase(filename);
    {$endif}
    j:=length(path);
    if MidStr(filename,1,j)=path then begin
      path:=PathDelim + 'LC_MESSAGES' + PathDelim + domain + '.mo';
      {$ifdef MSWINDOWS}
      path:=uppercase(path);
      {$endif}
      if MidStr(filename,length(filename)-length(path)+1,length(path))=path then begin
        // from the name as it was embedded, since filename may have been made upper case
        langcode:=NormalizeLanguageCode(MidStr(origname,j+1,length(origname)-length(path)-j));
        if list.IndexOf(langcode)=-1 then
          list.Add(langcode);
      end;
    end;
  end;

  {$IFDEF dx_SupportsResources}
  // Iterate through the resources
  FileLocator.GetResourceLanguages(Directory, domain, list);
  {$ENDIF dx_SupportsResources}
end;

function TDomain.HasTranslation(const langcode: LanguageString): boolean;
var
  filename: FilenameString;
begin
  if SpecificFilename<>'' then begin
    Result:=True;
    exit;
  end;
  filename := Directory + langcode + PathDelim + 'LC_MESSAGES' + PathDelim + domain + '.mo';
  Result := FileLocator.FileExists(filename) or fileexists(filename);
end;

procedure TDomain.SetFilename(const filename: FilenameString);
begin
  CloseMoFile;
  vDirectory := '';
  SpecificFilename:=filename;
end;

function TDomain.gettext( const msgid: RawUtf8String): RawUtf8String;
var
  found:boolean;
begin
  if not Enabled then begin
    Result:=msgid;
    exit;
  end;

  if ( mofile=nil) and
     ( not OpenHasFailedBefore) then
  begin
    OpenMoFile;
  end;

  if mofile=nil then begin
    {$ifdef DXGETTEXTDEBUG}
    DebugLogger('.mo file is not open. Not translating "'+string(msgid)+'"');
    {$endif}
    Result := msgid;
  end else begin
    Result:=mofile.gettext(msgid,found);
    {$ifdef DXGETTEXTDEBUG}
    if found then
      DebugLogger ('Found in .mo ('+Domain+'): "'+string(utf8encode(msgid))+'"->"'+string(utf8encode(Result))+'"')
    else
      DebugLogger ('Translation not found in .mo file ('+Domain+') : "'+string(utf8encode(msgid))+'"');
    {$endif}
  end;
end;

constructor TDomain.Create;
begin
  inherited Create;
  Enabled:=True;
end;

{ TGnuGettextInstance }

procedure TGnuGettextInstance.bindtextdomain(const szDomain:DomainString;
  const szDirectory: FilenameString);
var
  dir:FilenameString;
begin
  dir:=IncludeTrailingPathDelimiter(szDirectory);
  {$ifdef DXGETTEXTDEBUG}
  DebugWriteln ('Text domain "'+szDomain+'" is now located at "'+dir+'"');
  {$endif}
  getdomain(szDomain,DefaultDomainDirectory,CurLang).Directory := dir;
  WhenNewDomainDirectory (szDomain, szDirectory);
end;

constructor TGnuGettextInstance.Create(LocaleName: LanguageString = '');
begin
  {$ifdef dx_EMPTY_TO_EMPTY}
  EmptyToEmpty := True;
  {$endif}

  {$ifdef MSWindows}
  DesignTimeCodePage:=CP_ACP;
  {$endif}
  {$ifdef DXGETTEXTDEBUG}
  DebugLogCS:=TMultiReadExclusiveWriteSynchronizer.Create;
  DebugLog:=TMemoryStream.Create;
  DebugWriteln('Debug log started '+DateTimeToStr(Now));
  DebugWriteln('GNU gettext module version: '+VCSVersion);
  DebugWriteln('');
  {$endif}
  curGetPluralForm:=GetPluralForm2EN;
  Enabled:=True;
  FUseMemoryMappedFiles      := gnugettext.UseMemoryMappedFiles;
  FRetranslateOnSameLanguage := gnugettext.ReReadMoFileOnSameLanguage;
  SearchAllDomains:=False;
  SearchAllDomainsOrder := sadoCurrentFirst;
  curmsgdomain:=DefaultTextDomain;
  savefileCS := TMultiReadExclusiveWriteSynchronizer.Create;
  domainlist := TStringList.Create;
  TP_IgnoreList:=TStringList.Create;
  TP_IgnoreList.Sorted:=True;
  TP_GlobalClassHandling:=TList.Create;
  TP_ClassHandling:=TList.Create;
  fWhenNewLanguageListeners := TInterfaceList.Create;

  // Set some settings
  DefaultDomainDirectory := IncludeTrailingPathDelimiter(extractfilepath(ExecutableFilename))+'locale';

  UseLanguage(LocaleName);

  bindtextdomain(DefaultTextDomain, DefaultDomainDirectory);
  textdomain(DefaultTextDomain);

  // Add default properties to ignore
  TP_GlobalIgnoreClassProperty(TComponent,'Name');
  TP_GlobalIgnoreClassProperty(TCollection,'PropName');
end;

destructor TGnuGettextInstance.Destroy;
begin
  if savememory <> nil then begin
    savefileCS.BeginWrite;
    try
      CloseFile(savefile);
    finally
      savefileCS.EndWrite;
    end;
    FreeAndNil(savememory);
  end;
  FreeAndNil (savefileCS);
  FreeAndNil (TP_IgnoreList);
  while TP_GlobalClassHandling.Count<>0 do begin
    TObject(TP_GlobalClassHandling.Items[0]).Free;
    TP_GlobalClassHandling.Delete(0);
  end;
  FreeAndNil (TP_GlobalClassHandling);
  FreeTP_ClassHandlingItems;
  FreeAndNil (TP_ClassHandling);
  while domainlist.Count <> 0 do begin
    domainlist.Objects[0].Free;
    domainlist.Delete(0);
  end;
  FreeAndNil(domainlist);
  fWhenNewLanguageListeners.Free;
  {$ifdef DXGETTEXTDEBUG}
  FreeAndNil (DebugLog);
  FreeAndNil (DebugLogCS);
  {$endif}
  inherited;
end;

{$ifndef UNICODE}
function TGnuGettextInstance.dgettext( const szDomain: DomainString;
                                       const szMsgId: ansistring): TranslatedUnicodeString;
begin
  Result:=dgettext( szDomain,
                    ansi2wideDTCP( szMsgId));
end;
{$endif}

function TGnuGettextInstance.dgettext( const szDomain: DomainString;
                                       const szMsgId: MsgIdString): TranslatedUnicodeString;
begin
  if not Enabled then
  begin
    {$ifdef DXGETTEXTDEBUG}
    DebugWriteln( 'Translation has been disabled. Text is not being translated: ' +
                  szMsgid);
    {$endif}

    Result:=szMsgId;
  end
  else
  begin
    if EmptyToEmpty and
       ( szMsgId = '') then
    begin
      Result := '';
    end
    else
    begin
      Result := UTF8Decode( EnsureLineBreakInTranslatedString( getdomain( szDomain,
                                                                          DefaultDomainDirectory,
                                                                          CurLang).gettext( StripCRRawMsgId( utf8encode( szMsgId)))));

      {$ifdef DXGETTEXTDEBUG}
      if ( szMsgId<>'') and
         ( Result='') then
      begin
        DebugWriteln( Format( 'Error: Translation of %s was an empty string. This may never occur.',
                              [ szMsgId]));
      end;
      {$endif}
    end;
  end;
end;

function TGnuGettextInstance.dgettext_NoExtract(const szDomain: DomainString;
  const szMsgId: MsgIdString): TranslatedUnicodeString;
begin
  // This one is very useful for translating text in variables.
  // This can sometimes be necessary, and by using this function,
  // the source code scanner will not trigger warnings.
  Result:=dgettext(szDomain,szMsgId);
end;

function TGnuGettextInstance.dgettext_NoOp(const szDomain: DomainString; const szMsgId: MsgIdString): TranslatedUnicodeString;
begin
  Result := gettext_NoOp( szMsgId);
end;

function TGnuGettextInstance.GetCurrentLanguage: LanguageString;
begin
  Result:=GetCurrentLocaleName;
end;

function TGnuGettextInstance.GetCurrentLanguageCode: LanguageString;
begin
  Result := LocaleNameToLanguageCode(GetCurrentLocaleName);
end;

function TGnuGettextInstance.GetCurrentLocaleName: LanguageString;
begin
  Result:=curlang;
end;

function TGnuGettextInstance.getcurrenttextdomain: DomainString;
begin
  Result := curmsgdomain;
end;

function TGnuGettextInstance.getRetranslateOnSameLanguage: Boolean;
begin
  Result := FRetranslateOnSameLanguage;
end;

{$ifndef UNICODE}
function TGnuGettextInstance.gettext( const szMsgId: ansistring): TranslatedUnicodeString;
begin
  Result := gettext( ansi2wideDTCP( szMsgId));
end;
{$endif}

function TGnuGettextInstance.gettext( const szMsgId: MsgIdString): TranslatedUnicodeString;
begin
  if SearchAllDomains then
  begin
    Result := gettext_AllDomains( szMsgId);
  end
  else
  begin
    Result := dgettext( curmsgdomain,
                        szMsgId);
  end;
end;

function TGnuGettextInstance.gettext_AllDomains( const szMsgId: MsgIdString): TranslatedUnicodeString;
var
  i,
  lDomainDefaultIndex,
  lDomainCurrentIndex: integer;
begin
  Result := szMsgId;

  lDomainDefaultIndex := -1;
  lDomainCurrentIndex := -1;

  if ( ( SearchAllDomainsOrder = sadoCurrentFirst) or
       ( szMsgId = '')) then
  begin
    Result := dgettext( curmsgdomain,
                        szMsgId);
  end
  else if ( SearchAllDomainsOrder = sadoOtherCurrentDefault) then
  begin
    //*** find Default and current selected domain
    for i := 0 to domainlist.Count - 1 do
    begin
      if ( domainlist.Strings[ i] = curmsgdomain) then
      begin
        lDomainCurrentIndex := i;
      end
      else if ( domainlist.Strings[ i] = DefaultTextDomain) then
      begin
        lDomainDefaultIndex := i;
      end;

      if ( ( lDomainCurrentIndex <> -1) and
           ( lDomainDefaultIndex <> -1)) then
      begin
        break;
      end
    end;
  end;

  if ( szMsgId <> '') then
  begin
    //*** try to translate with the other domains
    if ( Result = szMsgId) then
    begin
      for i := 0 to domainlist.Count - 1 do
      begin
        if not ( ( i = lDomainCurrentIndex) or
                 ( i = lDomainDefaultIndex)) then
        begin
          Result := dgettext( domainlist.Strings[ i],
                              szMsgId);

          if ( Result <> szMsgId) then
          begin
            break;
          end;
        end;
      end;
    end;

    if ( SearchAllDomainsOrder = sadoOtherCurrentDefault) then
    begin
      //*** Translate with current domain, even if it is not in domainlist yet:
      //*** textdomain does not add it there, only bindtextdomain and the first lookup do
      if ( Result = szMsgId) then
      begin
        Result := dgettext( curmsgdomain,
                            szMsgId);
      end;

      //*** Translate with default Domain
      if ( ( Result = szMsgId) and
           ( curmsgdomain <> DefaultTextDomain)) then
      begin
        Result := dgettext( DefaultTextDomain,
                            szMsgId);
      end;
    end;
  end;
end;

function TGnuGettextInstance.gettext_NoExtract(
  const szMsgId: MsgIdString): TranslatedUnicodeString;
begin
  // This one is very useful for translating text in variables.
  // This can sometimes be necessary, and by using this function,
  // the source code scanner will not trigger warnings.
  Result:=gettext (szMsgId);
end;

function TGnuGettextInstance.gettext_NoOp(const szMsgId: MsgIdString): TranslatedUnicodeString;
begin
  //*** With this function Strings can be added to the po-file without being
  //    ResourceStrings (dxgettext will add the string and this function will
  //    return it without a change)
  //    see gettext manual
  //      4.7 - Special Cases of Translatable Strings
  //      http://www.gnu.org/software/hello/manual/gettext/Special-cases.html#Special-cases
  Result := TranslatedUnicodeString(szMsgId);
end;

procedure TGnuGettextInstance.pgettext_fixup(const szLookup,szMsgId: MsgIdString; var szTranslation: MsgIdString);
begin
  if szTranslation = szLookup then
    szTranslation := szMsgId;
end;

function TGnuGettextInstance.pgettext(const szMsgCtxt,szMsgId: MsgIdString): TranslatedUnicodeString;
var
  lookup: MsgIdString;
begin
  lookup := szMsgCtxt + GETTEXT_CONTEXT_GLUE + szMsgId;
  Result := gettext(lookup);
  pgettext_fixup(lookup, szMsgId, Result);
end;

function TGnuGettextInstance.pdgettext(const szDomain: DomainString; const szMsgCtxt,szMsgId: MsgIdString): TranslatedUnicodeString;
var
  lookup: MsgIdString;
begin
  lookup := szMsgCtxt + GETTEXT_CONTEXT_GLUE + szMsgId;
  Result := dgettext(szDomain, lookup);
  pgettext_fixup(lookup, szMsgId, Result);
end;

function TGnuGettextInstance.pngettext(const szMsgCtxt,singular,plural: MsgIdString; Number:longint): TranslatedUnicodeString;
var
  lookup: MsgIdString;
begin
  lookup := szMsgCtxt + GETTEXT_CONTEXT_GLUE + singular;
  Result := ngettext(lookup, plural, Number);
  pgettext_fixup(lookup, singular, Result);
end;

function TGnuGettextInstance.pdngettext(const szDomain: DomainString; const szMsgCtxt,singular,plural: MsgIdString; Number:longint): TranslatedUnicodeString;
var
  lookup: MsgIdString;
begin
  lookup := szMsgCtxt + GETTEXT_CONTEXT_GLUE + singular;
  Result := dngettext(szDomain, lookup, plural, Number);
  pgettext_fixup(lookup, singular, Result);
end;

procedure TGnuGettextInstance.textdomain(const szDomain: DomainString);
begin
  {$ifdef DXGETTEXTDEBUG}
  DebugWriteln ('Changed text domain to "'+szDomain+'"');
  {$endif}
  curmsgdomain := szDomain;
  WhenNewDomain (szDomain);
end;

function TGnuGettextInstance.TP_CreateRetranslator : TExecutable;
var
  ttpr:TTP_Retranslator;
begin
  ttpr:=TTP_Retranslator.Create;
  ttpr.Instance:=self;
  TP_Retranslator:=ttpr;
  Result:=ttpr;
  {$ifdef DXGETTEXTDEBUG}
  DebugWriteln ('A retranslator was created.');
  {$endif}
end;

procedure TGnuGettextInstance.TP_GlobalHandleClass(HClass: TClass;
  Handler: TTranslator);
var
  cm:TClassMode;
  i:integer;
begin
  for i:=0 to TP_GlobalClassHandling.Count-1 do begin
    cm:=TObject(TP_GlobalClassHandling.Items[i]) as TClassMode;
    if cm.HClass=HClass then
      raise EGGProgrammingError.Create ('You cannot set a handler for a class that has already been assigned otherwise.');
    if HClass.InheritsFrom(cm.HClass) then begin
      // This is the place to insert this class
      cm:=TClassMode.Create;
      cm.HClass:=HClass;
      cm.SpecialHandler:=Handler;
      TP_GlobalClassHandling.Insert(i,cm);
      {$ifdef DXGETTEXTDEBUG}
      DebugWriteln ('A handler was set for class '+HClass.ClassName+'.');
      {$endif}
      exit;
    end;
  end;
  cm:=TClassMode.Create;
  cm.HClass:=HClass;
  cm.SpecialHandler:=Handler;
  TP_GlobalClassHandling.Add(cm);
  {$ifdef DXGETTEXTDEBUG}
  DebugWriteln ('A handler was set for class '+HClass.ClassName+'.');
  {$endif}
end;

function TGnuGettextInstance.TP_TryGlobalIgnoreClass (IgnClass:TClass): boolean;
var
  cm:TClassMode;
  i:integer;
begin
  Result := false;
  for i:=0 to TP_GlobalClassHandling.Count-1 do begin
    cm:=TObject(TP_GlobalClassHandling.Items[i]) as TClassMode;
    if cm.HClass=IgnClass then
      exit; // class already in ignore list
    if IgnClass.InheritsFrom(cm.HClass) then begin
      // This is the place to insert this class
      cm:=TClassMode.Create;
      cm.HClass:=IgnClass;
      TP_GlobalClassHandling.Insert(i,cm);
      Result := true;
      {$ifdef DXGETTEXTDEBUG}
      DebugWriteln ('Globally, class '+IgnClass.ClassName+' is being ignored.');
      {$endif}
      exit;
    end;
  end;
  cm:=TClassMode.Create;
  cm.HClass:=IgnClass;
  TP_GlobalClassHandling.Add(cm);
  Result := true;
  {$ifdef DXGETTEXTDEBUG}
  DebugWriteln ('Globally, class '+IgnClass.ClassName+' is being ignored.');
  {$endif}
end;

procedure TGnuGettextInstance.TP_GlobalIgnoreClass(IgnClass: TClass);
begin
  if not TP_TryGlobalIgnoreClass(IgnClass) then
    raise EGGProgrammingError.Create ('You cannot add a class to the ignore list that is already on that list: '+IgnClass.ClassName+'. You should keep all TP_Global functions in one place in your source code.');
end;

procedure TGnuGettextInstance.TP_GlobalIgnoreClassProperty(
  IgnClass: TClass; propertyname: ComponentNameString);
var
  cm:TClassMode;
  i,idx:integer;
begin
  propertyname:=uppercase(propertyname);
  for i:=0 to TP_GlobalClassHandling.Count-1 do begin
    cm:=TObject(TP_GlobalClassHandling.Items[i]) as TClassMode;
    if cm.HClass=IgnClass then begin
      if Assigned(cm.SpecialHandler) then
        raise EGGProgrammingError.Create ('You cannot ignore a class property for a class that has a handler set.');
      if not cm.PropertiesToIgnore.Find(propertyname,idx) then
        cm.PropertiesToIgnore.Add(propertyname);
      {$ifdef DXGETTEXTDEBUG}
      DebugWriteln ('Globally, the '+propertyname+' property of class '+IgnClass.ClassName+' is being ignored.');
      {$endif}
      exit;
    end;
    if IgnClass.InheritsFrom(cm.HClass) then begin
      // This is the place to insert this class
      cm:=TClassMode.Create;
      cm.HClass:=IgnClass;
      cm.PropertiesToIgnore.Add(propertyname);
      TP_GlobalClassHandling.Insert(i,cm);
      {$ifdef DXGETTEXTDEBUG}
      DebugWriteln ('Globally, the '+propertyname+' property of class '+IgnClass.ClassName+' is being ignored.');
      {$endif}
      exit;
    end;
  end;
  cm:=TClassMode.Create;
  cm.HClass:=IgnClass;
  cm.PropertiesToIgnore.Add(propertyname);
  TP_GlobalClassHandling.Add(cm);
  {$ifdef DXGETTEXTDEBUG}
  DebugWriteln ('Globally, the '+propertyname+' property of class '+IgnClass.ClassName+' is being ignored.');
  {$endif}
end;

procedure TGnuGettextInstance.TP_Ignore(AnObject: TObject;
  const name: ComponentNameString);
begin
  TP_IgnoreList.Add(uppercase(name));
  {$ifdef DXGETTEXTDEBUG}
  DebugWriteln ('On object with class name '+AnObject.ClassName+', ignore is set on '+name);
  {$endif}
end;

procedure TGnuGettextInstance.TranslateComponent(AnObject: TComponent;
  const TextDomain: DomainString);
var
  comp:TGnuGettextComponentMarker;
  outerRetranslator:TExecutable;
begin
  {$ifdef DXGETTEXTDEBUG}
  DebugWriteln ('======================================================================');
  DebugWriteln ('TranslateComponent() was called for a component with name '+AnObject.Name+'.');
  {$endif}
  comp:=AnObject.FindComponent('GNUgettextMarker') as TGnuGettextComponentMarker;
  if comp=nil then begin
    // Remembering the original values needs HookedObjects and KnownRetranslators, which
    // the finalization section of this unit frees.
    if HookedObjects=nil then
      raise EGGProgrammingError.Create ('TranslateComponent was called after gnugettext had been finalized.');
    comp:=TGnuGettextComponentMarker.Create (nil);
    comp.Name:='GNUgettextMarker';
    // Set if this is called while another TranslateComponent runs, e.g. by an OnChange handler
    // that creates and translates a form. The other one must go on remembering into its own
    // retranslator afterwards.
    outerRetranslator:=TP_Retranslator;
    comp.Retranslator:=TP_CreateRetranslator;
    // A property setter may free AnObject while it is being translated, e.g. through an
    // OnChange handler.
    comp.Translating:=AnObject;
    AnObject.FreeNotification(comp);
    try
      TranslateProperties (AnObject, TextDomain);
    except
      TP_Retranslator:=outerRetranslator;
      // Do not leave a marker behind that is in no component and still watches AnObject.
      if not TTP_Retranslator(comp.Retranslator).componentFreed then
        AnObject.RemoveFreeNotification(comp);
      comp.Free;
      raise;
    end;
    TP_Retranslator:=outerRetranslator;
    if TTP_Retranslator(comp.Retranslator).componentFreed then begin
      // AnObject has been freed, so there is nothing to retranslate, and nothing to insert
      // comp into.
      comp.Free;
      Exit;
    end;
    comp.Translating:=nil;
    AnObject.RemoveFreeNotification(comp);
    AnObject.InsertComponent(comp);
    {$ifdef DXGETTEXTDEBUG}
    DebugWriteln ('This is the first time, that this component has been translated. A retranslator component has been created for this component.');
    {$endif}
  end else begin
    {$ifdef DXGETTEXTDEBUG}
    DebugWriteln ('This is not the first time, that this component has been translated.');
    {$endif}
    if comp.LastLanguage<>curlang then begin
      {$ifdef DXGETTEXTDEBUG}
      DebugWriteln ('ERROR: TranslateComponent() was called twice with different languages. This indicates an attempt to switch language at runtime, but by using TranslateComponent every time. This API has changed - please use RetranslateComponent() instead.');
      {$endif}
      {$ifdef mswindows}
      MessageBox (0,'This application tried to switch the language, but in an incorrect way. The programmer needs to replace a call to TranslateComponent with a call to RetranslateComponent(). The programmer should see the changelog of gnugettext.pas for more information.','Error',MB_OK);
      {$else}
      writeln (stderr,'This application tried to switch the language, but in an incorrect way. The programmer needs to replace a call to TranslateComponent with a call to RetranslateComponent(). The programmer should see the changelog of gnugettext.pas for more information.');
      {$endif}
    end else begin
      {$ifdef DXGETTEXTDEBUG}
      DebugWriteln ('ERROR: TranslateComponent has been called twice, but with the same language chosen. This is a mistake, but in order to prevent that the application breaks, no exception is raised.');
      {$endif}
    end;
  end;
  comp.LastLanguage:=curlang;
  {$ifdef DXGETTEXTDEBUG}
  DebugWriteln ('======================================================================');
  {$endif}
end;

function PropertyError(const ClassName,PropName,Reason:string):EGGComponentError;
begin
  Result:=EGGComponentError.Create ('Property cannot be translated.'+sLineBreak+
    'Add TP_GlobalIgnoreClassProperty('+ClassName+','''+PropName+''') to your source code or use'+sLineBreak+
    'TP_Ignore (self,''.'+PropName+''') to prevent this message.'+sLineBreak+
    'Reason: '+Reason);
end;

// Returns the value of a string property.
function GetStringProperty(AnObject:TObject; PropInfo:PPropInfo):TranslatedUnicodeString;
var
  Propname:ComponentNameString;
begin
  PropName:=string(PropInfo^.Name);
  case PropInfo^.PropType^.Kind of
    tkString, tkLString :
      Result := GetStrProp(AnObject, PropName);
    tkWString :
      Result := doGetWideStrProp(AnObject, Propname);
    {$IFDEF UNICODE}
    tkUString :
      Result := doGetUnicodeStrProp(AnObject, Propname);
    {$ENDIF}
  else
    raise Exception.Create ('Internal error: Illegal property type. This problem needs to be solved by a programmer, try to find a workaround.');
  end;
end;

function TGnuGettextInstance.TranslatePropertyValue(const Value:TranslatedUnicodeString;
  const TextDomain:DomainString):TranslatedUnicodeString;
begin
  if textdomain = '' then
    Result := ComponentGettext(Value, Self)
  else
    Result := dgettext(textdomain,Value);
end;

function TGnuGettextInstance.TranslateProperty (AnObject:TObject; PropInfo:PPropInfo; TodoList:TStrings; const TextDomain:DomainString;
  var OldValue,NewValue:TranslatedUnicodeString):Boolean;
var
  ws: TranslatedUnicodeString;
  old: TranslatedUnicodeString;
  compmarker:TComponent;
  obj:TObject;
  Propname:ComponentNameString;
begin
  Result:=False;
  PropName:=string(PropInfo^.Name);
  try
    // Translate certain types of properties
    case PropInfo^.PropType^.Kind of
      {$IFDEF UNICODE}
      // All dfm files returning tkUString
      tkString, tkLString, tkWString, tkUString:
      {$ELSE}
      tkString, tkLString, tkWString:
      {$ENDIF}
        begin
          {$ifdef DXGETTEXTDEBUG}
          DebugWriteln ('Translating '+AnObject.ClassName+'.'+PropName);
          {$endif}
          old := GetStringProperty(AnObject, PropInfo);
          {$ifdef DXGETTEXTDEBUG}
          if old='' then
            DebugWriteln ('(Empty, not translated)')
          else
            DebugWriteln ('Old value: "'+old+'"');
          {$endif}
          if (old <> '') and (IsWriteProp(PropInfo)) then begin
            if TP_Retranslator<>nil then
              (TP_Retranslator as TTP_Retranslator).Remember(AnObject, PropName, old);
            ws := TranslatePropertyValue(old, TextDomain);
            if ws <> old then begin
              OldValue:=old;
              NewValue:=ws;
              Result:=True;
            end;
          end;
        end { case item };
      tkClass:
        begin
          obj:=GetObjectProp(AnObject, PropName);
          if obj<>nil then begin
            if obj is TComponent then begin
              compmarker := TComponent(obj).FindComponent('GNUgettextMarker');
              if Assigned(compmarker) then
                exit;
            end;
            TodoList.AddObject ('',obj);
          end;
        end { case item };
      end { case };
  except
    on E:Exception do
      raise PropertyError(HookedObjects.OriginalClass(AnObject).ClassName, PropName, E.Message);
  end;
end;

function ObjectHasAssignedAction(AnObject: TObject; PropList: PPropList; Count: Integer; var ActionProperty: TObject): Boolean;
var
  I: Integer;
  PropInfo: PPropInfo;
  Obj: TObject;
begin
  Result := False;
  I := 0;
  while not Result and (I < Count) do
  begin
    PropInfo := PropList[I];
    if (PropInfo^.PropType^.Kind = tkClass) then
    begin
      Obj := GetObjectProp(AnObject, string(PropInfo.Name));
      Result := Obj is TBasicAction;
      if Result then
        ActionProperty := Obj;
    end;

    Inc(I);
  end;
end;

function TGnuGettextInstance.ClassIsIgnored(AClass:TClass): Boolean;
var
  cm:TClassMode;
  i:integer;
begin
  for i:=0 to TP_GlobalClassHandling.Count-1 do begin
    cm:=TObject(TP_GlobalClassHandling.Items[i]) as TClassMode;
    if AClass.InheritsFrom(cm.HClass) and (cm.PropertiesToIgnore.Count = 0) then
    begin
      Result := True;
      exit;
    end;
  end;
  for i:=0 to TP_ClassHandling.Count-1 do begin
    cm:=TObject(TP_ClassHandling.Items[i]) as TClassMode;
    if AClass.InheritsFrom(cm.HClass) then
    begin
      Result := True;
      exit;
    end;
  end;
  Result := False;
end;

procedure TGnuGettextInstance.TranslateProperties(AnObject: TObject; textdomain:DomainString='');
var
  TodoList:TStringList; // List of Name/TObject's that is to be processed
  DoneList:TStringList; // List of hex codes representing pointers to objects that have been done
  i, j, Count: integer;
  PropList: PPropList;
  UPropName: ComponentNameString;
  PropInfo: PPropInfo;
  compmarker,
  comp:TComponent;
  cm,
  currentcm:TClassMode; // currentcm is nil or contains special information about how to handle the current object
  ObjectPropertyIgnoreList:TStringList;
  objid:string;
  Name:ComponentNameString;
  ActionProperty:TObject;
  OldValue,NewValue,CurValue:TranslatedUnicodeString;
  // What the walk has found to change. The walk only reads; the setters, which may free
  // objects that are still to do (e.g. a sibling, as TRadioGroup.Items.Text recreates its
  // buttons, or the component itself), and the special handlers run when it has finished.
  changes:TTP_PendingChanges;
  item:TTP_PendingItem;
  objClassName:string;
  // the lines of a TStrings, and whether they could be read
  stringsText:string;
  stringsCount:integer;
  stringsReadable:boolean;
  {$IFDEF dx_has_WideStrings}
  wideText:WideString;
  {$ENDIF dx_has_WideStrings}
  // The TStrings properties of sorted list boxes and combo boxes (IsSortedControl), found when
  // the walk reads the properties of their owner, before it gets to the TStrings. The walk
  // frees nothing, so the addresses stay valid.
  SortedStrings:TList;
  ownerSorted,controlSorted:Boolean;
  obj:TObject;
begin
  {$ifdef DXGETTEXTDEBUG}
  DebugWriteln ('----------------------------------------------------------------------');
  DebugWriteln ('TranslateProperties() was called for an object of class '+AnObject.ClassName+' with domain "'+textdomain+'".');
  {$endif}

  // The changes hook their objects, which needs HookedObjects and KnownRetranslators, which the
  // finalization section of this unit frees.
  if HookedObjects=nil then
    raise EGGProgrammingError.Create ('TranslateProperties was called after gnugettext had been finalized.');
  if TP_Retranslator<>nil then
    if textdomain = '' then
      (TP_Retranslator as TTP_Retranslator).TextDomain:=curmsgdomain
    else
      (TP_Retranslator as TTP_Retranslator).TextDomain:=textdomain;
  changes:=nil;
  SortedStrings:=TList.Create;
  {$ifdef FPC}
  DoneList:=TCSStringList.Create;
  TodoList:=TCSStringList.Create;
  ObjectPropertyIgnoreList:=TCSStringList.Create;
  {$else}
  DoneList:=TStringList.Create;
  TodoList:=TStringList.Create;
  ObjectPropertyIgnoreList:=TStringList.Create;
  {$endif}
  try
    changes:=TTP_PendingChanges.Create;
    TodoList.AddObject('', AnObject);
    DoneList.Sorted:=True;
    ObjectPropertyIgnoreList.Sorted:=True;
    ObjectPropertyIgnoreList.Duplicates:=dupIgnore;
    ObjectPropertyIgnoreList.CaseSensitive:=False;
    DoneList.Duplicates:=dupError;
    DoneList.CaseSensitive:=True;

    while TodoList.Count<>0 do begin
      AnObject:=TodoList.Objects[0];
      Name:=TodoList.Strings[0];
      TodoList.Delete(0);
      if (AnObject<>nil) and (AnObject is TPersistent) then begin
        // Make sure each object is only translated once
        Assert (sizeof({$IFDEF CPUx64}NativeInt{$ELSE}Integer{$ENDIF CPUx64})=sizeof(TObject));
        objid:=IntToHex({$IFDEF CPUx64}NativeInt{$ELSE}Integer{$ENDIF CPUx64}(AnObject),8);
        if DoneList.Find(objid,i) then begin
          continue;
        end else begin
          DoneList.Add(objid);
        end;

        ObjectPropertyIgnoreList.Clear;

        // Find out if there is special handling of this object
        currentcm:=nil;
        // First check the local handling instructions
        for j:=0 to TP_ClassHandling.Count-1 do begin
          cm:=TObject(TP_ClassHandling.Items[j]) as TClassMode;
          if AnObject.InheritsFrom(cm.HClass) then begin
            if cm.PropertiesToIgnore.Count<>0 then begin
              ObjectPropertyIgnoreList.AddStrings(cm.PropertiesToIgnore);
            end else begin
              // Ignore the entire class
              currentcm:=cm;
              break;
            end;
          end;
        end;
        // Then check the global handling instructions
        if currentcm=nil then
        for j:=0 to TP_GlobalClassHandling.Count-1 do begin
          cm:=TObject(TP_GlobalClassHandling.Items[j]) as TClassMode;
          if AnObject.InheritsFrom(cm.HClass) then begin
            if cm.PropertiesToIgnore.Count<>0 then begin
              ObjectPropertyIgnoreList.AddStrings(cm.PropertiesToIgnore);
            end else begin
              // Ignore the entire class
              currentcm:=cm;
              break;
            end;
          end;
        end;
        if currentcm<>nil then begin
          ObjectPropertyIgnoreList.Clear;
          // Ignore or use special handler
          if Assigned(currentcm.SpecialHandler) then begin
            changes.AddChange(AnObject, pkHandler, '', '', '', currentcm.SpecialHandler);
            {$ifdef DXGETTEXTDEBUG}
            DebugWriteln ('Special handler will be activated for '+AnObject.ClassName);
            {$endif}
          end else begin
            {$ifdef DXGETTEXTDEBUG}
            DebugWriteln ('Ignoring object '+AnObject.ClassName);
            {$endif}
          end;
          continue;
        end;

        Count := GetPropList(AnObject, PropList);
        try
          if ObjectHasAssignedAction(AnObject, PropList, Count, ActionProperty) and not ClassIsIgnored(ActionProperty.ClassType) then
            Continue;

          ownerSorted:=IsSortedControl(AnObject);
          for j := 0 to Count - 1 do begin
            PropInfo := PropList[j];
            {$IFDEF UNICODE}
            if not (PropInfo^.PropType^.Kind in [tkString, tkLString, tkWString, tkClass, tkUString]) then
            {$ELSE}
            if not (PropInfo^.PropType^.Kind in [tkString, tkLString, tkWString, tkClass]) then
            {$ENDIF}
              continue;
            if ownerSorted and (PropInfo^.PropType^.Kind=tkClass) then begin
              obj:=GetObjectProp(AnObject, string(PropInfo^.Name));
              if obj is TStrings then
                SortedStrings.Add(obj);
            end;
            UPropName:=uppercase(string(PropInfo^.Name));
            // Ignore properties that are meant to be ignored
            if ((currentcm=nil) or (not currentcm.PropertiesToIgnore.Find(UPropName,i))) and
               (not TP_IgnoreList.Find(Name+'.'+UPropName,i)) and
               (not ObjectPropertyIgnoreList.Find(UPropName,i)) then begin
              if TranslateProperty (AnObject,PropInfo,TodoList,TextDomain,OldValue,NewValue) then
                changes.AddChange(AnObject, pkProperty, string(PropInfo^.Name), OldValue, NewValue, nil);
            end;  // if
          end;  // for
        finally
          if Count<>0 then
            FreeMem (PropList);
        end;
        {$IFDEF dx_has_WideStrings}
        if AnObject is TWideStrings then begin
          // as for TStrings below
          wideText:='';
          stringsCount:=0;
          stringsReadable:=False;
          try
            wideText:=(AnObject as TWideStrings).Text;
            stringsCount:=(AnObject as TWideStrings).Count;
            stringsReadable:=True;
          except
            on EInvalidOperation do begin
              {$ifdef DXGETTEXTDEBUG}
              DebugWriteln ('The lines of a '+AnObject.ClassName+
                ' could not be read and are not translated.');
              {$endif}
            end;
          end;
          if stringsReadable then begin
            if (wideText<>'') and (TP_Retranslator<>nil) then
              (TP_Retranslator as TTP_Retranslator).Remember(AnObject, 'Text', wideText);
            if stringsCount>0 then
              changes.AddChange(AnObject, pkWideStrings, '', '', '', nil);
          end;
        end;
        {$ENDIF dx_has_WideStrings}
        if AnObject is TStrings then begin
          // The lines of a VCL list box, combo box or memo are read from its window, which is
          // created for that. A control without a parent window cannot have one, e.g. the combo
          // box of TOpenTextFileDialog, which is on a panel without a parent until the dialog is
          // shown: the VCL raises EInvalidOperation, and such a list is left as it is. It is not
          // translated later either, so a control whose lines are to be translated (e.g. a memo
          // created at runtime) must have a parent window before TranslateComponent.
          stringsText:='';
          stringsCount:=0;
          stringsReadable:=False;
          try
            stringsText:=(AnObject as TStrings).Text;
            stringsCount:=(AnObject as TStrings).Count;
            stringsReadable:=True;
          except
            on EInvalidOperation do begin
              {$ifdef DXGETTEXTDEBUG}
              DebugWriteln ('The lines of a '+AnObject.ClassName+
                ' could not be read and are not translated.');
              {$endif}
            end;
          end;
          if stringsReadable then begin
            controlSorted:=SortedStrings.IndexOf(AnObject)>=0;
            if (stringsText<>'') and (TP_Retranslator<>nil) then
              (TP_Retranslator as TTP_Retranslator).Remember(AnObject, 'Text', stringsText,
                controlSorted);
            if stringsCount>0 then
              changes.AddChange(AnObject, pkStrings, '', '', '', nil, controlSorted);
          end;
        end;
        // Check for TCollection
        if AnObject is TCollection then begin
          for i := 0 to (AnObject as TCollection).Count - 1 do begin
            // Only add the object if it's not totally ignored already
            if not Assigned(currentcm) or not AnObject.InheritsFrom(currentcm.HClass) then
              TodoList.AddObject('',(AnObject as TCollection).Items[i]);
          end;
        end;
        if AnObject is TComponent then begin
          for i := 0 to TComponent(AnObject).ComponentCount - 1 do begin
            comp:=TComponent(AnObject).Components[i];
            if (not TP_IgnoreList.Find(uppercase(comp.Name),j)) then begin
              // Only add the object if it's not totally ignored or translated already
              if not Assigned(currentcm) or not AnObject.InheritsFrom(currentcm.HClass) then begin
                compmarker := comp.FindComponent('GNUgettextMarker');
                if not Assigned(compmarker) then
                  TodoList.AddObject(uppercase(comp.Name),comp);
              end;
            end;
          end;
        end;
      end { if AnObject<>nil };
    end { while todolist.count<>0 };

    // Make the changes, in the order in which the walk has found them. The list keeps its
    // length; the items of objects that a setter has freed are released (obj is nil). This
    // includes all objects of the component that TranslateComponent translates, if a setter
    // frees it.
    for i:=0 to changes.list.Count-1 do begin
      item:=TTP_PendingItem(changes.list.List[i]);
      if item.obj=nil then
        Continue;
      case item.Kind of
        pkProperty:
          begin
            // The setter may free the object, so take its class name for the message first.
            objClassName:=HookedObjects.OriginalClass(item.obj).ClassName;
            PropInfo:=GetPropInfo(item.obj, item.Propname);
            if PropInfo<>nil then begin
              try
                // An earlier setter may have changed the value (e.g. of a control it keeps in
                // step). Translate what it has set then, as the walk would have done if it had
                // read the value afterwards.
                CurValue:=GetStringProperty(item.obj, PropInfo);
                if CurValue=item.OldValue then
                  NewValue:=item.NewValue
                else if CurValue='' then
                  NewValue:=CurValue
                else
                  NewValue:=TranslatePropertyValue(CurValue, TextDomain);
                if NewValue<>CurValue then
                  SetWideStrProp(item.obj, PropInfo, NewValue);
              except
                on E:Exception do
                  raise PropertyError(objClassName, item.Propname, E.Message);
              end;
            end else begin
              {$ifdef DXGETTEXTDEBUG}
              DebugWriteln ('ERROR: Property disappeared: '+item.Propname+' for object of type '+objClassName);
              {$endif}
            end;
          end;
        pkStrings:
          begin
            TranslateStrings (item.obj as TStrings,TextDomain,item.ControlSorted);
            if (item.obj<>nil) and (TP_Retranslator<>nil) then
              (TP_Retranslator as TTP_Retranslator).StringsTranslated(item.obj as TStrings);
          end;
        {$IFDEF dx_has_WideStrings}
        pkWideStrings:
          TranslateWideStrings (item.obj as TWideStrings,TextDomain);
        {$ENDIF dx_has_WideStrings}
        pkHandler:
          begin
            // The handler is to see the object with its own class, as before, so unhook it
            // first if nothing else needs that. The item is released, since freeing the object
            // would not release it any more.
            AnObject:=item.obj;
            changes.Forget(AnObject);
            {$ifdef DXGETTEXTDEBUG}
            DebugWriteln ('Special handler activated for '+AnObject.ClassName);
            {$endif}
            item.Handler (AnObject);
          end;
      end;
    end;
  finally
    FreeAndNil (changes);
    FreeAndNil (todolist);
    FreeAndNil (ObjectPropertyIgnoreList);
    FreeAndNil (DoneList);
    FreeAndNil (SortedStrings);
    // also after an exception, so that the next call does not inherit them
    FreeTP_ClassHandlingItems;
    TP_IgnoreList.Clear;
  end;
  {$ifdef DXGETTEXTDEBUG}
  DebugWriteln ('----------------------------------------------------------------------');
  {$endif}
end;

procedure TGnuGettextInstance.UnregisterWhenNewLanguageListener(
  Listener: IGnuGettextInstanceWhenNewLanguageListener);
begin
  fWhenNewLanguageListeners.Remove(Listener);
end;

procedure TGnuGettextInstance.UseLanguage(LocaleName: LanguageString);
var
  i,p:integer;
  dom:TDomain;
  l2:string;
begin
  {$ifdef DXGETTEXTDEBUG}
  DebugWriteln('UseLanguage('''+LocaleName+'''); called');
  {$endif}

  if LocaleName='' then begin
    LocaleName:=GGGetEnvironmentVariable('LANG');
    {$ifdef DXGETTEXTDEBUG}
    DebugWriteln ('LANG env variable is '''+LocaleName+'''.');
    {$endif}
    {$ifdef MSWINDOWS}
    if LocaleName='' then begin
      LocaleName:=GetWindowsLanguage(LOCALE_USER_DEFAULT);
      {$ifdef DXGETTEXTDEBUG}
      DebugWriteln ('Found Windows language code to be '''+LocaleName+''' (the Regional format;'
        +' UseWindowsLanguageList uses the Windows language list instead).');
      {$endif}
    end;
    {$endif}
    p:=pos('.',LocaleName);
    if p<>0 then
      LocaleName:=LeftStr(LocaleName,p-1);
    {$ifdef DXGETTEXTDEBUG}
    DebugWriteln ('Language code that will be set is '''+LocaleName+'''.');
    {$endif}
  end;

  curlang := LocaleName;
  for i := 0 to domainlist.Count - 1 do
  begin
    dom := domainlist.Objects[ i] as TDomain;

    dom.UseMemoryMappedFiles := FUseMemoryMappedFiles;
    dom.SetLanguageCode( curlang);
  end;

  // The plural rule of the language. dngettext uses it only for a catalogue without a usable
  // Plural-Forms header (see ParsePluralForms); the header's rule comes first.
  l2:=lowercase(LeftStr(curlang,2));
  if (l2='en') or (l2='de') then curGetPluralForm:=GetPluralForm2EN else
  if (l2='hu') or (l2='ko') or (l2='zh') or (l2='ja') or (l2='tr') then curGetPluralForm:=GetPluralForm1 else
  if (l2='fr') or (l2='fa') or (lowercase(curlang)='pt_br') then curGetPluralForm:=GetPluralForm2FR else
  if (l2='lv') then curGetPluralForm:=GetPluralForm3LV else
  if (l2='ga') then curGetPluralForm:=GetPluralForm3GA else
  if (l2='lt') then curGetPluralForm:=GetPluralForm3LT else
  if (l2='ru') or (l2='uk') or (l2='hr') then curGetPluralForm:=GetPluralForm3RU else
  if (l2='cs') or (l2='sk') then curGetPluralForm:=GetPluralForm3SK else
  if (l2='pl') then curGetPluralForm:=GetPluralForm3PL else
  if (l2='sl') then curGetPluralForm:=GetPluralForm4SL else begin
    curGetPluralForm:=GetPluralForm2EN;
    {$ifdef DXGETTEXTDEBUG}
    DebugWriteln ('Plural form for the language was not found. English plurality system assumed.');
    {$endif}
  end;

  WhenNewLanguage (curlang);

  {$ifdef DXGETTEXTDEBUG}
  DebugWriteln('');
  {$endif}
end;

procedure TGnuGettextInstance.UseWindowsLanguageList(const SourceLanguage: LanguageString);
{$ifdef MSWINDOWS}
var
  candidates: TStringList;
  dom: TDomain;
  chosen, code: LanguageString;
  i: Integer;
{$endif}
begin
  {$ifdef MSWINDOWS}
  if GGGetEnvironmentVariable('LANG')<>'' then begin
    {$ifdef DXGETTEXTDEBUG}
    DebugWriteln('UseWindowsLanguageList: the LANG environment variable is set and wins.');
    {$endif}
    UseLanguage('');
    Exit;
  end;
  candidates:=TStringList.Create;
  try
    if GetWindowsLanguageList(candidates) and (candidates.Count>0) then begin
      for i:=0 to candidates.Count-1 do
        candidates[i]:=LanguageTagToCode(candidates[i]);
      {$ifdef DXGETTEXTDEBUG}
      DebugWriteln('UseWindowsLanguageList: Windows language list: '+candidates.CommaText);
      {$endif}
    end else begin
      candidates.Clear;
      code:=GetWindowsDisplayLanguage;
      if code<>'' then
        candidates.Add(code);
      candidates.Add(GetWindowsLanguage(LOCALE_USER_DEFAULT));
      {$ifdef DXGETTEXTDEBUG}
      DebugWriteln('UseWindowsLanguageList: no Windows language list, display language and'
        +' Regional format: '+candidates.CommaText);
      {$endif}
    end;
    dom:=getdomain(curmsgdomain,DefaultDomainDirectory,CurLang);
    {$ifdef DXGETTEXTDEBUG}
    DebugWriteln('UseWindowsLanguageList: looking for translations of domain '+curmsgdomain
      +' in '+dom.Directory+', source language: '+SourceLanguage);
    {$endif}
    chosen:='';
    for i:=0 to candidates.Count-1 do begin
      chosen:=FindTranslationFor(candidates[i], SourceLanguage, dom.HasTranslation);
      if chosen<>'' then
        Break;
    end;
    if chosen='' then
      chosen:=candidates[0];
  finally
    candidates.Free;
  end;
  {$ifdef DXGETTEXTDEBUG}
  DebugWriteln('UseWindowsLanguageList: chose '''+chosen+'''.');
  {$endif}
  UseLanguage(chosen);
  {$else}
  UseLanguage('');
  {$endif}
end;

// Returns True if sl are the Lines of a VCL TMemo: their Text is the text of the memo, but their
// lines are the displayed ones if it wraps. Checked by the class name, since this unit does not
// use the VCL, and of the original class, since sl may be hooked.
function IsMemoStrings(sl:TStrings):Boolean;
begin
  if HookedObjects<>nil then
    Result:=HookedObjects.OriginalClass(sl).ClassNameIs('TMemoStrings')
  else
    Result:=sl.ClassNameIs('TMemoStrings');
end;

// Returns NewText, the Text of a TStringList, which ends with a line break, without that line
// break if CurText, the current text of the strings it is to be assigned to, does not end with
// one: a memo would show it as an empty line.
function KeepTextEnding(const NewText, CurText: string): string;
begin
  Result:=NewText;
  if (Copy(CurText, Length(CurText)-Length(sLineBreak)+1, Length(sLineBreak))<>sLineBreak) and
     (Copy(Result, Length(Result)-Length(sLineBreak)+1, Length(sLineBreak))=sLineBreak) then
    SetLength(Result, Length(Result)-Length(sLineBreak));
end;

procedure TGnuGettextInstance.TranslateStrings(sl: TStrings;const TextDomain:DomainString;
  ControlSorted:Boolean);
var
  line: string;
  i: integer;
  tempSL: TStringList;
  {$ifdef dx_StringList_has_OwnsObjects}
  slAsTStringList: TStringList;
  originalOwnsObjects: Boolean;
  {$endif dx_StringList_has_OwnsObjects}
  slWatch: TFreeWatch; // setting a line may free sl
  wrapped: Boolean;
  origText, untranslated: string;
begin
  if sl.Count > 0 then begin
    {$ifdef dx_StringList_has_OwnsObjects}
    // From D2009 onward, the TStringList class has an OwnsObjects property, just like
    // TObjectList has. This means that if we call Clear on the given
    // list in the sl parameter, we could destroy the objects it contains.
    // To avoid this we must disable OwnsObjects while we replace the strings, but
    // only if sl is a TStringList instance and if using Delphi 2009 or later.
    originalOwnsObjects := False; // avoid warning
    if sl is TStringList then
      slAsTStringList := TStringList(sl)
    else
      slAsTStringList := nil;
    {$endif dx_StringList_has_OwnsObjects}

    sl.BeginUpdate;
    try
      WatchFree(slWatch, sl);
      tempSL:=TStringList.Create;
      try
        // A word-wrapped TMemo returns its lines as they are displayed, so a line that is wider
        // than the memo comes in pieces, which the translation does not know: it has the lines
        // of the .dfm, which are those of Text. If its Text has fewer lines than the memo
        // displays, translate the lines of Text and assign it as a whole (a memo has no
        // .Objects[] to keep).
        wrapped:=False;
        if IsMemoStrings(sl) then begin
          origText:=sl.Text;
          tempSL.Text:=origText;
          wrapped:=tempSL.Count<sl.Count;
          if wrapped then
            untranslated:=tempSL.Text;
        end;
        if not wrapped then begin
          // don't use Assign here as it will propagate the Sorted property (among others)
          // in versions of Delphi from Delphi XE onward
          tempSL.Clear;
          tempSL.AddStrings(sl);
        end;

        for i:=0 to tempSL.Count-1 do begin
          line:=tempSL.Strings[i];
          if line<>'' then
            if (TextDomain = '') or (TextDomain = DefaultTextDomain) then
              tempSL.Strings[i]:=ComponentGettext(line, Self)
            else
              tempSL.Strings[i]:=dgettext(TextDomain,line);
        end;

        if wrapped then begin
          if tempSL.Text<>untranslated then
            sl.Text:=KeepTextEnding(tempSL.Text, origText);
        end else
        //DH Fix 2013-09-19: Only refill sl if changed
        // Replace the lines one by one, so that they keep everything but their text, or, where
        // ReplaceLines finds that unsafe, all of them, with the .Objects[] that tempSL has
        // copied from them.
        if (sl.Text<>tempSL.Text) and not ReplaceLines(sl, tempSL, ControlSorted, slWatch) then
        begin
          {$ifdef dx_StringList_has_OwnsObjects}
          if Assigned(slAsTStringList) then begin
            originalOwnsObjects := slAsTStringList.OwnsObjects;
            slAsTStringList.OwnsObjects := False;
          end;
          {$endif dx_StringList_has_OwnsObjects}
          try
            // TStringList doesn't release the objects in PutObject, so we use this to get
            // sl.Clear to not destroy the objects in classes that inherit from TStringList
            // but do a ClearObject in Clear. This has nothing to do with OwnsObjects, so it
            // is done with every Delphi version.
            //
            // todo: Check whether this should be
            //   if sl is TStringList then
            // instead.
            if (sl is TStringList) and (sl.ClassType <> TStringList) then
              for I := 0 to sl.Count - 1 do
                sl.Objects[I] := nil;

            // same here, we don't use assign because we don't want to modify the properties of the orignal string list
            sl.Clear;
            if not slWatch.freed then
              sl.AddStrings(tempSL);
          finally
            {$ifdef dx_StringList_has_OwnsObjects}
            if Assigned(slAsTStringList) and not slWatch.freed then
              slAsTStringList.OwnsObjects := originalOwnsObjects;
            {$endif dx_StringList_has_OwnsObjects}
          end;
        end;
      finally
        FreeAndNil (tempSL);
      end;
    finally
      UnwatchFree(slWatch);
      if not slWatch.freed then
        sl.EndUpdate;
    end;
  end;
end;

{$IFDEF dx_has_WideStrings}
procedure TGnuGettextInstance.TranslateWideStrings(sl: TWideStrings;
  const TextDomain: DomainString);
var
  line: string;
  i: integer;
  tempSL:TWideStringList;
  {$ifdef dx_StringList_has_OwnsObjects}
  slAsTWideStringList:TWideStringList;
  originalOwnsObjects: Boolean;
  {$endif dx_StringList_has_OwnsObjects}
  slWatch: TFreeWatch; // setting a line may free sl
begin
  if sl.Count > 0 then begin
    {$ifdef dx_StringList_has_OwnsObjects}
    // From D2009 onward, the TWideStringList class has an OwnsObjects property, just like
    // TObjectList has. This means that if we call Clear on the given
    // list in the sl parameter, we could destroy the objects it contains.
    // To avoid this we must disable OwnsObjects while we replace the strings, but
    // only if sl is a TWideStringList instance and if using Delphi 2009 or later.
    originalOwnsObjects := False; // avoid warning
    if sl is TWideStringList then
      slAsTWideStringList := TWideStringList(sl)
    else
      slAsTWideStringList := nil;
    {$endif dx_StringList_has_OwnsObjects}

    sl.BeginUpdate;
    try
      WatchFree(slWatch, sl);
      tempSL:=TWideStringList.Create;
      try
        // don't use Assign here as it will propagate the Sorted property (among others)
        // in versions of Delphi from Delphi XE ownard
        tempSL.AddStrings(sl);

        for i:=0 to tempSL.Count-1 do begin
          line:=tempSL.Strings[i];
          if line<>'' then
            if TextDomain = '' then
              tempSL.Strings[i]:=ComponentGettext(line, Self)
            else
              tempSL.Strings[i]:=dgettext(TextDomain,line);
        end;

        //DH Fix 2013-09-19: Only refill sl if changed
        if sl.Text<>tempSL.Text then
        begin
          {$ifdef dx_StringList_has_OwnsObjects}
          if Assigned(slAsTWideStringList) then begin
            originalOwnsObjects := slAsTWideStringList.OwnsObjects;
            slAsTWideStringList.OwnsObjects := False;
          end;
          {$endif dx_StringList_has_OwnsObjects}
          try
            {$ifdef dx_StringList_has_OwnsObjects}
            if Assigned(slAsTWideStringList) and slAsTWideStringList.Sorted then
            begin
              // TWideStringList doesn't release the objects in PutObject, so we use this to get
              // sl.Clear to not destroy the objects in classes that inherit from TWideStringList
              // but do a ClearObject in Clear.
              //
              // todo: Check whether this should be
              //   if sl is TWideStringList then
              // instead.
              if sl.ClassType <> TWideStringList then
                for I := 0 to sl.Count - 1 do
                  sl.Objects[I] := nil;

              // same here, we don't use assign because we don't want to modify the properties of the orignal string list
              sl.Clear;
              if not slWatch.freed then
                sl.AddStrings(tempSL);
            end
            else
            {$endif dx_StringList_has_OwnsObjects}
            begin
              for i := 0 to sl.Count - 1 do begin
                sl[i] := tempSL[i];
                if slWatch.freed then
                  Break;
              end;
            end;
          finally
            {$ifdef dx_StringList_has_OwnsObjects}
            if Assigned(slAsTWideStringList) and not slWatch.freed then
              slAsTWideStringList.OwnsObjects := originalOwnsObjects;
            {$endif dx_StringList_has_OwnsObjects}
          end;
        end;
      finally
        FreeAndNil (tempSL);
      end;
    finally
      UnwatchFree(slWatch);
      if not slWatch.freed then
        sl.EndUpdate;
    end;
  end;
end;
{$ENDIF dx_has_WideStrings}

function TGnuGettextInstance.GetTranslatorNameAndEmail: TranslatedUnicodeString;
begin
  Result:=GetTranslationProperty('LAST-TRANSLATOR');
end;

function TGnuGettextInstance.getUseMemoryMappedFiles: Boolean;
begin
  Result := FUseMemoryMappedFiles;
end;

function TGnuGettextInstance.GetTranslationProperty(
  const Propertyname: ComponentNameString): TranslatedUnicodeString;
begin
  Result:=getdomain(curmsgdomain,DefaultDomainDirectory,CurLang).GetTranslationProperty (Propertyname);
end;

function TGnuGettextInstance.dngettext(const szDomain: DomainString; const singular, plural: MsgIdString;
  Number: Integer): TranslatedUnicodeString;
var
  org:MsgIdString;
  trans:TranslatedUnicodeString;
  idx:integer;
  p:integer;
begin
  {$ifdef DXGETTEXTDEBUG}
  DebugWriteln ('dngettext translation (domain '+szDomain+', number is '+IntTostr(Number)+') of '+singular+'/'+plural);
  {$endif}
  org:=singular+#0+plural;
  trans:=dgettext(szDomain,org);
  if org=trans then begin
    {$ifdef DXGETTEXTDEBUG}
    DebugWriteln ('Translation was equal to english version. English plural forms assumed.');
    {$endif}
    idx:=GetPluralForm2EN(Number)
  end else if getdomain(szDomain,DefaultDomainDirectory,CurLang).GetPluralIndex(Number,idx)
  then begin
    {$ifdef DXGETTEXTDEBUG}
    DebugWriteln ('Plural form taken from the Plural-Forms header of the catalogue.');
    {$endif}
  end else
    // no usable Plural-Forms header: the rule of the language, from the table in UseLanguage
    idx:=curGetPluralForm(Number);
  {$ifdef DXGETTEXTDEBUG}
  DebugWriteln ('Index '+IntToStr(idx)+' will be used');
  {$endif}
  while true do begin
    p:=pos(#0,trans);
    if p=0 then begin
      {$ifdef DXGETTEXTDEBUG}
      DebugWriteln ('Last translation used: '+string(utf8encode(trans)));
      {$endif}
      Result:=trans;
      exit;
    end;
    if idx=0 then begin
      {$ifdef DXGETTEXTDEBUG}
      DebugWriteln ('Translation found: '+string(utf8encode(trans)));
      {$endif}
      Result:=LeftStr(trans,p-1);
      exit;
    end;
    delete (trans,1,p);
    dec (idx);
  end;
end;

function TGnuGettextInstance.dngettext_NoExtract(const szDomain: DomainString;
  const singular, plural: MsgIdString;
  Number: Integer): TranslatedUnicodeString;
begin
  // This one is very useful for translating text in variables.
  // This can sometimes be necessary, and by using this function,
  // the source code scanner will not trigger warnings.
  Result:=dngettext(szDomain,singular,plural,Number);
end;

{$ifndef UNICODE}
function TGnuGettextInstance.ngettext( const singular,
                                             plural: ansistring;
                                       const Number: Integer): TranslatedUnicodeString;
begin
  Result := ngettext( ansi2wideDTCP( singular),
                      ansi2wideDTCP( plural),
                      Number);
end;
{$endif}

function TGnuGettextInstance.ngettext( const singular,
                                             plural: MsgIdString;
                                       const Number: Integer): TranslatedUnicodeString;
begin
  if SearchAllDomains then
  begin
    Result := ngettext_AllDomains( singular,
                                   plural,
                                   Number);
  end
  else
  begin
    Result := dngettext( curmsgdomain,
                         singular,
                         plural,
                         Number);
  end;
end;

function TGnuGettextInstance.ngettext_AllDomains( const xSingular,
                                                        xPlural: MsgIdString;
                                                  const xNumber: Integer): TranslatedUnicodeString;
var
  i,
  lDomainDefaultIndex,
  lDomainCurrentIndex: integer;

  function isTranslated( const xResult,
                               xSingular,
                               xPlural: MsgIdString): Boolean;
  begin
    Result := not (xResult = '') and
              ( ( xResult <> xSingular) and
                ( xResult <> xPlural));
  end;
begin
  Result := '';

  lDomainDefaultIndex := -1;
  lDomainCurrentIndex := -1;

  if ( SearchAllDomainsOrder = sadoCurrentFirst) then
  begin
    Result := dngettext( curmsgdomain,
                         xSingular,
                         xPlural,
                         xNumber);
  end
  else if ( SearchAllDomainsOrder = sadoOtherCurrentDefault) then
  begin
    //*** find Default and current selected domain
    for i := 0 to domainlist.Count - 1 do
    begin
      if ( domainlist.Strings[ i] = curmsgdomain) then
      begin
        lDomainCurrentIndex := i;
      end
      else if ( domainlist.Strings[ i] = DefaultTextDomain) then
      begin
        lDomainDefaultIndex := i;
      end;

      if ( ( lDomainCurrentIndex <> -1) and
           ( lDomainDefaultIndex <> -1)) then
      begin
        break;
      end
    end;
  end;

  //*** try to translate with the other domains
  if not isTranslated( Result,
                       xSingular,
                       xPlural) then
  begin
    for i := 0 to domainlist.Count - 1 do
    begin
      if not ( ( i = lDomainCurrentIndex) or
               ( i = lDomainDefaultIndex)) then
      begin
        Result := dngettext( domainlist.Strings[ i],
                             xSingular,
                             xPlural,
                             xNumber);

        if isTranslated( Result,
                         xSingular,
                         xPlural) then
        begin
          break;
        end;
      end;
    end;
  end;

  if ( SearchAllDomainsOrder = sadoOtherCurrentDefault) then
  begin
    //*** Translate with current domain, even if it is not in domainlist yet:
    //*** textdomain does not add it there, only bindtextdomain and the first lookup do
    if not isTranslated( Result,
                         xSingular,
                         xPlural) then
    begin
      Result := dngettext( curmsgdomain,
                           xSingular,
                           xPlural,
                           xNumber);
    end;

    //*** Translate with default Domain
    if ( not isTranslated( Result,
                           xSingular,
                           xPlural) and
         ( curmsgdomain <> DefaultTextDomain)) then
    begin
      Result := dngettext( DefaultTextDomain,
                           xSingular,
                           xPlural,
                           xNumber);
    end;
  end;
end;

function TGnuGettextInstance.ngettext_NoExtract(const singular,
  plural: MsgIdString; Number: Integer): TranslatedUnicodeString;
begin
  // This one is very useful for translating text in variables.
  // This can sometimes be necessary, and by using this function,
  // the source code scanner will not trigger warnings.
  Result:=ngettext(singular,plural,Number);
end;

procedure TGnuGettextInstance.WhenNewDomain(const TextDomain: DomainString);
begin
  // This is meant to be empty.
end;

procedure TGnuGettextInstance.WhenNewLanguage(const LanguageID: LanguageString);
var
  I: Integer;
begin
  for I := 0 to fWhenNewLanguageListeners.Count - 1 do
    IGnuGettextInstanceWhenNewLanguageListener(fWhenNewLanguageListeners[I]).WhenNewLanguage(LanguageID);
end;

procedure TGnuGettextInstance.WhenNewDomainDirectory(const TextDomain:DomainString; const Directory: FilenameString);
begin
  // This is meant to be empty.
end;

procedure TGnuGettextInstance.GetListOfLanguages(const domain: DomainString;
  list: TStrings);
begin
  getdomain(Domain,DefaultDomainDirectory,CurLang).GetListOfLanguages(list);
end;

procedure TGnuGettextInstance.bindtextdomainToFile(const szDomain:DomainString; const filename: FilenameString);
begin
  {$ifdef DXGETTEXTDEBUG}
  DebugWriteln ('Text domain "'+szDomain+'" is now bound to file named "'+filename+'"');
  {$endif}
  getdomain(szDomain,DefaultDomainDirectory,CurLang).SetFilename (filename);
end;

procedure TGnuGettextInstance.DebugLogPause(PauseEnabled: boolean);
begin
  {$ifdef DXGETTEXTDEBUG}
  DebugLogOutputPaused:=PauseEnabled;
  {$endif}
end;

procedure TGnuGettextInstance.DebugLogToFile(const filename: FilenameString; append:boolean=false);
{$ifdef DXGETTEXTDEBUG}
var
  fs:TFileStream;
  marker:ansistring;
{$endif}
begin
  {$ifdef DXGETTEXTDEBUG}
  // Create the file if needed
  if (not fileexists(filename)) or (not append) then
    fileclose (filecreate (filename));

  // Open file
  fs:=TFileStream.Create (filename,fmOpenWrite or fmShareDenyWrite);
  if append then
    fs.Seek(0,soFromEnd);

  // Write header if appending
  if fs.Position<>0 then begin
    marker:=sLineBreak+'==========================================================================='+sLineBreak;
    fs.WriteBuffer(marker[1],length(marker));
  end;

  // Copy the memorystream contents to the file
  if DebugLog <> nil then
  begin
    DebugLog.Seek(0,soFromBeginning);
    fs.CopyFrom(DebugLog,0);
  end;

  // Make DebugLog point to the filestream
  FreeAndNil (DebugLog);
  DebugLog:=fs;
  {$endif}
end;

procedure TGnuGettextInstance.DebugWriteln(Line: string);
{$ifdef DXGETTEXTDEBUG}
Var
  Discard: Boolean;
  ALine: AnsiString;
{$endif}
begin
  {$ifdef DXGETTEXTDEBUG}
  Assert (DebugLogCS<>nil);
  Assert (DebugLog<>nil);

  DebugLogCS.BeginWrite;
  try
    if DebugLogOutputPaused then
      exit;

    if Assigned (fOnDebugLine) then begin
      Discard := True;
      fOnDebugLine (Self, Line, Discard);
      If Discard then Exit;
    end;

    ALine := AnsiString(Line);
    ALine:=ALine+sLineBreak;

    // Ensure that memory usage doesn't get too big.
    if (DebugLog is TMemoryStream) and (DebugLog.Position>1000000) then begin
      ALine:=sLineBreak+sLineBreak+sLineBreak+sLineBreak+sLineBreak+
            'Debug log halted because memory usage grew too much.'+sLineBreak+
            'Specify a filename to store the debug log in or disable debug loggin in gnugettext.pas.'+
            sLineBreak+sLineBreak+sLineBreak+sLineBreak+sLineBreak;
      DebugLogOutputPaused:=True;
    end;
    DebugLog.WriteBuffer(ALine[1],length(ALine));
  finally
    DebugLogCS.EndWrite;
  end;
  {$endif}
end;

function TGnuGettextInstance.Getdomain( const domain: DomainString;
                                        const DefaultDomainDirectory: FilenameString;
                                        const LocaleName: LanguageString): TDomain;
// Retrieves the TDomain object for the specified domain.
// Creates one, if none there, yet.
var
  idx: integer;
begin
  idx := domainlist.IndexOf(Domain);
  if idx = -1 then begin
    Result := TDomain.Create;
    {$ifdef DXGETTEXTDEBUG}
    Result.DebugLogger:=DebugWriteln;
    {$endif}
    Result.UseMemoryMappedFiles := FUseMemoryMappedFiles;
    Result.Domain := Domain;
    Result.Directory := DefaultDomainDirectory;
    Result.SetLanguageCode(LocaleName);
    domainlist.AddObject(Domain, Result);
  end else begin
    Result := domainlist.Objects[idx] as TDomain;
  end;
end;

function TGnuGettextInstance.GetResString(ResStringRec: PResStringRec): UnicodeString;
{$ifdef MSWINDOWS}
var
  Len: Integer;
  Buffer: array [0..1023] of char;
{$endif}
{$ifdef LINUX }
const
  ResStringTableLen = 16;
type
  ResStringTable = array [0..ResStringTableLen-1] of LongWord;
var
  Handle: TResourceHandle;
  Tab: ^ResStringTable;
  ResMod: HMODULE;
{$endif }
begin
  if ResStringRec=nil then
    exit;
  if ResStringRec.Identifier>=64*1024 then begin
    {$ifdef DXGETTEXTDEBUG}
    DebugWriteln ('LoadResString was given an invalid ResStringRec.Identifier');
    {$endif}
    Result:='ERROR';
    exit;
  end;
  {$ifdef LINUX}
  // This works with Unicode if the Linux has utf-8 character set
  // Result:=System.LoadResString(ResStringRec);
  ResMod:=FindResourceHInstance(ResStringRec^.Module^);
  Handle:=FindResource(ResMod,
    PAnsiChar(ResStringRec^.Identifier div ResStringTableLen), PAnsiChar(6));   // RT_STRING
  Tab:=Pointer(LoadResource(ResMod, Handle));
  if Tab=nil then
    Result:=''
  else
    Result:=PWideChar(PAnsiChar(Tab)+Tab[ResStringRec^.Identifier mod ResStringTableLen]);
  {$endif}
  {$ifdef MSWINDOWS}
  if not Win32PlatformIsUnicode then begin
    SetString(Result, Buffer,
      LoadString(FindResourceHInstance(ResStringRec.Module^),
        ResStringRec.Identifier, Buffer, Length(Buffer)))
  end else begin
    Result := '';
    Len := 0;
    While Length(Result)<=Len+1 do begin
      if Length(Result) = 0 then
        SetLength(Result, 1024)
      else
        SetLength(Result, Length(Result) * 2);
      Len := LoadStringW(FindResourceHInstance(ResStringRec.Module^),
        ResStringRec.Identifier, PWideChar(Result), Length(Result));
    end;
    SetLength(Result, Len);
  end;
  {$endif}
  {$ifdef DXGETTEXTDEBUG}
  DebugWriteln ('Loaded resourcestring: '+string(utf8encode(Result)));
  {$endif}
end;

function TGnuGettextInstance.ResourceStringGettext(MsgId: MsgIdString): TranslatedUnicodeString;
var
  i:integer;
begin
  if (MsgID='') or (ResourceStringDomainListCS=nil) then begin
    // This only happens during very complicated program startups that fail,
    // or when Msgid=''
    Result:=MsgId;
    exit;
  end;
  ResourceStringDomainListCS.BeginRead;
  try
    for i:=0 to ResourceStringDomainList.Count-1 do begin
      Result:=dgettext(ResourceStringDomainList.Strings[i], MsgId);
      if Result<>MsgId then
        break;
    end;
  finally
    ResourceStringDomainListCS.EndRead;
  end;
end;

function TGnuGettextInstance.LoadResString(
  ResStringRec: PResStringRec): UnicodeString;
begin
  Result:=ResourceStringGettext(GetResString(ResStringRec));
end;

function TGnuGettextInstance.PLoadResString(const szMsgCtxt: MsgIdString; ResStringRec: PResStringRec): UnicodeString;
begin
  Result:=PGettext(szMsgCtxt, GetResString(ResStringRec));
end;

procedure TGnuGettextInstance.RegisterWhenNewLanguageListener(
  Listener: IGnuGettextInstanceWhenNewLanguageListener);
begin
  fWhenNewLanguageListeners.Add(Listener);
end;

procedure TGnuGettextInstance.RetranslateComponent(AnObject: TComponent;
  const TextDomain: DomainString);
var
  comp:TGnuGettextComponentMarker;
begin
  {$ifdef DXGETTEXTDEBUG}
  DebugWriteln ('======================================================================');
  DebugWriteln ('RetranslateComponent() was called for a component with name '+AnObject.Name+'.');
  {$endif}
  comp:=AnObject.FindComponent('GNUgettextMarker') as TGnuGettextComponentMarker;
  if comp=nil then
  begin
    {$ifdef DXGETTEXTDEBUG}
    DebugWriteln ('Retranslate was called on an object that has not been translated before. An Exception is being raised.');
    {$endif}
    raise EGGProgrammingError.Create ('Retranslate was called on an object that has not been translated before. Please use TranslateComponent() before RetranslateComponent().');
  end
  else
  begin
    //*** if param ReReadMoFileOnSameLanguage is set, use the ReTranslate
    //    function nevertheless if the current language is the same like the
    //    new (-> reread the current .mo-file from the file system).
    if ( FRetranslateOnSameLanguage or
         ( comp.LastLanguage <> curlang)) then
    begin
      {$ifdef DXGETTEXTDEBUG}
      DebugWriteln ('The retranslator is being executed.');
      {$endif}
      if not (comp.Retranslator as TTP_Retranslator).Retranslate then
        Exit; // AnObject has been freed during the retranslation, and comp with it
    end
    else
    begin
      {$ifdef DXGETTEXTDEBUG}
      DebugWriteln ('The language has not changed. The retranslator is not executed.');
      {$endif}
    end;
  end;
  comp.LastLanguage:=curlang;

  {$ifdef DXGETTEXTDEBUG}
  DebugWriteln ('======================================================================');
  {$endif}
end;

procedure TGnuGettextInstance.setRetranslateOnSameLanguage( const Value: Boolean);
begin
  FRetranslateOnSameLanguage := Value;
end;

procedure TGnuGettextInstance.setUseMemoryMappedFiles( const Value: Boolean);
begin
  FUseMemoryMappedFiles := Value;

  //*** set the current language again ->
  UseLanguage( curlang);
end;

procedure TGnuGettextInstance.TP_IgnoreClass(IgnClass: TClass);
var
  cm:TClassMode;
  i:integer;
begin
  for i:=0 to TP_ClassHandling.Count-1 do begin
    cm:=TObject(TP_ClassHandling.Items[i]) as TClassMode;
    if cm.HClass=IgnClass then
      raise EGGProgrammingError.Create ('You cannot add a class to the ignore list that is already on that list: '+IgnClass.ClassName+'.');
    if IgnClass.InheritsFrom(cm.HClass) then begin
      // This is the place to insert this class
      cm:=TClassMode.Create;
      cm.HClass:=IgnClass;
      TP_ClassHandling.Insert(i,cm);
      {$ifdef DXGETTEXTDEBUG}
      DebugWriteln ('Locally, class '+IgnClass.ClassName+' is being ignored.');
      {$endif}
      exit;
    end;
  end;
  cm:=TClassMode.Create;
  cm.HClass:=IgnClass;
  TP_ClassHandling.Add(cm);
  {$ifdef DXGETTEXTDEBUG}
  DebugWriteln ('Locally, class '+IgnClass.ClassName+' is being ignored.');
  {$endif}
end;

procedure TGnuGettextInstance.TP_IgnoreClassProperty(IgnClass: TClass;
  propertyname: ComponentNameString);
var
  cm:TClassMode;
  i:integer;
begin
  propertyname:=uppercase(propertyname);
  for i:=0 to TP_ClassHandling.Count-1 do begin
    cm:=TObject(TP_ClassHandling.Items[i]) as TClassMode;
    if cm.HClass=IgnClass then begin
      if Assigned(cm.SpecialHandler) then
        raise EGGProgrammingError.Create ('You cannot ignore a class property for a class that has a handler set.');
      cm.PropertiesToIgnore.Add(propertyname);
      {$ifdef DXGETTEXTDEBUG}
      DebugWriteln ('Globally, the '+propertyname+' property of class '+IgnClass.ClassName+' is being ignored.');
      {$endif}
      exit;
    end;
    if IgnClass.InheritsFrom(cm.HClass) then begin
      // This is the place to insert this class
      cm:=TClassMode.Create;
      cm.HClass:=IgnClass;
      cm.PropertiesToIgnore.Add(propertyname);
      TP_ClassHandling.Insert(i,cm);
      {$ifdef DXGETTEXTDEBUG}
      DebugWriteln ('Locally, the '+propertyname+' property of class '+IgnClass.ClassName+' is being ignored.');
      {$endif}
      exit;
    end;
  end;
  cm:=TClassMode.Create;
  cm.HClass:=IgnClass;
  cm.PropertiesToIgnore.Add(propertyname);
  TP_GlobalClassHandling.Add(cm);
  {$ifdef DXGETTEXTDEBUG}
  DebugWriteln ('Locally, the '+propertyname+' property of class '+IgnClass.ClassName+' is being ignored.');
  {$endif}
end;

procedure TGnuGettextInstance.TP_Remember(AnObject: TObject;
  PropName: ComponentNameString; OldValue: TranslatedUnicodeString);
begin
  if Assigned(TP_Retranslator) then
    (TP_Retranslator as TTP_Retranslator).Remember(AnObject, PropName, OldValue)
  else
    raise EGGProgrammingError.Create ('You can only call TP_Remember when doing the initial translation (TP_Retranslator is not set).');
end;

procedure TGnuGettextInstance.FreeTP_ClassHandlingItems;
begin
  while TP_ClassHandling.Count<>0 do begin
    TObject(TP_ClassHandling.Items[0]).Free;
    TP_ClassHandling.Delete(0);
  end;
end;

{$ifndef UNICODE}
function TGnuGettextInstance.ansi2wideDTCP(const s: ansistring): MsgIdString;
{$ifdef MSWindows}
var
  len:integer;
{$endif}
begin
{$ifdef MSWindows}
  if DesignTimeCodePage=CP_ACP then begin
    // No design-time codepage specified. Using runtime codepage instead.
{$endif}
    Result:=s;
{$ifdef MSWindows}
  end else begin
    len:=length(s);
    if len=0 then
      Result:=''
    else begin
      SetLength (Result,len);
      len:=MultiByteToWideChar(DesignTimeCodePage,0,pansichar(s),len,pwidechar(Result),len);
      if len=0 then
        raise EGGAnsi2WideConvError.Create ('Cannot convert string to widestring:'+sLineBreak+s);
      SetLength (Result,len);
    end;
  end;
{$endif}
end;
{$endif}

{$ifndef UNICODE}
function TGnuGettextInstance.dngettext(const szDomain: DomainString; const singular,
  plural: ansistring; Number: Integer): TranslatedUnicodeString;
begin
  Result:=dngettext (szDomain, ansi2wideDTCP(singular), ansi2wideDTCP(plural), Number);
end;
{$endif}

{ TClassMode }

constructor TClassMode.Create;
begin
  PropertiesToIgnore:=TStringList.Create;
  PropertiesToIgnore.Sorted:=True;
  PropertiesToIgnore.Duplicates:=dupError;
  PropertiesToIgnore.CaseSensitive:=False;
end;

destructor TClassMode.Destroy;
begin
  FreeAndNil (PropertiesToIgnore);
  inherited;
end;

{ TFileLocator }

{$IFDEF dx_SupportsResources}
// Returns in ResType and ResName the type and name of the resource that holds the file filename
// (...\<language>\LC_MESSAGES\<domain>.mo) in the scheme described at dx_SupportsResources:
// GNUGETTEXT_<DOMAIN> and the language, with '__' for '@', e.g. GNUGETTEXT_DEFAULT and
// SR_RS__LATIN for locale\sr_RS@latin\LC_MESSAGES\default.mo. Returns False if filename does
// not have that form.
function TFileLocator.NewResourceNameOf(const filename: FilenameString;
  out ResType, ResName: string): Boolean;
var
  dir, lang: FilenameString;
begin
  Result := False;
  ResType := '';
  ResName := '';
  if not SameText(ExtractFileExt(filename), '.mo') then
    exit;
  dir := ExtractFileDir(filename);
  if not SameText(ExtractFileName(dir), 'LC_MESSAGES') then
    exit;
  lang := ExtractFileName(ExtractFileDir(dir));
  if lang = '' then
    exit;
  ResType := 'GNUGETTEXT_' + UpperCase(ChangeFileExt(ExtractFileName(filename), ''));
  ResName := UpperCase(StringReplace(lang, '@', '__', [rfReplaceAll]));
  Result := True;
end;

{$IFNDEF dx_NEW_RESOURCE_NAME_ONLY}
// Returns the name of the RCDATA resource that holds the file filename (relative to the
// directory of the executable) in the old scheme: e.g. LOCALE_DE_DEFAULT for
// locale\de\LC_MESSAGES\default.mo.
function TFileLocator.ResourceNameOf(const filename: FilenameString): string;
begin
  Result := UpperCase(filename);
  Result := StringReplace(Result,  '/', '_', [rfReplaceAll]);
  Result := StringReplace(Result,  '\', '_', [rfReplaceAll]);
  Result := StringReplace(Result, '_LC_MESSAGES_', '_', [rfReplaceAll]);
  Result := StringReplace(Result, '.MO', '', [rfReplaceAll]);
end;

// Returns True if s, a language taken from an old resource name, has the form LL, LLL, LL_CC or
// LL_123 (upper case, as resource names are).
function IsOldResourceLanguage(const s: string): Boolean;
var
  i, p: Integer;
begin
  Result := False;
  p := Pos('_', s);
  if p = 0 then
    p := Length(s) + 1;
  if (p < 3) or (p > 4) then
    exit;
  for i := 1 to p - 1 do
    if (s[i] < 'A') or (s[i] > 'Z') then
      exit;
  if p <= Length(s) then begin
    if Length(s) - p = 2 then begin
      for i := p + 1 to Length(s) do
        if (s[i] < 'A') or (s[i] > 'Z') then
          exit;
    end else if Length(s) - p = 3 then begin
      for i := p + 1 to Length(s) do
        if (s[i] < '0') or (s[i] > '9') then
          exit;
    end else
      exit;
  end;
  Result := True;
end;
{$ENDIF dx_NEW_RESOURCE_NAME_ONLY}

// Declared here, since the declarations in the Windows unit differ between Delphi versions.
function dxEnumResourceNamesW(hModule: HMODULE; lpType: PWideChar; lpEnumFunc: Pointer;
  lParam: LPARAM): BOOL; stdcall; external kernel32 name 'EnumResourceNamesW';

// Callback of dxEnumResourceNamesW: adds the name of a resource to the TStrings given as lParam,
// in upper case. Resources identified by a number are skipped.
function CollectResourceName(hModule: HMODULE; lpszType, lpszName: PWideChar;
  lParam: LPARAM): BOOL; stdcall;
begin
  if NativeUInt(lpszName) shr 16 <> 0 then
    TStrings(lParam).Add(UpperCase(string(WideString(lpszName))));
  Result := True;
end;

procedure TFileLocator.GetResourceLanguages(const Directory: FilenameString;
  const Domain: DomainString; list: TStrings);
var
  ResType, ResName: string;
  langcode: LanguageString;
  names: TStringList;
  i: Integer;
{$IFNDEF dx_NEW_RESOURCE_NAME_ONLY}
  filename, pattern, prefix, suffix, name: string;
  p: Integer;
{$ENDIF dx_NEW_RESOURCE_NAME_ONLY}
begin
  names := TStringList.Create;
  try
    // The new scheme: all names of the type of the domain, in any directory. The names have no
    // case, so the language is normalized (pt_BR), a modifier comes back in lower case.
    if NewResourceNameOf('x' + PathDelim + 'LC_MESSAGES' + PathDelim + Domain + '.mo',
      ResType, ResName) then begin
      // with the module that FileExists searches; fails if there is no such type
      dxEnumResourceNamesW(HInstance, PWideChar(WideString(ResType)), @CollectResourceName,
        LPARAM(names));
      for i := 0 to names.Count - 1 do begin
        langcode := NormalizeLanguageCode(StringReplace(LowerCase(names[i]), '__', '@',
          [rfReplaceAll]));
        if list.IndexOf(langcode) = -1 then
          list.Add(langcode);
      end;
    end;

{$IFNDEF dx_NEW_RESOURCE_NAME_ONLY}
    // The old scheme: RCDATA named after the path of the file of an imagined language '*' (which
    // brcc32 does not allow in a name), cut at the '*': e.g. LOCALE_ and _DEFAULT.
    filename := Directory + '*' + PathDelim + 'LC_MESSAGES' + PathDelim + Domain + '.mo';
    if LeftStr(filename, length(basedirectory)) = basedirectory then
      filename := MidStr(filename, length(basedirectory) + 1, maxint);
    pattern := ResourceNameOf(filename);
    p := Pos('*', pattern);
    if p > 0 then begin
      prefix := Copy(pattern, 1, p - 1);
      suffix := Copy(pattern, p + 1, maxint);
      names.Clear;
      dxEnumResourceNamesW(HInstance, PWideChar(10) {RT_RCDATA}, @CollectResourceName,
        LPARAM(names));
      for i := 0 to names.Count - 1 do begin
        name := names[i];
        if (length(name) > length(prefix) + length(suffix))
          and (LeftStr(name, length(prefix)) = prefix)
          and (RightStr(name, length(suffix)) = suffix) then begin
          name := MidStr(name, length(prefix) + 1, length(name) - length(prefix) - length(suffix));
          if IsOldResourceLanguage(name) then begin
            langcode := NormalizeLanguageCode(LowerCase(name));
            if list.IndexOf(langcode) = -1 then
              list.Add(langcode);
          end;
        end;
      end;
    end;
{$ENDIF dx_NEW_RESOURCE_NAME_ONLY}
  finally
    names.Free;
  end;
end;
{$ENDIF dx_SupportsResources}

function TFileLocator.FindSignaturePos(const signature: RawByteString;
  str: TFileStream): Int64;
// Finds the position of signature in the file.
const
  bufsize=100000;
var
  a:RawByteString;
  b:RawByteString;
  offset:integer;
  rd,p:Integer;
begin
  if signature='' then
  begin
    Result := 0;
    Exit;
  end;

  offset:=0;
  str.Seek(0, soFromBeginning);

  SetLength (a, bufsize);
  SetLength (b, bufsize);
  str.ReadBuffer(a[1],bufsize);

  while true do begin
    rd:=str.Read(b[1],bufsize);
    p:=pos(signature,a+b);
    if (p<>0) then begin // do not check p < bufsize+100 here!
      Result:=offset+p-1;
      exit;
    end;
    if rd<>bufsize then begin
      // Prematurely ended without finding anything
      Result:=0;
      exit;
    end;
    a:=b;
    offset:=offset+bufsize;
  end;
{$IF CompilerVersion<34}
  // this causes a hint in Delphi 10.4 and newer
  Result:=0;
{$IFEND}
end;

procedure TFileLocator.Analyze;
var
  HeaderSize,
  PrefixSize: Integer;
  dummysig,
  headerpre,
  headerbeg,
  headerend:RawByteString;
  i:integer;
  headerbeginpos,
  headerendpos:integer;
  offset,
  tableoffset:int64;
  fs:TFileStream;
  fi:TEmbeddedFileInfo;
  filename:FilenameString;
  filename8bit:RawByteString;
const
  // DetectionSignature: used solely to detect gnugettext usage by assemble
  DetectionSignature: array[0..35] of AnsiChar='2E23E563-31FA-4C24-B7B3-90BE720C6B1A';
  // Embedded Header Begin Signature (without dynamic prefix written by assemble)
  BeginHeaderSignature: array[0..35] of AnsiChar='BD7F1BE4-9FCF-4E3A-ABA7-3443D11AB362';
  // Embedded Header End Signature (without dynamic prefix written by assemble)
  EndHeaderSignature: array[0..35] of AnsiChar='1C58841C-D8A0-4457-BF54-D8315D4CF49D';
  // Assemble Prefix (do not put before the Header Signatures!)
  SignaturePrefix: array[0..2] of AnsiChar='DXG'; // written from assemble
begin
  // Attn: Ensure all Signatures have the same size!
  HeaderSize := High(BeginHeaderSignature) - Low(BeginHeaderSignature) + 1;
  PrefixSize := High(SignaturePrefix) - Low(SignaturePrefix) + 1;

  // dummy usage of DetectionSignature (otherwise not compiled into exe)
  SetLength(dummysig, HeaderSize);
  for i := 0 to HeaderSize-1 do
    dummysig[i+1] := DetectionSignature[i];

  // copy byte by byte (D2009+ compatible)
  SetLength(headerpre, PrefixSize);
  for i:= 0 to PrefixSize-1 do
    headerpre[i+1] := SignaturePrefix[i];

  SetLength(headerbeg, HeaderSize);
  for i:= 0 to HeaderSize-1 do
    headerbeg[i+1] := BeginHeaderSignature[i];

  SetLength(headerend, HeaderSize);
  for i:= 0 to HeaderSize-1 do
    headerend[i+1] := EndHeaderSignature[i];

  BaseDirectory:=ExtractFilePath(ExecutableFilename);
  try
    fs:=TFileStream.Create(ExecutableFilename,fmOpenRead or fmShareDenyNone);
    try
      // try to find new header begin and end signatures
      headerbeginpos := FindSignaturePos(headerpre+headerbeg, fs);
      headerendpos := FindSignaturePos(headerpre+headerend, fs);

      if (headerbeginpos > 0) and (headerendpos > 0) then
      begin
        // adjust positions (to the end of each signature)
        headerbeginpos := headerbeginpos + HeaderSize + PrefixSize;

        // get file table offset (8 byte, stored directly before the end header)
        fs.Seek(headerendpos - 8, soFromBeginning);
        // get relative offset and convert to absolute offset during runtime
        tableoffset := headerbeginpos + ReadInt64(fs);

        // go to beginning of embedded block
        fs.Seek(headerbeginpos, soFromBeginning);

        offset := tableoffset;
        Assert(sizeof(offset)=8);
        while (true) and (fs.Position<headerendpos) do begin
          fs.Position := offset;
          offset:=ReadInt64(fs);
          if offset=0 then
            exit;
          offset:=headerbeginpos+offset;
          fi:=TEmbeddedFileInfo.Create;
          try
            // get embedded file info (adjusting dynamic to real offsets now)
            fi.Offset:=headerbeginpos+ReadInt64(fs);
            fi.Size:=ReadInt64(fs);
            SetLength (filename8bit, offset-fs.position);
            fs.ReadBuffer (filename8bit[1], offset-fs.position);
            filename:=trim(utf8decode(filename8bit));
            if PreferExternal and
               sysutils.fileexists(basedirectory+filename) then
            begin
              // Disregard the internal version and use the external version instead
              FreeAndNil (fi);
            end
            else
            begin
              filelist.AddObject(filename,fi);
            end;
          except
            FreeAndNil (fi);
            raise;
          end;
        end;
      end;
    finally
      FreeAndNil (fs);
    end;
  except
    {$ifdef DXGETTEXTDEBUG}
    raise;
    {$endif}
  end;
end;

constructor TFileLocator.Create;
begin
  MoFilesCS:=TMultiReadExclusiveWriteSynchronizer.Create;

  MoFiles:=TStringList.Create;
  MoFiles.Sorted:=True;
  MoFiles.Duplicates:=dupError;
  MoFiles.CaseSensitive:=False;

  filelist:=TStringList.Create;
  filelist.Duplicates:=dupError;
  { TODO : what if it's neither LINUX nor MSWINDOWS? }
  {$ifdef LINUX}
  filelist.CaseSensitive:=True;
  {$endif}
  {$ifdef MSWINDOWS}
  filelist.CaseSensitive:=False;
  {$endif}
  filelist.Sorted:=True;

  {$IFDEF dx_SupportsResources}
  FResourceList := TStringList.Create;
  FResourceList.Duplicates := dupError;
  FResourceList.CaseSensitive := False;
  FResourceList.Sorted := True;
{$ENDIF dx_SupportsResources}
end;

destructor TFileLocator.Destroy;
var
  Idx: integer;
begin
{$IFDEF dx_SupportsResources}
  if Assigned(FResourceList) then begin
    while FResourceList.Count > 0 do begin
      Idx := FResourceList.Count - 1;
      FResourceList.Objects[Idx].Free;
      FResourceList.Delete(Idx);
    end;
    FreeAndNil(FResourceList);
  end;
{$ENDIF dx_SupportsResources}

  for Idx := 0 to filelist.Count-1  do
    FileList.Objects[Idx].Free;
  FreeAndNil (filelist);

  FreeAndNil (MoFiles);
  FreeAndNil (MoFilesCS);
  inherited;
end;

function TFileLocator.FileExists(filename: FilenameString): boolean;
var
  idx:integer;
{$IFDEF dx_SupportsResources}
  ResName, ResType: string;
{$ENDIF dx_SupportsResources}
begin
  if LeftStr(filename,length(basedirectory))=basedirectory then begin
    // Cut off basedirectory if the file is located beneath that base directory
    filename:=MidStr(filename,length(basedirectory)+1,maxint);
  end;
  Result:=filelist.Find(filename,idx);

{$IFDEF dx_SupportsResources}
  if not Result then begin
    Result := FResourceList.Find(filename, Idx);
    if not Result then begin
      if NewResourceNameOf(filename, ResType, ResName) then
        Result := FindResource(HInstance, PChar(ResName), PChar(ResType)) <> 0;
{$IFNDEF dx_NEW_RESOURCE_NAME_ONLY}
      if not Result then begin
        ResName := ResourceNameOf(filename);
        ResType := '';
        Result := FindResource(HInstance, PChar(ResName), RT_RCDATA) <> 0;
      end;
{$ENDIF dx_NEW_RESOURCE_NAME_ONLY}
      if Result then
        FResourceList.AddObject(filename, TResourceFileInfo.Create(ResName, ResType));
    end;
  end;
{$ENDIF dx_SupportsResources}
end;

function TFileLocator.GetMoFile( filename: FilenameString;
                                 DebugLogger: TDebugLogger;
                                 const xUseMemoryMappedFiles: Boolean): TMoFile;
var
  fi:TEmbeddedFileInfo;
  idx:integer;
  idxname:FilenameString;
  Offset, Size: Int64;
  realfilename:FilenameString;
  ResName, ResType: string;
{$IFDEF dx_SupportsResources}
  embedded:boolean;
{$ENDIF dx_SupportsResources}
begin
  // Find real filename
  offset:=0;
  size:=0;
  Resname := '';
  ResType := '';
  {$IFDEF dx_SupportsResources}
  embedded:=false;
  {$ENDIF dx_SupportsResources}
  realfilename:=filename;
  if LeftStr(filename,length(basedirectory))=basedirectory then begin
    filename:=MidStr(filename,length(basedirectory)+1,maxint);
    idx:=filelist.IndexOf(filename);
    if idx<>-1 then begin
      fi:=filelist.Objects[idx] as TEmbeddedFileInfo;
      {$IFDEF dx_SupportsResources}
      embedded:=true;
      {$ENDIF dx_SupportsResources}
      realfilename:=ExecutableFilename;
      offset:=fi.offset;
      size:=fi.size;
      {$ifdef DXGETTEXTDEBUG}
      DebugLogger ('Instead of '+filename+', using '+realfilename+' from offset '+IntTostr(offset)+', size '+IntToStr(size));
      {$endif}
    end;
  end;
{$IFDEF dx_SupportsResources}
  // FileExists has put the resource there, under the same name as filename now (relative if
  // below basedirectory); resources with the new names are found in any directory
  if embedded then
    Idx := -1
  else
    Idx := FResourceList.IndexOf(filename);
  if Idx <> -1 then begin
    realfilename := ExecutableFilename;
    ResName := (FResourceList.Objects[Idx] as TResourceFileInfo).ResourceName;
    ResType := (FResourceList.Objects[Idx] as TResourceFileInfo).ResourceType;
    {$ifdef DXGETTEXTDEBUG}
    DebugLogger ('Instead of '+filename+', using resource '+ResType+' '+ResName+' from '
      +realfilename);
    {$endif}
  end;
{$ENDIF dx_SupportsResources}


  {$ifdef DXGETTEXTDEBUG}
  DebugLogger ('Reading .mo data from file '''+filename+'''');
  {$endif}

  // Find TMoFile object
  MoFilesCS.BeginWrite;
  try
{$IFDEF dx_SupportsResources}
    if ResName <> '' then begin
      // the type too, since every domain has its own type with the same names (DE, PT_BR)
      idxname := realfilename + ' //\\ ' + ResType + ' ' + ResName;
    end else
{$ENDIF dx_SupportsResources}
      idxname:=realfilename+' //\\ '+IntToStr(offset);
    if MoFiles.Find(idxname, idx) then begin
      Result:=MoFiles.Objects[idx] as TMoFile;
    end else begin
      Result := TMoFile.Create( realfilename,
                                Offset,
                                Size,
                                xUseMemoryMappedFiles,
                                ResName, ResType);
      MoFiles.AddObject(idxname, Result);
    end;
    Inc (Result.Users);
  finally
    MoFilesCS.EndWrite;
  end;
end;

function TFileLocator.ReadInt64(str: TStream): int64;
begin
  Assert (sizeof(Result)=8);
  str.ReadBuffer(Result,8);
end;

procedure TFileLocator.ReleaseMoFile(mofile: TMoFile);
var
  i:integer;
begin
  Assert (mofile<>nil);

  MoFilesCS.BeginWrite;
  try
    dec (mofile.Users);
    if mofile.Users<=0 then begin
      i:=MoFiles.Count-1;
      while i>=0 do begin
        if MoFiles.Objects[i]=mofile then begin
          MoFiles.Delete(i);
          FreeAndNil (mofile);
          break;
        end;
        dec (i);
      end;
    end;
  finally
    MoFilesCS.EndWrite;
  end;
end;

{ TTP_Retranslator }

constructor TTP_Retranslator.Create;
begin
  list:=TList.Create;
  byObj:=TList.Create;
  KnownRetranslators.Add(Self);
end;

destructor TTP_Retranslator.Destroy;
var
  i:integer;
begin
  for i:=0 to list.Count-1 do
    TObject(list.Items[i]).Free;
  FreeAndNil (list);
  FreeAndNil (byObj);

  // some times, we are finalized before the main form's unit
  if Assigned(KnownRetranslators) then
    KnownRetranslators.Remove(Self);

  inherited;
end;

// Returns the index in byObj of the first item for obj, or where it would be inserted.
// This is the same binary search as in THookedObjects.Find, only with item.obj as the key;
// keep the two in step.
function TTP_Retranslator.FirstItemIndexOf(obj:TObject):Integer;
var
  lo,hi,mid:Integer;
begin
  lo:=0;
  hi:=byObj.Count;
  while lo<hi do begin
    mid:=(lo+hi) shr 1;
    if PAnsiChar(TTP_RetranslatorItem(byObj.List[mid]).obj)<PAnsiChar(obj) then
      lo:=mid+1
    else
      hi:=mid;
  end;
  Result:=lo;
end;

// Releases the items of a hooked object that is being freed.
procedure TTP_Retranslator.ReleaseItemsOf(obj:TObject);
var
  first,last,i:Integer;
begin
  first:=FirstItemIndexOf(obj);
  last:=first;
  while (last<byObj.Count) and (TTP_RetranslatorItem(byObj.List[last]).obj=obj) do begin
    TTP_RetranslatorItem(byObj.List[last]).obj:=nil;
    Inc(last);
  end;
  if last>first then begin
    // The items of obj form one run in byObj, so remove it with a single pass over the rest.
    for i:=last to byObj.Count-1 do
      byObj.List[i-(last-first)]:=byObj.List[i];
    byObj.Count:=byObj.Count-(last-first);
    Inc(released,last-first);
  end;
  // Removing the released items costs a pass over list, so it is only done once they make up
  // half of it, which keeps the cost per item constant on average.
  if (executing=0) and (released*2>list.Count) then
    RemoveReleasedItems;
end;

procedure RemoveFromKnowRetranslators(obj: TObject); {$ifdef dx_has_Inline}inline;{$endif}
var
  retranslatorIndex:Integer;
begin
  for retranslatorIndex:=0 to KnownRetranslators.Count-1 do
    TTP_Retranslator(KnownRetranslators.List[retranslatorIndex]).ReleaseItemsOf(obj);
end;

procedure TTP_Retranslator.Execute;
begin
  Retranslate;
end;

function TTP_Retranslator.Retranslate:Boolean;
begin
  // A property setter called by RetranslateItems may free hooked objects. Their items are then
  // only released (see ReleaseItemsOf), so list keeps its length and every item
  // stays valid until the loop has finished. It may also free the component that owns this
  // retranslator; then the retranslator is only freed here, at the end (see FreeWhenDone).
  Inc(executing);
  try
    RetranslateItems;
  finally
    Dec(executing);
    Result:=not freeRequested;
    if executing=0 then begin
      if freeRequested then
        Free
      else if released>0 then
        RemoveReleasedItems;
    end;
  end;
end;

procedure TTP_Retranslator.FreeWhenDone;
begin
  if executing>0 then
    freeRequested:=True
  else
    Free;
end;

procedure TTP_Retranslator.RetranslateItems;
var
  i:integer;
  sl,strs:TStrings;
  strsWatch:TFreeWatch;
  item:TTP_RetranslatorItem;
  newvalue:TranslatedUnicodeString;
  curText:string;
  comp:TGnuGettextComponentMarker;
  ppi:PPropInfo;
begin
  for i:=0 to list.Count-1 do begin
    if freeRequested then
      Break; // a setter has freed the component that this retranslator translates
    item:=TObject(list.items[i]) as TTP_RetranslatorItem;
    if item.obj=nil then
      Continue; // released: the object has been freed, and the item not yet removed
    if item.obj is TComponent then begin
      comp:=TComponent(item.obj).FindComponent('GNUgettextMarker') as TGnuGettextComponentMarker;
      if Assigned(comp) and (self<>comp.Retranslator) then begin
        (comp.Retranslator as TTP_Retranslator).Retranslate;
        Continue;
      end;
    end;
    if item.obj is TStrings then begin
      // Translate the original lines again. If the application has not changed the lines since
      // they were last translated, they are still in the order of the original ones and can be
      // replaced one by one, where ReplaceLines finds that safe, so that they keep their
      // .Objects[] and the like. Otherwise we cannot anticipate anything about the current
      // lines and have to replace them all, which discards their .Objects[].
      strs:=item.obj as TStrings;
      // The lines of a list box, combo box or memo that cannot create its window now (e.g. it
      // has been taken off its parent) cannot be read, nor BeginUpdate be called. Such a list is
      // left as it is and stays remembered, so a later retranslation translates it again.
      try
        curText:=strs.Text;
      except
        on EInvalidOperation do
          Continue;
      end;
      sl:=TStringList.Create;
      try
        sl.Text:=item.OldValue;
        Instance.TranslateStrings(sl,textdomain);
        strs.BeginUpdate;
        try
          WatchFree(strsWatch, strs);
          try
            curText:=strs.Text;
            if (curText<>item.TranslatedText) or not ReplaceLines(strs, sl, item.ControlSorted, strsWatch) then
              strs.Text:=KeepTextEnding(sl.Text, curText);
          finally
            UnwatchFree(strsWatch);
          end;
          if item.obj<>nil then
            item.TranslatedText:=strs.Text;
        finally
          // Setting Text or a line may free the strings: TMemo.Lines fires OnChange right away
          // (not only in EndUpdate, as a TStringList does), and a handler may free the memo's
          // form. The item of the strings is then released.
          if item.obj<>nil then
            strs.EndUpdate;
        end;
      finally
        FreeAndNil (sl);
      end;
    end else begin
      if (textdomain = '') or (textdomain = DefaultTextDomain) then
        newValue := ComponentGettext(item.OldValue, instance)
      else
        newValue := instance.dgettext(textdomain,item.OldValue);
      ppi:=GetPropInfo(item.obj, item.Propname);
      if ppi<>nil then begin
        SetWideStrProp(item.obj, ppi, newValue);
      end else begin
        {$ifdef DXGETTEXTDEBUG}
        Instance.DebugWriteln ('ERROR: On retranslation, property disappeared: '+item.Propname+' for object of type '+item.obj.ClassName);
        {$endif}
      end;
    end;
  end;
end;

// Removes the released items from list in one pass, keeping the order of the others.
procedure TTP_Retranslator.RemoveReleasedItems;
var
  i,kept:integer;
  item:TTP_RetranslatorItem;
begin
  kept:=0;
  for i:=0 to list.Count-1 do begin
    item:=TTP_RetranslatorItem(list.List[i]);
    if item.obj=nil then
      item.Free
    else begin
      list.List[kept]:=item;
      Inc(kept);
    end;
  end;
  list.Count:=kept;
  released:=0;
end;

procedure TTP_Retranslator.Remember(obj: TObject; PropName: ComponentNameString;
  OldValue: TranslatedUnicodeString; ControlSorted:Boolean);
var
  item:TTP_RetranslatorItem;
begin
  item:=TTP_RetranslatorItem.Create;
  item.obj:=obj;
  item.Propname:=Propname;
  item.OldValue:=OldValue;
  // until StringsTranslated stores the translated text
  item.TranslatedText:=OldValue;
  item.ControlSorted:=ControlSorted;
  Add(item);
end;

procedure TTP_Retranslator.StringsTranslated(strs:TStrings);
var
  i:Integer;
  item:TTP_RetranslatorItem;
begin
  i:=FirstItemIndexOf(strs);
  while (i<byObj.Count) and (TTP_RetranslatorItem(byObj.List[i]).obj=strs) do begin
    item:=TTP_RetranslatorItem(byObj.List[i]);
    if item.Propname='Text' then
      item.TranslatedText:=strs.Text;
    Inc(i);
  end;
end;

procedure TTP_Retranslator.Add(item:TTP_RetranslatorItem);
var
  idx:Integer;
begin
  list.Add(item);
  // Appending costs nothing; only an object below the last one needs the binary search and an
  // Insert that moves the items after it.
  idx:=byObj.Count;
  if (idx>0) and (PAnsiChar(TTP_RetranslatorItem(byObj.List[idx-1]).obj)>PAnsiChar(item.obj)) then
    idx:=FirstItemIndexOf(item.obj);
  byObj.Insert(idx, item);

  // As we are storing a reference to an object in our list, we must be notified
  // when that object is deleted.
  // The only way to do that for any instance of TObject is to hook into
  // BeforeDestruction and FreeInstance via the virtual method table
  // (see THookedObjects.BeforeDestructionHook and THookedObjects.FreeInstanceHook).
  HookedObjects.Proxify(item.obj);
end;

{ TTP_PendingChanges }

constructor TTP_PendingChanges.Create;
begin
  inherited Create;
  // Released items stay in list until the end, since TranslateProperties iterates over it
  // while setters free objects (see ReleaseItemsOf).
  executing:=1;
end;

destructor TTP_PendingChanges.Destroy;
var
  i:Integer;
  item:TTP_PendingItem;
begin
  // TranslateProperties called directly, or the special handler of a class, would otherwise
  // leave objects hooked that nothing remembers. They are still alive: the items of freed
  // objects have been released.
  for i:=0 to list.Count-1 do begin
    item:=TTP_PendingItem(list.List[i]);
    if item.obj<>nil then
      UnhookUnremembered(item.obj);
  end;
  inherited;
end;

procedure TTP_PendingChanges.Execute;
begin
  raise EGGProgrammingError.Create ('Internal error: the pending changes of TranslateProperties were executed as a retranslator.');
end;

procedure TTP_PendingChanges.Forget(obj:TObject);
begin
  ReleaseItemsOf(obj);
  UnhookUnremembered(obj);
end;

procedure TTP_PendingChanges.UnhookUnremembered(obj:TObject);
var
  idx:Integer;
begin
  // Find first: it is cheaper, and for an object with several items, only the first one finds
  // it still hooked.
  if HookedObjects.Find(obj, idx) and not HasItemsElsewhere(obj) then begin
    HookedObjects.Delete(idx);
    HookedObjects.Unproxify(obj);
  end;
end;

procedure TTP_PendingChanges.AddChange(obj:TObject; Kind:TTP_PendingKind;
  const PropName:ComponentNameString; const OldValue,NewValue:TranslatedUnicodeString;
  Handler:TTranslator; ControlSorted:Boolean);
var
  item:TTP_PendingItem;
begin
  item:=TTP_PendingItem.Create;
  item.obj:=obj;
  item.Propname:=PropName;
  item.Kind:=Kind;
  item.OldValue:=OldValue;
  item.NewValue:=NewValue;
  item.Handler:=Handler;
  item.ControlSorted:=ControlSorted;
  Add(item);
end;

// Returns True if a retranslator, or the changes of another TranslateProperties, have items for
// obj, so that it must stay hooked.
function TTP_PendingChanges.HasItemsElsewhere(obj:TObject):Boolean;
var
  i,idx:Integer;
  other:TTP_Retranslator;
begin
  // Newest first, since the newest one usually has the items: the retranslator of the running
  // TranslateComponent has been created just before this list (in a nested call, the newest is
  // the outer call's list of changes). The order only affects the speed.
  for i:=KnownRetranslators.Count-1 downto 0 do begin
    other:=TTP_Retranslator(KnownRetranslators.List[i]);
    if other<>Self then begin
      idx:=other.FirstItemIndexOf(obj);
      if (idx<other.byObj.Count) and (TTP_RetranslatorItem(other.byObj.List[idx]).obj=obj) then begin
        Result:=True;
        Exit;
      end;
    end;
  end;
  Result:=False;
end;

{ TGnuGettextComponentMarker }

destructor TGnuGettextComponentMarker.Destroy;
begin
  // The marker is freed with its component, which a property setter may do while the
  // retranslator runs.
  // Only TP_CreateRetranslator fills Retranslator, so the hard cast is safe, and unlike "as"
  // it cannot raise in a destructor.
  if Assigned(Retranslator) then
    TTP_Retranslator(Retranslator).FreeWhenDone;
  Retranslator:=nil;
  inherited;
end;

procedure TGnuGettextComponentMarker.Notification(AComponent:TComponent; Operation:TOperation);
begin
  inherited;
  // Once inserted, the marker is also told about every component that leaves its owner.
  if (Operation=opRemove) and (AComponent<>nil) and (AComponent=Translating)
    and (csDestroying in AComponent.ComponentState) then
    TTP_Retranslator(Retranslator).componentFreed:=True;
end;

{ THook }

constructor THook.Create(OldProcedure, NewProcedure: pointer; FollowJump:boolean=false);
{ Idea and original code from Igor Siticov }
{ Modified by Jacques Garcia Vazquez and Lars Dybdahl }
begin
  {$ifndef CPU386}
  {$ifndef CPUx64}
  raise Exception.Create ('This procedure only works on Intel i386 or x64 compatible processors.');
  {$endif}
  {$endif}

  oldproc:=OldProcedure;
  newproc:=NewProcedure;

  Reset (FollowJump);
end;

destructor THook.Destroy;
begin
  Shutdown;
  inherited;
end;

procedure THook.Disable;
begin
  Assert (PatchPosition<>nil,'Patch position in THook was nil when Disable was called');
  PatchPosition[0]:=Original[0];
  PatchPosition[1]:=Original[1];
  PatchPosition[2]:=Original[2];
  PatchPosition[3]:=Original[3];
  PatchPosition[4]:=Original[4];
end;

procedure THook.Enable;
begin
  Assert (PatchPosition<>nil,'Patch position in THook was nil when Enable was called');
  PatchPosition[0]:=Patch[0];
  PatchPosition[1]:=Patch[1];
  PatchPosition[2]:=Patch[2];
  PatchPosition[3]:=Patch[3];
  PatchPosition[4]:=Patch[4];
end;

procedure THook.Reset(FollowJump: boolean);
var
  offset:integer;
  {$ifdef LINUX}
  p:pointer;
  pagesize:integer;
  {$endif}
  {$ifdef MSWindows}
  ov: cardinal;
  {$endif}
begin
  if PatchPosition<>nil then
    Shutdown;

  patchPosition := OldProc;
  if FollowJump and (Word(OldProc^) = $25FF) then begin
    // This finds the correct procedure if a virtual jump has been inserted
    // at the procedure address
    Inc(patchPosition, 2); // skip the jump
    {$IFDEF CPUX64}
    patchPosition := pansiChar(Pointer(patchPosition + 4 + PInteger(patchPosition)^)^);
    {$ELSE}
    patchPosition := pansiChar(Pointer(pointer(patchPosition)^)^);
    {$ENDIF CPUX64}
  end;
  offset:=pansiChar(NewProc)-pansiChar(pointer(patchPosition))-5;

  Patch[0] := ansichar($E9);
  Patch[1] := ansichar(offset and 255);
  Patch[2] := ansichar((offset shr 8) and 255);
  Patch[3] := ansichar((offset shr 16) and 255);
  Patch[4] := ansichar((offset shr 24) and 255);

  Original[0]:=PatchPosition[0];
  Original[1]:=PatchPosition[1];
  Original[2]:=PatchPosition[2];
  Original[3]:=PatchPosition[3];
  Original[4]:=PatchPosition[4];

  {$ifdef MSWINDOWS}
  if not VirtualProtect(Pointer(PatchPosition), 5, PAGE_EXECUTE_READWRITE, @ov) then
    RaiseLastOSError;
  {$endif}
  {$ifdef LINUX}
  pageSize:=sysconf (_SC_PAGE_SIZE);
  p:=pointer(PatchPosition);
  p:=pointer((pansichar(p) + PAGESIZE-1) and not (PAGESIZE-1) - pageSize);
  if mprotect (p, pageSize, PROT_READ + PROT_WRITE + PROT_EXEC) <> 0 then
    RaiseLastOSError;
  {$endif}
end;

procedure THook.Shutdown;
begin
  Disable;
  PatchPosition:=nil;
end;

procedure HookIntoResourceStrings (enabled:boolean=true; SupportPackages:boolean=false);
begin
  HookLoadResString.Reset (SupportPackages);
  HookLoadStr.Reset (SupportPackages);
  HookFmtLoadStr.Reset (SupportPackages);
  if enabled then begin
    HookLoadResString.Enable;
    HookLoadStr.Enable;
    HookFmtLoadStr.Enable;
  end;
end;

{ TMoFile }

function TMoFile.autoswap32(i: cardinal): cardinal;
var
  cnv1, cnv2:
    record
      case integer of
        0: (arr: array[0..3] of byte);
        1: (int: cardinal);
    end;
begin
  if doswap then begin
    cnv1.int := i;
    cnv2.arr[0] := cnv1.arr[3];
    cnv2.arr[1] := cnv1.arr[2];
    cnv2.arr[2] := cnv1.arr[1];
    cnv2.arr[3] := cnv1.arr[0];
    Result := cnv2.int;
  end else
    Result := i;
end;

function TMoFile.CardinalInMem(baseptr: PansiChar; Offset: Cardinal): Cardinal;
var pc:^Cardinal;
begin
  inc (baseptr,offset);
  pc:=Pointer(baseptr);
  Result:=pc^;
  if doswap then
    autoswap32(Result);
end;

constructor TMoFile.Create(const filename: FilenameString;
                           const Offset: int64; Size: int64;
                           const xUseMemoryMappedFiles: Boolean;
                           const ResName, ResType: string);
var
  i:cardinal;
  nn:integer;
  mofile:TStream;
  found:boolean;
begin
  if sizeof(i) <> 4 then
    raise EGGProgrammingError.Create('TDomain in gnugettext is written for an architecture that has 32 bit integers.');

  {$ifdef mswindows}
  FUseMemoryMappedFiles := xUseMemoryMappedFiles;
  {$endif}

  {$ifdef linux}
  FUseMemoryMappedFiles := False;
  {$endif}

{$IFDEF dx_SupportsResources}
  if ResName <> '' then begin
    // A resource is always read into memory, never mapped, so Destroy must free it with FreeMem
    FUseMemoryMappedFiles := False;
    // Read the whole file into memory
    if ResType = '' then
      mofile:=TResourceStream.Create(HInstance, ResName, RT_RCDATA)
    else
      mofile:=TResourceStream.Create(HInstance, ResName, PChar(ResType));
    try
      size := mofile.Size;
      Getmem (momemoryHandle, size);
      momemory := momemoryHandle;
      mofile.ReadBuffer(momemory^, size);
    finally
      FreeAndNil(mofile);
    end;
  end else
{$endif dx_SupportsResources}
  if FUseMemoryMappedFiles then
  begin
    // Map the mo file into memory and let the operating system decide how to cache
    mo:=createfile (PChar(filename),GENERIC_READ,FILE_SHARE_READ,nil,OPEN_EXISTING,0,0);
    if mo=INVALID_HANDLE_VALUE then
      raise EGGIOError.Create ('Cannot open file '+filename);
    momapping:=CreateFileMapping (mo, nil, PAGE_READONLY, 0, 0, nil);
    if momapping=0 then
      raise EGGIOError.Create ('Cannot create memory map on file '+filename);
    momemoryHandle:=MapViewOfFile (momapping,FILE_MAP_READ,0,0,0);
    if momemoryHandle=nil then begin
      raise EGGIOError.Create ('Cannot map file '+filename+' into memory. Reason: '+GetLastWinError);
    end;
    momemory:=momemoryHandle+offset;
  end
  else
  begin
    // Read the whole file into memory
    mofile:=TFileStream.Create (filename, fmOpenRead or fmShareDenyNone);
    try
      if (size = 0) then
        size := mofile.Size;
      Getmem (momemoryHandle, size);
      momemory := momemoryHandle;
      mofile.Position := offset;
      mofile.ReadBuffer(momemory^, size);
    finally
      FreeAndNil(mofile);
    end;
  end;

  // Check the magic number
  doswap:=False;
  i:=CardinalInMem(momemory,0);
  if (i <> $950412DE) and (i <> $DE120495) then
    raise EGGIOError.Create('This file is not a valid GNU gettext mo file: ' + filename);
  doswap := (i = $DE120495);


  // Find the positions in the file according to the file format spec
  CardinalInMem(momemory,4);       // Read the version number, but don't use it for anything.
  N:=CardinalInMem(momemory,8);    // Get string count
  O:=CardinalInMem(momemory,12);   // Get offset of original strings
  T:=CardinalInMem(momemory,16);   // Get offset of translated strings

  // Calculate start conditions for a binary search
  nn := N;
  startindex := 1;
  while nn <> 0 do begin
    nn := nn shr 1;
    startindex := startindex shl 1;
  end;
  startindex := startindex shr 1;
  startstep := startindex shr 1;

  // The plural rule of the header (the translation of the empty msgid)
  FPluralRule := ParsePluralForms(gettext('', found));
end;

destructor TMoFile.Destroy;
begin
  FreeAndNil(FPluralRule);
  if FUseMemoryMappedFiles then
  begin
    UnMapViewOfFile (momemoryHandle);
    CloseHandle (momapping);
    CloseHandle (mo);
  end
  else
  begin
    FreeMem (momemoryHandle);
  end;

  inherited;
end;

function TMoFile.gettext(const msgid: RawUtf8String;var found:boolean): RawUtf8String;
var
  i, step: cardinal;
  offset, pos: cardinal;
  CompareResult:integer;
  msgidptr,a,b:PAnsiChar;
  abidx:integer;
  size, msgidsize:integer;
  singularfound:boolean;
  j:integer;
begin
  found:=false;
  msgidptr:=PAnsiChar(msgid);
  msgidsize:=length(msgid);

  // Do binary search
  i:=startindex;
  step:=startstep;
  while true do begin
    // Get string for index i
    pos:=O+8*(i-1);
    offset:=CardinalInMem (momemory,pos+4);
    size:=CardinalInMem (momemory,pos);
    a:=msgidptr;
    b:=momemory+offset;
    abidx:=size;
    if msgidsize<abidx then
      abidx:=msgidsize;
    CompareResult:=0;
    while abidx<>0 do begin
      CompareResult:=integer(byte(a^))-integer(byte(b^));
      if CompareResult<>0 then
        break;
      dec (abidx);
      inc (a);
      inc (b);
    end;
    // The msgid of an entry with plural forms is stored as singular#0plural. A lookup of the
    // singular alone finds it too, as with GNU gettext, and gets the first translation: the
    // extractor makes one entry of a msgid used both without and with a plural form. msgfmt
    // sorts the entries by the singular, so this does not upset the binary search.
    singularfound:=(CompareResult=0) and (msgidsize<size) and (b^=#0);
    if (CompareResult=0) and not singularfound then
      CompareResult:=msgidsize-size;
    if CompareResult=0 then begin  // msgid=s
      // Found the msgid
      pos:=T+8*(i-1);
      offset:=CardinalInMem (momemory,pos+4);
      size:=CardinalInMem (momemory,pos);
      SetString (Result,momemory+offset,size);
      if singularfound then begin
        // only the first translation, up to the #0 (a byte scan, since Result is UTF-8)
        j:=1;
        while (j<=Length(Result)) and (Result[j]<>#0) do
          Inc(j);
        SetLength(Result,j-1);
      end;
      found:=True;
      break;
    end;
    if step=0 then begin
      // Not found
      Result:=msgid;
      break;
    end;
    if CompareResult<0 then begin  // msgid<s
      if i < 1+step then
        i := 1
      else
        i := i - step;
      step := step shr 1;
    end else begin  // msgid>s
      i := i + step;
      if i > N then
        i := N;
      step := step shr 1;
    end;
  end;
end;

{ THookedObjects }

function getClassData(aClass:TClass):PProxyClassData; overload; {$ifdef dx_has_Inline}inline;{$endif}
begin
  Result:=PProxyClassData((PAnsiChar(aClass) + vmtSelfPtr));
end;

function getClassData(obj:TObject):PProxyClassData; overload; {$ifdef dx_has_Inline}inline;{$endif}
begin
  Result:=getClassData(obj.ClassType);
end;

// Returns the size of the class data of aClass that a proxy class must copy: the header from
// vmtSelfPtr on and the virtual method pointers after it. Delphi stores the RTTI tables and the
// class name after the virtual methods, so the lowest of them that lies after the class marks the
// end. C++Builder (Win64) may store them elsewhere, even below the class data, and other data
// before the next one. So the virtual methods also end at the first entry that is not the
// address of executable code.
function getClassDataSize(aClass:TClass):Integer;
const
  TableOffsets:array[0..7] of Integer=(vmtIntfTable,vmtAutoTable,vmtInitTable,vmtTypeInfo,
    vmtFieldTable,vmtMethodTable,vmtDynamicTable,vmtClassName);
var
  vmtStart,vmtEnd,table:NativeUInt;
  i:Integer;
  {$ifdef MSWINDOWS}
  slot,code,codeStart,codeEnd:NativeUInt;
  mbi:TMemoryBasicInformation;
  {$endif}
begin
  vmtStart:=NativeUInt(aClass);
  vmtEnd:=0;
  for i:=Low(TableOffsets) to High(TableOffsets) do begin
    table:=NativeUInt(PPointer(PAnsiChar(aClass)+TableOffsets[i])^);
    if (table>vmtStart) and ((vmtEnd=0) or (table<vmtEnd)) then
      vmtEnd:=table;
  end;
  {$ifdef MSWINDOWS}
  codeStart:=0;
  codeEnd:=0;
  slot:=vmtStart;
  while (vmtEnd=0) or (slot<vmtEnd) do begin
    code:=NativeUInt(PPointer(slot)^);
    if (code<codeStart) or (code>=codeEnd) then begin
      if (VirtualQuery(Pointer(code),mbi,SizeOf(mbi))<>SizeOf(mbi)) or (mbi.State<>MEM_COMMIT) or
         (mbi.Protect and (PAGE_EXECUTE or PAGE_EXECUTE_READ or PAGE_EXECUTE_READWRITE or PAGE_EXECUTE_WRITECOPY)=0) then
        Break;
      codeStart:=NativeUInt(mbi.BaseAddress);
      codeEnd:=codeStart+mbi.RegionSize;
    end;
    Inc(slot,SizeOf(Pointer));
  end;
  vmtEnd:=slot;
  {$else}
  if vmtEnd=0 then
    raise EGGProgrammingError.Create('Cannot determine the size of the VMT of '+aClass.ClassName);
  {$endif}
  Result:=Integer(vmtEnd-vmtStart)-vmtSelfPtr;
end;

// The two functions below take AClass from the register of the first argument: EAX with the
// register calling convention of 32-bit x86, RCX on Win64. Other targets are not supported. On
// 64-bit Linux or macOS the first argument is in RDI, so they would compute the address from
// whatever RCX holds and the hook would be written to that address; for other CPUs the asm
// block would be empty. Stop the compilation rather than corrupt memory at runtime.
{$IFDEF CPUX64}
  {$IFNDEF MSWINDOWS}
    {$MESSAGE ERROR 'gnugettext: hooking translated objects (THookedObjects) is only implemented for 32-bit x86 and Win64'}
  {$ENDIF}
{$ELSE}
  {$IFNDEF CPU386}
    {$MESSAGE ERROR 'gnugettext: hooking translated objects (THookedObjects) is only implemented for 32-bit x86 and Win64'}
  {$ENDIF}
{$ENDIF}

function GetBeforeDestructionVmtAddress(AClass: TClass): PPointer;
asm
  {$IFDEF CPU386}
  lea eax, eax + VMTOFFSET TObject.BeforeDestruction
  {$ENDIF CPU386}
  {$IFDEF CPUx64}
  lea rax, rcx + VMTOFFSET TObject.BeforeDestruction
  {$ENDIF CPUx64}
end;

function GetFreeInstanceVmtAddress(AClass: TClass): PPointer;
asm
  {$IFDEF CPU386}
  lea eax, eax + VMTOFFSET TObject.FreeInstance
  {$ENDIF CPU386}
  {$IFDEF CPUx64}
  lea rax, rcx + VMTOFFSET TObject.FreeInstance
  {$ENDIF CPUx64}
end;

// Called by the hooks below when a hooked object is being destroyed: removes it from
// HookedObjects and from all retranslators and gives it back its original class.
// Both BeforeDestruction and FreeInstance are hooked, because neither is called in all cases:
// - BeforeDestruction is not called if the constructor raises an exception (in Delphi 6 and 7
//   also not if AfterConstruction raises one), but the memory is freed anyway. The object would
//   then stay in HookedObjects and Unproxify would later write to freed memory.
// - FreeInstance is not called if the destructor raises an exception. The memory is then not
//   freed, but the object has been destroyed, and a retranslator would later set properties of
//   it, running its setters against freed sub-objects.
// Since the first hook to run restores the original class, the other one is not called any
// more, and the original BeforeDestruction or FreeInstance runs with the class the object was
// created as. FreeInstance must not run with the proxy class: the proxy class has a copy of the
// original's InitTable, so CleanupInstance would finalize the managed fields of the original
// class twice, and FreeInstance overrides would see the wrong ClassType.
procedure ReleaseDestroyedHookedObject(obj: TObject);
var
  idx:Integer;
  watch:PFreeWatch;
begin
  // HookedObjects and KnownRetranslators always exist here: the hooks only run for proxified
  // objects, THookedObjects.Destroy unproxifies every object it still holds, and
  // KnownRetranslators is freed after HookedObjects.
  if HookedObjects.Find(obj, idx) then
    HookedObjects.Delete(idx);
  RemoveFromKnowRetranslators(obj);
  watch:=FreeWatches;
  while watch<>nil do begin
    if watch^.obj=obj then
      watch^.freed:=True;
    watch:=watch^.next;
  end;
  HookedObjects.Unproxify(obj);
end;

procedure THookedObjects.BeforeDestructionHook;
begin
  // NOTE: this method is declared inside THookedObjects to have access
  // to Self, but because it is used as a hook for other classes' BeforeDestruction,
  // Self will not be an instance of THookedObjects but one of the hooked class.

  ReleaseDestroyedHookedObject(Self);

  // Self has its original class again, so this virtual call reaches the original
  // BeforeDestruction.
  BeforeDestruction;
end;

function THookedObjects.GetBeforeDestructionHookAddress: Pointer;
type
  TBeforeDestructionHook=procedure of object;
var
  m:TBeforeDestructionHook;
begin
  m:=BeforeDestructionHook;
  Result:=TMethod(m).Code;
end;

procedure THookedObjects.FreeInstanceHook;
begin
  // NOTE: this method is declared inside THookedObjects to have access
  // to Self, but because it is used as a hook for other classes' FreeInstance,
  // Self will not be an instance of THookedObjects but one of the hooked class.

  ReleaseDestroyedHookedObject(Self);

  // Self has its original class again, so this virtual call reaches the original
  // FreeInstance.
  FreeInstance;
end;

function THookedObjects.GetFreeInstanceHookAddress: Pointer;
type
  TFreeInstanceHook=procedure of object;
var
  m:TFreeInstanceHook;
begin
  m:=FreeInstanceHook;
  Result:=TMethod(m).Code;
end;

constructor THookedObjects.Create;
begin
  inherited Create;

  interceptorClassDatas:=TList.Create;
end;

destructor THookedObjects.Destroy;
var
  i:Integer;
begin
  for i:=0 to Count-1 do
    Unproxify(TObject(Items[i]));

  for i:=0 to interceptorClassDatas.Count-1 do
    FreeMem(interceptorClassDatas[i]);
  interceptorClassDatas.Free;

  inherited Destroy;
end;

// Returns whether obj is in the list, and in Index its position or where it would be inserted.
// TTP_Retranslator.FirstItemIndexOf does the same binary search; keep the two in step.
function THookedObjects.Find(obj:TObject; var Index:Integer):Boolean;
var
  lo,hi,mid:Integer;
begin
  lo:=0;
  hi:=Count;
  while lo<hi do begin
    mid:=(lo+hi) shr 1;
    if PAnsiChar(List[mid])<PAnsiChar(obj) then
      lo:=mid+1
    else
      hi:=mid;
  end;
  Index:=lo;
  Result:=(lo<Count) and (List[lo]=Pointer(obj));
end;

function THookedObjects.findInterceptorClassData(aClass:TClass):Pointer;
var
  i:Integer;
  proxyClassData:Pointer;
begin
  i:=0;
  Result:=nil;
  while (i<interceptorClassDatas.Count) and (Result=nil) do
  begin
    proxyClassData:=interceptorClassDatas[i];
    if (PProxyClassData(proxyClassData)^.Parent^=aClass) or (PProxyClassData(proxyClassData)^.SelfPtr=aClass) then
      Result:=proxyClassData;

    Inc(i);
  end;
end;

{$ifdef dx_has_VclThemes}
type
  TCustomStyleEngineAccess=
    class(TCustomStyleEngine)
    public
      class property RegisteredStyleHooks;
    end;
{$endif dx_has_VclThemes}

procedure THookedObjects.Proxify(obj:TObject);
const
  growthCapacity=50;
var
  proxyClass:TClass;
  proxyClassData:Pointer;
  objClassData:PProxyClassData;
  size,origSize,classOfs:Integer;
  hookedClassNameLength:Cardinal;
  idx:Integer;
begin
  if not Find(obj, idx) then
  begin
    classOfs:=-vmtSelfPtr;
    proxyClassData:=findInterceptorClassData(obj.ClassType);
    if proxyClassData=nil then
    begin
      // The proxy gets a copy of the original class data (header and virtual method pointers),
      // followed by room for the class name with the '!dx' suffix and a trailing #0.
      // See the following link for the structure of the VMT:
      // http://stackoverflow.com/questions/760513/where-can-i-find-information-on-the-structure-of-the-delphi-vmt
      objClassData:=getClassData(obj.ClassType);
      origSize:=getClassDataSize(obj.ClassType);
      hookedClassNameLength:=Length(objClassData.ClassName^)+3;
      if hookedClassNameLength>255 then
        hookedClassNameLength:=255;
      size:=origSize+Integer(hookedClassNameLength)+2;

      proxyClassData:=AllocMem(size);
      interceptorClassDatas.Add(proxyClassData);

      proxyClass:=TClass(PAnsiChar(proxyClassData) + classOfs);

      // Copy everything from the original class data then do the following adjustments:
      // - Parent points to the address of the original data SelfPtr.
      // - SelfPtr points to ourselves
      // - ClassName points at the room reserved after the copy
      // - ClassName gets a suffix as it helps when debugging
      System.Move(objClassData^, proxyClassData^, origSize);
      PProxyClassData(proxyClassData)^.Parent:=@(objClassData^.SelfPtr);
      PProxyClassData(proxyClassData)^.SelfPtr:=proxyClass;
{$IFDEF dx_ChangeProxyClassname}
      PProxyClassData(proxyClassData)^.ClassName:=PShortString(PAnsiChar(proxyClassData)+origSize);
      System.Move(objClassData^.ClassName^,PProxyClassData(proxyClassData)^.ClassName^,Length(objClassData^.ClassName^)+1);
      SetLength(PProxyClassData(proxyClassData)^.ClassName^,hookedClassNameLength);
      System.Move(AnsiString('!dx'#0),(PAnsiChar(PProxyClassData(proxyClassData)^.ClassName)+hookedClassNameLength+1-3)^,4);
{$ENDIF}

      // Place our BeforeDestruction and FreeInstance virtual methods in the metaclass VMT
      GetBeforeDestructionVmtAddress(proxyClass)^:=GetBeforeDestructionHookAddress;
      GetFreeInstanceVmtAddress(proxyClass)^:=GetFreeInstanceHookAddress;

      {$ifdef dx_has_VclThemes}
      // As we replace the metaclass for the object, the style engine will not
      // know about our new metaclass, and thus we must tell it it exists.
      // (Only up to Delphi XE7, see where dx_has_VclThemes is defined.)
      if TCustomStyleEngineAccess.RegisteredStyleHooks.ContainsKey(obj.ClassType) and
         not TCustomStyleEngineAccess.RegisteredStyleHooks.ContainsKey(proxyClass) then
        TCustomStyleEngine.RegisterStyleHook(proxyClass, TCustomStyleEngineAccess.RegisteredStyleHooks[obj.ClassType].Last);
      {$endif dx_has_VclThemes}
    end
    else
    begin
      proxyClass:=TClass(PAnsiChar(proxyClassData) + classOfs);
    end;

    PPointer(obj)^:=proxyClass;
    Insert(idx, obj);
  end;
end;

function THookedObjects.OriginalClass(obj:TObject):TClass;
var
  idx:Integer;
begin
  if Find(obj, idx) then
    Result:=getClassData(obj)^.Parent^
  else
    Result:=obj.ClassType;
end;

procedure THookedObjects.Unproxify(obj:TObject);
begin
  PPointer(obj)^:=getClassData(obj)^.Parent^;
end;
{$ifdef dx_German_Delphi_fix}
function VclMenusShortCutToText(ShortCut: TShortCut): string;
{$IfDEF dx_has_StringBuilder}
var
  sbShortCut: TStringBuilder;
begin
  HookShortCutToText.Disable;
  try
    // Call original function to get shortcut
{$IFDEF dx_has_dotted_unitnames}
    Result := Vcl.Menus.ShortCutToText(ShortCut);
{$ELSE ~dx_has_dotted_unitnames}
    Result := Menus.ShortCutToText(ShortCut);
{$ENDIF dx_has_dotted_unitnames}

    // Shortcuts are in German by default, so
    // if currently used language is not German: replace the German names by English names
    if not SameText(GetCurrentLanguageCode, 'de') then
      begin
        // Use a Stringbuilder as it is way more performant in replace operations than StringReplace
        sbShortCut := TStringBuilder.Create(Result);
        try
          // Replace German shortcut names
{$IFDEF dx_has_dotted_unitnames}
          sbShortCut.
            Replace(Vcl.Consts.SmkcBkSp, 'BkSp'). // 'Rueck'
            Replace(Vcl.Consts.SmkcEnter, 'Enter'). // 'Eingabe'
            Replace(Vcl.Consts.SmkcSpace, 'Space'). // 'Leer'
            Replace(Vcl.Consts.SmkcPgUp, 'PgUp'). // 'BildAuf'
            Replace(Vcl.Consts.SmkcPgDn, 'PgDn'). // 'BildAb'
            Replace(Vcl.Consts.SmkcEnd, 'End'). // 'Ende'
            Replace(Vcl.Consts.SmkcHome, 'Home'). // 'Pos1'
            Replace(Vcl.Consts.SmkcLeft, 'Left'). // 'Links'
            Replace(Vcl.Consts.SmkcUp, 'Up'). // 'Auf'
            Replace(Vcl.Consts.SmkcRight, 'Right'). // 'Rechts'
            Replace(Vcl.Consts.SmkcDown, 'Down'). // 'Ab'
            Replace(Vcl.Consts.SmkcIns, 'Ins'). // 'Einfg'
            Replace(Vcl.Consts.SmkcDel, 'Del'). // 'Entf'
            Replace(Vcl.Consts.SmkcShift, 'Shift+'). // 'Umsch+'
            Replace(Vcl.Consts.SmkcCtrl, 'Ctrl+'); // 'Strg+'
{$ELSE ~dx_has_dotted_unitnames}
          sbShortCut.
            Replace(Consts.SmkcBkSp, 'BkSp'). // 'Rueck'
            Replace(Consts.SmkcEnter, 'Enter'). // 'Eingabe'
            Replace(Consts.SmkcSpace, 'Space'). // 'Leer'
            Replace(Consts.SmkcPgUp, 'PgUp'). // 'BildAuf'
            Replace(Consts.SmkcPgDn, 'PgDn'). // 'BildAb'
            Replace(Consts.SmkcEnd, 'End'). // 'Ende'
            Replace(Consts.SmkcHome, 'Home'). // 'Pos1'
            Replace(Consts.SmkcLeft, 'Left'). // 'Links'
            Replace(Consts.SmkcUp, 'Up'). // 'Auf'
            Replace(Consts.SmkcRight, 'Right'). // 'Rechts'
            Replace(Consts.SmkcDown, 'Down'). // 'Ab'
            Replace(Consts.SmkcIns, 'Ins'). // 'Einfg'
            Replace(Consts.SmkcDel, 'Del'). // 'Entf'
            Replace(Consts.SmkcShift, 'Shift+'). // 'Umsch+'
            Replace(Consts.SmkcCtrl, 'Ctrl+'); // 'Strg+'
{$ENDIF dx_has_dotted_unitnames}
          Result := sbShortCut.ToString;
        finally
          sbShortCut.Free;
        end;
      end;
  finally
    HookShortCutToText.Enable;
  end;
end;
{$ELSE ~ dx_has_StringBuilder}
begin
  HookShortCutToText.Disable;
  try
    // Call original function to get shortcut
    Result := Menus.ShortCutToText(ShortCut);

    // Shortcuts are in German by default, so
    // if currently used language is not German: replace the German names by English names
    if not SameText(GetCurrentLanguageCode, 'de') then
      begin
        Result := StringReplace(Result, Consts.SmkcBkSp, 'BkSp', []); // 'Rueck'
        Result := StringReplace(Result, Consts.SmkcEnter, 'Enter', []); // 'Eingabe'
        Result := StringReplace(Result, Consts.SmkcSpace, 'Space', []); // 'Leer'
        Result := StringReplace(Result, Consts.SmkcPgUp, 'PgUp', []); // 'BildAuf'
        Result := StringReplace(Result, Consts.SmkcPgDn, 'PgDn', []); // 'BildAb'
        Result := StringReplace(Result, Consts.SmkcEnd, 'End', []); // 'Ende'
        Result := StringReplace(Result, Consts.SmkcHome, 'Home', []); // 'Pos1'
        Result := StringReplace(Result, Consts.SmkcLeft, 'Left', []); // 'Links'
        Result := StringReplace(Result, Consts.SmkcUp, 'Up', []); // 'Auf'
        Result := StringReplace(Result, Consts.SmkcRight, 'Right', []); // 'Rechts'
        Result := StringReplace(Result, Consts.SmkcDown, 'Down', []); // 'Ab'
        Result := StringReplace(Result, Consts.SmkcIns, 'Ins', []); // 'Einfg'
        Result := StringReplace(Result, Consts.SmkcDel, 'Del', []); // 'Entf'
        Result := StringReplace(Result, Consts.SmkcShift, 'Shift+', []); // 'Umsch+'
        Result := StringReplace(Result, Consts.SmkcCtrl, 'Ctrl+', []); // 'Strg+'
      end;
  finally
    HookShortCutToText.Enable;
  end;
end;
{$ENDIF dx_has_StringBuilder}
{$endif dx_German_Delphi_fix}

{$IFDEF dx_SupportsResources}
{ TResourceFileInfo }

constructor TResourceFileInfo.Create(const _ResourceName, _ResourceType: string);
begin
  inherited Create;
  ResourceName := _ResourceName;
  ResourceType := _ResourceType;
end;
{$ENDIF dx_SupportsResources}

var
  param0:string;

initialization
  {$ifdef DXGETTEXTDEBUG}
  {$ifdef MSWINDOWS}
  MessageBox (0,'gnugettext.pas debugging is enabled. Turn it off before releasing this piece of software.','Information',MB_OK);
  {$endif}
  {$ifdef LINUX}
  writeln (stderr,'gnugettext.pas debugging is enabled. Turn it off before releasing this piece of software.');
  {$endif}
  {$endif}
  {$ifdef FPC}
    {$ifdef LINUX}
      SetLocale(LC_ALL, '');
      SetCWidestringManager;
    {$endif LINUX}
  {$endif FPC}
  // Get DLL/shared object filename
  SetLength(ExecutableFilename, 300); // MAX_PATH ?
  {$ifdef MSWINDOWS}
  SetLength(ExecutableFilename, GetModuleFileName(HInstance,
    PChar(ExecutableFilename), Length(ExecutableFilename)));
  {$endif}
  {$ifdef LINUX}
  if ModuleIsLib or ModuleIsPackage then
  begin
    // This line has not been tested on Linux, yet, but should work.
    SetLength(ExecutableFilename, GetModuleFileName(0, PChar(ExecutableFilename),
      Length(ExecutableFilename)));
  end else
    ExecutableFilename:=Paramstr(0);
  {$endif}
  FileLocator:=TFileLocator.Create;
  FileLocator.Analyze;
  ResourceStringDomainList:=TStringList.Create;
  ResourceStringDomainList.Add(DefaultTextDomain);
  ResourceStringDomainListCS:=TMultiReadExclusiveWriteSynchronizer.Create;
  ComponentDomainList:=TStringList.Create;
  ComponentDomainList.Add(DefaultTextDomain);
  ComponentDomainListCS:=TMultiReadExclusiveWriteSynchronizer.Create;
  DefaultInstance:=TGnuGettextInstance.Create;
  {$ifdef MSWINDOWS}
  Win32PlatformIsUnicode := (Win32Platform = VER_PLATFORM_WIN32_NT);
  {$endif}

  // replace Borlands LoadResString with gettext enabled version:
  {$ifdef UNICODE}
  HookLoadResString:=THook.Create (@system.LoadResString, @LoadResStringW);
  {$else}
  HookLoadResString:=THook.Create (@system.LoadResString, @LoadResStringA);
  {$endif}
  HookLoadStr:=THook.Create (@sysutils.LoadStr, @SysUtilsLoadStr);
  HookFmtLoadStr:=THook.Create (@sysutils.FmtLoadStr, @SysUtilsFmtLoadStr);
{$ifdef dx_German_Delphi_fix}
  // Create hook for Vcl.Menus.ShortCutToText to translate shortcut strings.
{$IFDEF dx_has_dotted_unitnames}
  HookShortCutToText := THook.Create(@Vcl.Menus.ShortCutToText, @VclMenusShortCutToText);
{$ELSE ~dx_has_dotted_unitnames}
  HookShortCutToText := THook.Create(@Menus.ShortCutToText, @VclMenusShortCutToText);
{$ENDIF dx_has_dotted_unitnames}
{$endif dx_German_Delphi_fix}
  param0:=lowercase(extractfilename(paramstr(0)));
  if (param0<>'delphi32.exe') and (param0<>'kylix') and (param0<>'bds.exe') then
    begin
      HookIntoResourceStrings (AutoCreateHooks,false);
{$ifdef dx_German_Delphi_fix}
      HookShortCutToText.Enable;
{$endif dx_German_Delphi_fix}
    end;
  param0:='';

  HookedObjects:=THookedObjects.Create;
  KnownRetranslators:=TList.Create;

finalization
  FreeAndNil (DefaultInstance);
  FreeAndNil (ResourceStringDomainListCS);
  FreeAndNil (ResourceStringDomainList);
  FreeAndNil (ComponentDomainListCS);
  FreeAndNil (ComponentDomainList);
  FreeAndNil (HookFmtLoadStr);
  FreeAndNil (HookLoadStr);
  FreeAndNil (HookLoadResString);
  FreeAndNil (FileLocator);
  FreeAndNil (HookedObjects);
  FreeAndNil (KnownRetranslators);
{$ifdef dx_German_Delphi_fix}
  FreeAndNil (HookShortCutToText);
{$endif dx_German_Delphi_fix}

{$ENDIF}
end.

