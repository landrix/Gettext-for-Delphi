unit PreferencesUi;
(****************************************************************)
(*                                                              *)
(*  (C) Copyright by Lars B. Dybdahl                            *)
(*  E-mail: Lars@dybdahl.dk, phone +45 70201241                 *)
(*  You received this file under the Mozilla Public License 1.1 *)
(*                                                              *)
(*  See http://dxgettext.po.dk/ for more information            *)
(*                                                              *)
(****************************************************************)

interface

uses
  Windows, Messages, SysUtils, Variants, Classes, Graphics, Controls, Forms,
  Dialogs, StdCtrls, ExtCtrls, Buttons, ComCtrls, ImgList,
  u_dzVclUtils;

type
  TButtonedEdit = class(TdzButtonedEdit)
  end;

type
  TFormPreferences = class(TForm)
    LabelPath: TStaticText;
    ButtonOK: TButton;
    ButtonCancel: TButton;
    GroupBoxStartupSettings: TGroupBox;
    ComboBoxParallelTranslation: TComboBox;
    LabelParallelTranslation: TLabel;
    l_OpenFile: TLabel;
    CheckBoxStartupAddStdLabels: TCheckBox;
    GroupBoxTranslationTest: TGroupBox;
    l_ApplicationExeFilename: TLabel;
    ed_ApplicationExeFilename: TButtonedEdit;
    l_MoFilename: TLabel;
    ed_MoFilename: TButtonedEdit;
    l_msgfmtexe: TLabel;
    ed_msgfmtexe: TButtonedEdit;
    l_msgcatexe: TLabel;
    ed_msgcatexe: TButtonedEdit;
    b_CheckMsgCat: TButton;
    CheckBoxApplySettingsAtStartup: TCheckBox;
    CheckBoxAutoUpgrade: TCheckBox;
    grp_SaveSettings: TGroupBox;
    chk_WrapAtNCharacters: TCheckBox;
    ed_WrapLinesAfter: TEdit;
    chk_ShowStatus: TCheckBox;
    groupTranslationMemory: TGroupBox;
    CheckBoxTranslationMemory: TCheckBox;
    edMaxMemoryFileSize: TLabeledEdit;
    edCompareAccuracy: TLabeledEdit;
    edSuggestionsNumber: TLabeledEdit;
    udWrap: TUpDown;
    udMaxMemoryFSize: TUpDown;
    unMemCopmAccur: TUpDown;
    udMemSuggNum: TUpDown;
    EditFilenameToOpen: TButtonedEdit;
    ilOpenFile: TImageList;
    gbSymbols: TGroupBox;
    memSpecialChars: TMemo;
    b_Default: TButton;
    l_ListOfChars: TLabel;
    edSymbolsFontSize: TLabeledEdit;
    udSymbolsFontSize: TUpDown;
    grp_TranslationRepositiory: TGroupBox;
    l_TransRepDir: TLabel;
    ed_TransRepDir: TButtonedEdit;
    gb_ExternalEditor: TGroupBox;
    l_ExternalEditor: TLabel;
    cb_ExternalEditorUseLineNumbers: TCheckBox;
    ed_ExternalEditor: TButtonedEdit;
    cb_UseGetTextDefaultFormatting: TCheckBox;
    procedure FormCreate(Sender: TObject);
    procedure ButtonOKClick(Sender: TObject);
    procedure ButtonBrowseExenameClick(Sender: TObject);
    procedure ed_MoFilenameRightButtonClick(Sender: TObject);
    procedure chk_WrapAtNCharactersClick(Sender: TObject);
    procedure CheckBoxTranslationMemoryClick(Sender: TObject);
    procedure EditFilenameToOpenRightButtonClick(Sender: TObject);
    procedure ed_ExternalEditorRightButtonClick(Sender: TObject);
    procedure ed_TransRepDirRightButtonClick(Sender: TObject);
    procedure ed_msgfmtexeRightButtonClick(Sender: TObject);
    procedure ed_msgcatexeRightButtonClick(Sender: TObject);
    procedure b_CheckMsgCatClick(Sender: TObject);
    procedure b_DefaultClick(Sender: TObject);
    procedure cb_UseGetTextDefaultFormattingClick(Sender: TObject);
  private
    procedure SelectFile(_ed: TCustomEdit; _Filter: string);
  public
  end;

implementation

uses
  System.UITypes, // If you get a compile error here, add System.UITypes=Types to the project's unit aliases.
  gnugettext, AppSettings, GoogleTranslate, Menus, xgettexttools;

{$R *.dfm}

procedure TFormPreferences.SelectFile(_ed: TCustomEdit; _Filter: string);
var
  od:TOpenDialog;
begin
  od := TOpenDialog.Create(self);
  try
    od.FileName := _ed.Text;
    od.Filter := _Filter;
    if od.Execute then begin
      _ed.Text := od.FileName;
    end;
  finally
    FreeAndNil(od);
  end;
end;

procedure TFormPreferences.ed_MoFilenameRightButtonClick(Sender: TObject);
begin
  SelectFile(ed_MoFilename, _('MO files (*.mo)') + '|*.mo');
end;

procedure TFormPreferences.ed_msgfmtexeRightButtonClick(Sender: TObject);
begin
  SelectFile(ed_msgfmtexe, _('Executables (*.exe)') + '|*.exe');
end;

procedure TFormPreferences.ed_msgcatexeRightButtonClick(Sender: TObject);
begin
  SelectFile(ed_msgcatexe, _('Executables (*.exe)') + '|*.exe');
end;

procedure TFormPreferences.b_CheckMsgCatClick(Sender: TObject);
var
  Exe, FullPath, Error: string;
  Works: Boolean;
begin
  // with the paths as they are in the dialog, not yet saved
  Exe := ResolveMsgCatExe(ed_msgcatexe.Text, ed_msgfmtexe.Text);
  if not TryFindMsgCat(Exe, FullPath) then begin
    MessageDlg(Format(_('%s was not found.'), [Exe]), mtWarning, [mbOK], 0);
    Exit;
  end;
  // it must really work as msgcat, not be e.g. msgfmt.exe or a GUI program picked by mistake
  Screen.Cursor := crHourGlass;
  try
    Works := CheckMsgCatWorks(FullPath, Error);
  finally
    Screen.Cursor := crDefault;
  end;
  if Works then
    MessageDlg(_('msgcat.exe was found and works:') + sLineBreak + FullPath, mtInformation, [mbOK], 0)
  else
    MessageDlg(Format(_('%s was found, but it does not work as GNU msgcat:'), [FullPath]) + sLineBreak + Error,
      mtWarning, [mbOK], 0);
end;

procedure TFormPreferences.ed_TransRepDirRightButtonClick(Sender: TObject);
var
  dir: string;
begin
  dir := ed_TransRepDir.Text;
  if dzSelectDirectory(dir, Self) then
    ed_TransRepDir.Text := dir;
end;

procedure TFormPreferences.ed_ExternalEditorRightButtonClick(Sender: TObject);
begin
  SelectFile(ed_ExternalEditor, _('Executables (*.exe)') + '|*.exe');
end;

procedure TFormPreferences.ButtonBrowseExenameClick(Sender: TObject);
begin
  SelectFile(ed_ApplicationExeFilename, _('Executables (*.exe)') + '|*.exe');
end;

procedure TFormPreferences.ButtonOKClick(Sender: TObject);

  function GetSelectedTranslation: string;
  var
    Idx: Integer;
    i: Integer;
    s: string;
  begin
    Result := '';
    Idx := ComboBoxParallelTranslation.ItemIndex;
    if Idx > 0 then begin
      s := ComboBoxParallelTranslation.Items[Idx];
      for i := Low(TRANSLATION_ARR) to High(TRANSLATION_ARR) do begin
        if SameText(s, StripHotkey(TRANSLATION_ARR[i].Caption)) then begin
          Result := TRANSLATION_ARR[i].GTString;
          exit;
        end;
      end;
    end;
  end;

  var SpecCharsList : TStringList;

begin
  SetSetting ('Startup','Enabled',CheckBoxApplySettingsAtStartup.Checked);
  SetSetting ('Startup','AutoCreateLabels',CheckBoxStartupAddStdLabels.Checked);
  SetSetting ('Startup','OpenFilename',trim(EditFilenameToOpen.Text));
  SetSetting ('Startup','ParallelTranslation', GetSelectedTranslation());
  SetSetting ('Startup','AutoUpgrade',CheckBoxAutoUpgrade.Checked);
  SetSetting ('GUI', 'ShowStatus', chk_ShowStatus.Checked);
  SetSetting ('Application','ExeFilename', ed_ApplicationExeFilename.Text);
  SetSetting ('Application','MoFilename', ed_MoFilename.Text);
  SetSetting ('Application','MsgFmtExe', ed_msgfmtexe.Text);
  SetSetting ('Application','MsgCatExe', ed_msgcatexe.Text);
  SetSetting ('Application','ExternalEditorFilename', ed_ExternalEditor.Text);
  SetSetting ('Application','ExternalEditorUseLineNumbers', cb_ExternalEditorUseLineNumbers.Checked);

  SetSetting ('Save', 'UseGetTextDefaultFormatting', cb_UseGetTextDefaultFormatting.Checked);
  if chk_WrapAtNCharacters.Checked then
  begin
    SetSetting ('Save', 'WrapAfter', ed_WrapLinesAfter.Text);
  end
  else
  begin
    SetSetting ('Save', 'WrapAfter', '0');
  end;

  // Set all translation memory settings
  SetSetting ('MemoryTranslation','TranslationMemory',CheckBoxTranslationMemory.Checked);
  if CheckBoxTranslationMemory.Checked then begin
    SetSetting ('MemoryTranslation','MaxMemoryFileSize',edMaxMemoryFileSize.Text);
    SetSetting ('MemoryTranslation','SuggestionsAccuracy',edCompareAccuracy.Text);
    SetSetting ('MemoryTranslation','SuggestionsNumber',edSuggestionsNumber.Text);
  end;

  // Special chars settings
  SpecCharsList := TStringList.Create;
  try
    SpecCharsList.Assign(memSpecialChars.Lines);
    SaveList('SpecialChars', SpecCharsList);
  finally
    FreeAndNil(SpecCharsList);
  end;
  SetSetting ('SpecialChars','FontSize',IntToStr(udSymbolsFontSize.Position));

  SetSetting('TranslationRepository', 'Directory', ed_TransRepDir.Text);

  Close;
end;

procedure TFormPreferences.b_DefaultClick(Sender: TObject);
begin
  memSpecialChars.Lines.Clear;
  memSpecialChars.Lines.Add(#167#169#174#183'$'#8364#8470); // do not translate
  memSpecialChars.Lines.Add(#186#185#178#179#170#176); // do not translate
  memSpecialChars.Lines.Add(#188#189#8531#8532#190#8539#8540#8541#8542#8453); // do not translate
  memSpecialChars.Lines.Add(#215#247#708#709#8240); // do not translate
  memSpecialChars.Lines.Add(#8804#8805#8801#8800#8776#8734#177); // do not translate
  memSpecialChars.Lines.Add(#8226#171#8212#187#8211); // do not translate
  memSpecialChars.Lines.Add(#8592#8593#8594#8595#8596#8597); // do not translate
  memSpecialChars.Lines.Add(#8710#8706#181#8721#8467); // do not translate
  memSpecialChars.Lines.Add(#9792#9794#9786#9787); // do not translate
end;

procedure TFormPreferences.cb_UseGetTextDefaultFormattingClick(Sender: TObject);
begin
  chk_WrapAtNCharacters.Enabled := not cb_UseGetTextDefaultFormatting.Checked;
  if not chk_WrapAtNCharacters.Enabled then
  begin
    chk_WrapAtNCharacters.Checked := False;
  end;
end;

procedure TFormPreferences.CheckBoxTranslationMemoryClick(Sender: TObject);
var i : Integer;
begin
   For i:=0 To groupTranslationMemory.ControlCount-1 Do
    groupTranslationMemory.Controls[i].Enabled := CheckBoxTranslationMemory.Checked;
  CheckBoxTranslationMemory.Enabled := true;
end;

procedure TFormPreferences.chk_WrapAtNCharactersClick(Sender: TObject);
begin
  ed_WrapLinesAfter.Enabled := chk_WrapAtNCharacters.Checked;
end;

procedure TFormPreferences.EditFilenameToOpenRightButtonClick(Sender: TObject);
begin
  SelectFile(EditFilenameToOpen, _('PO files (*.po)') + '|*.po');
end;

procedure TFormPreferences.FormCreate(Sender: TObject);

  function SelectConfiguredTranslation(pt: string): integer;
  var
    i: Integer;
    s: string;
  begin
    Result := 0;

    for i := Low(TRANSLATION_ARR) to High(TRANSLATION_ARR) do begin
      if SameText(TRANSLATION_ARR[i].GTString, pt) then begin
        s := StripHotkey(TRANSLATION_ARR[i].Caption);
        break;
      end;
    end;

    for i := 0 to ComboBoxParallelTranslation.Items.Count - 1 do begin
      if ComboBoxParallelTranslation.Items[i] = s then begin
        Result := i;
        break;
      end;
    end;
  end;

var
  i:integer;
  pt:string;
  SpecChars : TStringList;
begin
  TranslateComponent (self);
  LabelPath.Caption:=format(_('Settings file: %s'),[GetIniFilename]);

  for i:= Low(TRANSLATION_ARR) to High(TRANSLATION_ARR) do
    ComboBoxParallelTranslation.Items.Add(StripHotkey(TRANSLATION_ARR[i].Caption));

  CheckBoxApplySettingsAtStartup.Checked:=GetSettingStartupAutoCreateLabels;
  CheckBoxStartupAddStdLabels.Checked:=GetSettingStartupActionsEnabled;
  CheckBoxAutoUpgrade.Checked:=GetSettingStartupAutoUpgrade;
  CheckBoxTranslationMemory.Checked := GetSettingTranslationMemory;
  chk_ShowStatus.Checked := GetSettingShowStatus;
  pt := GetSettingStartupParallelTranslation;
  EditFilenameToOpen.Text:=GetSettingStartupOpenFilename;
  ed_ApplicationExeFilename.Text := GetSettingApplicationExeFilename;
  ed_MoFilename.Text := GetSettingApplicationMoFilename;
  ed_msgfmtexe.Text := GetSettingApplicationMsgFmtExe;
  ed_msgcatexe.Text := GetSettingApplicationMsgCatExe;

  ed_ExternalEditor.Text := GetSettingApplicationExternalEditorFilename;
  cb_ExternalEditorUseLineNumbers.Checked := GetSettingApplicationExternalEditorUseLineNumbers;

  cb_UseGetTextDefaultFormatting.Checked := GetSettingUseGetTextDefaultFormatting;
  i := GetSettingSaveWrapAfter;
  chk_WrapAtNCharacters.Checked := (i <> 0);
  if i =0 then
    i := 70;
  // ed_WrapLinesAfter.Text := IntToStr(i);
  udWrap.Position := i;

  ComboBoxParallelTranslation.ItemIndex := SelectConfiguredTranslation(pt);

  // translations memory settings
  CheckBoxTranslationMemory.Checked := GetSettingTranslationMemory;
  udMaxMemoryFSize.Position := GetSettingMemoryFileSize;
  unMemCopmAccur.Position := GetSettingMemorySuggestionsAccuracy;
  udMemSuggNum.Position := GetSettingMemorySuggestionsNumber;

  // special chars settings
  udSymbolsFontSize.Position := GetSettingSpecCharsFontSize;
  SpecChars := TStringList.Create;
  try
    memSpecialChars.Lines.Clear;
    ReadList('SpecialChars', SpecChars);
    memSpecialChars.Lines.Assign(SpecChars);
  finally
    FreeAndNil(SpecChars);
  end;

  CheckBoxTranslationMemoryClick(Sender);

  ed_TransRepDir.Text := GetSettingTranslationRepositoryDir;

  TEdit_SetAutocomplete(EditFilenameToOpen);
  TEdit_SetAutocomplete(ed_ApplicationExeFilename);
  TEdit_SetAutocomplete(ed_MoFilename);
  TEdit_SetAutocomplete(ed_msgfmtexe);
  TEdit_SetAutocomplete(ed_msgcatexe);
  TEdit_SetAutocomplete(ed_ExternalEditor);
  TEdit_SetAutocomplete(ed_TransRepDir);
end;

end.