unit TestActionRetranslation;

{ Unit tests for translating a button whose caption comes from an action.

  TranslateProperties skips an object that has an action assigned: its texts come from the action,
  which is translated instead (usually with the form that owns it), and the action link passes
  them on to the button. So translating such a button on its own changes nothing.

  The realistic case: the form, with the action, the button and a label, is translated with the
  domain bla in English, which has no translation, so everything keeps its text. Clicking the
  button executes the action, whose handler switches the language and retranslates the whole form,
  while the button's click is being handled. bla.po translates "German" -> "Deutsch" and
  "Hello" -> "Hallo". }

interface

uses
  SysUtils,
  Classes,
  Forms,
  StdCtrls,
  Actions,
  ActnList,
  TestFramework,
  gnugettext;

type
  TTestActionRetranslation = class(TTestCase)
  private
    FInstance: TGnuGettextInstance;
    FForm: TForm;
    FAction: TAction;
    FButton: TButton;
    FLabel: TLabel;
    // the language the action's handler switches to
    FNewLanguage: string;
    FExecuted: Integer;
    procedure ActionExecute(Sender: TObject);
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    procedure TestControlWithActionIsSkipped;
    procedure TestRetranslateFromActionHandler;
    procedure TestRetranslateBackAndForth;
  end;

implementation

uses
  TestEmptyToEmpty;

{ TTestActionRetranslation }

procedure TTestActionRetranslation.SetUp;
var
  ActionList: TActionList;
begin
  inherited;
  FInstance := TGnuGettextInstance.Create('en');
  FInstance.bindtextdomain('bla', LocaleDir);
  FForm := TForm.CreateNew(nil);
  FForm.Name := 'f_Test';
  ActionList := TActionList.Create(FForm);
  ActionList.Name := 'TheActionList';
  FAction := TAction.Create(FForm);
  FAction.Name := 'act_German';
  FAction.ActionList := ActionList;
  FAction.Caption := 'German';
  FAction.OnExecute := ActionExecute;
  FButton := TButton.Create(FForm);
  FButton.Name := 'b_German';
  FButton.Parent := FForm;
  FButton.Action := FAction;
  FLabel := TLabel.Create(FForm);
  FLabel.Name := 'l_Hello';
  FLabel.Parent := FForm;
  FLabel.Caption := 'Hello';
  FExecuted := 0;
end;

procedure TTestActionRetranslation.TearDown;
begin
  FreeAndNil(FForm);
  FreeAndNil(FInstance);
  inherited;
end;

procedure TTestActionRetranslation.ActionExecute(Sender: TObject);
begin
  Inc(FExecuted);
  FInstance.UseLanguage(FNewLanguage);
  FInstance.RetranslateComponent(FForm, 'bla');
end;

procedure TTestActionRetranslation.TestControlWithActionIsSkipped;
begin
  // translated on its own, without its action, the button keeps the action's caption
  FInstance.UseLanguage('de');
  FInstance.TranslateComponent(FButton, 'bla');
  CheckEquals('German', FButton.Caption);
  CheckEquals('German', FAction.Caption);
end;

procedure TTestActionRetranslation.TestRetranslateFromActionHandler;
begin
  FInstance.TranslateComponent(FForm, 'bla');
  CheckEquals('German', FButton.Caption, 'before');
  CheckEquals('Hello', FLabel.Caption, 'before');
  FNewLanguage := 'de';
  FButton.Click;
  CheckEquals(1, FExecuted, 'the click did not execute the action');
  CheckEquals('Deutsch', FAction.Caption);
  CheckEquals('Deutsch', FButton.Caption);
  CheckEquals('Hallo', FLabel.Caption);
  // the button is still linked to the action
  CheckSame(FAction, FButton.Action);
end;

procedure TTestActionRetranslation.TestRetranslateBackAndForth;
begin
  FInstance.TranslateComponent(FForm, 'bla');
  FNewLanguage := 'de';
  FButton.Click;
  CheckEquals('Deutsch', FButton.Caption);
  FNewLanguage := 'en';
  FButton.Click;
  CheckEquals('German', FButton.Caption);
  CheckEquals('Hello', FLabel.Caption);
  FNewLanguage := 'de';
  FButton.Click;
  CheckEquals(3, FExecuted);
  CheckEquals('Deutsch', FButton.Caption);
  CheckEquals('Hallo', FLabel.Caption);
end;

initialization
  RegisterTest(TTestActionRetranslation.Suite);
end.
