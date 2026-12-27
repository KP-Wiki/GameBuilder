unit UnitBuilder;
interface
uses
  System.Classes,
  Vcl.Forms, Vcl.StdCtrls, Vcl.Controls, Vcl.ExtCtrls,
  KM_BuilderManager, KM_BuilderCommon;


type
  TForm1 = class(TForm)
    meLog: TMemo;
    btnStop: TButton;
    pnlBuildSteps: TPanel;
    pnlBuildScenarios: TPanel;
    meInfo: TMemo;
    Label1: TLabel;
    Label2: TLabel;
    Label3: TLabel;
    Label4: TLabel;
    btnBuildAllProjects: TButton;
    Label5: TLabel;
    rgBuildConfiguration: TRadioGroup;
    btnCommitEverything: TButton;
    procedure FormCreate(Sender: TObject);
    procedure btnStopClick(Sender: TObject);
    procedure btnStepClick(Sender: TObject);
    procedure btnScenarioClick(Sender: TObject);
    procedure btnBuildAllProjectsClick(Sender: TObject);
    procedure rgBuildConfigurationClick(Sender: TObject);
    procedure btnCommitEverythingClick(Sender: TObject);
  private
    fGame: TKMBuilderGame;
    fBuilderManager: TKMBuilderManager;
    fScenarioButton: array {Scenario} of TButton;
    fStepButton: array {Step} of TButton;
    fStepPanel: array {Step} of TPanel;
    fDefaultBuildConfiguration: TKMBuildConfiguration;

    fRunStartTick: Cardinal;
    fInsideStep: Boolean;

    procedure CreateButtons;
    procedure ControlsEnable(aFlag: Boolean);
    procedure UpdateStepVisibility(aScenario: Integer);
    procedure ResetRunState;
    function GetTimestampPrefix: string;
    procedure LogAppend(const aText: string = '');
    procedure LogAppendVerbose(const aText: string = '');
    procedure HandleBuilderLog(aText: string);
    procedure HandleBuilderLogVerbose(aText: string);
    procedure HandleBuilderStepBegin(aStep: Integer);
    procedure HandleBuilderStepDone(aStep: Integer; aTimeMsec: Integer);
    procedure HandleBuilderStepFail(aStep: Integer; aTimeMsec: Integer);
    procedure HandleBuilderScenarioDone;
    procedure HandleBuildMouseEnter(Sender: TObject);
    procedure HandleBuildMouseLeave(Sender: TObject);
  end;


implementation
uses
  System.SysUtils, System.StrUtils,
  Winapi.Windows,
  Vcl.Graphics,
  KromUtils;


{$R *.dfm}


{ TForm1 }
procedure TForm1.FormCreate(Sender: TObject);
begin
  if FileExists('KaM_Remake.dpr') then
    fGame := bgKMR
  else
  if FileExists('KnightsProvince.dpr') then
    fGame := bgKP;

  fDefaultBuildConfiguration := bcDebug;

  fBuilderManager := TKMBuilderManager.Create(fGame, HandleBuilderLog, HandleBuilderLogVerbose, HandleBuilderStepBegin, HandleBuilderStepDone, HandleBuilderStepFail, HandleBuilderScenarioDone);

  meInfo.Text := fBuilderManager.GetInfo;

  CreateButtons;

  LogAppendVerbose('');
  LogAppend(DateTimeToStr(Now));
  LogAppend(DupeString('-', 40));
end;


procedure TForm1.CreateButtons;
begin
  pnlBuildScenarios.Caption := '';
  SetLength(fScenarioButton, fBuilderManager.GetScenarioCount);
  for var I := 0 to fBuilderManager.GetScenarioCount - 1 do
  begin
    fScenarioButton[I] := TButton.Create(pnlBuildScenarios);
    fScenarioButton[I].Parent := pnlBuildScenarios;
    fScenarioButton[I].Top := 28 * Ord(I);
    fScenarioButton[I].Width := pnlBuildScenarios.Width;
    fScenarioButton[I].Height := 25;
    fScenarioButton[I].Caption := fBuilderManager.GetScenarioName(I);
    fScenarioButton[I].Tag := Ord(I);
    fScenarioButton[I].OnMouseEnter := HandleBuildMouseEnter;
    fScenarioButton[I].OnMouseLeave := HandleBuildMouseLeave;
    fScenarioButton[I].OnClick := btnScenarioClick;
  end;

  pnlBuildSteps.Caption := '';
  SetLength(fStepButton, fBuilderManager.GetStepCount);
  SetLength(fStepPanel, fBuilderManager.GetStepCount);
  for var I := 0 to fBuilderManager.GetStepCount - 1 do
  begin
    fStepButton[I] := TButton.Create(pnlBuildSteps);
    fStepButton[I].Parent := pnlBuildSteps;
    fStepButton[I].Top := 28 * Ord(I);
    fStepButton[I].Width := pnlBuildSteps.Width - 80;
    fStepButton[I].Height := 25;
    fStepButton[I].Caption := fBuilderManager.GetStepName(I);
    fStepButton[I].Tag := Ord(I);
    fStepButton[I].OnClick := btnStepClick;

    fStepPanel[I] := TPanel.Create(pnlBuildSteps);
    fStepPanel[I].Parent := pnlBuildSteps;
    fStepPanel[I].Left := pnlBuildSteps.Width - 72;
    fStepPanel[I].Top := 28 * Ord(I);
    fStepPanel[I].Width := 72;
    fStepPanel[I].Height := 25;
    fStepPanel[I].Caption := '-';
    fStepPanel[I].Color := $CCCCCC;
    fStepPanel[I].BevelKind := bkFlat;
    fStepPanel[I].BevelOuter := bvNone;
    fStepPanel[I].ParentBackground := False;
    fStepPanel[I].ParentColor := False;
  end;
end;


procedure TForm1.ResetRunState;
begin
  fRunStartTick := GetTickCount;
  fInsideStep := False;
  LogAppend(DupeString('-', 40));

  ControlsEnable(False);

  for var I := 0 to fBuilderManager.GetStepCount - 1 do
    fStepPanel[I].Color := $808080;

  meInfo.Text := fBuilderManager.GetInfo;
end;


function TForm1.GetTimestampPrefix: string;
begin
  if fRunStartTick = 0 then
    Result := ''
  else
  begin
    var timeSec := Round((GetTickCount - fRunStartTick) / 1000);
    Result := Format('[%.2d:%.2d] ', [timeSec div 60, timeSec mod 60]);
  end;
end;


procedure TForm1.LogAppend(const aText: string = '');
begin
  var line := GetTimestampPrefix + aText;

  var sw := TStreamWriter.Create(ChangeFileExt(Application.ExeName, '.log'), True);
  sw.WriteLine(line);
  sw.Free;

  meLog.Lines.Append(line);
end;


procedure TForm1.LogAppendVerbose(const aText: string = '');
begin
  var line := GetTimestampPrefix + aText;

  var sw := TStreamWriter.Create(ChangeFileExt(Application.ExeName, '.log'), True);
  sw.WriteLine(line);
  sw.Free;
end;


procedure TForm1.HandleBuilderStepBegin(aStep: Integer);
begin
  TThread.Synchronize(nil,
    procedure
    begin
      meInfo.Text := fBuilderManager.GetInfo;

      LogAppend('----------');
      LogAppend(Format('%s:', [fBuilderManager.GetStepName(aStep)]));

      fInsideStep := True;
      fStepPanel[aStep].Color := $80FFFF; // Yellow
    end);
end;


procedure TForm1.HandleBuilderStepDone(aStep: Integer; aTimeMsec: Integer);
begin
  TThread.Synchronize(nil,
    procedure
    begin
      meInfo.Text := fBuilderManager.GetInfo;

      LogAppend('Done');

      fInsideStep := False;
      fStepPanel[aStep].Caption := Format('%.1fsec', [aTimeMsec / 1000]);
      fStepPanel[aStep].Color := $80FF80; // Green
    end);
end;


procedure TForm1.HandleBuilderStepFail(aStep: Integer; aTimeMsec: Integer);
begin
  TThread.Synchronize(nil,
    procedure
    begin
      meInfo.Text := fBuilderManager.GetInfo;

      LogAppend(Format('FAIL "%s"', [fBuilderManager.GetStepName(aStep)]));

      fInsideStep := False;
      fStepPanel[aStep].Caption := Format('%.1fsec', [aTimeMsec / 1000]);
      fStepPanel[aStep].Color := $8080FF; // Red
    end);
end;


procedure TForm1.UpdateStepVisibility(aScenario: Integer);
begin
  var btnShowCount := 0;
  for var I := 0 to fBuilderManager.GetStepCount - 1 do
  begin
    var btnShow := (aScenario = -1) or fBuilderManager.GetScenarioContainsStep(aScenario, I);

    btnShowCount := btnShowCount + Ord(btnShow);
    fStepButton[I].Visible := btnShow;
  end;

  LogAppendVerbose(Format('Showing %d/%d buttons', [btnShowCount, fBuilderManager.GetStepCount]));
end;


procedure TForm1.HandleBuilderScenarioDone;
begin
  TThread.Synchronize(nil,
    procedure
    begin
      ControlsEnable(True);

      LogAppend('----------');

      LogAppend('RESULT: SUCCESS');
    end);
end;


procedure TForm1.HandleBuilderLog(aText: string);
begin
  TThread.Synchronize(nil,
    procedure
    begin
      var line := aText;
      if fInsideStep then
        line := '| ' + line;

      LogAppend(line);
    end);
end;


procedure TForm1.HandleBuilderLogVerbose(aText: string);
begin
  TThread.Synchronize(nil,
    procedure
    begin
      var line := aText;
      if fInsideStep then
        line := '| ' + line;

      LogAppendVerbose(line);
    end);
end;


procedure TForm1.ControlsEnable(aFlag: Boolean);
  procedure Toggle(aControl: TWinControl; var aBtnCount: Integer);
  begin
    for var I := 0 to aControl.ControlCount - 1 do
      if (aControl.Controls[I] is TButton) and (aControl.Controls[I] <> btnStop) then
      begin
        (aControl.Controls[I] as TButton).Enabled := aFlag;
        Inc(aBtnCount);
      end;
  end;
begin
  var btnCount := 0;
  Toggle(Self, btnCount);
  Toggle(pnlBuildScenarios, btnCount);

  LogAppendVerbose(Format('Toggled %d buttons', [btnCount]));
end;


procedure TForm1.HandleBuildMouseEnter(Sender: TObject);
begin
  if fInsideStep then Exit;

  var buildConfig := TButton(Sender).Tag;

  rgBuildConfiguration.ItemIndex := Ord(fBuilderManager.GetScenarioConfiguration(buildConfig)) - 1;
  UpdateStepVisibility(buildConfig);
end;


procedure TForm1.HandleBuildMouseLeave(Sender: TObject);
begin
  if fInsideStep then Exit;
  if not (Sender as TButton).Enabled then Exit;

  rgBuildConfiguration.ItemIndex := Ord(fDefaultBuildConfiguration) - 1;
  UpdateStepVisibility(-1);
end;


procedure TForm1.rgBuildConfigurationClick(Sender: TObject);
begin
  fDefaultBuildConfiguration := TKMBuildConfiguration(rgBuildConfiguration.ItemIndex + 1);
end;


procedure TForm1.btnBuildAllProjectsClick(Sender: TObject);
begin
  if fInsideStep then Exit;

  ResetRunState;

  fBuilderManager.ExecuteWholeProjectGroup(fDefaultBuildConfiguration);
end;


procedure TForm1.btnScenarioClick(Sender: TObject);
begin
  if fInsideStep then Exit;

  ResetRunState;

  var buildScenario := TButton(Sender).Tag;
  fBuilderManager.ExecuteScenario(buildScenario);
end;


procedure TForm1.btnStepClick(Sender: TObject);
begin
  if fInsideStep then Exit;

  ResetRunState;

  var step := TButton(Sender).Tag;
  fBuilderManager.ExecuteStep(step, fDefaultBuildConfiguration);
end;


procedure TForm1.btnCommitEverythingClick(Sender: TObject);
begin
  if fInsideStep then Exit;

  ResetRunState;

  fBuilderManager.CommitEverything;

  ControlsEnable(True);
end;


procedure TForm1.btnStopClick(Sender: TObject);
begin
  fBuilderManager.Stop;
end;


end.
