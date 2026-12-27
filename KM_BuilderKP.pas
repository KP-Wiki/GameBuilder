unit KM_BuilderKP;
interface
uses
  System.Classes, System.SysUtils,
  KM_BuilderCommon;


type
  TKMBuilderKP = class(TKMBuilder)
  private
    fGameName: string;
    fGameBuildFlags: string;

    fBuildEpoch: Integer;
    fBuildMajor: Integer;
    fBuildMinor: Integer;
    fBuildRevision: Integer;

    fMapsRepoPath: string;
    fWikiRepoPath: string;

    fDelphiRSVarsPath: string;
    fFPCUPdeluxePath: string;
    fMadExceptPath: string;
    f7zipPath: string;
    fInnoSetupPath: string;
    fTortoiseGitPath: string;

    fBuildFolder: string;
    fBuildResult7zip: string;
    fBuildResultInstaller: string;

    procedure Step00_UpdateRepositories(aConfig: TKMBuildConfiguration);
    procedure Step01_NoUncommitedChanges(aConfig: TKMBuildConfiguration);
    procedure Step02_Initialize(aConfig: TKMBuildConfiguration);
    procedure Step03_CheckVersion(aConfig: TKMBuildConfiguration);
    procedure Step04_ScanForDebugFlags(aConfig: TKMBuildConfiguration);
    procedure Step05_WriteVersion(aConfig: TKMBuildConfiguration);
    procedure Step06_DeleteTempFiles(aConfig: TKMBuildConfiguration);
    procedure Step07_UpdateScripting(aConfig: TKMBuildConfiguration);
    procedure Step08_BuildGameExe(aConfig: TKMBuildConfiguration);
    procedure Step09_PatchGameExe(aConfig: TKMBuildConfiguration);
    procedure Step10_BuildDedicatedServer(aConfig: TKMBuildConfiguration);
    procedure Step11_BuildMinimapGenerator(aConfig: TKMBuildConfiguration);
    procedure Step12_PackData(aConfig: TKMBuildConfiguration);
    procedure Step13_RunTests(aConfig: TKMBuildConfiguration);
    procedure Step14_ArrangeFolder(aConfig: TKMBuildConfiguration);
    procedure Step15_Pack7zip(aConfig: TKMBuildConfiguration);
    procedure Step16_PackInstaller(aConfig: TKMBuildConfiguration);
    procedure Step17_CreatePatch(aConfig: TKMBuildConfiguration);
    procedure Step18_RegisterOnKT(aConfig: TKMBuildConfiguration);
    procedure Step19_CommitAndTag(aConfig: TKMBuildConfiguration);

    //todo -cBuilder: Move into Common to be used by KMR build too
    procedure ListUncommited(aMain: string; aSibling: TArray<string>; aList: TStringList);
  protected
    procedure SettingsLoad; override;
  public
    constructor Create(aOnLog, aOnLogVerbose: TProc<string>; aOnStepBegin: TKMEventStepBegin; aOnStepDone, aOnStepFail: TKMEventStepDone; aOnDone: TProc); override;

    procedure ExecuteWholeProjectGroup(aConfig: TKMBuildConfiguration); override;

    function GetInfo: string; override;
  end;


implementation
uses
  System.IniFiles, System.IOUtils, System.DateUtils, System.StrUtils,
  KromUtils,
  KM_BuilderUtility;


{ TKMBuilderKP }
constructor TKMBuilderKP.Create(aOnLog, aOnLogVerbose: TProc<string>; aOnStepBegin: TKMEventStepBegin; aOnStepDone, aOnStepFail: TKMEventStepDone; aOnDone: TProc);
begin
  inherited;

  // Builder constants
  fGameName := 'Knights Province';

  fBuildEpoch := 0;
  fBuildMajor := 14;
  fBuildMinor := 0;
  fBuildRevision := -1; // Determined automatically

  // Build information
  fBuildFolder := '<no folder>';
  fBuildResult7zip := '<no filename>';
  fBuildResultInstaller := '<no filename>';

  // Steps (order is important)
  fBuildSteps.Add(TKMBuildStep.New('Update repositories',     Step00_UpdateRepositories));
  fBuildSteps.Add(TKMBuildStep.New('Check uncommited',        Step01_NoUncommitedChanges));
  fBuildSteps.Add(TKMBuildStep.New('Initialize',              Step02_Initialize));
  fBuildSteps.Add(TKMBuildStep.New('Check version',           Step03_CheckVersion));
  fBuildSteps.Add(TKMBuildStep.New('Scan for debug flags',    Step04_ScanForDebugFlags));
  fBuildSteps.Add(TKMBuildStep.New('Write version',           Step05_WriteVersion));
  fBuildSteps.Add(TKMBuildStep.New('Delete temp files',       Step06_DeleteTempFiles));
  fBuildSteps.Add(TKMBuildStep.New('Update scripting',        Step07_UpdateScripting));
  fBuildSteps.Add(TKMBuildStep.New('Build executables',       Step08_BuildGameExe));
  fBuildSteps.Add(TKMBuildStep.New('Patch game executable',   Step09_PatchGameExe));
  fBuildSteps.Add(TKMBuildStep.New('Build Dedicated Server',  Step10_BuildDedicatedServer));
  fBuildSteps.Add(TKMBuildStep.New('Build Minimap Generator', Step11_BuildMinimapGenerator));
  fBuildSteps.Add(TKMBuildStep.New('Pack data',               Step12_PackData));
  fBuildSteps.Add(TKMBuildStep.New('Run tests',               Step13_RunTests));
  fBuildSteps.Add(TKMBuildStep.New('Arrange build folder',    Step14_ArrangeFolder));
  fBuildSteps.Add(TKMBuildStep.New('Pack 7-zip',              Step15_Pack7zip));
  fBuildSteps.Add(TKMBuildStep.New('Pack installer',          Step16_PackInstaller));
  fBuildSteps.Add(TKMBuildStep.New('Create patch',            Step17_CreatePatch));
  fBuildSteps.Add(TKMBuildStep.New('Register on KT',          Step18_RegisterOnKT));
  fBuildSteps.Add(TKMBuildStep.New('Commit and Tag',          Step19_CommitAndTag));

  // Scenarios
  // Full build for tools only (we still want ot build the game exe to make sure it's not broken)
  fBuildScenarios.Add(TKMBuildScenario.Create('Tools only',                  bcRelease, [0,1,2,3,4,5,6,7,8,  10,11,   13]));

  // Full game build to local folder
  fBuildScenarios.Add(TKMBuildScenario.Create('Full build to folder',        bcRelease, [0,1,2,3,4,5,6,7,8,9,10,   12,13,14]));

  // Nightly build (same as Release, without Installer)
  fBuildScenarios.Add(TKMBuildScenario.Create('Nightly build (7z)',          bcRelease, [0,1,2,3,4,5,6,7,8,9,10,   12,13,14,15,   17,18,19]));

  // Public release version
  fBuildScenarios.Add(TKMBuildScenario.Create('Full build (7z + installer)', bcRelease, [0,1,2,3,4,5,6,7,8,9,10,11,12,13,14,15,16,17,18,19]));
end;


procedure TKMBuilderKP.SettingsLoad;
begin
  // Using INI to minimize external dependencies
  var newIni := TMemIniFile.Create(ChangeFileExt(ParamStr(0), '.ini'));
  try
    // Paths relative to Builder.exe
    fMapsRepoPath     := newIni.ReadString('KP', 'Missions',    '..\missions\');
    fWikiRepoPath     := newIni.ReadString('KP', 'Wiki',        '..\wiki\');

    if not DirectoryExists(fMapsRepoPath) then fMapsRepoPath := 'N/A';
    if not DirectoryExists(fWikiRepoPath) then fWikiRepoPath := 'N/A';

    // External apps
    fDelphiRSVarsPath := newIni.ReadString('KP', 'RSVars',      'C:\Program Files (x86)\Embarcadero\Studio\22.0\bin\rsvars.bat');
    fFPCUPdeluxePath  := newIni.ReadString('KP', 'FPCUPDeluxe', 'C:\fpcupdeluxe\lazarus\lazbuild.exe');
    fMadExceptPath    := newIni.ReadString('KP', 'MadExcept',   'C:\Program Files (x86)\madCollection\madExcept\Tools\madExceptPatch.exe');
    f7zipPath         := newIni.ReadString('KP', '7zip',        'C:\Program Files\7-Zip\7z.exe');
    fInnoSetupPath    := newIni.ReadString('KP', 'InnoSetup',   'C:\Program Files (x86)\Inno Setup 6\iscc.exe');
    fTortoiseGitPath  := newIni.ReadString('KP', 'TortoiseGit', 'C:\Program Files\TortoiseGit\bin\TortoiseGitProc.exe');
  finally
    newIni.Free;
  end;
end;


function TKMBuilderKP.GetInfo: string;
begin
  var sb := TStringBuilder.Create;

  // Constants
  sb.AppendLine(Format('Game name:      %s', [fGameName]));
  sb.AppendLine(Format('Version:        %d.%d.%d r%d', [fBuildEpoch, fBuildMajor, fBuildMinor, fBuildRevision]));
  sb.AppendLine(Format('Build flags:    %s', [fGameBuildFlags]));

  // Component paths
  sb.AppendLine('');
  sb.AppendLine(Format('Maps repo:      %s', [fMapsRepoPath]));
  sb.AppendLine(Format('Wiki repo:      %s', [fWikiRepoPath]));

  // External apps
  sb.AppendLine('');
  sb.AppendLine(Format('Delphi rsvars:  %s', [fDelphiRSVarsPath]));
  sb.AppendLine(Format('FPCUPdeluxe:    %s', [fFPCUPdeluxePath]));
  sb.AppendLine(Format('madExcept:      %s', [fMadExceptPath]));
  sb.AppendLine(Format('7-zip:          %s', [f7zipPath]));
  sb.AppendLine(Format('Inno Setup:     %s', [fInnoSetupPath]));

  // Results
  sb.AppendLine('');
  sb.AppendLine(Format('Folder:         %s', [fBuildFolder]));
  sb.AppendLine(Format('7-zip package:  %s', [fBuildResult7zip]));
  sb.AppendLine(Format('Installer:      %s', [fBuildResultInstaller]));

  Result := Trim(sb.ToString);
  sb.Free;
end;


procedure TKMBuilderKP.ExecuteWholeProjectGroup(aConfig: TKMBuildConfiguration);
begin
  fWorker := TThread.CreateAnonymousThread(
    procedure
    begin
      try
        fOnLog(Format('Starting builder thread %d', [TThread.CurrentThread.ThreadID]));

        BuildDelphiGroup(fDelphiRSVarsPath, 'KP_ProjectGroup.groupproj', aConfig);

        if CheckTerminated then Exit;

        // FPC projects dont have a group, but we still want to build them too
        BuildFpc(fFPCUPdeluxePath, 'utils\KP_DedicatedServer\KP_DedicatedServer_Linux_x86.lpi', 'utils\KP_DedicatedServer\KP_DedicatedServer_Linux_x86');
        BuildFpc(fFPCUPdeluxePath, 'utils\KP_DedicatedServer\KP_DedicatedServer_Linux_x64.lpi', 'utils\KP_DedicatedServer\KP_DedicatedServer_Linux_x64');

        fOnDone;
      except
        on E: Exception do
          fOnLog('ERROR: ' + E.Message);
      end;
    end);

  fWorker.FreeOnTerminate := False;
  fWorker.Start;
end;


procedure TKMBuilderKP.Step00_UpdateRepositories(aConfig: TKMBuildConfiguration);
begin
  if Trim(CaptureConsoleOutput('.\', 'git rev-parse --abbrev-ref HEAD')) = 'HEAD' then
    raise Exception.Create('HEAD is detached - check out a branch before building');

  fOnLog('Update submodules ..');
  var cmdUpdateSubmodules := 'git submodule update --init --merge --recursive --remote --progress';
  var resUpdateSubmodules := CaptureConsoleOutput('.\', cmdUpdateSubmodules);
  resUpdateSubmodules := StringReplace(resUpdateSubmodules, #10, sLineBreak, [rfReplaceAll]);
  fOnLog(resUpdateSubmodules);
  fOnLog('Update submodules done' + sLineBreak);

  if CheckTerminated then Exit;

  fOnLog(Format('Pulling maps repo from "%s" ..', [fMapsRepoPath]));
  var cmdPullMaps := 'git pull --ff-only';
  var resPullMaps := CaptureConsoleOutput(fMapsRepoPath, cmdPullMaps);
  fOnLog(resPullMaps);
  fOnLog('Pull maps done' + sLineBreak);

  if CheckTerminated then Exit;

  fOnLog(Format('Pulling wiki repo from "%s" ..', [fWikiRepoPath]));
  var cmdPullWiki := 'git pull --ff-only';
  var resPullWiki := CaptureConsoleOutput(fWikiRepoPath, cmdPullWiki);
  fOnLog(resPullWiki);
  fOnLog('Pull wiki done' + sLineBreak);
end;


procedure TKMBuilderKP.ListUncommited(aMain: string; aSibling: TArray<string>; aList: TStringList);
  procedure GitStatus(const aPath: string);
  begin
    var gitChanges := CaptureConsoleOutput(aPath, 'git status --porcelain --untracked-files=no');
    if gitChanges <> '' then
    begin
      fOnLog('Changes in ' + aPath + ':');
      fOnLog(gitChanges);

      aList.Add(aPath);
    end;
  end;
begin
  // List submodules
  var gitSubmoduleList := CaptureConsoleOutput(aMain, 'git submodule foreach --quiet "echo $displaypath"');
  if gitSubmoduleList <> '' then
  begin
    var sl := TStringList.Create;
    try
      sl.Text := gitSubmoduleList;

      fOnLog('List of submodules:');
      for var I := 0 to sl.Count - 1 do
      begin
        if CheckTerminated then Exit;

        var submodulePath := '.\' + StringReplace(sl[I], '/', '\', [rfReplaceAll]) + '\';

        GitStatus(submodulePath);
      end;
    finally
      sl.Free;
    end;
  end;

  // Main repo
  GitStatus(aMain);

  // Sibling repos
  for var I := 0 to High(aSibling) do
  begin
    if CheckTerminated then Exit;

    GitStatus(aSibling[I]);
  end;
end;


procedure TKMBuilderKP.Step01_NoUncommitedChanges(aConfig: TKMBuildConfiguration);
begin
  var listHasChanges := TStringList.Create;
  try
    ListUncommited('.\', [fMapsRepoPath, fWikiRepoPath], listHasChanges);

    // Uncommited changes is a risk for the build reproducibilty
    if listHasChanges.Count > 0 then
    begin
      var strQuestion := 'Uncommited changes in:' + sLineBreak;
      for var I := 0 to listHasChanges.Count - 1 do
        strQuestion := strQuestion + '  ' + listHasChanges[I] + sLineBreak;
      strQuestion := strQuestion + sLineBreak + 'Commit now?';

      // Offer to commit everything
      if DialogConfirm(strQuestion) then
        for var I := 0 to listHasChanges.Count - 1 do
        begin
          var cmdCommit := fTortoiseGitPath + ' /command:commit /path:"' + listHasChanges[I] + '"';
          CreateProcessSimple(cmdCommit, True, False, False);
        end;

      // Exception is a bit harsh, but we dont have other options to stop the Build atm
      raise Exception.Create('Repositiories with uncommited changes: ' + listHasChanges.CommaText);
    end;

    fOnLog('No uncommited changes detected');
  finally
    listHasChanges.Free;
  end;
end;


procedure TKMBuilderKP.Step02_Initialize(aConfig: TKMBuildConfiguration);
begin
  CheckFileExists('Main project file', 'KnightsProvince.dproj');

  // Get revision number from git
  fOnLog('rev-list ..');
  var cmdRevList := Format('cmd.exe /C "@FOR /F "USEBACKQ tokens=*" %%F IN (`git rev-list --count HEAD`) DO @ECHO %%F"', []);
  var res := CaptureConsoleOutput('.\', cmdRevList);

  // KP history is slightly botched up, ~8500 commits got duplicated
  fBuildRevision := StrToInt(Trim(res)) - 8500;
  fOnLog(Format('Rev number - %d', [fBuildRevision]));

  // E.g.: "Knights Province 0.14.0 r17800"
  fBuildFolder := Format('Knights Province %d.%d.%d r%d\', [fBuildEpoch, fBuildMajor, fBuildMinor, fBuildRevision]);
  fBuildResult7zip := ExcludeTrailingPathDelimiter(fBuildFolder) + '.7z';
  fBuildResultInstaller := ExcludeTrailingPathDelimiter(fBuildFolder) + ' Installer.exe';
end;


procedure TKMBuilderKP.Step03_CheckVersion(aConfig: TKMBuildConfiguration);
  procedure CheckVersion;
  begin
    var foundEpoch := False;
    var foundMajor := False;
    var foundMinor := False;

    var sr := TStreamReader.Create('.\src\KM_Version.pas');
    repeat
      var pasLine := sr.ReadLine;
      if ContainsStr(pasLine, 'GAME_VERSION_EPOCH ') then
      begin
        foundEpoch := True;
        if Pos(Format('= %d;', [fBuildEpoch]), pasLine) = 0 then
          raise Exception.CreateFmt('Game version Epoch mismatch: "%s"', [Trim(pasLine)]);
      end;
      if ContainsStr(pasLine, 'GAME_VERSION_MAJOR ') then
      begin
        foundMajor := True;
        if Pos(Format('= %d;', [fBuildMajor]), pasLine) = 0 then
          raise Exception.CreateFmt('Game version Major mismatch: "%s"', [Trim(pasLine)]);
      end;
      if ContainsStr(pasLine, 'GAME_VERSION_MINOR ') then
      begin
        foundMinor := True;
        if Pos(Format('= %d;', [fBuildMinor]), pasLine) = 0 then
          raise Exception.CreateFmt('Game version Minor mismatch: "%s"', [Trim(pasLine)]);
      end;
    until sr.EndOfStream;
    sr.Free;

    if not foundEpoch then raise Exception.Create('GAME_VERSION_EPOCH not found in KM_Version.pas');
    if not foundMajor then raise Exception.Create('GAME_VERSION_MAJOR not found in KM_Version.pas');
    if not foundMinor then raise Exception.Create('GAME_VERSION_MINOR not found in KM_Version.pas');

    fOnLog(Format('Game version in "%s" - ok', ['.\src\KM_Version.pas']));
  end;

  procedure CheckModInfo(const aBuildName: string);
  begin
    // Main game modinfo.xml should have game version

    var foundVersion := False;
    var foundGameVersion := False;

    var strVersion := Format(' Version="%s" ', [aBuildName]);
    var strGameVersion := Format(' GameVersion="%s" ', [aBuildName]);

    var sr := TStreamReader.Create('.\data\modinfo.xml');
    repeat
      var pasLine := sr.ReadLine;

      if ContainsStr(pasLine, strVersion) then
        foundVersion := True;

      if ContainsStr(pasLine, strGameVersion) then
        foundGameVersion := True;
    until sr.EndOfStream;
    sr.Free;

    if not foundVersion then raise Exception.Create('Version not found in modinfo.xml');
    if not foundGameVersion then raise Exception.Create('GameVersion not found in modinfo.xml');

    fOnLog(Format('Game version in "%s" - ok', ['.\data\modinfo.xml']));
  end;

  procedure CheckChangelog(const aBuildName: string);
  begin
    // We have changelogs only after Major versions. Release versions get included into them
    // Changelog 0.14.txt
    var changelogFilename := Format('.\Changelog %d.%d.txt', [fBuildEpoch, fBuildMajor]);
    CheckFileExists('Changelog', changelogFilename);

    var gameVersionFound := False;
    var sr := TStreamReader.Create(changelogFilename);
    repeat
      var txtLine := sr.ReadLine;
      if Pos(aBuildName, txtLine) > 0 then
      begin
        gameVersionFound := True;
        Break;
      end;
    until sr.EndOfStream;
    sr.Free;

    if not gameVersionFound then
      raise Exception.CreateFmt('Game version const not found in "%s"', [changelogFilename]);

    fOnLog(Format('Game version in "%s" - ok', [changelogFilename]));
  end;

  procedure CheckReadme(const aReadme, aBuildName: string);
  begin
    var gameVersionFound := 0;
    var sr := TStreamReader.Create(aReadme, TEncoding.ANSI);
    var verPos := 0;
    repeat
      var htmlLine := sr.ReadLine;
      verPos := Pos(aBuildName, htmlLine, verPos + 1);
      if verPos > 0 then
        Inc(gameVersionFound);
    until sr.EndOfStream;
    sr.Free;

    if gameVersionFound <> 2 then
      raise Exception.CreateFmt('Game version const found %d times. Expected to be found exactly 2 times in the "%s"', [gameVersionFound, aReadme]);

    fOnLog(Format('Game version in "%s" - ok', [aReadme]));
  end;
begin
  // E.g.: 0.14.0
  var buildName := Format('%d.%d.%d', [fBuildEpoch, fBuildMajor, fBuildMinor]);

  // There is a number of locations that have game version:
  //  - KM_Version
  CheckVersion;

  if CheckTerminated then Exit;

  //  - modinfo.xml
  CheckModInfo(buildName);

  if CheckTerminated then Exit;

  //  - Changelog
  CheckChangelog(buildName);

  if CheckTerminated then Exit;

  //  - Readme
  CheckReadme('.\Win32\readme_eng.html', buildName);
  CheckReadme('.\Win32\readme_rus.html', buildName);
  CheckReadme('.\Win32\readme_spa.html', buildName);
end;


procedure TKMBuilderKP.Step04_ScanForDebugFlags(aConfig: TKMBuildConfiguration);
begin
  // DEFINEs:
  // - DEBUG
  // - DBG_SKIP_SECURE_AUTH
  // - DBG_PERFLOG
  // - DBG_DBG_RNG_SPY
  // KM_Defaults:
  // - DBG_ flags // I want to make a rule that every debug flag must be named DBG_*** and be set to False by default (like in KP). Then any True one is a red flag

  fGameBuildFlags := '';

  // Scan game code for compiler directives included (ignore Utils for now)
  begin
    var scanCount: Integer;
    ScanForCompilerDirectivesInPas('.\src\', '3rdparty\', '{$I KM_CompilerDirectives.inc}',
      procedure (aFlag: TKMDebugScan)
      begin
        fOnLog(Format('%s: %s', [aFlag.FilePath, aFlag.FlagName]));
      end,
      scanCount);
    fOnLog(Format('Scanned %d pas files', [scanCount]));
  end;

  // Scan game code for debug flags (ignore Utils for now)
  begin
    var pasFilesScanned: Integer;
    ScanForDebugFlagsInPas('.\src\',
      procedure (aFlag: TKMDebugScan)
      begin
        fOnLog(Format('%s [%d]: %s', [aFlag.FilePath, aFlag.LineNumber, aFlag.LineText]));
        fGameBuildFlags := fGameBuildFlags + IfThen(fGameBuildFlags <> '', ', ') + aFlag.FlagName;
      end,
      pasFilesScanned);
    fOnLog(Format('Scanned %d pas files', [pasFilesScanned]));
  end;

  // Scan game code for debug flags (ignore Utils for now)
  begin
    var incFilesScanned: Integer;
    ScanForDebugFlagsInInc('.\src\',
      procedure (aFlag: TKMDebugScan)
      begin
        fOnLog(Format('%s [%d]: %s', [aFlag.FilePath, aFlag.LineNumber, aFlag.LineText]));
        fGameBuildFlags := fGameBuildFlags + IfThen(fGameBuildFlags <> '', ', ') + aFlag.FlagName;
      end,
      incFilesScanned);
    fOnLog(Format('Scanned %d inc files', [incFilesScanned]));
  end;
end;


procedure TKMBuilderKP.Step05_WriteVersion(aConfig: TKMBuildConfiguration);
begin
  // Revision number in quotes for the game exe - "'r19200'"
  TFile.WriteAllText('.\KM_Revision.inc', #39 + 'r' + IntToStr(fBuildRevision) + #39);

  // SemVer for Launcher/Updater - "Knights Province 0.14.0 r19200"
  TFile.WriteAllText('.\version', Format('%s %d.%d.%d r%d', [fGameName, fBuildEpoch, fBuildMajor, fBuildMinor, fBuildRevision]));

  // App version for Exe
  begin
    var countVerInfoMajor := 0;
    var countVerInfoMinor := 0;
    var countVerInfoRelease := 0;
    var countVerInfoBuild := 0;
    var countFileVersion := 0;
    var countProductVersion := 0;

    var sl := TStringList.Create;
    try
      sl.LoadFromFile('.\KnightsProvince.dproj');
      for var I := 0 to sl.Count - 1 do
      begin
        var tagVerInfoMajorOpen := Pos('<VerInfo_MajorVer>', sl[I]);
        if tagVerInfoMajorOpen > 0 then
        begin
          sl[I] := Copy(sl[I], 1, tagVerInfoMajorOpen - 1) + Format('<VerInfo_MajorVer>%d</VerInfo_MajorVer>', [fBuildEpoch]);
          Inc(countVerInfoMajor);
        end;
        var tagVerInfoMinorOpen := Pos('<VerInfo_MinorVer>', sl[I]);
        if tagVerInfoMinorOpen > 0 then
        begin
          sl[I] := Copy(sl[I], 1, tagVerInfoMinorOpen - 1) + Format('<VerInfo_MinorVer>%d</VerInfo_MinorVer>', [fBuildMajor]);
          Inc(countVerInfoMinor);
        end;
        var tagVerInfoReleaseOpen := Pos('<VerInfo_Release>', sl[I]);
        if tagVerInfoReleaseOpen > 0 then
        begin
          sl[I] := Copy(sl[I], 1, tagVerInfoReleaseOpen - 1) + Format('<VerInfo_Release>%d</VerInfo_Release>', [fBuildMinor]);
          Inc(countVerInfoRelease);
        end;
        var tagVerInfoBuildOpen := Pos('<VerInfo_Build>', sl[I]);
        if tagVerInfoBuildOpen > 0 then
        begin
          sl[I] := Copy(sl[I], 1, tagVerInfoBuildOpen - 1) + Format('<VerInfo_Build>%d</VerInfo_Build>', [fBuildRevision]);
          Inc(countVerInfoBuild);
        end;

        var tagVerInfoKeysOpen := Pos('<VerInfo_Keys>', sl[I]);
        if tagVerInfoKeysOpen > 0 then
        begin
          var tagFileVersionOpen := Pos('FileVersion=', sl[I]);
          var tagFileVersionClose := Pos(';', sl[I], tagFileVersionOpen);

          // Must contain only four numbers separated by "."
          sl[I] := Copy(sl[I], 1, tagFileVersionOpen - 1) + Format('FileVersion=%d.%d.%d.%d', [fBuildEpoch, fBuildMajor, fBuildMinor, fBuildRevision]) + Copy(sl[I], tagFileVersionClose, Length(sl[I]));
          Inc(countFileVersion);

          var tagProductVersionOpen := Pos('ProductVersion=', sl[I]);
          var tagProductVersionClose := Pos(';', sl[I], tagProductVersionOpen);

          sl[I] := Copy(sl[I], 1, tagProductVersionOpen - 1) + Format('ProductVersion=%d.%d.%d', [fBuildEpoch, fBuildMajor, fBuildMinor]) + Copy(sl[I], tagProductVersionClose, Length(sl[I]));
          Inc(countProductVersion);
        end;
      end;

      // We save updated DPROJ even if it is malformed - since it is under VCS it will be trivial to inspect and revert
      sl.SaveToFile('.\KnightsProvince.dproj');
    finally
      sl.Free;
    end;

    // We expect every tag to be present exactly once
    if countVerInfoMajor <> 1 then   raise Exception.Create('VerInfo_Major encountered not once');
    if countVerInfoMinor <> 1 then   raise Exception.Create('VerInfo_Minor encountered not once');
    if countVerInfoRelease <> 1 then raise Exception.Create('VerInfo_Release encountered not once');
    if countVerInfoBuild <> 1 then   raise Exception.Create('VerInfo_Build encountered not once');
    if countFileVersion <> 1 then    raise Exception.Create('FileVersion encountered not once');
    if countProductVersion <> 1 then raise Exception.Create('ProductVersion encountered not once');
  end;
end;


procedure TKMBuilderKP.Step06_DeleteTempFiles(aConfig: TKMBuildConfiguration);
begin
  // Delete folders
  fOnLog('Deleting temp folders ..');
  DeleteRecursive(ExpandFileName('.\'), ['__history', '__recovery', 'backup', 'logs', 'dcu'], ['.git']);

  if CheckTerminated then Exit;

  // Delete files
  fOnLog('Deleting temp files ..');
  DeleteRecursive(ExpandFileName('.\'), [
    '*.~*', '*.ddp', '*.drc', '*.dcp', '*.dcu', '*.dsk', '*.o', '*.or', '*.ppu', '*.compiled', '*.local', '*.tmp', '*.log',
    'thumbs.db', 'descript.ion', 'bugreport.txt', '*.skincfg', '*.identcache', '*.tvsconfig', '*.mi', '*.log.txt', '*.stat', '*.bak'], ['.git', 'Builder.log']);

  // Delete old binaries
  DeleteFileIfExists('.\KnightsProvince.exe');
  DeleteFileIfExists('.\ScriptValidator.exe');
  DeleteFileIfExists('.\utils\TranslationManager (from kp-wiki)\TranslationManager.exe');
  DeleteFileIfExists('.\utils\KP_DedicatedServer\KP_DedicatedServer.exe');
  DeleteFileIfExists('.\utils\KP_DedicatedServer\KP_DedicatedServer_Linux_x86');
  DeleteFileIfExists('.\utils\KP_DedicatedServer\KP_DedicatedServer_Linux_x64');
  DeleteFileIfExists('.\MinimapGenerator');
end;


procedure TKMBuilderKP.Step07_UpdateScripting(aConfig: TKMBuildConfiguration);
begin
  var scriptingParserExe := '.\utils\Scripting-Parser (from kp-wiki)\ScriptingParser.exe';

  DeleteFileIfExists(scriptingParserExe);

  BuildDelphi(fDelphiRSVarsPath, 'utils\Scripting-Parser (from kp-wiki)\ScriptingParser.dproj', bcRelease, bpWin32, scriptingParserExe);

  if CheckTerminated then Exit;

  var cmdScripting := scriptingParserExe + ' kp ScriptingParser.krom.kp.ini';
  var resScripting := CaptureConsoleOutput(ExpandFileName('.\utils\Scripting-Parser (from kp-wiki)\'), cmdScripting);
  fOnLogVerbose(resScripting);

  if Pos('ALL DONE', resScripting) > 0 then
    fOnLog('Scripting parser all done')
  else
    raise Exception.Create('Scripting parser did not succeed');
end;


procedure TKMBuilderKP.Step08_BuildGameExe(aConfig: TKMBuildConfiguration);
begin
  BuildDelphi(fDelphiRSVarsPath, 'KnightsProvince.dproj', aConfig, bpWin32, 'KnightsProvince.exe');

  if CheckTerminated then Exit;

  BuildDelphi(fDelphiRSVarsPath, 'utils\ScriptValidator\ScriptValidator.dproj', aConfig, bpWin32, 'ScriptValidator.exe');

  if CheckTerminated then Exit;

  BuildDelphi(fDelphiRSVarsPath, 'utils\TranslationManager (from kp-wiki)\TranslationManager.dproj', aConfig, bpWin32, 'utils\TranslationManager (from kp-wiki)\TranslationManager.exe');
end;


procedure TKMBuilderKP.Step09_PatchGameExe(aConfig: TKMBuildConfiguration);
begin
  var exeSizeBefore := TFile.GetSize('KnightsProvince.exe');
  fOnLog(Format('Size before patch - %d bytes', [exeSizeBefore]));

  fOnLog('Patching KnightsProvince.exe');
  begin
    CheckFileExists('madExcept', fMadExceptPath);

    var s := Format('cmd.exe /C ""%s" "%s""', [fMadExceptPath, 'KnightsProvince.exe']);
    var s2 := CaptureConsoleOutput('.\', s);
    fOnLog(s2);
  end;

  // Check that patching went well and file is still there
  CheckFileExists('Game exe', 'KnightsProvince.exe');

  var exeSizeAfter := TFile.GetSize('KnightsProvince.exe');
  fOnLog(Format('Size after patch - %d bytes', [exeSizeAfter]));

  if exeSizeAfter <= exeSizeBefore then
    raise Exception.Create('Patching failed?');
end;


procedure TKMBuilderKP.Step10_BuildDedicatedServer(aConfig: TKMBuildConfiguration);
begin
  // Build
  begin
    BuildDelphi(fDelphiRSVarsPath, 'utils\KP_DedicatedServer\KP_DedicatedServer.dproj', aConfig, bpWin32, 'utils\KP_DedicatedServer\KP_DedicatedServer.exe');

    if CheckTerminated then Exit;

    BuildFpc(fFPCUPdeluxePath, 'utils\KP_DedicatedServer\KP_DedicatedServer_Linux_x86.lpi', 'utils\KP_DedicatedServer\KP_DedicatedServer_Linux_x86');

    if CheckTerminated then Exit;

    BuildFpc(fFPCUPdeluxePath, 'utils\KP_DedicatedServer\KP_DedicatedServer_Linux_x64.lpi', 'utils\KP_DedicatedServer\KP_DedicatedServer_Linux_x64');
  end;

  var buildFolder := Format('.\Knights Province DedicatedServer r%d\', [fBuildRevision]);
  var archiveFilename := Format('.\Knights Province DedicatedServer r%d.7z', [fBuildRevision]);

  // Remove previous attempt
  if DirectoryExists(buildFolder) then
  begin
    fOnLog(Format('Deleting old DedicatedServer folder of "%s"', [buildFolder]));
    TDirectory.Delete(buildFolder, True);
  end;

  // Arrange
  begin
    ForceDirectories(buildFolder);
    CopyFile('.\utils\KP_DedicatedServer\KP_DedicatedServer.exe', buildFolder + 'KP_DedicatedServer.exe');
    CopyFile('.\utils\KP_DedicatedServer\KP_DedicatedServer_Linux_x86', buildFolder + 'KP_DedicatedServer_Linux_x86');
    CopyFile('.\utils\KP_DedicatedServer\KP_DedicatedServer_Linux_x64', buildFolder + 'KP_DedicatedServer_Linux_x64');
    CopyFile('.\utils\KP_DedicatedServer\KnightsProvince_Settings.ini', buildFolder + 'KnightsProvince_Settings.ini');
    CopyFile('.\utils\KP_DedicatedServer\readme.md', buildFolder + 'readme.md');
  end;

  // Pack
  begin
    CheckFileExists('7-zip', f7zipPath);

    // Delete old archive if we had it for some reason
    DeleteFileIfExists(archiveFilename);

    var cmd7zip := Format('"%s" a -t7z -m0=lzma2 -mx=9 -mfb=64 -md=128m -ms=on "%s" "%s*"', [f7zipPath, archiveFilename, buildFolder]);
    var res := CaptureConsoleOutput('.\', cmd7zip);
    fOnLog(res);

    CheckFileExists('Resulting 7z archive', archiveFilename);

    var szAfter := TFile.GetSize(archiveFilename);
    fOnLog(Format('Size of 7z - %d bytes', [szAfter]));

    if szAfter <= 0 then
      raise Exception.Create('Resulting 7z archive is too small?');
  end;
end;


procedure TKMBuilderKP.Step11_BuildMinimapGenerator(aConfig: TKMBuildConfiguration);
begin
  // Build
  BuildDelphi(fDelphiRSVarsPath, 'utils\MinimapGenerator\MinimapGenerator.dproj', aConfig, bpLinux64, 'MinimapGenerator');

  var buildFolder := Format('.\Knights Province MinimapGenerator r%d\', [fBuildRevision]);
  var archiveFilename := Format('.\Knights Province MinimapGenerator r%d.7z', [fBuildRevision]);

  // Remove previous attempt
  if DirectoryExists(buildFolder) then
  begin
    fOnLog(Format('Deleting old MinimapGenerator folder of "%s"', [buildFolder]));
    TDirectory.Delete(buildFolder, True);
  end;

  // Arrange
  begin
    ForceDirectories(buildFolder);

    // Copy all spec XMLs
    CopyFilesRecursive('.\data\', buildFolder + 'data\', '*.xml', True);

    // Remove text_meta xml
    TDirectory.Delete(buildFolder + 'data\text', True);

    CopyFile('.\MinimapGenerator', buildFolder + 'MinimapGenerator');
    CopyFile('.\utils\MinimapGenerator\Changelog.txt', buildFolder + 'Changelog.txt');
  end;

  // Pack
  begin
    CheckFileExists('7-zip', f7zipPath);

    // Delete old archive if we had it for some reason
    DeleteFileIfExists(archiveFilename);

    var cmd7zip := Format('"%s" a -t7z -m0=lzma2 -mx=9 -mfb=64 -md=128m -ms=on "%s" "%s*"', [f7zipPath, archiveFilename, buildFolder]);
    var res := CaptureConsoleOutput('.\', cmd7zip);
    fOnLog(res);

    CheckFileExists('Resulting 7z archive', archiveFilename);

    var szAfter := TFile.GetSize(archiveFilename);
    fOnLog(Format('Size of 7z - %d bytes', [szAfter]));

    if szAfter <= 0 then
      raise Exception.Create('Resulting 7z archive is too small?');
  end;
end;


procedure TKMBuilderKP.Step12_PackData(aConfig: TKMBuildConfiguration);
begin
  var dataPackerExe := 'DataPacker.exe';
  CheckFileExists('DataPacker', dataPackerExe);

  DeleteFileIfExists('data.pack');

  fOnLog('Preparing data.pack (including RGBA update)');
  begin
    var cmdDataPacker := Format('cmd.exe /C "CALL "%s" %s"', [dataPackerExe, 'pack']);
    var res := CaptureConsoleOutput('.\', cmdDataPacker);
    fOnLog(res);
  end;

  CheckFileExists('Resulting data.pack', 'data.pack');

  var szAfter := TFile.GetSize('data.pack');
  fOnLog(Format('Size of data.pack - %d bytes', [szAfter]));

  if szAfter <= 0 then
    raise Exception.Create('Data.pack size is too small?');
end;


//todo -cBuilder: It seems to make more sense to run the tests ASAP (fail fast), so think about moving this step to be executed earlier
procedure TKMBuilderKP.Step13_RunTests(aConfig: TKMBuildConfiguration);
begin
  // Unit tests
  BuildDelphi(fDelphiRSVarsPath, 'utils\TestingUnitTests\TestingUnitTests.dproj', bcRelease, bpWin32, 'TestingUnitTests.exe');

  var cmdUnitTests := '.\TestingUnitTests.exe -test';
  var resUnitTests := CaptureConsoleOutput('.\', cmdUnitTests);
  fOnLog(resUnitTests);

  if Pos('UNIT TESTS PASSED', resUnitTests) = 0 then
    raise Exception.Create('Unit tests did not succeed');

  // Game tests
  BuildDelphi(fDelphiRSVarsPath, 'utils\TestingGameTests\TestingGameTests.dproj', bcRelease, bpWin32, 'TestingGameTests.exe');

  var cmdGameTests := '.\TestingGameTests.exe -test';
  var resGameTests := CaptureConsoleOutput('.\', cmdGameTests);
  fOnLog(resGameTests);

  if Pos('GAME TESTS PASSED', resGameTests) = 0 then
    raise Exception.Create('Game tests did not succeed');
end;


procedure TKMBuilderKP.Step14_ArrangeFolder(aConfig: TKMBuildConfiguration);
begin
  if DirectoryExists('.\' + fBuildFolder) then
  begin
    fOnLog(Format('Deleting old build folder of "%s"', [fBuildFolder]));
    TDirectory.Delete('.\' + fBuildFolder, True);
  end;

  ForceDirectories('.\' + fBuildFolder);

  CheckFolderExists('Maps repository', fMapsRepoPath);
  CopyFolder(fMapsRepoPath + 'campaigns\', fBuildFolder + 'campaigns\');
  CopyFolder(fMapsRepoPath + 'maps\', fBuildFolder + 'maps\');

  if CheckTerminated then Exit;

  //CopyFolder('.\ExtAI', fBuildFolder + 'ExtAI\');
  CopyFolder('.\mapsdev\', fBuildFolder + 'mapsdev\');
  CopyFolder('.\mods\', fBuildFolder + 'mods\');
  CopyFolder('.\Win32\', fBuildFolder);

  if CheckTerminated then Exit;

  CopyFilesRecursive('.\data\', fBuildFolder + 'data\', '*.libx', True);
  CopyFilesRecursive('.\', fBuildFolder, 'Changelog*.txt', False);

  CopyFile('.\data\locales.xml', fBuildFolder + 'data\locales.xml');
  CopyFile('.\data\text\text_IDs.inc', fBuildFolder + 'data\text\text_IDs.inc');
  CopyFile('.\data.pack', fBuildFolder + 'data.pack');

  CopyFile('.\KnightsProvince.exe', fBuildFolder + 'KnightsProvince.exe');
  CopyFile('.\raudio_x86.dll', fBuildFolder + 'raudio_x86.dll');
  CopyFile('.\Launcher.exe', fBuildFolder + 'Launcher.exe');
  CopyFile('.\hdiffz.dll', fBuildFolder + 'hdiffz.dll');
  CopyFile('.\version', fBuildFolder + 'version');

  if CheckTerminated then Exit;

  // Include Dedicated Server too
  CopyFile('.\utils\KP_DedicatedServer\KP_DedicatedServer.exe', fBuildFolder + 'KP_DedicatedServer.exe');
  CopyFile('.\utils\KP_DedicatedServer\KP_DedicatedServer_Linux_x86', fBuildFolder + 'KP_DedicatedServer_Linux_x86');
  CopyFile('.\utils\KP_DedicatedServer\KP_DedicatedServer_Linux_x64', fBuildFolder + 'KP_DedicatedServer_Linux_x64');

  CopyFile('.\ScriptValidator.exe', fBuildFolder + 'ScriptValidator.exe');
  CopyFile('.\utils\TranslationManager (from kp-wiki)\TranslationManager.exe', fBuildFolder + 'TranslationManager.exe');
end;


procedure TKMBuilderKP.Step15_Pack7zip(aConfig: TKMBuildConfiguration);
begin
  CheckFileExists('7-zip', f7zipPath);

  // Delete old archive if we had it for some reason
  DeleteFileIfExists(fBuildResult7zip);

  var cmd7zip := Format('"%s" a -t7z -m0=lzma2 -mx=9 -mfb=64 -md=128m -ms=on "%s" "%s"', [f7zipPath, fBuildResult7zip, fBuildFolder]);
  var res := CaptureConsoleOutput('.\', cmd7zip);
  fOnLog(res);

  CheckFileExists('Resulting 7z archive', fBuildResult7zip);

  var szAfter := TFile.GetSize(fBuildResult7zip);
  fOnLog(Format('Size of 7z - %d bytes', [szAfter]));

  if szAfter <= 0 then
    raise Exception.Create('Resulting 7z archive is too small?');
end;


procedure TKMBuilderKP.Step16_PackInstaller(aConfig: TKMBuildConfiguration);
begin
  // old - Knights Province (Alpha 13.2 r17800)
  // new - Knights Province 0.13.2 r17800
  var appName := Format('%s %d.%d.%d r%d', [fGameName, fBuildEpoch, fBuildMajor, fBuildMinor, fBuildRevision]);

  // Delete old installer if we had it for some reason
  if DirectoryExists('.\temp123\') then
    TDirectory.Delete('.\temp123\', True);
  DeleteFileIfExists(fBuildResultInstaller);

  var swConstants := TStreamWriter.Create('.\installer\Constants.iss');
  swConstants.WriteLine('; REVISION (write into Registry)');
  swConstants.WriteLine(Format('#define Revision '#39'r%d'#39, [fBuildRevision]));
  swConstants.WriteLine('');
  swConstants.WriteLine('; Folder from where files get taken');
  swConstants.WriteLine(Format('#define SourceFolder '#39'..\%s'#39, [fBuildFolder]));
  swConstants.WriteLine('');

  // Place installer in a temp folder, so that the Explorer does not touch it while it's being worked on by Inno
  swConstants.WriteLine(Format('#define OutputFolder '#39'%s'#39, ['..\temp123\']));
  swConstants.WriteLine('');

  swConstants.WriteLine('; How the installer executable will be named');
  swConstants.WriteLine(Format('#define OutputInstallerName '#39'%s'#39, [ChangeFileExt(fBuildResultInstaller, '')]));
  swConstants.WriteLine('');
  swConstants.WriteLine('; Application name used in many places');
  swConstants.WriteLine(Format('#define MyAppName '#39'%s'#39, [appName]));
  swConstants.WriteLine('');
  swConstants.WriteLine(Format('#define MyAppExeName '#39'%s'#39, ['KnightsProvince.exe']));
  swConstants.WriteLine(Format('#define Website '#39'%s'#39, ['http://www.knightsprovince.com/']));
  swConstants.Free;

  if CheckTerminated then Exit;

  CheckFileExists('InnoSetup', fInnoSetupPath);
  // InnoSetup is way too verbose
  var cmdInstaller := Format('"%s" ".\installer\InstallerFull.iss"', [fInnoSetupPath]);
  CaptureConsoleOutput2('.\', cmdInstaller, procedure (const aMsg: string) begin fOnLogVerbose(aMsg); end);

  RenameFile('.\temp123\' + fBuildResultInstaller, '.\' + fBuildResultInstaller);
  TDirectory.Delete('.\temp123\', True);

  var szAfter := TFile.GetSize(fBuildResultInstaller);
  fOnLog(Format('Size of "%s" - %d bytes', [fBuildResultInstaller, szAfter]));

  if szAfter <= 100000000 then
    raise Exception.Create('Resulting installer is less than 100mb - too small?' + sLineBreak +
      'This step often fails due to Windows Defender inspecting the installer EXE while Inno works with it. Add build folder to exclusions or temporary disable the antivirus.');
end;


procedure TKMBuilderKP.Step17_CreatePatch(aConfig: TKMBuildConfiguration);
begin
  var launcherFilename := ExpandFileName('.\Launcher.exe');
  var result7zipFilename := ExpandFileName('.\' + fBuildResult7zip);
  CheckFileExists('Launcher', launcherFilename);
  CheckFileExists('7-zip package', result7zipFilename);

  // Example:
  // old - .\Launcher.exe ".\kp2025-10-29 (Alpha 13 wip r17455).7z"
  // new - .\Launcher.exe ".\Knights Province Alpha 13.2.17455.7z"
  var cmdPatch := Format('%s "%s"', [launcherFilename, result7zipFilename]);
  CreateProcessSimple(cmdPatch, False, True, False);
end;


procedure TKMBuilderKP.Step18_RegisterOnKT(aConfig: TKMBuildConfiguration);
begin
  var ktAdminFilename := '.\KT_Admin.exe';
  CheckFileExists('KT Admin', ktAdminFilename);

  // Registrator will locate "version" file and read version info from it

  // Example:
  // old - ".\KT_Admin.exe" register "kp2025-10-29 (Alpha 13 wip r17455)"
  // new - ".\KT_Admin.exe" register "Knights Province 0.14.0 r17800"
  var cmdKtAdmin := Format('"%s" register "%s"', [ktAdminFilename, fBuildFolder]);
  CreateProcessSimple(cmdKtAdmin, True, True, False);
end;


// If we got this far - new build has succeeded!
// We should commit it now
procedure TKMBuilderKP.Step19_CommitAndTag(aConfig: TKMBuildConfiguration);
begin
  var listHasChanges := TStringList.Create;
  try
    // Step01 verified there were no stray changes before the build
    // Everything that is changed now - is a product of the build
    ListUncommited('.\', [fMapsRepoPath, fWikiRepoPath], listHasChanges);

    // Rerunning the build without changes changes no files
    for var I := 0 to listHasChanges.Count - 1 do
    begin
      var cmdCommit := Format('git commit -a -m "New version r%d"', [fBuildRevision]);
      var resCommit := CaptureConsoleOutput(listHasChanges[I], cmdCommit);
      fOnLog(resCommit);
    end;

    // Tag the main repo (duplicate tag is ignored, thats okay)
    var cmdTag := Format('git tag r%d', [fBuildRevision]);
    var resTag := CaptureConsoleOutput('.\', cmdTag);
    fOnLog(resTag);
  finally
    listHasChanges.Free;
  end;
end;


end.
