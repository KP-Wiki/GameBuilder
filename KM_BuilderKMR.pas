unit KM_BuilderKMR;
interface
uses
  System.SysUtils,
  KM_BuilderCommon;


type
  TKMBuilderKMR = class(TKMBuilder)
  private
    fGameName: string;
    fGameVersion: string;
    fGameBuildFlags: string;

    fTPRPath: string;
    fPreviousVersionPath: string;
    fMapsRepoPath: string;
    fPrivateRepoPath: string;
    fResourcesRepoPath: string;

    fDelphiRSVarsPath: string;
    fFPCUPdeluxePath: string;
    fMadExceptPath: string;
    fPandocPath: string;
    fInnoSetupPath: string;
    fTortoiseGitPath: string;

    fBuildRevision: Integer;
    fBuildFolder: string;
    fBuildResultInstaller: string;

    procedure Step00_UpdateRepositories(aConfig: TKMBuildConfiguration);
    procedure Step01_Initialize(aConfig: TKMBuildConfiguration);
    procedure Step02_ScanForDebugFlags(aConfig: TKMBuildConfiguration);
    procedure Step03_WriteVersion(aConfig: TKMBuildConfiguration);
    procedure Step04_CopyNetAuthSecure(aConfig: TKMBuildConfiguration);
    procedure Step05_DeleteTempFiles(aConfig: TKMBuildConfiguration);
    //todo -cBuilder: Update scripting code and wiki
    procedure Step06_GenerateDocs(aConfig: TKMBuildConfiguration);
    procedure Step07_CopyPrePack(aConfig: TKMBuildConfiguration);
    procedure Step08_RxxPack(aConfig: TKMBuildConfiguration);
    procedure Step09_BuildGameExe(aConfig: TKMBuildConfiguration);
    procedure Step10_PatchGameExe(aConfig: TKMBuildConfiguration);
    procedure Step11_ArrangeFolder(aConfig: TKMBuildConfiguration);
    procedure Step12_PackInstaller(aConfig: TKMBuildConfiguration);
    procedure Step13_CommitAndTag(aConfig: TKMBuildConfiguration);
    //todo -cBuilder: git Push wiki
  protected
    procedure SettingsLoad; override;
  public
    constructor Create(aOnLog, aOnLogVerbose: TProc<string>; aOnStepBegin: TKMEventStepBegin; aOnStepDone, aOnStepFail: TKMEventStepDone; aOnDone: TProc); override;

    procedure ExecuteWholeProjectGroup(aConfig: TKMBuildConfiguration); override;
    procedure CommitEverything; override;

    function GetInfo: string; override;
  end;


implementation
uses
  System.Classes, System.IniFiles, System.IOUtils, System.DateUtils, System.StrUtils,
  KromUtils,
  KM_BuilderUtility;


{ TKMBuilderKMR }
constructor TKMBuilderKMR.Create(aOnLog, aOnLogVerbose: TProc<string>; aOnStepBegin: TKMEventStepBegin; aOnStepDone, aOnStepFail: TKMEventStepDone; aOnDone: TProc);
begin
  inherited;

  // Builder constants
  fGameName := 'KaM Remake';
  fGameVersion := 'Beta';

  // Build information
  fBuildRevision := -1;
  fBuildFolder := '<no folder>';
  fBuildResultInstaller := '<no filename>';

  // Steps (order is important)
  fBuildSteps.Add(TKMBuildStep.New('Update repositories',   Step00_UpdateRepositories));
  fBuildSteps.Add(TKMBuildStep.New('Initialize',            Step01_Initialize));
  fBuildSteps.Add(TKMBuildStep.New('Scan for debug flags',  Step02_ScanForDebugFlags));
  fBuildSteps.Add(TKMBuildStep.New('Write version',         Step03_WriteVersion));
  fBuildSteps.Add(TKMBuildStep.New('Copy NetAuthSecure',    Step04_CopyNetAuthSecure));
  fBuildSteps.Add(TKMBuildStep.New('Delete temp files',     Step05_DeleteTempFiles));
  fBuildSteps.Add(TKMBuildStep.New('Generate docs',         Step06_GenerateDocs));
  fBuildSteps.Add(TKMBuildStep.New('Copy pre-pack',         Step07_CopyPrePack));
  fBuildSteps.Add(TKMBuildStep.New('RXX pack',              Step08_RxxPack));
  fBuildSteps.Add(TKMBuildStep.New('Build executables',     Step09_BuildGameExe));
  fBuildSteps.Add(TKMBuildStep.New('Patch game executable', Step10_PatchGameExe));
  fBuildSteps.Add(TKMBuildStep.New('Arrange build folder',  Step11_ArrangeFolder));
  fBuildSteps.Add(TKMBuildStep.New('Pack installer',        Step12_PackInstaller));
  fBuildSteps.Add(TKMBuildStep.New('Commit and Tag',        Step13_CommitAndTag));

  // Scenarios

  // Beta build to folder, lots of debug features enabled
  fBuildScenarios.Add(TKMBuildScenario.Create('Debug (no installer, no commit)', bcDebug,   [0,1,2,3,4,5,6,7,8,9,10,11      ]));

  // Beta build with lots of debug features enabled
  fBuildScenarios.Add(TKMBuildScenario.Create('Debug (installer, no commit)',    bcDebug,   [0,1,2,3,4,5,6,7,8,9,10,11,12   ]));

  // Public release version, without any extra slowdowns like DBG_DBG_RNG_SPY or alike
  fBuildScenarios.Add(TKMBuildScenario.Create('Release (installer)',             bcRelease, [0,1,2,3,4,5,6,7,8,9,10,11,12,13]));
end;


procedure TKMBuilderKMR.SettingsLoad;
begin
  var newIni := TMemIniFile.Create(ChangeFileExt(ParamStr(0), '.ini'));
  try
    // Paths relative to Builder.exe
    fTPRPath              := newIni.ReadString('KMR', 'TPR',          '..\kam_tpr_gog\');
    fPreviousVersionPath  := newIni.ReadString('KMR', 'PreviousKMR',  '..\kam_remake_previous\');
    fMapsRepoPath         := newIni.ReadString('KMR', 'Missions',     '..\missions\');
    fPrivateRepoPath      := newIni.ReadString('KMR', 'Private',      '..\private\');
    fResourcesRepoPath    := newIni.ReadString('KMR', 'Resources',    '..\resources\');

    if not DirectoryExists(fTPRPath)             then fTPRPath             := 'N/A';
    if not DirectoryExists(fPreviousVersionPath) then fPreviousVersionPath := 'N/A';
    if not DirectoryExists(fMapsRepoPath)        then fMapsRepoPath        := 'N/A';
    if not DirectoryExists(fPrivateRepoPath)     then fPrivateRepoPath     := 'N/A';
    if not DirectoryExists(fResourcesRepoPath)   then fResourcesRepoPath   := 'N/A';

    // External apps
    fDelphiRSVarsPath := newIni.ReadString('KMR', 'RSVars',      'C:\Program Files (x86)\Embarcadero\Studio\22.0\bin\rsvars.bat');
    fFPCUPdeluxePath  := newIni.ReadString('KMR', 'FPCUPDeluxe', 'C:\fpcupdeluxe\lazarus\lazbuild.exe');
    fMadExceptPath    := newIni.ReadString('KMR', 'MadExcept',   'C:\Program Files (x86)\madCollection\madExcept\Tools\madExceptPatch.exe');
    fPandocPath       := newIni.ReadString('KMR', 'Pandoc',      'C:\pandoc-3.8.2.1\pandoc.exe');
    fInnoSetupPath    := newIni.ReadString('KMR', 'InnoSetup',   'C:\Program Files (x86)\Inno Setup 6\iscc.exe');
    fTortoiseGitPath  := newIni.ReadString('KMR', 'TortoiseGit', 'C:\Program Files\TortoiseGit\bin\TortoiseGitProc.exe');
  finally
    newIni.Free;
  end;
end;


function TKMBuilderKMR.GetInfo: string;
begin
  var sb := TStringBuilder.Create;

  // Constants
  sb.AppendLine(Format('Game name:    %s', [fGameName]));
  sb.AppendLine(Format('Game version: %s', [fGameVersion]));
  sb.AppendLine(Format('Build flags:  %s', [fGameBuildFlags]));

  // Component paths
  sb.AppendLine('');
  sb.AppendLine(Format('Previous build: %s', [fPreviousVersionPath]));
  sb.AppendLine(Format('Maps repo:      %s', [fMapsRepoPath]));
  sb.AppendLine(Format('TPR:            %s', [fTPRPath]));
  sb.AppendLine(Format('Private repo:   %s', [fPrivateRepoPath]));
  sb.AppendLine(Format('Resources repo: %s', [fResourcesRepoPath]));

  // External apps
  sb.AppendLine('');
  sb.AppendLine(Format('Delphi rsvars:  %s', [fDelphiRSVarsPath]));
  sb.AppendLine(Format('FPCUPdeluxe:    %s', [fFPCUPdeluxePath]));
  sb.AppendLine(Format('madExcept:      %s', [fMadExceptPath]));
  sb.AppendLine(Format('Pandoc:         %s', [fPandocPath]));
  sb.AppendLine(Format('Inno Setup:     %s', [fInnoSetupPath]));

  // Properties
  sb.AppendLine('');
  sb.AppendLine(Format('Revision:       r%d', [fBuildRevision]));
  sb.AppendLine(Format('Folder:         %s', [fBuildFolder]));
  sb.AppendLine(Format('Installer:      %s', [fBuildResultInstaller]));

  Result := Trim(sb.ToString);
  sb.Free;
end;


procedure TKMBuilderKMR.ExecuteWholeProjectGroup(aConfig: TKMBuildConfiguration);
begin
  fWorker := TThread.CreateAnonymousThread(
    procedure
    begin
      try
        fOnLog(Format('Starting builder thread %d', [TThread.CurrentThread.ThreadID]));

        BuildDelphiGroup(fDelphiRSVarsPath, 'KaMProjectGroup.groupproj', aConfig);

        fOnDone;
      except
        on E: Exception do
          fOnLog('ERROR: ' + E.Message);
      end;
    end);

  fWorker.FreeOnTerminate := False;
  fWorker.Start;
end;


procedure TKMBuilderKMR.CommitEverything;
begin
  var listHasChanges := TStringList.Create;
  try
    //todo -cBuilder: Skip missing repos
    ListUncommited('.\', [fMapsRepoPath, fPrivateRepoPath, fResourcesRepoPath], listHasChanges);

    if listHasChanges.Count = 0 then
      fOnLog('No changes to commit');

    // Iterate in reverse to have submodules on top
    for var I := listHasChanges.Count - 1 downto 0 do
    begin
      var cmdCommit := fTortoiseGitPath + ' /command:commit /path:"' + listHasChanges[I] + '"';
      CreateProcessSimple(cmdCommit, True, False, False);
    end;

    fOnLog('Done');
  finally
    listHasChanges.Free;
  end;
end;


procedure TKMBuilderKMR.Step00_UpdateRepositories(aConfig: TKMBuildConfiguration);
begin
  if Trim(CaptureConsoleOutput('.\', 'git rev-parse --abbrev-ref HEAD')) = 'HEAD' then
    raise Exception.Create('HEAD is detached');

  fOnLog('Update submodules ..');
  var cmdUpdateSubmodules := 'git submodule update --init --merge --recursive --remote --progress';
  var resUpdateSubmodules := CaptureConsoleOutput('.\', cmdUpdateSubmodules);
  resUpdateSubmodules := StringReplace(resUpdateSubmodules, #10, sLineBreak, [rfReplaceAll]);
  fOnLog(resUpdateSubmodules);
  fOnLog('Update submodules done' + sLineBreak);

  if CheckTerminated then Exit;

  fOnLog('Checkout "master" ..');
  var cmdCheckoutMaster := 'git checkout master';
  var resCheckoutMaster := CaptureConsoleOutput('.\', cmdCheckoutMaster);
  fOnLog(resCheckoutMaster);
  fOnLog('Checkout "master" done' + sLineBreak);

  if CheckTerminated then Exit;

  fOnLog('Pull "master" ..');
  var cmdPullMaster := 'git pull';
  var resPullMaster := CaptureConsoleOutput('.\', cmdPullMaster);
  fOnLog(resPullMaster);
  fOnLog('Pull "master" done' + sLineBreak);

  if CheckTerminated then Exit;

  if DirectoryExists(fPrivateRepoPath) then
  begin
    fOnLog('Pull "private" ..');
    var cmdPullPrivate := 'git pull';
    var resPullPrivate := CaptureConsoleOutput(fPrivateRepoPath, cmdPullPrivate);
    fOnLog(resPullPrivate);
    fOnLog('Pull "private" done' + sLineBreak);
  end else
    fOnLog('WARNING: Private repo not available');

  if CheckTerminated then Exit;

  // Resources repo is public, should be available
  CheckFolderExists('Resources repo', fResourcesRepoPath);

  fOnLog('Pull "resources" ..');
  var cmdPullResources := 'git pull';
  var resPullResources := CaptureConsoleOutput(fResourcesRepoPath, cmdPullResources);
  fOnLog(resPullResources);
  fOnLog('Pull "resources" done' + sLineBreak);

  if CheckTerminated then Exit;

  // Missions repo is public, should be available
  CheckFolderExists('Missions repo', fMapsRepoPath);

  fOnLog(Format('Pulling "missions" repo from "%s" ..', [fMapsRepoPath]));
  var cmdPullMaps := 'git pull';
  var resPullMaps := CaptureConsoleOutput(fMapsRepoPath, cmdPullMaps);
  fOnLog(resPullMaps);
  fOnLog('Pull "missions" done' + sLineBreak);
end;


procedure TKMBuilderKMR.Step01_Initialize(aConfig: TKMBuildConfiguration);
begin
  CheckFileExists('Main project file', 'KaM_Remake.dproj');

  // Get revision number from git
  fOnLog('rev-list ..');
  var cmdRevList := Format('cmd.exe /C "@FOR /F "USEBACKQ tokens=*" %%F IN (`git rev-list --count HEAD`) DO @ECHO %%F"', []);
  var res := CaptureConsoleOutput('.\', cmdRevList);

  // We increment revision number by 1, as we are going to make one more commit for KM_Revision.inc
  fBuildRevision := StrToInt(Trim(res)) + 1;
  fOnLog(Format('Rev number - %d', [fBuildRevision]));

  fBuildFolder := Format('%s %s r%d\', [fGameName, fGameVersion, fBuildRevision]);
  fBuildResultInstaller := ExcludeTrailingPathDelimiter(fBuildFolder) + '.exe';
end;


procedure TKMBuilderKMR.Step02_ScanForDebugFlags(aConfig: TKMBuildConfiguration);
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
    ScanForCompilerDirectivesInPas('.\src\', 'ext\', '{$I KaM_Remake.inc}',
      procedure (aFlag: TKMDebugScan)
      begin
        fOnLog(Format('%s: %s', [aFlag.FilePath, aFlag.FlagName]));
      end,
      scanCount);
    fOnLog(Format('Scanned %d pas files for {$I KaM_Remake.inc}', [scanCount]));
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
    fOnLog(Format('Scanned %d pas files (ignoring utils) for debug flags', [pasFilesScanned]));
  end;

  // Scan game code for debug flags (ignore Utils for now)
  begin
    var incFilesScanned: Integer;
    ScanForDebugFlagsInInc('.\',
      procedure (aFlag: TKMDebugScan)
      begin
        fOnLog(Format('%s [%d]: %s', [aFlag.FilePath, aFlag.LineNumber, aFlag.LineText]));
        fGameBuildFlags := fGameBuildFlags + IfThen(fGameBuildFlags <> '', ', ') + aFlag.FlagName;
      end,
      incFilesScanned);
    fOnLog(Format('Scanned %d inc files (ignoring utils) for debug flags', [incFilesScanned]));
  end;
end;


procedure TKMBuilderKMR.Step03_WriteVersion(aConfig: TKMBuildConfiguration);
begin
  // Write revision number for the game exe
  TFile.WriteAllText('.\KM_Revision.inc', 'GAME_REVISION_NUM = ' + IntToStr(fBuildRevision));

  // Write a revision number and a build date into Changelog.txt
  begin
    var sl := TStringList.Create;
    sl.LoadFromFile('.\Changelog.txt');

    var placeholderFound := False;
    for var I := 0 to sl.Count - 1 do
    begin
      var placeholder := Pos('r_____ []', sl[I]);
      if placeholder > 0 then
      begin
        placeholderFound := True;

        if (I + 2 > sl.Count - 1) or (sl[I + 1] = '') or (sl[I + 2] = '') then
          raise Exception.Create('Version placeholder in Changelog.txt must be followed by a separator line and at least one entry');

        // We dont trust system function for date formatting, they fallback to native OS format
        var buildYear := YearOf(Now);
        var buildMonth := MonthOf(Now);
        var buildDay := DayOf(Now);
        var verString := LeftStr(sl[I], placeholder - 2) + Format(' r%d [%4d.%.2d.%.2d]', [fBuildRevision, buildYear, buildMonth, buildDay]);

        // Insert below, (so that we keep the placeholder for the next version above)
        sl.Insert(I + 1, DupeString('-', 30));
        sl.Insert(I + 2, '');
        sl.Insert(I + 3, '');
        sl.Insert(I + 4, verString);
        Break;
      end;
    end;

    if not placeholderFound then
      raise Exception.Create('Version placeholder could not be found in the Changelog.txt');

    sl.SaveToFile('.\Changelog.txt');
    sl.Free;
  end;
end;


procedure TKMBuilderKMR.Step04_CopyNetAuthSecure(aConfig: TKMBuildConfiguration);
begin
  if DirectoryExists(fPrivateRepoPath) then
  begin
    var nsaSource := fPrivateRepoPath + 'src\net\KM_NetAuthSecure.pas';
    var nsaDest := '.\src\net\KM_NetAuthSecure.pas';

    var szDest := TFile.GetSize(nsaDest);
    fOnLog(Format('Size of old - %d bytes', [szDest]));
    CopyFile(nsaSource, nsaDest);
    szDest := TFile.GetSize(nsaDest);
    fOnLog(Format('Size of new - %d bytes', [szDest]));
  end else
  begin
    if not ContainsText(fGameBuildFlags, 'DBG_SKIP_SECURE_AUTH') then
      raise Exception.Create('KM_NetAuthSecure unavailable. DBG_SKIP_SECURE_AUTH must be defined')
    else
      fOnLog('KM_NetAuthSecure unavailable, but DBG_SKIP_SECURE_AUTH is defined');
  end;
end;


procedure TKMBuilderKMR.Step05_DeleteTempFiles(aConfig: TKMBuildConfiguration);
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

  if CheckTerminated then Exit;

  // Delete all count.dat files from sfx folders recursively, they are temp game files
  fOnLog('Deleting sfx\count.dat');
  DeleteRecursive(ExpandFileName('.\data\sfx\'), ['count.dat'], []);
end;


procedure TKMBuilderKMR.Step06_GenerateDocs(aConfig: TKMBuildConfiguration);
const
  LANG: array [0..3] of string = ('eng', 'ger', 'pol', 'rus');
begin
  CheckFileExists('Pandoc', fPandocPath);

  fOnLog('Generating docs ..');
  for var I := Low(LANG) to High(LANG) do
  begin
    fOnLog('language: ' + LANG[I]);

    //todo -cBuilder: Folder structure should be simplified
    var cmd := Format(
      '"%s" ' +                                                     // Pandoc.exe
      '-c .\Docs\Readme\readme.css ' +                              // Specifies a CSS stylesheet (--css)
      '-s ' +                                                       // Generates a standalone document (--standalone), including HTML headers and body
      '-f gfm ' +                                                   // Specifies GitHub Flavored Markdown as the input format (--from=gfm)
      '.\Docs\Readme\getting-started_%s.md ' +                      // Input Markdown file
      '-o .\Docs\Readme\Readme_%s.html ' +                          // Specifies the output file (--output)
      '--metadata-file=".\Docs\Readme\Readme\metadata_%s.yml" ' +   // Loads document metadata from an external YAML file
      '--embed-resources',                                          // Complete HTML document with embedded resources
      [fPandocPath, LANG[I], LANG[I], LANG[I]]);

    var res := CaptureConsoleOutput('.\', cmd);

    if res <> '' then
      fOnLog(res);
  end;
  fOnLog('Generating docs done' + sLineBreak);
end;


procedure TKMBuilderKMR.Step07_CopyPrePack(aConfig: TKMBuildConfiguration);
begin
  // Copy palettes and defines (required for RXX packing)

  if DirectoryExists(fPrivateRepoPath) then
  begin
    // Private repo contains required versions of files
    fOnLog('Copy data files from private repo');

    CheckFolderExists('Data GFX', fPrivateRepoPath + 'data\gfx\');
    CopyFilesRecursive(fPrivateRepoPath + 'data\gfx\', '.\data\gfx\', '*', False);

    // We need to check CRCs because KaM is inconsistent:
    //  - Steam version has 18 for Scout range, where's older TPR has it at 9 and some versions at 12
    CheckFileExists('TPR houses.dat', fPrivateRepoPath + 'data\defines\houses.dat');
    CheckFileCRC(fPrivateRepoPath + 'data\defines\houses.dat', $2D7A7842);
    CopyFile(fPrivateRepoPath + 'data\defines\houses.dat', '.\data\defines\houses.dat');

    CheckFileExists('TPR unit.dat', fPrivateRepoPath + 'data\defines\unit.dat');
    CheckFileCRC(fPrivateRepoPath + 'data\defines\unit.dat', $9129140C);
    CopyFile(fPrivateRepoPath + 'data\defines\unit.dat', '.\data\defines\unit.dat');
  end else
  begin
    // It is important that KMR build process requires original TPR
    fOnLog('Copy data files from original KaM TPR game');

    CheckFolderExists('Data GFX', fTPRPath + 'data\gfx\');
    CopyFilesRecursive(fTPRPath + 'data\gfx\', '.\data\gfx\', '*', False);

    // We need to check CRCs because KaM is inconsistent:
    //  - Steam version has 18 for Scout range, where's older TPR has it at 9 and some versions at 12
    CheckFileExists('TPR houses.dat', fTPRPath + 'data\defines\houses.dat');
    CheckFileCRC(fTPRPath + 'data\defines\houses.dat', $2D7A7842);
    CopyFile(fTPRPath + 'data\defines\houses.dat', '.\data\defines\houses.dat');

    CheckFileExists('TPR unit.dat', fTPRPath + 'data\defines\unit.dat');
    CheckFileCRC(fTPRPath + 'data\defines\unit.dat', $9129140C);
    CopyFile(fTPRPath + 'data\defines\unit.dat', '.\data\defines\unit.dat');
  end;
end;


procedure TKMBuilderKMR.Step08_RxxPack(aConfig: TKMBuildConfiguration);
begin
  // The tool is thought to be quite reliable, hence we opt for "Release" build, so that it works faster
  BuildDelphi(fDelphiRSVarsPath, '.\Utils\RXXPacker\RXXPacker.dproj', bcRelease, bpWin32, '.\Utils\RXXPacker\RXXPacker.exe');

  if CheckTerminated then Exit;

  // Remove previous attempt
  if DirectoryExists('.\data\sprites\') then
    TDirectory.Delete('.\data\sprites\', True);

  if CheckTerminated then Exit;

  if DirectoryExists(fPrivateRepoPath) then
  begin
    CheckFolderExists('Original RX', fPrivateRepoPath + 'data\gfx\res\');
    CheckFolderExists('SpriteResource', fResourcesRepoPath + 'SpriteResource\');
    CheckFolderExists('SpriteInterpolatedResource', fPrivateRepoPath + 'SpriteInterp\Output\');

    fOnLog('RXX Pack ..');
    // Pack rx textures to rxx (with interpolated)
    var cmdRxxPack := Format('cmd.exe /C ".\Utils\RXXPacker\RXXPacker.exe srx "%s" srmk "%s" sint "%s" d "%s" rxa all"', [
      fPrivateRepoPath + 'data\gfx\res\',         // Source RX
      fResourcesRepoPath + 'SpriteResource\',     // Source Remake
      fPrivateRepoPath + 'SpriteInterp\Output\',  // Source interpolated (could be missing)
      '.\data\sprites\'                           // Destination
      ]);

    CaptureConsoleOutput2('.\', cmdRxxPack, procedure (const aMsg: string) begin fOnLog(aMsg); end);
  end else
  begin
    //todo -cBuilder: Allow to specify interpolated sprites path
    CheckFolderExists('Original RX', fTPRPath + 'data\gfx\res\');
    CheckFolderExists('SpriteResource', fResourcesRepoPath + 'SpriteResource\');

    fOnLog('RXX Pack ..');
    // Pack rx textures to rxx (without interpolated)
    var cmdRxxPack := Format('cmd.exe /C ".\Utils\RXXPacker\RXXPacker.exe srx "%s" srmk "%s" d "%s" all"', [
      fTPRPath + 'data\gfx\res\',               // Source RX
      fResourcesRepoPath + 'SpriteResource\',     // Source Remake
      '.\data\sprites\'                           // Destination
      ]);

    CaptureConsoleOutput2('.\', cmdRxxPack, procedure (const aMsg: string) begin fOnLog(aMsg); end);
  end;

  fOnLog('RXX Pack done' + sLineBreak);
end;


procedure TKMBuilderKMR.Step09_BuildGameExe(aConfig: TKMBuildConfiguration);
begin
  BuildDelphi(fDelphiRSVarsPath, 'KaM_Remake.dproj', aConfig, bpWin32, 'KaM_Remake.exe');

  if CheckTerminated then Exit;

  BuildDelphi(fDelphiRSVarsPath, 'Utils\Campaign builder\CampaignBuilder.dproj', aConfig, bpWin32, 'Utils\Campaign builder\CampaignBuilder.exe');

  if CheckTerminated then Exit;

  BuildDelphi(fDelphiRSVarsPath, 'Utils\DedicatedServer\KaM_DedicatedServer.dproj', aConfig, bpWin32, 'Utils\DedicatedServer\KaM_DedicatedServer.exe');

  if CheckTerminated then Exit;

  BuildDelphi(fDelphiRSVarsPath, 'Utils\DedicatedServerGUI\KaM_DedicatedServerGUI.dproj', aConfig, bpWin32, 'Utils\DedicatedServerGUI\KaM_DedicatedServerGUI.exe');

  if CheckTerminated then Exit;

  BuildDelphi(fDelphiRSVarsPath, 'Utils\ScriptValidator\ScriptValidator.dproj', aConfig, bpWin32, 'Utils\ScriptValidator\ScriptValidator.exe');

  if CheckTerminated then Exit;

  BuildDelphi(fDelphiRSVarsPath, 'Utils\TranslationManager (from kp-wiki)\TranslationManager.dproj', aConfig, bpWin32, 'Utils\TranslationManager (from kp-wiki)\TranslationManager.exe');

  if CheckTerminated then Exit;

  //todo -cBuilder: Add ScriptingEditor as submodule
  //BuildDelphi(fDelphiRSVarsPath, 'Utils\ScriptingEditor (from kp-wiki)\ScriptingEditor.dproj', aConfig, bpWin32, 'Utils\ScriptingEditor (from kp-wiki)\ScriptingEditor.exe');

  if CheckTerminated then Exit;

  BuildFpc(fFPCUPdeluxePath, 'Utils\DedicatedServer\KaM_DedicatedServer_win32-linux_x86.lpi', 'Utils\DedicatedServer\KaM_Remake_Server_linux_x86');

  if CheckTerminated then Exit;

  BuildFpc(fFPCUPdeluxePath, 'Utils\DedicatedServer\KaM_DedicatedServer_win32-linux_x86_64.lpi', 'Utils\DedicatedServer\KaM_Remake_Server_linux_x86_64');
end;


procedure TKMBuilderKMR.Step10_PatchGameExe(aConfig: TKMBuildConfiguration);
begin
  var exeSizeBefore := TFile.GetSize('KaM_Remake.exe');
  fOnLog(Format('Size before patch - %d bytes', [exeSizeBefore]));

  fOnLog('Patching KaM_Remake.exe');
  begin
    CheckFileExists('madExcept', fMadExceptPath);

    var s := Format('cmd.exe /C ""%s" "%s""', [fMadExceptPath, 'KaM_Remake.exe']);
    var s2 := CaptureConsoleOutput('.\', s);
    fOnLog(s2);
  end;

  // Check that patching went well and file is still there
  CheckFileExists('Game exe', 'KaM_Remake.exe');

  var exeSizeAfter := TFile.GetSize('KaM_Remake.exe');
  fOnLog(Format('Size after patch - %d bytes', [exeSizeAfter]));

  if exeSizeAfter <= exeSizeBefore then
    raise Exception.Create('Patching failed?');
end;


procedure TKMBuilderKMR.Step11_ArrangeFolder(aConfig: TKMBuildConfiguration);
begin
  if DirectoryExists('.\' + fBuildFolder) then
  begin
    fOnLog(Format('Deleting old build folder of "%s"', [fBuildFolder]));
    TDirectory.Delete('.\' + fBuildFolder, True);
  end;

  ForceDirectories('.\' + fBuildFolder);

  // cur1.ani - maintained by Main code repo
  CopyFolder('.\data\cursors\', fBuildFolder + 'data\cursors\');

  // Houses.dat - brought over from TPR or Private
  // interp.dat - maintained by Main code repo
  // mapelem.dat - maintained by Main code repo
  // tiles.json - maintained by Main code repo
  // Unit.dat - brought over from TPR or Private
  CopyFolder('.\data\defines\', fBuildFolder + 'data\defines\');

  // *.libx - maintained by Main code repo
  CopyFolder('.\data\text\', fBuildFolder + 'data\text\');

  // *.rxx - generated by RxxPack step
  CopyFolder('.\data\sprites\', fBuildFolder + 'data\sprites\');

  // locales.txt - maintained by Main code repo
  CopyFile('.\data\locales.txt', fBuildFolder + 'data\locales.txt');

  // *.libx - generated by GenerateDocs step
  CopyFilesRecursive('.\Docs\Readme\', fBuildFolder + '.\', '*.html', False);

  // Sounds\ - maintained by Main code repo
  CopyFolder('.\Sounds\', fBuildFolder + 'Sounds\');

  // lib\ - maintained by Main code repo
  CopyFolder('.\lib\', fBuildFolder + 'lib\');

  // Readme.txt - maintained by Main code repo
  CopyFile('.\Modding graphics\Readme.txt', fBuildFolder + 'Modding graphics\Readme.txt');

  // Copy maps directly to build folder, as we may have altered test maps locally that we dont want to loose
  CheckFolderExists('Maps repository', fMapsRepoPath);
  CopyFolder(fMapsRepoPath + 'Campaigns\', fBuildFolder + 'Campaigns\');
  CopyFolder(fMapsRepoPath + 'Maps\', fBuildFolder + 'Maps\');
  CopyFolder(fMapsRepoPath + 'MapsMP\', fBuildFolder + 'MapsMP\');
  CopyFolder(fMapsRepoPath + 'Tutorials\', fBuildFolder + 'Tutorials\');

  if CheckTerminated then Exit;

  // Fonts\ - maintained by Resources repo
  CopyFolder(fResourcesRepoPath + 'Fonts\', fBuildFolder + 'data\gfx\fonts\');

  if DirectoryExists(fPrivateRepoPath) then
  begin
    CopyFolder(fPrivateRepoPath + 'data\', fBuildFolder + 'data\');

    // Videos\ - maintained by Private repo
    CopyFolder(fPrivateRepoPath + 'Video\Campaigns\', fBuildFolder + 'Campaigns\');
    CopyFolder(fPrivateRepoPath + 'Video\data\', fBuildFolder + 'data\');
  end else
  begin
    //todo -cBuilder: Copy from KaM_TPR
  end;

  // We rely on previous build to maintain the Media files
  CopyFolder(fPreviousVersionPath + 'data\sfx\', fBuildFolder + 'data\sfx\');
  CopyFolder(fPreviousVersionPath + 'Music\', fBuildFolder + 'Music\');
  CopyFilesRecursive(fPreviousVersionPath + 'Campaigns\', fBuildFolder + 'Campaigns\', '*.mp3', True);

  CopyFile('.\Changelog.txt', fBuildFolder + 'Changelog.txt');

  // Copy selected executable files
  CopyFile('.\KaM_Remake.exe', fBuildFolder + 'KaM_Remake.exe');
  CopyFile('.\bass.dll', fBuildFolder + 'bass.dll');
  CopyFile('.\ogg.dll', fBuildFolder + 'ogg.dll');
  CopyFile('.\vorbis.dll', fBuildFolder + 'vorbis.dll');
  CopyFile('.\vorbisfile.dll', fBuildFolder + 'vorbisfile.dll');
  CopyFile('.\Installer\uninst_clean.bat', fBuildFolder + 'uninst_clean.bat');
  CopyFile('.\Installer\oalinst.exe', fBuildFolder + 'oalinst.exe');

  //todo -cBuilder: Copy Scripting Editor
  //Utils\ScriptingEditor (from kp-wiki)\ScriptingEditor.exe

  // copy utility applications exe files
  CopyFile('.\KM_TextIDs.inc', fBuildFolder + 'Utils\KM_TextIDs.inc');
  CopyFile('.\KaM_Remake_Settings_ini_readme.txt', fBuildFolder + 'Utils\KaM_Remake_Settings_ini_readme.txt');
  CopyFile('.\Utils\Campaign builder\CampaignBuilder.exe', fBuildFolder + 'Utils\CampaignBuilder.exe');
  CopyFile('.\Utils\DedicatedServer\KaM_DedicatedServer.exe', fBuildFolder + 'Utils\KaM_Remake_Server_win32.exe');
  CopyFile('.\Utils\DedicatedServerGUI\KaM_DedicatedServerGUI.exe', fBuildFolder + 'Utils\KaM_Remake_ServerGUI_win32.exe');
  CopyFile('.\Utils\ScriptValidator\ScriptValidator.exe', fBuildFolder + 'Utils\ScriptValidator.exe');
  CopyFile('.\Utils\TranslationManager (from kp-wiki)\TranslationManager.exe', fBuildFolder + 'Utils\TranslationManager.exe');

  // copy Linux dedicated servers
  CopyFile('.\Utils\DedicatedServer\KaM_Remake_Server_linux_x86', fBuildFolder + 'Utils\KaM_Remake_Server_linux_x86');
  CopyFile('.\Utils\DedicatedServer\KaM_Remake_Server_linux_x86_64', fBuildFolder + 'Utils\KaM_Remake_Server_linux_x86_64');
end;


procedure TKMBuilderKMR.Step12_PackInstaller(aConfig: TKMBuildConfiguration);
begin
  if DirectoryExists(fPrivateRepoPath) then
  begin
    CheckFileExists('Installer secret', fPrivateRepoPath + 'Installer\CheckKaM.iss');
    CopyFile(fPrivateRepoPath + 'Installer\CheckKaM.iss', '.\Installer\CheckKaM.iss');
  end else
  begin
    fOnLog('WARNING: Private repo unavailable. No installer can be made.');
    Exit;
  end;

  // Delete old installer if we had it for some reason
  if DirectoryExists('.\temp123\') then
    TDirectory.Delete('.\temp123\', True);
  DeleteFileIfExists(fBuildResultInstaller);

  var swConstants := TStreamWriter.Create('.\Installer\Constants_local.iss');
  // Folders are relative to ".\Installer\"
  swConstants.WriteLine(Format('#define BuildFolder '#39'%s'#39, ['..\' + ExcludeTrailingPathDelimiter(fBuildFolder)]));
  // Place installer in a temp folder, so that the Explorer does not touch it while it's being worked on by Inno
  swConstants.WriteLine(Format('#define OutputFolder '#39'%s'#39, ['..\temp123\']));
  swConstants.Free;

  var swRevision := TStreamWriter.Create('.\Installer\Revision.iss');
  swRevision.WriteLine(Format('#define Revision '#39'r%d'#39, [fBuildRevision]));
  swRevision.Free;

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


procedure TKMBuilderKMR.Step13_CommitAndTag(aConfig: TKMBuildConfiguration);
begin
  fOnLog('commit ..');
  var cmdCommit := Format('git commit -m "New version %d" -- "KM_Revision.inc"', [fBuildRevision]);
  CreateProcessSimple(cmdCommit, False, True, False);

  if CheckTerminated then Exit;

  fOnLog('tag ..');
  var cmdTag := Format('git tag r%d', [fBuildRevision]);
  CreateProcessSimple(cmdTag, False, True, False);
end;


end.
