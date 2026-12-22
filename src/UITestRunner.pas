
unit UITestRunner;

//----------------------------------------------------------------------------------------------------------------------
//
// UITestRunner - Automated UI Self-Test Runner
//
// Comprehensive automated testing:
//   Phase 0: Close startup dialogs (Tips etc.)
//   Phase 1: Open a test model file (Examples/order.xml)
//   Phase 2: Create tables and relationships programmatically
//   Phase 3: Open and close modal dialogs (Options, Model Options, SQL Script)
//   Phase 4: Export SQL create script to file
//   Phase 5: Save model to a new file
//   Phase 6: Click all menu items and check for exceptions
//   Phase 7: Click all buttons and check for exceptions
//
//----------------------------------------------------------------------------------------------------------------------

{$I DBDesigner4.inc}

interface

uses
  SysUtils, Classes, Forms, Controls, Menus, Buttons, StdCtrls, ExtCtrls;

function RunUITests(AMainForm: TForm; const LogFileName: string = ''): Integer;
function HasSelfTestParam: Boolean;
(** Tells whether the unattended MS SQL reverse engineering run was requested.
    @returns(True when the command line holds --reveng-mssql=<params>) *)
function HasRevEngMSSQLParam: Boolean;
(** Runs EERMSSQLReverseEngineer on all tables with relations from declared foreign keys,
    saves the model to the file of --reveng-out= and reopens it with the application's loader.
    --reveng-mssql= holds dbExpress-style parameters separated by semicolons, for example
    Database=MyDSN;OS Authentication=True. The log goes to <out>.log. Reads the database only.
    @param(AMainForm [In] the main form, owner of the model forms)
    @returns(0 on success, 1 on failure, usable as process exit code) *)
function RunRevEngMSSQL(AMainForm: TForm): Integer;

implementation

uses EER, EERModel, EERExportSQLScript, OptionsModel, Options, Main,
     EditorImage, ZoomSel, PaletteDataTypesReplace, EERPageSetup,
     DBDM, DBEERDM, MainDM, IniFiles;

type
  TTestResult = (trPass, trFail, trSkip);

  TTestEntry = record
    ComponentName: string;
    ComponentClass: string;
    Result: TTestResult;
    ErrorMessage: string;
    StackTrace: string;
  end;

  { Helper class to provide TNotifyEvent for the modal-close timer }
  TModalCloser = class
    procedure OnTimer(Sender: TObject);
  end;

var
  TestLog: TStringList;
  ModalCloseTimer: TTimer;
  ModalCloser: TModalCloser;
  // Track the last created EERForm so phases can share it
  LastCreatedEERForm: TEERForm;

// ---------------------------------------------------------------------------
// Logging
// ---------------------------------------------------------------------------
procedure Log(const Msg: string);
begin
  if Assigned(TestLog) then
    TestLog.Add(Msg);
  WriteLn(Msg);
  Flush(Output); // stdout is block-buffered when redirected; keep it live for hang diagnosis
end;

procedure LogSeparator;
begin
  Log(StringOfChar('=', 78));
end;

procedure FlushLog(const FileName: string);
begin
  if Assigned(TestLog) then
  try
    TestLog.SaveToFile(FileName);
  except
  end;
end;

function GetExceptionStackTrace: string;
var
  I: Integer;
  Frames: PPointer;
begin
  Result := BackTraceStrFunc(ExceptAddr);
  if ExceptFrameCount > 0 then
  begin
    Frames := ExceptFrames;
    for I := 0 to ExceptFrameCount - 1 do
      Result := Result + LineEnding + '  ' + BackTraceStrFunc(Frames[I]);
  end;
end;

function HasSelfTestParam: Boolean;
var
  I: Integer;
begin
  Result := False;
  for I := 1 to ParamCount do
    if (CompareText(ParamStr(I), '--selftest') = 0) or
       (CompareText(ParamStr(I), '-selftest') = 0) then
    begin
      Result := True;
      Exit;
    end;
end;

// ---------------------------------------------------------------------------
// Modal-close timer
// ---------------------------------------------------------------------------
procedure TModalCloser.OnTimer(Sender: TObject);
var
  I: Integer;
  F: TForm;
begin
  TTimer(Sender).Enabled := False;
  for I := Screen.FormCount - 1 downto 0 do
  begin
    F := Screen.Forms[I];
    if (F.Visible) and (fsModal in F.FormState) then
    begin
      Log('  [AUTO-CLOSE] Closing modal: ' + F.Name + ' (' + F.ClassName + ')');
      F.ModalResult := mrCancel;
      Exit;
    end;
  end;
end;

procedure ScheduleModalClose(DelayMs: Integer);
begin
  if not Assigned(ModalCloser) then
    ModalCloser := TModalCloser.Create;
  if not Assigned(ModalCloseTimer) then
  begin
    ModalCloseTimer := TTimer.Create(nil);
    ModalCloseTimer.OnTimer := ModalCloser.OnTimer;
  end;
  ModalCloseTimer.Interval := DelayMs;
  ModalCloseTimer.Enabled := True;
end;

// ---------------------------------------------------------------------------
// Unsafe list
// ---------------------------------------------------------------------------
function IsUnsafe(const AName: string): Boolean;
const
  UnsafeNames: array[0..27] of string = (
    'ExitMI', 'CloseMI', 'CloseAllMI',
    'SaveMI', 'SaveAsMI', 'SaveinDatabaseMI',
    'OpenMI', 'OpenfromDatabaseMI',
    'Save2DiskImg', 'Save2DBImg',
    'PrintMI',
    'ConnecttoDatabaseMI', 'DisconnectfromDatabaseMI',
    'ConnectionSBtn', 'ReverseEngineeringMI',
    'DatabasesyncronisationMI', 'SyncImg',
    'DeleteMI', 'CutMI',
    'ImportERwin41XMLModelMI',
    'AddLinkModelFromFileMI', 'AddLinkModelfromDBMI',
    'AddLinkModelfromOnlineLibraryMI',
    'ExportMDBXMLFileMI',
    'SaveModelasImageMI', 'ExportSelectedObjectsAsImgMi',
    'Test1',
    'RefreshLinkedObjectsMI'
  );
var
  I: Integer;
  Mid: string;
  AllDigits: Boolean;
begin
  Result := False;
  for I := Low(UnsafeNames) to High(UnsafeNames) do
    if CompareText(AName, UnsafeNames[I]) = 0 then
    begin
      Result := True;
      Exit;
    end;

  // Skip dynamically created plugin menu items (Plugin<digits>MI).
  // Their OnClick launches an external plugin executable and waits for it,
  // which deadlocks the self-test.
  if (Length(AName) > 8) and
     (CompareText(Copy(AName, 1, 6), 'Plugin') = 0) and
     (CompareText(Copy(AName, Length(AName) - 1, 2), 'MI') = 0) then
  begin
    Mid := Copy(AName, 7, Length(AName) - 8);
    AllDigits := Length(Mid) > 0;
    for I := 1 to Length(Mid) do
      if not (Mid[I] in ['0'..'9']) then
      begin
        AllDigits := False;
        Break;
      end;
    if AllDigits then
      Result := True;
  end;
end;

// ---------------------------------------------------------------------------
// Test helpers
// ---------------------------------------------------------------------------
function TestMenuItem(Item: TMenuItem; const FormName: string): TTestEntry;
begin
  Result.ComponentName := FormName + '.' + Item.Name;
  Result.ComponentClass := Item.ClassName;
  Result.ErrorMessage := '';
  Result.StackTrace := '';

  // Help launches a browser. Open Recent loads files from the user's session.
  if IsUnsafe(Item.Name) or (Item.Parent = MainForm.HelpMI) or
     (Item.Parent = MainForm.OpenRecentMI) then
  begin
    Result.Result := trSkip;
    Result.ErrorMessage := 'In unsafe/skip list';
    Exit;
  end;
  if not Item.Enabled then
  begin
    Result.Result := trSkip;
    Result.ErrorMessage := 'Disabled';
    Exit;
  end;
  if (Item.Caption = '-') or (Item.Caption = '') then
  begin
    Result.Result := trSkip;
    Result.ErrorMessage := 'Separator';
    Exit;
  end;
  if Item.Count > 0 then
  begin
    Result.Result := trSkip;
    Result.ErrorMessage := 'Submenu parent';
    Exit;
  end;

  try
    ScheduleModalClose(800);
    Item.Click;
    Application.ProcessMessages;
    Sleep(500);
    Application.ProcessMessages;
    Result.Result := trPass;
  except
    on E: Exception do
    begin
      Result.Result := trFail;
      Result.ErrorMessage := E.ClassName + ': ' + E.Message;
      Result.StackTrace := GetExceptionStackTrace;
    end;
  end;
end;

function TestButton(Btn: TControl; const FormName: string): TTestEntry;
var
  BtnEnabled: Boolean;
begin
  Result.ComponentName := FormName + '.' + Btn.Name;
  Result.ComponentClass := Btn.ClassName;
  Result.ErrorMessage := '';
  Result.StackTrace := '';

  if IsUnsafe(Btn.Name) then
  begin
    Result.Result := trSkip;
    Result.ErrorMessage := 'In unsafe/skip list';
    Exit;
  end;

  BtnEnabled := True;
  if Btn is TSpeedButton then
    BtnEnabled := TSpeedButton(Btn).Enabled
  else if Btn is TButton then
    BtnEnabled := TButton(Btn).Enabled
  else if Btn is TBitBtn then
    BtnEnabled := TBitBtn(Btn).Enabled;

  if not BtnEnabled then
  begin
    Result.Result := trSkip;
    Result.ErrorMessage := 'Disabled';
    Exit;
  end;

  try
    ScheduleModalClose(800);
    if Btn is TSpeedButton then
      TSpeedButton(Btn).Click
    else if Btn is TButton then
      TButton(Btn).Click
    else if Btn is TBitBtn then
      TBitBtn(Btn).Click;
    Application.ProcessMessages;
    Sleep(500);
    Application.ProcessMessages;
    Result.Result := trPass;
  except
    on E: Exception do
    begin
      Result.Result := trFail;
      Result.ErrorMessage := E.ClassName + ': ' + E.Message;
      Result.StackTrace := GetExceptionStackTrace;
    end;
  end;
end;

procedure LogTestEntry(const Entry: TTestEntry);
var
  Lines: TStringList;
  I: Integer;
begin
  case Entry.Result of
    trPass:
      Log('[PASS] ' + Entry.ComponentName + ' (' + Entry.ComponentClass + ')');
    trFail:
    begin
      Log('[FAIL] ' + Entry.ComponentName + ' (' + Entry.ComponentClass + ')');
      Log('       Error: ' + Entry.ErrorMessage);
      if Entry.StackTrace <> '' then
      begin
        Log('       Stack trace:');
        Lines := TStringList.Create;
        try
          Lines.Text := Entry.StackTrace;
          for I := 0 to Lines.Count - 1 do
            Log('         ' + Lines[I]);
        finally
          Lines.Free;
        end;
      end;
    end;
    trSkip:
      Log('[SKIP] ' + Entry.ComponentName + ' (' + Entry.ComponentClass +
          ') - ' + Entry.ErrorMessage);
  end;
end;

procedure CollectMenuItems(AItem: TMenuItem; var List: TList);
var
  I: Integer;
begin
  List.Add(AItem);
  for I := 0 to AItem.Count - 1 do
    CollectMenuItems(AItem.Items[I], List);
end;

// ---------------------------------------------------------------------------
// Helper: Get the current model - prefer tracked form, fall back to FActiveEERForm
// ---------------------------------------------------------------------------
function GetCurrentModel(AMainForm: TForm): TEERModel;
begin
  Result := nil;
  // First try our tracked form
  if Assigned(LastCreatedEERForm) and Assigned(LastCreatedEERForm.EERModel) then
  begin
    Result := LastCreatedEERForm.EERModel;
    Exit;
  end;
  // Fall back to MainForm.FActiveEERForm
  if Assigned(MainForm.FActiveEERForm) and (MainForm.FActiveEERForm.ClassName = 'TEERForm') then
    Result := TEERForm(MainForm.FActiveEERForm).EERModel;
end;

// ---------------------------------------------------------------------------
// Find test file
// ---------------------------------------------------------------------------
function FindTestFile: string;
var
  AppDir, Candidate: string;
begin
  Result := '';
  AppDir := ExtractFilePath(Application.ExeName);

  Candidate := AppDir + 'Examples' + PathDelim + 'order.xml';
  if FileExists(Candidate) then begin Result := Candidate; Exit; end;

  Candidate := 'bin' + PathDelim + 'Examples' + PathDelim + 'order.xml';
  if FileExists(Candidate) then begin Result := Candidate; Exit; end;

  Candidate := AppDir + '..' + PathDelim + 'test-base' + PathDelim + 'db-sql-create-test.xml';
  if FileExists(Candidate) then begin Result := Candidate; Exit; end;
end;

// ===========================================================================
// Phases
// ===========================================================================

{ Phase 0: Close startup dialogs }
procedure Phase0_CloseStartupDialogs(AMainForm: TForm);
var
  I: Integer;
begin
  Log('--- Phase 0: Closing startup dialogs ---');
  Log('');
  for I := Screen.FormCount - 1 downto 0 do
  begin
    if (Screen.Forms[I] <> AMainForm) and Screen.Forms[I].Visible then
    begin
      if (Pos('Tips', Screen.Forms[I].ClassName) > 0) or
         (Pos('Tips', Screen.Forms[I].Name) > 0) then
      begin
        Log('Closing: ' + Screen.Forms[I].Name + ' (' + Screen.Forms[I].ClassName + ')');
        try
          Screen.Forms[I].Close;
          Application.ProcessMessages;
          Sleep(300);
          Application.ProcessMessages;
        except
          on E: Exception do
            Log('WARNING: Could not close ' + Screen.Forms[I].Name + ': ' + E.Message);
        end;
      end;
    end;
  end;
  Log('');
end;

{ Phase 1: Open test file }
procedure Phase1_OpenTestFile(AMainForm: TForm);
var
  TestFile: string;
  NewForm: TEERForm;
  I: Integer;
begin
  Log('--- Phase 1: Opening test file ---');
  Log('');

  TestFile := FindTestFile;
  if TestFile = '' then
  begin
    Log('[SKIP] No test file found. Creating blank model instead.');
    try
      for I := 0 to AMainForm.ComponentCount - 1 do
        if (CompareText(AMainForm.Components[I].Name, 'NewMI') = 0) and
           (AMainForm.Components[I] is TMenuItem) then
        begin
          TMenuItem(AMainForm.Components[I]).Click;
          Application.ProcessMessages;
          Sleep(300);
          Application.ProcessMessages;
          Log('[PASS] Created new blank model via NewMI.');
          Break;
        end;
    except
      on E: Exception do
        Log('[FAIL] Could not create new model: ' + E.Message);
    end;
  end
  else
  begin
    Log('Test file found: ' + TestFile);
    try
      NewForm := TEERForm.Create(AMainForm);
      NewForm.EERModel.LoadFromFile(TestFile, True, False, True, False);
      NewForm.WindowState := wsMaximized;
      LastCreatedEERForm := NewForm;
      Application.ProcessMessages;
      Sleep(500);
      Application.ProcessMessages;
      Log('[PASS] Opened test file: ' + TestFile);
    except
      on E: Exception do
        Log('[FAIL] Could not open test file: ' + E.ClassName + ': ' + E.Message);
    end;
  end;
  Log('');
end;

{ Phase 2: Create tables and relationships }
procedure Phase2_CreateTablesAndRelations(AMainForm: TForm);
var
  Model: TEERModel;
  NewForm: TEERForm;
  Tbl1, Tbl2, Tbl3: Pointer;
  Rel: Pointer;
begin
  Log('--- Phase 2: Creating tables and relationships ---');
  Log('');

  try
    NewForm := TEERForm.Create(AMainForm);
    NewForm.WindowState := wsMaximized;
    LastCreatedEERForm := NewForm;
    Application.ProcessMessages;
    Sleep(200);
    Application.ProcessMessages;
    Model := NewForm.EERModel;
  except
    on E: Exception do
    begin
      Log('[FAIL] Could not create new model: ' + E.Message);
      Log('');
      Exit;
    end;
  end;

  Tbl1 := nil;
  Tbl2 := nil;
  Tbl3 := nil;

  // Table 1: customers
  try
    Tbl1 := Model.NewTable(80, 80, True);
    TEERTable(Tbl1).ObjName := 'customers';
    TEERTable(Tbl1).RefreshObj;
    Application.ProcessMessages;
    Log('[PASS] Created table: customers');
  except
    on E: Exception do
    begin
      Log('[FAIL] Could not create table customers: ' + E.Message);
      Log('');
      Exit;
    end;
  end;

  // Table 2: orders
  try
    Tbl2 := Model.NewTable(300, 80, True);
    TEERTable(Tbl2).ObjName := 'orders';
    TEERTable(Tbl2).RefreshObj;
    Application.ProcessMessages;
    Log('[PASS] Created table: orders');
  except
    on E: Exception do
    begin
      Log('[FAIL] Could not create table orders: ' + E.Message);
      Log('');
      Exit;
    end;
  end;

  // Table 3: order_items
  try
    Tbl3 := Model.NewTable(520, 80, True);
    TEERTable(Tbl3).ObjName := 'order_items';
    TEERTable(Tbl3).RefreshObj;
    Application.ProcessMessages;
    Log('[PASS] Created table: order_items');
  except
    on E: Exception do
    begin
      Log('[FAIL] Could not create table order_items: ' + E.Message);
      Log('');
      Exit;
    end;
  end;

  // Relation: customers -> orders (1:n non-identifying, rk_1nNonId=2)
  try
    Rel := Model.NewRelation(2, Tbl1, Tbl2, True);
    Application.ProcessMessages;
    Log('[PASS] Created relation: customers -> orders (1:n non-identifying)');
  except
    on E: Exception do
      Log('[FAIL] Could not create relation customers->orders: ' + E.Message);
  end;

  // Relation: orders -> order_items (1:n identifying, rk_1n=1)
  try
    Rel := Model.NewRelation(1, Tbl2, Tbl3, True);
    Application.ProcessMessages;
    Log('[PASS] Created relation: orders -> order_items (1:n identifying)');
  except
    on E: Exception do
      Log('[FAIL] Could not create relation orders->order_items: ' + E.Message);
  end;

  Application.ProcessMessages;
  Sleep(300);
  Application.ProcessMessages;
  Log('');
end;

{ Phase 3: Open and close modal dialogs }
procedure Phase3_OpenModalDialogs(AMainForm: TForm);
var
  Model: TEERModel;
  OptFrm: TOptionsForm;
  OptModelFrm: TOptionsModelForm;
  SQLFrm: TEERExportSQLScriptFrom;
begin
  Log('--- Phase 3: Opening and closing modal dialogs ---');
  Log('');

  // DBDesigner Options
  try
    Log('  Opening DBDesigner Options...');
    OptFrm := TOptionsForm.Create(AMainForm);
    try
      ScheduleModalClose(800);
      OptFrm.ShowModal;
    finally
      OptFrm.Free;
    end;
    Application.ProcessMessages;
    Log('[PASS] DBDesigner Options dialog opened and closed.');
  except
    on E: Exception do
      Log('[FAIL] DBDesigner Options: ' + E.ClassName + ': ' + E.Message);
  end;

  // Model Options
  Model := GetCurrentModel(AMainForm);
  if Model <> nil then
  begin
    try
      Log('  Opening Model Options...');
      OptModelFrm := TOptionsModelForm.Create(AMainForm);
      try
        OptModelFrm.SetModel(Model);
        ScheduleModalClose(800);
        OptModelFrm.ShowModal;
      finally
        OptModelFrm.Free;
      end;
      Application.ProcessMessages;
      Log('[PASS] Model Options dialog opened and closed.');
    except
      on E: Exception do
        Log('[FAIL] Model Options: ' + E.ClassName + ': ' + E.Message);
    end;
  end
  else
    Log('[SKIP] Model Options - no active model');

  // SQL Create Script
  Model := GetCurrentModel(AMainForm);
  if Model <> nil then
  begin
    try
      Log('  Opening SQL Create Script...');
      SQLFrm := TEERExportSQLScriptFrom.Create(AMainForm);
      try
        SQLFrm.SetModel(Model);
        ScheduleModalClose(800);
        SQLFrm.ShowModal;
      finally
        SQLFrm.Free;
      end;
      Application.ProcessMessages;
      Log('[PASS] SQL Create Script dialog opened and closed.');
    except
      on E: Exception do
        Log('[FAIL] SQL Create Script: ' + E.ClassName + ': ' + E.Message);
    end;
  end
  else
    Log('[SKIP] SQL Create Script - no active model');

  Application.ProcessMessages;
  Log('');
end;

{ Phase 4: Export SQL create script to file }
procedure Phase4_ExportSQL(AMainForm: TForm; const LogDir: string);
var
  Model: TEERModel;
  Frm: TEERExportSQLScriptFrom;
  SQL, SQLFile: string;
  F: TextFile;
begin
  Log('--- Phase 4: Exporting SQL create script to file ---');
  Log('');

  Model := GetCurrentModel(AMainForm);
  if Model = nil then
  begin
    Log('[SKIP] No active model for SQL export.');
    Log('');
    Exit;
  end;

  SQLFile := LogDir + 'selftest_export.sql';
  Frm := TEERExportSQLScriptFrom.Create(AMainForm);
  try
    Frm.SetModel(Model, 0);
    try
      SQL := Frm.GetSQLScript;
    except
      on E: Exception do
      begin
        Log('[FAIL] GetSQLScript raised: ' + E.ClassName + ': ' + E.Message);
        Log('');
        Exit;
      end;
    end;

    if SQL = '' then
      Log('[WARN] SQL script is empty (model may have no tables).')
    else
    begin
      try
        AssignFile(F, SQLFile);
        Rewrite(F);
        Write(F, SQL);
        CloseFile(F);
        Log('[PASS] SQL script exported to: ' + SQLFile);
        Log('  SQL length: ' + IntToStr(Length(SQL)) + ' characters');
      except
        on E: Exception do
          Log('[FAIL] Could not write SQL file: ' + E.ClassName + ': ' + E.Message);
      end;
    end;
  finally
    Frm.Free;
  end;
  Log('');
end;

{ Phase 5: Save model to a new file }
procedure Phase5_SaveModel(AMainForm: TForm; const LogDir: string);
var
  Model: TEERModel;
  SaveFile: string;
  SR: TSearchRec;
  FSize: Int64;
begin
  Log('--- Phase 5: Saving model to a new file ---');
  Log('');

  Model := GetCurrentModel(AMainForm);
  if Model = nil then
  begin
    Log('[SKIP] No active model to save.');
    Log('');
    Exit;
  end;

  SaveFile := LogDir + 'selftest_saved_model.xml';
  try
    Model.SaveToFile(SaveFile);
    Log('[PASS] Model saved to: ' + SaveFile);
  except
    on E: Exception do
      Log('[FAIL] Could not save model: ' + E.ClassName + ': ' + E.Message);
  end;

  if FileExists(SaveFile) then
  begin
    if FindFirst(SaveFile, faAnyFile, SR) = 0 then
    begin
      FSize := SR.Size;
      FindClose(SR);
      Log('  Saved file size: ' + IntToStr(FSize) + ' bytes');
      if FSize > 100 then
        Log('[PASS] Saved file is non-trivial.')
      else
        Log('[WARN] Saved file seems too small.');
    end;
  end
  else
    Log('[FAIL] Saved file does not exist after SaveToFile call.');

  Log('');
end;

{ Phase 6: Test all menu items }
procedure Phase6_TestMenuItems(AMainForm: TForm; var PassCount, FailCount, SkipCount: Integer; const LogFile: string);
var
  I, J: Integer;
  Entry: TTestEntry;
  MenuItems: TList;
  Menu: TMainMenu;
  ItemName: string;
begin
  Log('--- Phase 6: Testing Menu Items ---');
  Log('');

  MenuItems := TList.Create;
  try
    for I := 0 to AMainForm.ComponentCount - 1 do
      if AMainForm.Components[I] is TMainMenu then
      begin
        Menu := TMainMenu(AMainForm.Components[I]);
        for J := 0 to Menu.Items.Count - 1 do
          CollectMenuItems(Menu.Items[J], MenuItems);
      end;

    Log('Found ' + IntToStr(MenuItems.Count) + ' menu items to test.');
    Log('');

    for I := 0 to MenuItems.Count - 1 do
    begin
      ItemName := TMenuItem(MenuItems[I]).Name;

      Log('  [TRYING] menu item: ' + ItemName);
      FlushLog(LogFile);

      // Schedule auto-close for menu items that open modal dialogs
      if (CompareText(ItemName, 'EERModelOptionsMI') = 0) or
         (CompareText(ItemName, 'DBDesignerOptionsMI') = 0) or
         (CompareText(ItemName, 'PageSetupMI') = 0) or
         (CompareText(ItemName, 'SQLCreateScriptMI') = 0) or
         (CompareText(ItemName, 'SQLDropScriptMI') = 0) or
         (CompareText(ItemName, 'SQLOptimizeTableScriptMI') = 0) or
         (CompareText(ItemName, 'SQLRepairTableScriptMI') = 0) then
      begin
        ScheduleModalClose(800);
      end;

      Entry := TestMenuItem(TMenuItem(MenuItems[I]), AMainForm.Name);
      LogTestEntry(Entry);
      case Entry.Result of
        trPass: Inc(PassCount);
        trFail: Inc(FailCount);
        trSkip: Inc(SkipCount);
      end;
      Application.ProcessMessages;
      FlushLog(LogFile);
    end;
  finally
    MenuItems.Free;
  end;
  Log('');
end;

{ Phase 7: Test buttons on MainForm and visible forms }
procedure Phase7_TestButtons(AMainForm: TForm; var PassCount, FailCount, SkipCount: Integer; const LogFile: string);
var
  I, J: Integer;
  Entry: TTestEntry;
  Component: TComponent;
  VisibleForms: TList;
  ButtonList: TList;
  AForm: TForm;
begin
  Log('--- Phase 7: Testing Buttons on MainForm ---');
  Log('');

  for I := 0 to AMainForm.ComponentCount - 1 do
  begin
    Component := AMainForm.Components[I];
    if (Component is TSpeedButton) or (Component is TButton) or (Component is TBitBtn) then
    begin
      Log('  [TRYING] button: ' + AMainForm.Name + '.' + Component.Name);
      FlushLog(LogFile);
      Entry := TestButton(TControl(Component), AMainForm.Name);
      LogTestEntry(Entry);
      case Entry.Result of
        trPass: Inc(PassCount);
        trFail: Inc(FailCount);
        trSkip: Inc(SkipCount);
      end;
      Application.ProcessMessages;
      FlushLog(LogFile);
    end;
  end;

  Log('');
  Log('--- Phase 7b: Testing Buttons on Other Visible Forms ---');
  Log('');

  VisibleForms := TList.Create;
  try
    for I := 0 to Screen.FormCount - 1 do
      if (Screen.Forms[I] <> AMainForm) and Screen.Forms[I].Visible then
        VisibleForms.Add(Screen.Forms[I]);

    for I := 0 to VisibleForms.Count - 1 do
    begin
      AForm := TForm(VisibleForms[I]);
      Log('  Form: ' + AForm.Name + ' (' + AForm.ClassName + ')');

      ButtonList := TList.Create;
      try
        for J := 0 to AForm.ComponentCount - 1 do
        begin
          Component := AForm.Components[J];
          if (Component is TSpeedButton) or (Component is TButton) or (Component is TBitBtn) then
            ButtonList.Add(Component);
        end;

        for J := 0 to ButtonList.Count - 1 do
        begin
          Log('  [TRYING] button: ' + AForm.Name + '.' + TComponent(ButtonList[J]).Name);
          FlushLog(LogFile);
          Entry := TestButton(TControl(ButtonList[J]), AForm.Name);
          LogTestEntry(Entry);
          case Entry.Result of
            trPass: Inc(PassCount);
            trFail: Inc(FailCount);
            trSkip: Inc(SkipCount);
          end;
          Application.ProcessMessages;
          FlushLog(LogFile);
        end;
      finally
        ButtonList.Free;
      end;
    end;
  finally
    VisibleForms.Free;
  end;
  Log('');
end;

{ Phase 8: Additional editor dialog and button tests }
procedure Phase8_AdditionalEditors(AMainForm: TForm; var PassCount, FailCount, SkipCount: Integer);
var
  Model: TEERModel;
  ImgFrm: TEditorImageForm;
  ZoomFrm: TZoomSelForm;
  ReplaceFrm: TPaletteDataTypesReplaceForm;
  PageFrm: TEERPageSetupForm;
  Img: TEERImage;
  I: Integer;
  Component: TComponent;
  SnapBtn: TSpeedButton;
begin
  Log('--- Phase 8: Additional editor dialogs and button tests ---');
  Log('');

  Model := GetCurrentModel(AMainForm);

  // 8.1 - TEditorImageForm
  if Model <> nil then
  begin
    try
      Log('  Opening Image Editor...');
      Img := TEERImage(Model.NewImage(50, 50, 100, 100, True));
      ImgFrm := TEditorImageForm.Create(AMainForm);
      try
        ImgFrm.SetImage(Img);
        ScheduleModalClose(800);
        ImgFrm.ShowModal;
      finally
        ImgFrm.Free;
      end;
      Application.ProcessMessages;
      Log('[PASS] Image Editor dialog opened and closed.');
      Inc(PassCount);
    except
      on E: Exception do
      begin
        Log('[FAIL] Image Editor: ' + E.ClassName + ': ' + E.Message);
        Inc(FailCount);
      end;
    end;
  end
  else
  begin
    Log('[SKIP] Image Editor - no active model');
    Inc(SkipCount);
  end;

  // 8.2 - TZoomSelForm
  try
    Log('  Opening Zoom Selection dialog...');
    ZoomFrm := TZoomSelForm.Create(AMainForm);
    try
      ZoomFrm.FocusZoom(1.0);
      ScheduleModalClose(800);
      ZoomFrm.ShowModal;
    finally
      ZoomFrm.Free;
    end;
    Application.ProcessMessages;
    Log('[PASS] Zoom Selection dialog opened and closed.');
    Inc(PassCount);
  except
    on E: Exception do
    begin
      Log('[FAIL] Zoom Selection: ' + E.ClassName + ': ' + E.Message);
      Inc(FailCount);
    end;
  end;

  // 8.3 - TPaletteDataTypesReplaceForm
  if Model <> nil then
  begin
    try
      Log('  Opening DataTypes Replace dialog...');
      ReplaceFrm := TPaletteDataTypesReplaceForm.Create(AMainForm);
      try
        ReplaceFrm.SetModel(Model);
        ScheduleModalClose(800);
        ReplaceFrm.ShowModal;
      finally
        ReplaceFrm.Free;
      end;
      Application.ProcessMessages;
      Log('[PASS] DataTypes Replace dialog opened and closed.');
      Inc(PassCount);
    except
      on E: Exception do
      begin
        Log('[FAIL] DataTypes Replace: ' + E.ClassName + ': ' + E.Message);
        Inc(FailCount);
      end;
    end;
  end
  else
  begin
    Log('[SKIP] DataTypes Replace - no active model');
    Inc(SkipCount);
  end;

  // 8.4 - TEERPageSetupForm
  if Model <> nil then
  begin
    try
      Log('  Opening Page Setup dialog...');
      PageFrm := TEERPageSetupForm.Create(AMainForm);
      try
        PageFrm.SetModel(Model);
        ScheduleModalClose(800);
        PageFrm.ShowModal;
      finally
        PageFrm.Free;
      end;
      Application.ProcessMessages;
      Log('[PASS] Page Setup dialog opened and closed.');
      Inc(PassCount);
    except
      on E: Exception do
      begin
        Log('[FAIL] Page Setup: ' + E.ClassName + ': ' + E.Message);
        Inc(FailCount);
      end;
    end;
  end
  else
  begin
    Log('[SKIP] Page Setup - no active model');
    Inc(SkipCount);
  end;

  // 8.5 - SnapToGridBtn via OnMouseUp (it has no OnClick handler)
  SnapBtn := nil;
  for I := 0 to AMainForm.ComponentCount - 1 do
  begin
    Component := AMainForm.Components[I];
    if (CompareText(Component.Name, 'SnapToGridBtn') = 0) and
       (Component is TSpeedButton) then
    begin
      SnapBtn := TSpeedButton(Component);
      Break;
    end;
  end;
  if SnapBtn <> nil then
  begin
    try
      Log('  Invoking SnapToGridBtn.OnMouseUp...');
      if Assigned(SnapBtn.OnMouseUp) then
      begin
        SnapBtn.OnMouseUp(SnapBtn, mbLeft, [], 5, 5);
        Application.ProcessMessages;
        // Toggle back to original state
        SnapBtn.OnMouseUp(SnapBtn, mbLeft, [], 5, 5);
        Application.ProcessMessages;
        Log('[PASS] SnapToGridBtn.OnMouseUp invoked successfully.');
        Inc(PassCount);
      end
      else
      begin
        Log('[SKIP] SnapToGridBtn has no OnMouseUp handler.');
        Inc(SkipCount);
      end;
    except
      on E: Exception do
      begin
        Log('[FAIL] SnapToGridBtn: ' + E.ClassName + ': ' + E.Message);
        Inc(FailCount);
      end;
    end;
  end
  else
  begin
    Log('[SKIP] SnapToGridBtn not found.');
    Inc(SkipCount);
  end;

  Application.ProcessMessages;
  Log('');
end;


// ===========================================================================
// Unattended MS SQL reverse engineering (--reveng-mssql)
// ===========================================================================
(** Returns the text after a --name=value command line prefix.
    @param(Prefix [In] the prefix including the equals sign)
    @returns(the value, empty when the parameter is absent) *)
function GetParamValue(const Prefix: string): string;
var
  I: Integer;
begin
  Result := '';
  for I := 1 to ParamCount do
    if CompareText(Copy(ParamStr(I), 1, Length(Prefix)), Prefix) = 0 then
    begin
      Result := Copy(ParamStr(I), Length(Prefix) + 1, MaxInt);
      Exit;
    end;
end;

function HasRevEngMSSQLParam: Boolean;
var
  I: Integer;
begin
  Result := False;
  for I := 1 to ParamCount do
    if CompareText(Copy(ParamStr(I), 1, 15), '--reveng-mssql=') = 0 then
    begin
      Result := True;
      Exit;
    end;
end;

(** Logs the object counts of a model for comparison with the database catalog.
    @param(Caption [In] label for the log line)
    @param(Model [In] the model to count) *)
procedure LogModelCounts(const Caption: string; Model: TEERModel);
var
  I, J, Tables, Columns, PKTables, PKColumns, NotNullCols, AutoIncCols, FKColumns, Rels, Indices: Integer;
  Table: TEERTable;
  HasPK: Boolean;
begin
  Tables := 0; Columns := 0; PKTables := 0; PKColumns := 0; NotNullCols := 0;
  AutoIncCols := 0; FKColumns := 0; Rels := 0; Indices := 0;
  for I := 0 to Model.ComponentCount - 1 do
    if Model.Components[I].ClassNameIs('TEERRel') then
      Inc(Rels)
    else if Model.Components[I].ClassNameIs('TEERTable') then
    begin
      Table := TEERTable(Model.Components[I]);
      Inc(Tables);
      HasPK := False;
      Inc(Columns, Table.Columns.Count);
      for J := 0 to Table.Columns.Count - 1 do
      begin
        if TEERColumn(Table.Columns[J]).PrimaryKey then
        begin
          Inc(PKColumns);
          HasPK := True;
        end;
        if TEERColumn(Table.Columns[J]).NotNull then Inc(NotNullCols);
        if TEERColumn(Table.Columns[J]).AutoInc then Inc(AutoIncCols);
        if TEERColumn(Table.Columns[J]).IsForeignKey then Inc(FKColumns);
      end;
      for J := 0 to Table.Indices.Count - 1 do
        if TEERIndex(Table.Indices[J]).IndexKind <> ik_PRIMARY then
          Inc(Indices);
      if HasPK then Inc(PKTables);
    end;
  Log(Caption + ': tables=' + IntToStr(Tables) + ' columns=' + IntToStr(Columns) +
    ' tablesWithPK=' + IntToStr(PKTables) + ' pkColumns=' + IntToStr(PKColumns) +
    ' notNull=' + IntToStr(NotNullCols) + ' identity=' + IntToStr(AutoIncCols) +
    ' fkColumns=' + IntToStr(FKColumns) + ' relations=' + IntToStr(Rels) +
    ' nonPrimaryIndices=' + IntToStr(Indices));
end;

function RunRevEngMSSQL(AMainForm: TForm): Integer;
var
  ModelForm, ReopenedForm: TEERForm;
  Model: TEERModel;
  Conn: TDBConn;
  ConnParams, OutFile, LogFile: string;
  Tables, Subst: TStringList;
  Ini: TMemIniFile;
begin
  Result := 1;
  ConnParams := GetParamValue('--reveng-mssql=');
  OutFile := GetParamValue('--reveng-out=');
  if OutFile = '' then
    OutFile := 'reveng-mssql.xml';
  LogFile := OutFile + '.log';

  TestLog := TStringList.Create;
  Tables := TStringList.Create;
  Subst := TStringList.Create;
  try
    try
      LogSeparator;
      Log('MS SQL reverse engineering run');
      LogSeparator;

      if Trim(ConnParams) = '' then
        raise Exception.Create('--reveng-mssql= needs connection parameters, for example ' +
          'Database=MyDataSource;OS Authentication=True');

      ModelForm := TEERForm.Create(AMainForm);
      Model := ModelForm.EERModel;

      // Same model settings as TEERReverseEngineeringForm.SubmitBtnClick
      Model.CreateFKRefDefIndex := False;
      Model.TableNameInRefs := False;
      Model.FKPrefix := '';
      Model.FKPostfix := '';

      Ini := TMemIniFile.Create(DMMain.SettingsPath + DMMain.ProgName + '_DatabaseInfo.ini');
      try
        Ini.ReadSectionValues('MSSQL_' + Model.DatabaseType + '_DatatypeSubst', Subst);
      finally
        Ini.Free;
      end;

      Conn := DMDB.GetNewDBConn('RevEngMSSQL', False, 'MSSQL');
      Conn.Params.Clear;
      ExtractStrings([';'], [], PChar(ConnParams), Conn.Params);
      DMDB.ConnectToDB(Conn);
      Log('Connected.');

      DMDB.GetDBTables(Tables);
      Log('Tables listed: ' + IntToStr(Tables.Count));
      if Tables.Count = 0 then
        raise Exception.Create('The database has no tables to reverse engineer.');

      DMDBEER.EERMSSQLReverseEngineer(Model, DMDB.CurrentDBConn, Tables, 10, True, False,
        Subst, nil, False, 0, True);
      DMDB.DisconnectFromDB;
      Log('Tables skipped as already present: ' + IntToStr(RevEngSkippedTables));
      if RevEngFKActionsFallback then
        Log('[WARN] Foreign key actions could not be read from sys.foreign_keys.');

      Model.SaveToFile(OutFile);
      Log('[PASS] Model saved.');
      LogModelCounts('saved', Model);

      ReopenedForm := TEERForm.Create(AMainForm);
      ReopenedForm.EERModel.LoadFromFile(OutFile, True, False, True, False);
      Log('[PASS] Model reopened.');
      LogModelCounts('reopened', ReopenedForm.EERModel);

      Result := 0;
    except
      on E: Exception do
        Log('[FAIL] ' + E.ClassName + ': ' + E.Message);
    end;
  finally
    FlushLog(LogFile);
    Tables.Free;
    Subst.Free;
    TestLog.Free;
    TestLog := nil;
  end;
end;

// ===========================================================================
// Main entry point
// ===========================================================================
function RunUITests(AMainForm: TForm; const LogFileName: string): Integer;
var
  ActualLogFile, LogDir: string;
  PassCount, FailCount, SkipCount: Integer;
  StartTime: TDateTime;
begin
  if LogFileName = '' then
    ActualLogFile := '/tmp/UITestResults.log'
  else
    ActualLogFile := LogFileName;

  LogDir := ExtractFilePath(ActualLogFile);
  if LogDir = '' then
    LogDir := '/tmp/';

  LastCreatedEERForm := nil;
  TestLog := TStringList.Create;
  try
    PassCount := 0;
    FailCount := 0;
    SkipCount := 0;
    StartTime := Now;

    LogSeparator;
    Log('UI TEST RUNNER - Comprehensive Self-Test');
    Log('Started: ' + DateTimeToStr(StartTime));
    Log('Form: ' + AMainForm.Name + ' (' + AMainForm.ClassName + ')');
    LogSeparator;
    Log('');

    Phase0_CloseStartupDialogs(AMainForm);
    FlushLog(ActualLogFile);

    Phase1_OpenTestFile(AMainForm);
    FlushLog(ActualLogFile);

    Phase2_CreateTablesAndRelations(AMainForm);
    FlushLog(ActualLogFile);

    Phase3_OpenModalDialogs(AMainForm);
    FlushLog(ActualLogFile);

    Phase4_ExportSQL(AMainForm, LogDir);
    FlushLog(ActualLogFile);

    Phase5_SaveModel(AMainForm, LogDir);
    FlushLog(ActualLogFile);

    Phase6_TestMenuItems(AMainForm, PassCount, FailCount, SkipCount, ActualLogFile);
    FlushLog(ActualLogFile);

    Phase7_TestButtons(AMainForm, PassCount, FailCount, SkipCount, ActualLogFile);
    FlushLog(ActualLogFile);

    Phase8_AdditionalEditors(AMainForm, PassCount, FailCount, SkipCount);
    FlushLog(ActualLogFile);
    // Summary
    LogSeparator;
    Log('TEST SUMMARY');
    LogSeparator;
    Log('Total tests: ' + IntToStr(PassCount + FailCount + SkipCount));
    Log('  PASS: ' + IntToStr(PassCount));
    Log('  FAIL: ' + IntToStr(FailCount));
    Log('  SKIP: ' + IntToStr(SkipCount));
    Log('');
    Log('Finished: ' + DateTimeToStr(Now));
    Log('Duration: ' + FormatDateTime('nn:ss.zzz', Now - StartTime));
    Log('Log file: ' + ActualLogFile);
    LogSeparator;

    Result := FailCount;

    try
      TestLog.SaveToFile(ActualLogFile);
    except
      on E: Exception do
      begin
        ActualLogFile := 'UITestResults.log';
        TestLog.SaveToFile(ActualLogFile);
      end;
    end;

  finally
    TestLog.Free;
    TestLog := nil;
    if Assigned(ModalCloseTimer) then
    begin
      ModalCloseTimer.Free;
      ModalCloseTimer := nil;
    end;
    if Assigned(ModalCloser) then
    begin
      ModalCloser.Free;
      ModalCloser := nil;
    end;
  end;
end;

end.
