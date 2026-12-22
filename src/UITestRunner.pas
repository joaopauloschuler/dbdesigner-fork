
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
  TTestCounts = array[TTestResult] of Integer;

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

procedure LogResult(var Counts: TTestCounts; Outcome: TTestResult; const Msg: string);
const
  Labels: array[TTestResult] of string = ('[PASS] ', '[FAIL] ', '[SKIP] ');
begin
  Inc(Counts[Outcome]);
  Log(Labels[Outcome] + Msg);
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

procedure LogTestEntry(var Counts: TTestCounts; const Entry: TTestEntry);
var
  Description: string;
  Lines: TStringList;
  I: Integer;
begin
  Description := Entry.ComponentName + ' (' + Entry.ComponentClass + ')';
  if Entry.Result = trSkip then
    Description := Description + ' - ' + Entry.ErrorMessage;
  LogResult(Counts, Entry.Result, Description);
  if Entry.Result <> trFail then Exit;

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
procedure Phase1_OpenTestFile(AMainForm: TForm; var Counts: TTestCounts);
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
    LogResult(Counts, trSkip, 'No test file found. Creating blank model instead.');
    try
      for I := 0 to AMainForm.ComponentCount - 1 do
        if (CompareText(AMainForm.Components[I].Name, 'NewMI') = 0) and
           (AMainForm.Components[I] is TMenuItem) then
        begin
          TMenuItem(AMainForm.Components[I]).Click;
          Application.ProcessMessages;
          Sleep(300);
          Application.ProcessMessages;
          LogResult(Counts, trPass, 'Created new blank model via NewMI.');
          Break;
        end;
    except
      on E: Exception do
        LogResult(Counts, trFail, 'Could not create new model: ' + E.Message);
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
      LogResult(Counts, trPass, 'Opened test file: ' + TestFile);
    except
      on E: Exception do
        LogResult(Counts, trFail, 'Could not open test file: ' + E.ClassName + ': ' + E.Message);
    end;
  end;
  Log('');
end;

{ Phase 2: Create tables and relationships }
procedure Phase2_CreateTablesAndRelations(AMainForm: TForm; var Counts: TTestCounts);
var
  Model: TEERModel;
  NewForm: TEERForm;
  Customers, Orders, Items: TEERTable;

  function CreateTable(X: Integer; const TableName, KeyName: string): TEERTable;
  var
    Key: TEERColumn;
    IntegerType: TEERDatatype;
  begin
    try
      IntegerType := Model.GetDataTypeByName('INTEGER');
      if IntegerType = nil then
        raise Exception.Create('INTEGER datatype unavailable');
      Result := Model.NewTable(X, 80, True);
      Result.ObjName := TableName;
      Key := TEERColumn.Create(Result);
      Result.Columns.Add(Key);
      Key.Obj_id := DMMain.GetNextGlobalID;
      Key.ColName := KeyName;
      Key.idDatatype := IntegerType.id;
      Key.PrimaryKey := True;
      Key.NotNull := True;
      Result.CheckPrimaryIndex;
      Result.RefreshObj;
      Application.ProcessMessages;
      LogResult(Counts, trPass, 'Created table: ' + TableName);
    except
      on E: Exception do
      begin
        Result := nil;
        LogResult(Counts, trFail, 'Could not create table ' + TableName + ': ' + E.Message);
      end;
    end;
  end;

  procedure CreateRelation(Kind: Integer; Parent, Child: TEERTable);
  var
    Rel: TEERRel;
    FK: TEERColumn;
    Description: string;
  begin
    Description := Parent.ObjName + ' -> ' + Child.ObjName;
    try
      Rel := Model.NewRelation(Kind, Parent, Child, True);
      Model.CheckAllRelations;
      if Rel.FKFields.Count <> 1 then
        raise Exception.Create('Expected a single foreign key column');
      FK := Child.GetColumnByName(Rel.FKFields.ValueFromIndex[0]);
      if (FK = nil) or not FK.IsForeignKey or (FK.PrimaryKey <> (Kind = rk_1n)) then
        raise Exception.Create('Invalid foreign key');
      Application.ProcessMessages;
      LogResult(Counts, trPass, 'Created relation: ' + Description);
    except
      on E: Exception do
        LogResult(Counts, trFail, 'Could not create relation ' + Description + ': ' + E.Message);
    end;
  end;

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
      LogResult(Counts, trFail, 'Could not create new model: ' + E.Message);
      Log('');
      Exit;
    end;
  end;

  Customers := CreateTable(80, 'customers', 'customer_id');
  if Customers = nil then Exit;
  Orders := CreateTable(300, 'orders', 'order_id');
  if Orders = nil then Exit;
  Items := CreateTable(520, 'order_items', 'item_id');
  if Items = nil then Exit;

  CreateRelation(rk_1nNonId, Customers, Orders);
  CreateRelation(rk_1n, Orders, Items);

  Application.ProcessMessages;
  Sleep(300);
  Application.ProcessMessages;
  Log('');
end;

{ Phase 3: Open and close modal dialogs }
procedure Phase3_OpenModalDialogs(AMainForm: TForm; var Counts: TTestCounts);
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
    LogResult(Counts, trPass, 'DBDesigner Options dialog opened and closed.');
  except
    on E: Exception do
      LogResult(Counts, trFail, 'DBDesigner Options: ' + E.ClassName + ': ' + E.Message);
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
      LogResult(Counts, trPass, 'Model Options dialog opened and closed.');
    except
      on E: Exception do
        LogResult(Counts, trFail, 'Model Options: ' + E.ClassName + ': ' + E.Message);
    end;
  end
  else
    LogResult(Counts, trSkip, 'Model Options - no active model');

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
      LogResult(Counts, trPass, 'SQL Create Script dialog opened and closed.');
    except
      on E: Exception do
        LogResult(Counts, trFail, 'SQL Create Script: ' + E.ClassName + ': ' + E.Message);
    end;
  end
  else
    LogResult(Counts, trSkip, 'SQL Create Script - no active model');

  Application.ProcessMessages;
  Log('');
end;

{ Phase 4: Export SQL create script to file }
procedure Phase4_ExportSQL(AMainForm: TForm; var Counts: TTestCounts; const LogDir: string);
var
  Model: TEERModel;
  Frm: TEERExportSQLScriptFrom;
  SQLFile: string;
  SelectedOnly, Exported: Boolean;
begin
  Log('--- Phase 4: Exporting SQL create script to file ---');
  Log('');

  Model := GetCurrentModel(AMainForm);
  if Model = nil then
  begin
    LogResult(Counts, trSkip, 'No active model for SQL export.');
    Log('');
    Exit;
  end;

  SQLFile := LogDir + 'selftest_export.sql';
  try
    Frm := TEERExportSQLScriptFrom.Create(AMainForm);
    try
      Frm.SetModel(Model, 0);
      // The fixture uses all tables. The form saves this setting on destruction.
      SelectedOnly := Frm.ExportSelTablesCBox.Checked;
      try
        Frm.ExportSelTablesCBox.Checked := False;
        Exported := Frm.SaveSQLScript(SQLFile);
      finally
        Frm.ExportSelTablesCBox.Checked := SelectedOnly;
      end;
    finally
      Frm.Free;
    end;
    if Exported then
      LogResult(Counts, trPass, 'SQL script exported to: ' + SQLFile)
    else
      LogResult(Counts, trFail, 'SQL script is empty.');
  except
    on E: Exception do
      LogResult(Counts, trFail, 'Could not export SQL: ' + E.ClassName + ': ' + E.Message);
  end;
  Log('');
end;

{ Phase 5: Save model to a new file }
procedure Phase5_SaveModel(AMainForm: TForm; var Counts: TTestCounts; const LogDir: string);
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
    LogResult(Counts, trSkip, 'No active model to save.');
    Log('');
    Exit;
  end;

  SaveFile := LogDir + 'selftest_saved_model.xml';
  try
    Model.SaveToFile(SaveFile);
    if FindFirst(SaveFile, faAnyFile, SR) <> 0 then
      raise Exception.Create('Saved file does not exist after SaveToFile call.');
    FSize := SR.Size;
    FindClose(SR);
    if FSize <= 100 then
      raise Exception.Create('Saved file seems too small.');
    LogResult(Counts, trPass, 'Model saved to: ' + SaveFile + ' (' + IntToStr(FSize) + ' bytes)');
  except
    on E: Exception do
      LogResult(Counts, trFail, 'Could not save model: ' + E.ClassName + ': ' + E.Message);
  end;
  Log('');
end;

{ Phase 6: Test all menu items }
procedure Phase6_TestMenuItems(AMainForm: TForm; var Counts: TTestCounts; const LogFile: string);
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
      LogTestEntry(Counts, Entry);
      Application.ProcessMessages;
      FlushLog(LogFile);
    end;
  finally
    MenuItems.Free;
  end;
  Log('');
end;

{ Phase 7: Test buttons on MainForm and visible forms }
procedure Phase7_TestButtons(AMainForm: TForm; var Counts: TTestCounts; const LogFile: string);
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
      LogTestEntry(Counts, Entry);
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
          LogTestEntry(Counts, Entry);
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
procedure Phase8_AdditionalEditors(AMainForm: TForm; var Counts: TTestCounts);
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
      LogResult(Counts, trPass, 'Image Editor dialog opened and closed.');
    except
      on E: Exception do
      begin
        LogResult(Counts, trFail, 'Image Editor: ' + E.ClassName + ': ' + E.Message);
      end;
    end;
  end
  else
  begin
    LogResult(Counts, trSkip, 'Image Editor - no active model');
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
    LogResult(Counts, trPass, 'Zoom Selection dialog opened and closed.');
  except
    on E: Exception do
    begin
      LogResult(Counts, trFail, 'Zoom Selection: ' + E.ClassName + ': ' + E.Message);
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
      LogResult(Counts, trPass, 'DataTypes Replace dialog opened and closed.');
    except
      on E: Exception do
      begin
        LogResult(Counts, trFail, 'DataTypes Replace: ' + E.ClassName + ': ' + E.Message);
      end;
    end;
  end
  else
  begin
    LogResult(Counts, trSkip, 'DataTypes Replace - no active model');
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
      LogResult(Counts, trPass, 'Page Setup dialog opened and closed.');
    except
      on E: Exception do
      begin
        LogResult(Counts, trFail, 'Page Setup: ' + E.ClassName + ': ' + E.Message);
      end;
    end;
  end
  else
  begin
    LogResult(Counts, trSkip, 'Page Setup - no active model');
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
        LogResult(Counts, trPass, 'SnapToGridBtn.OnMouseUp invoked successfully.');
      end
      else
      begin
        LogResult(Counts, trSkip, 'SnapToGridBtn has no OnMouseUp handler.');
      end;
    except
      on E: Exception do
      begin
        LogResult(Counts, trFail, 'SnapToGridBtn: ' + E.ClassName + ': ' + E.Message);
      end;
    end;
  end
  else
  begin
    LogResult(Counts, trSkip, 'SnapToGridBtn not found.');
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
  Counts: TTestCounts;
  StartTime: TDateTime;
begin
  if LogFileName = '' then
    ActualLogFile := GetTempDir(False) + 'UITestResults.log'
  else
    ActualLogFile := LogFileName;

  LogDir := ExtractFilePath(ActualLogFile);
  if LogDir = '' then
    LogDir := GetTempDir(False);

  LastCreatedEERForm := nil;
  TestLog := TStringList.Create;
  try
    Counts := Default(TTestCounts);
    StartTime := Now;

    LogSeparator;
    Log('UI TEST RUNNER - Comprehensive Self-Test');
    Log('Started: ' + DateTimeToStr(StartTime));
    Log('Form: ' + AMainForm.Name + ' (' + AMainForm.ClassName + ')');
    LogSeparator;
    Log('');

    Phase0_CloseStartupDialogs(AMainForm);
    FlushLog(ActualLogFile);

    Phase1_OpenTestFile(AMainForm, Counts);
    FlushLog(ActualLogFile);

    Phase2_CreateTablesAndRelations(AMainForm, Counts);
    FlushLog(ActualLogFile);

    Phase3_OpenModalDialogs(AMainForm, Counts);
    FlushLog(ActualLogFile);

    Phase4_ExportSQL(AMainForm, Counts, LogDir);
    FlushLog(ActualLogFile);

    Phase5_SaveModel(AMainForm, Counts, LogDir);
    FlushLog(ActualLogFile);

    Phase6_TestMenuItems(AMainForm, Counts, ActualLogFile);
    FlushLog(ActualLogFile);

    Phase7_TestButtons(AMainForm, Counts, ActualLogFile);
    FlushLog(ActualLogFile);

    Phase8_AdditionalEditors(AMainForm, Counts);
    FlushLog(ActualLogFile);
    // Summary
    LogSeparator;
    Log('TEST SUMMARY');
    LogSeparator;
    Log('Total tests: ' + IntToStr(Counts[trPass] + Counts[trFail] + Counts[trSkip]));
    Log('  PASS: ' + IntToStr(Counts[trPass]));
    Log('  FAIL: ' + IntToStr(Counts[trFail]));
    Log('  SKIP: ' + IntToStr(Counts[trSkip]));
    Log('');
    Log('Finished: ' + DateTimeToStr(Now));
    Log('Duration: ' + FormatDateTime('nn:ss.zzz', Now - StartTime));
    Log('Log file: ' + ActualLogFile);
    LogSeparator;

    Result := Counts[trFail];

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
