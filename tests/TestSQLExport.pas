program TestSQLExport;
{$I DBDesigner4.inc}

// SQL export test: loads bin/Examples/order.xml into a TEERModel and prints
// the CREATE TABLE statement of every table, then checks an XML round trip.
//
// Build:  lazbuild tests/TestSQLExport.lpi
// Run:    bin/TestSQLExport        (from the repository root)
//
// The exit code is 0 only when the export and round trip both pass.
// Failures are written to stdout and end with exit code 1.

uses
  {$IFDEF UNIX}cthreads, BaseUnix,{$ENDIF}
  Interfaces, // LCL
  // InterfaceBase added: hook for the message dialogs
  //Classes, SysUtils, Forms, Controls, Graphics,
  Classes, SysUtils, Forms, Controls, Graphics, InterfaceBase,
  // MainDM added: the model needs the DMMain and DMEER data modules
  //EERModel, EERDM, LibXmlParser;
  MainDM, EERModel, EERDM, LibXmlParser, EERExportSQLScript, Clipbrd;

type
  // Exceptions raised inside LCL message handlers would otherwise end in the
  // modal LCL exception dialog.
  TTestExceptionHandler = class
    procedure HandleException(Sender: TObject; E: Exception);
  end;

  ESaveInterrupted = class(Exception);
  TFailingPrefixes = class(TStringList)
  protected
    function Get(Index: Integer): string; override;
  end;

var
  Model: TEERModel;
  i: Integer;
  Table: TEERTable;
  SQL: string;
  ModelFile: string;
  ParentForm: TForm;
  ExceptionHandler: TTestExceptionHandler;
  TableCount, FailCount: Integer;

procedure TTestExceptionHandler.HandleException(Sender: TObject; E: Exception);
begin
  WriteLn('FAILED: ', E.ClassName, ': ', E.Message);
  Halt(1);
end;

// Replaces the LCL message dialog (MessageDlg, ShowMessage): the application
// code reports many errors with a modal dialog, a test must not wait for a click.
function TestPromptDialog(const DialogCaption, DialogMessage: String;
  DialogType: longint; Buttons: PLongint;
  ButtonCount, DefaultIndex, EscapeResult: Longint;
  UseDefaultPos: boolean;
  X, Y: Longint): Longint;
begin
  WriteLn('FAILED: the program asked for a message dialog: ', DialogMessage);
  Halt(1);
  Result := EscapeResult;
end;

procedure Check(Condition: Boolean; const MessageText: string);
begin
  if not Condition then
    raise Exception.Create(MessageText);
end;

function TFailingPrefixes.Get(Index: Integer): string;
begin
  if Index = 0 then
    raise ESaveInterrupted.Create('Interrupted while writing table prefixes');
  Result := inherited Get(Index);
end;

procedure TestSelectedSQLExport(Source: TEERModel);
var
  ExportForm: TEERExportSQLScriptFrom;
  Child, Orders, OriginalParent, EmptyTable, Cart, Customer: TEERTable;
  Overlap: TEERRegion;
  OrderRel: TEERRel;
  Target, Script: string;
  Data: TStringList;

  procedure CheckOriginal;
  begin
    Data.LoadFromFile(Target);
    Check(Data.Text = 'previous SQL' + LineEnding, 'Export damaged the existing file');
  end;

begin
  WriteLn('Testing selected SQL export');
  Child := TEERTable(Source.GetEERObjectByName(EERTable, 'onlineorderhasproduct'));
  Orders := TEERTable(Source.GetEERObjectByName(EERTable, 'onlineorder'));
  OrderRel := TEERRel(Source.GetEERObjectByName(EERRelation, 'CustOrderRel'));
  Check(Assigned(Child) and Assigned(Orders) and Assigned(OrderRel),
    'Missing order tables or relation');
  Source.DeSelectAllObjs(nil);
  ExportForm := TEERExportSQLScriptFrom.Create(ParentForm);
  Target := GetTempFileName(GetTempDir(False), 'dbd');
  Data := TStringList.Create;
  try
    ExportForm.SetModel(Source);
    ExportForm.ExportSelTablesCBox.Checked := True;
    ExportForm.FKCBox.Checked := True;
    ExportForm.PhysicalCBox.Checked := True;
    ExportForm.CommentsCBox.Checked := False;
    ExportForm.StdInsertsCBox.Checked := False;
    ExportForm.CBTargetDataBase.ItemIndex := ExportForm.CBTargetDataBase.Items.IndexOf('SQLite');
    ExportForm.CBTargetDataBaseChange(nil);
    Data.Add('previous SQL');
    Data.SaveToFile(Target);

    Check(not ExportForm.SaveSQLScript(Target), 'Export reported success with no selection');
    CheckOriginal;
    // Keep clipboard data in the LCL cache and discard it without publishing.
    Clipboard.Open;
    try
      Clipboard.AsText := 'previous SQL';
      ExportForm.CopyBtnClick(nil);
      Check(Clipboard.AsText = 'previous SQL', 'Empty export cleared the clipboard');
      Check(Pos('No SQL', ExportForm.StatusBar.SimpleText) > 0, 'Missing empty export feedback');
    finally
      SetClipboard(nil);
    end;

    ExportForm.DropTablesCBox.Checked := True;
    EmptyTable := TEERTable.Create(Source, 'emptytable', '', 0, 0, nil);
    try
      EmptyTable.SetSelected(True);
      Check(ExportForm.GetSQLScript = '', 'Generated DROP without a replacement table');
    finally
      EmptyTable.Free;
    end;

    Child.SetSelected(True);
    Script := ExportForm.GetSQLScript;
    Check((Pos('CREATE TABLE onlineorderhasproduct ', Script) > 0)
      and (Pos('CREATE TABLE onlineorder ', Script) = 0)
      and (Pos('CREATE TABLE product ', Script) = 0)
      and (Pos('REFERENCES onlineorder(', Script) > 0)
      and (Pos('-- Warning: Referenced table onlineorder ', Script) > 0)
      and (Pos('-- Warning: Referenced table product ', Script) = 0),
      'Incorrect external dependencies for onlineorderhasproduct');

    // The selected child is already inside OnlineStore.
    Overlap := TEERRegion.Create(Source, 'Overlap');
    try
      Overlap.Obj_X := Child.Obj_X;
      Overlap.Obj_Y := Child.Obj_Y;
      Overlap.Obj_W := Child.Obj_W;
      Overlap.Obj_H := Child.Obj_H;
      ExportForm.SetModel(Source);
      with ExportForm.RegionsListBox do
      begin
        Checked[0] := False;
        Checked[Items.IndexOf('OnlineStore')] := True;
        Checked[Items.IndexOf(Overlap.ObjName)] := True;
      end;
      Check(ExportForm.GetSQLScript = Script, 'Overlapping regions duplicated a table');
    finally
      Overlap.Free;
      ExportForm.SetModel(Source);
    end;

    Orders.SetSelected(True);
    Orders.IsLinkedObject := True;
    try
      Check(ExportForm.GetSQLScript = Script, 'Filtered parent changed the selected export');
    finally
      Orders.IsLinkedObject := False;
    end;

    // Turn the disabled customer relation into a back edge in memory.
    OriginalParent := OrderRel.SrcTbl;
    OrderRel.SrcTbl := Child;
    try
      Script := ExportForm.GetSQLScript;
      Check((Pos('-- Warning:', Script) = 0)
        and (Pos('DROP TABLE onlineorderhasproduct;', Script) > 0)
        and (Pos('DROP TABLE onlineorderhasproduct;', Script) < Pos('DROP TABLE onlineorder;', Script))
        and (Pos('CREATE TABLE onlineorder ', Script) > 0)
        and (Pos('CREATE TABLE onlineorder ', Script) < Pos('CREATE TABLE onlineorderhasproduct ', Script)),
        'Incorrect DROP or CREATE order for selected tables');

      ExportForm.DropTablesCBox.Checked := False;
      OrderRel.CreateRefDef := True;
      try
        ExportForm.SaveSQLScript(Target);
        Check(False, 'Expected a cycle between the selected tables');
      except
        on E: EInOutError do
          Check((Pos('circular', E.Message) > 0) and (Pos(Child.ObjName, E.Message) > 0),
            'Unexpected export error: ' + E.Message);
      end;
      CheckOriginal;
      ExportForm.FKCBox.Checked := False;
      ExportForm.PhysicalCBox.Checked := True;
      Check(ExportForm.SaveSQLScript(Target), 'Disabled FK prevented export');
      Data.LoadFromFile(Target);
      Check((Pos('CREATE TABLE onlineorder ', Data.Text) > 0)
        and (Pos('REFERENCES ', Data.Text) = 0) and (Pos('-- Warning:', Data.Text) = 0),
        'Wrong script saved with FK generation disabled');
    finally
      OrderRel.SrcTbl := OriginalParent;
      OrderRel.CreateRefDef := False;
    end;

    // The cart sorts alphabetically before its parent. DROP reverses FK order
    // even when the new tables will be created without constraints.
    Child.SetSelected(False);
    Orders.SetSelected(False);
    Cart := TEERTable(Source.GetEERObjectByName(EERTable, 'carthasproduct'));
    Customer := TEERTable(Source.GetEERObjectByName(EERTable, 'onlinecustomer'));
    Cart.SetSelected(True);
    Customer.SetSelected(True);
    try
      ExportForm.DropTablesCBox.Checked := True;
      Script := ExportForm.GetSQLScript;
      Check((Pos('DROP TABLE carthasproduct;', Script) > 0)
        and (Pos('DROP TABLE carthasproduct;', Script) < Pos('DROP TABLE onlinecustomer;', Script))
        and (Pos('CREATE TABLE carthasproduct ', Script) > 0)
        and (Pos('CREATE TABLE carthasproduct ', Script) < Pos('CREATE TABLE onlinecustomer ', Script)),
        'DROP and CREATE did not respect their separate FK options');
    finally
      Cart.SetSelected(False);
      Customer.SetSelected(False);
    end;
  finally
    Child.SetSelected(False);
    Orders.SetSelected(False);
    Data.Free;
    DeleteFile(Target);
    ExportForm.Free;
  end;
end;

procedure TestSafeModelSave;
var
  Source: TEERModel;
  Data: TStringList;
  ID: TGUID;
  Dir, Target, Temp, OldName, OldPath: string;
  {$IFDEF UNIX}
  Info: Stat;
  RealDir, AliasDir, LinkName, RealTarget: string;
  {$ENDIF}
begin
  WriteLn('Testing failed and temporary model saves');
  Check(CreateGUID(ID) = 0, 'Cannot generate test directory name');
  Dir := GetTempDir(False) + GUIDToString(ID);
  Check(CreateDir(Dir), 'Cannot create test directory');
  Target := Dir + PathDelim + 'saved.xml';
  Temp := Dir + PathDelim + 'clipboard.xml';
  Source := TEERModel.Create(ParentForm);
  Data := TStringList.Create;
  try
    Source.Parent := ParentForm;
    OldName := Source.GetModelName;
    OldPath := Source.ModelFilename;
    Source.IsChanged := True;
    Data.Add('previous file');
    Data.SaveToFile(Target);
    {$IFDEF UNIX}
    Check(fpChmod(Target, &600) = 0, 'Cannot set test permissions');
    {$ENDIF}

    // Fail after the XML header and global settings have been written.
    FreeAndNil(Source.TablePrefix);
    Source.TablePrefix := TFailingPrefixes.Create;
    Source.TablePrefix.Add('prefix');
    try
      Source.SaveAsFile(Target);
      Check(False, 'Expected serialization failure');
    except
      on ESaveInterrupted do ;
    end;
    Data.LoadFromFile(Target);
    Check(Data.Text = 'previous file' + LineEnding, 'Failed save damaged the original');
    Check((Source.ModelFilename = OldPath) and (Source.GetModelName = OldName)
      and Source.IsChanged, 'Failed Save As changed model state');

    Source.TablePrefix.Clear;
    Source.SaveAsFile(Target);
    Data.LoadFromFile(Target);
    Check((Source.ModelFilename = Target) and (Source.GetModelName = 'saved')
      and (Pos('ModelName="saved"', Data.Text) > 0), 'Incorrect Save As name');
    {$IFDEF UNIX}
    Check((fpStat(Target, Info) = 0) and ((Info.st_mode and &777) = &600),
      'Overwriting model changed file permissions');

    // alias/link.xml points one directory above real/sub, not above alias.
    RealDir := Dir + '/real';
    AliasDir := Dir + '/alias';
    LinkName := AliasDir + '/link.xml';
    RealTarget := RealDir + '/saved.xml';
    try
      Check(ForceDirectories(RealDir + '/sub'), 'Cannot create link target directory');
      Check(fpSymlink('real/sub', PChar(AliasDir)) = 0, 'Cannot create directory link');
      Check(fpSymlink('../saved.xml', PChar(LinkName)) = 0, 'Cannot create model link');
      Data.Text := 'old target';
      Data.SaveToFile(RealTarget);
      Source.SaveToFile(LinkName, False, True, False);
      Check(fpReadLink(LinkName) = '../saved.xml', 'Save replaced the model link');
      Data.LoadFromFile(RealTarget);
      Check(Pos('</DBMODEL>', Data.Text) > 0, 'Save missed the linked model');
      Data.LoadFromFile(Target);
      Check(Pos('ModelName="saved"', Data.Text) > 0, 'Save overwrote an unrelated model');
    finally
      DeleteFile(LinkName);
      DeleteFile(AliasDir);
      DeleteFile(RealTarget);
      RemoveDir(RealDir + '/sub');
      RemoveDir(RealDir);
    end;
    {$ENDIF}

    Source.SaveToFile(Temp, False, True, False);
    Data.LoadFromFile(Temp);
    Check((Pos('<SETTINGS>', Data.Text) = 0) and (Pos('</DBMODEL>', Data.Text) > 0),
      'Incorrect selection XML');
    Check((Source.ModelFilename = Target) and (Source.GetModelName = 'saved')
      and Source.IsChanged, 'Temporary save changed model state');
  finally
    Data.Free;
    Source.Free;
    DeleteFile(Temp);
    DeleteFile(Target);
    Check(RemoveDir(Dir), 'Save left a temporary file behind');
  end;
end;

procedure TestSelectionClipboard(Source: TEERModel);
var
  Dest: TEERModel;
  Product, News, Employee, OldNews: TEERTable;
  Bookshop, Persons: TEERLinkedModel;
  Data: TStringList;
  TempFile, XML, LegacyData: string;

  procedure CopySelection;
  begin
    Source.SaveToFile(TempFile, False, True, False);
    Data.LoadFromFile(TempFile);
    XML := Data.Text;
    Check((Pos('<QUERYDATA', XML) = 0) and (Pos('<PLUGINDATA', XML) = 0)
      and (Pos('History/', XML) = 0) and (Pos('private payload', XML) = 0),
      'Selection exposed query history or plugin data');
  end;

  procedure Paste(const Text: string);
  begin
    Data.Text := DMEER.AssignNewIDsToEERObjects(Text, True);
    Data.SaveToFile(TempFile);
    Dest.DeSelectAllObjs(nil);
    Dest.LoadFromFile(TempFile, False, True);
  end;

  procedure CheckPasted(Table: TEERTable; LinkID: Integer);
  var
    k: Integer;
    Added: TEERTable;
  begin
    for k := 0 to Dest.ComponentCount - 1 do
      if Dest.Components[k] is TEERTable then
      begin
        Added := TEERTable(Dest.Components[k]);
        if Added.Selected and (Added.ObjName = Table.ObjName) then
        begin
          Check((Added.IsLinkedObject = Table.IsLinkedObject) and (Added.IDLinkedModel = LinkID)
            and (Added.Obj_id_Linked = Table.Obj_id_Linked), 'Incorrect link on ' + Table.ObjName);
          Exit;
        end;
      end;
    Check(False, 'Missing pasted table ' + Table.ObjName);
  end;

begin
  WriteLn('Testing selection clipboard metadata');
  Product := TEERTable(Source.GetEERObjectByName(EERTable, 'product'));
  News := TEERTable(Source.GetEERObjectByName(EERTable, 'News'));
  Employee := TEERTable(Source.GetEERObjectByName(EERTable, 'Employee'));
  Source.DeSelectAllObjs(nil);
  Source.AddPluginData('ClipboardTest', Product.Obj_id).Params.Add('private payload');
  TempFile := GetTempFileName(GetTempDir(False), 'dbd');
  Data := TStringList.Create;
  Dest := TEERModel.Create(ParentForm);
  try
    // The full model passed to a plugin still includes all three sections.
    Source.SaveToFile(TempFile, True, False, False);
    Data.LoadFromFile(TempFile);
    LegacyData := Copy(Data.Text, Pos('<PLUGINDATA>', Data.Text), MaxInt);
    Dest.LoadFromFile(TempFile, True, False, True, False);
    Check((Dest.GetPluginDataCount('ClipboardTest') = 1) and
      (Dest.GetPluginDataByID('ClipboardTest', Product.Obj_id).Params[0] = 'private payload') and
      (Dest.StoredSQLCmds.Count > 0) and (Dest.StoredSQLCmds.Count = Source.StoredSQLCmds.Count)
      and (Dest.LinkedModels.Count = 2), 'Full save lost model data');
    Bookshop := Dest.GetPlacedModelByID(1);
    Persons := Dest.GetPlacedModelByID(2);
    OldNews := TEERTable(Dest.GetEERObjectByName(EERTable, 'News'));

    Product.SetSelected(True);
    CopySelection;
    Check((Pos('<LINKEDMODEL', XML) = 0) and (Pos('persons', XML) = 0),
      'Plain selection exposed linked models');
    Paste(XML);
    CheckPasted(Product, -1);
    Paste(StringReplace(XML, '</DBMODEL>', '<LINKEDMODELS></LINKEDMODELS></DBMODEL>', []));
    LegacyData := StringReplace(LegacyData, 'ModelName="persons"', 'ModelName="unrelated"', []);
    Paste(StringReplace(XML, '</DBMODEL>', LegacyData, []));
    Check((Dest.LinkedModels.Count = 2) and (Dest.GetPlacedModelByID(1) = Bookshop)
      and (Dest.GetPlacedModelByID(2) = Persons), 'Legacy paste replaced destination links');

    Product.SetSelected(False);
    News.SetSelected(True);
    CopySelection;
    Check((Pos('ModelName="bookshop"', XML) > 0) and (Pos('persons', XML) = 0)
      and (Pos('User="mike"', XML) = 0), 'Selection included incorrect link definitions');

    // Swap the destination IDs to exercise 1 -> 2 and 2 -> 1 in one paste.
    Bookshop.IDLinkedModel := 2;
    Persons.IDLinkedModel := 1;
    OldNews.IDLinkedModel := 2;
    Employee.IDLinkedModel := 2;
    Employee.SetSelected(True);
    CopySelection;
    Paste(XML);
    CheckPasted(News, 2);
    CheckPasted(Employee, 1);
    Check((Dest.LinkedModels.Count = 2) and (OldNews.IDLinkedModel = 2),
      'Paste duplicated a link or changed an existing object');

    Bookshop.ModelFilename := 'local.xml';
    Paste(XML);
    CheckPasted(News, 3);
    CheckPasted(Employee, 1);
    Check((Dest.LinkedModels.Count = 3) and (Dest.GetPlacedModelByID(2) = Bookshop)
      and (Bookshop.ModelFilename = 'local.xml') and (OldNews.IDLinkedModel = 2)
      and (Dest.GetPlacedModelByID(3).ModelFilename = Source.GetPlacedModelByID(1).ModelFilename),
      'Conflicting link replaced the destination definition');
  finally
    Employee.IDLinkedModel := 1;
    Source.DeSelectAllObjs(nil);
    Dest.Free;
    Data.Free;
    DeleteFile(TempFile);
  end;
end;

procedure TestModelRoundTrip(Source: TEERModel);
const
  ExpectedPrefix = 'ação';
  ExpectedComments = 'C:\new\notes\'#13#10'More notes';
  QueryPosition = 'SQL Commands/XML round trip';
  ExpectedQuery = 'SELECT ''C:\new\notes'''#13#10'FROM productgroup';
var
  TempFile: string;
  ProductGroup: TEERTable;

  function GroupNameColumn(ATable: TEERTable): TEERColumn;
  begin
    Result := TEERColumn(ATable.GetColumnByName('groupname'));
    Check(Result <> nil, 'Missing column productgroup.groupname');
  end;

  procedure RoundTrip(const ExpectedDefault: string);
  var
    Reloaded: TEERModel;
    SavedTable: TEERTable;
    QueryIndex: Integer;
  begin
    GroupNameColumn(ProductGroup).DefaultValue := ExpectedDefault;
    Source.SaveToFile(TempFile);
    Reloaded := TEERModel.Create(Source.Owner);
    try
      Reloaded.Parent := Source.Parent;
      Reloaded.LoadFromFile(TempFile);
      SavedTable := TEERTable(Reloaded.GetEERObjectByName(EERTable, 'productgroup'));
      Check(SavedTable <> nil, 'Missing productgroup after reload');
      Check(SavedTable.GetTablePrefix = ExpectedPrefix,
        'XML round trip changed table prefix to ' + SavedTable.GetTablePrefix);
      Check(SavedTable.GetSQLTableName = ExpectedPrefix + '.productgroup',
        'XML round trip changed qualified name to ' + SavedTable.GetSQLTableName);
      Check(GroupNameColumn(SavedTable).DefaultValue = ExpectedDefault,
        'XML round trip changed default ' + ExpectedDefault);
      Check(SavedTable.Comments = ExpectedComments,
        'XML round trip changed backslashes or line breaks in table comments');
      QueryIndex := Reloaded.GetStoredSQLCmdIndex(ct_SQLCmd, QueryPosition);
      Check(QueryIndex >= 0, 'Missing stored query after reload');
      Check(TStoredSQLCmd(Reloaded.StoredSQLCmds[QueryIndex]).SQLText = ExpectedQuery,
        'XML round trip changed backslashes or line breaks in stored SQL');
    finally
      Reloaded.Free;
    end;
  end;

begin
  WriteLn('Testing model XML round trip');
  ProductGroup := TEERTable(Source.GetEERObjectByName(EERTable, 'productgroup'));
  Check(ProductGroup <> nil, 'Missing productgroup in example model');
  ProductGroup.TablePrefix := Source.TablePrefix.Add(ExpectedPrefix);
  ProductGroup.Comments := ExpectedComments;
  Source.StoredSQLCmds.Add(TStoredSQLCmd.Create(ct_SQLCmd, QueryPosition, ExpectedQuery));
  TempFile := GetTempFileName(GetTempDir(False), 'dbd');
  try
    // Double decoding corrupts \a and can open a read-error dialog for \1.
    RoundTrip(QuotedStr('C:\archive\files'));
    RoundTrip(QuotedStr('C:\1\files'));
  finally
    DeleteFile(TempFile);
  end;
end;

begin
  Application.Initialize;

  // No modal exception dialog: report on stdout and exit with code 1
  ExceptionHandler := TTestExceptionHandler.Create;
  Application.OnException := ExceptionHandler.HandleException;
  PromptDialogFunction := @TestPromptDialog;

  WriteLn('=== SQL Export Test ===');
  WriteLn;

  ModelFile := 'bin/Examples/order.xml';
  if not FileExists(ModelFile) then
  begin
    WriteLn('ERROR: Model file not found: ', ModelFile);
    // hint added
    WriteLn('Run from the project root directory');
    Halt(1);
  end;

  // Everything below is guarded: an exception outside a message handler is
  // reported here instead of by the default handler (slow backtrace + dialog).
  try
    // The model reads its texts, datatypes and display settings from the
    // DMMain and DMEER data modules, like the main form creates them.
    // The test uses the default settings shipped next to the executable
    // (bin/Data) and never writes settings.
    SettingsReadOnly := True;
    DMMain := TDMMain.Create(Application);
    DMMain.SettingsPath := ExtractFilePath(Application.ExeName) + 'Data' + PathDelim;
    DMMain.ProgName := 'DBDesignerFork';
    if not FileExists(DMMain.SettingsPath + 'DBDesignerFork_DatabaseInfo.ini') then
    begin
      WriteLn('ERROR: Default settings not found in: ', DMMain.SettingsPath);
      Halt(1);
    end;
    DMMain.LoadLanguageFromIniFile;
    DMMain.LoadTranslatedMessages;
    // Message numbers start at 1: 0 and a number above the last message
    // give the original text
    if (DMMain.GetTranslatedMessage('original', 0) <> 'original') or
       (DMMain.GetTranslatedMessage('original', MaxInt) <> 'original') then
    begin
      WriteLn('FAILED: no original text for an unknown message number');
      Halt(1);
    end;
    DMEER := TDMEER.Create(Application);

    // Create a parent form (TEERModel inherits from TPanel, needs a parent)
    ParentForm := TForm.Create(nil);
    try
      Model := TEERModel.Create(ParentForm);
      Model.Parent := ParentForm;

      WriteLn('Loading model: ', ModelFile);
      try
        Model.LoadFromFile(ModelFile);
      except
        on E: Exception do
        begin
          WriteLn('Load error: ', E.ClassName, ': ', E.Message);
          Halt(1);
        end;
      end;
      WriteLn('Components: ', Model.ComponentCount);
      WriteLn;

      TableCount := 0;
      FailCount := 0;

      // Iterate through components to find tables
      for i := 0 to Model.ComponentCount - 1 do
      begin
        if Model.Components[i] is TEERTable then
        begin
          Table := TEERTable(Model.Components[i]);
          Inc(TableCount);
          WriteLn('--- ', Table.ObjName, ' ---');
          try
            // wrong parameter list in the old comment
            //// params: DefinePK, DefineIndices, HideNullField, DefaultBeforeNotNull, DatabaseType, OutputComments
            // params: DefinePK, CreateIndices, DefineFK, TblOptions, StdInserts, OutputComments
            SQL := Table.GetSQLCreateCode(True, True, False, True, False, True);
            WriteLn(SQL);
            if Pos('CREATE TABLE', SQL) = 0 then
            begin
              WriteLn('  SQL ERROR: no CREATE TABLE statement');
              Inc(FailCount);
            end;
          except
            on E: Exception do
            begin
              WriteLn('  SQL ERROR: ', E.ClassName, ': ', E.Message);
              Inc(FailCount);
            end;
          end;
        end;
      end;

      WriteLn;
      if TableCount = 0 then
      begin
        WriteLn('FAILED: the model contains no tables');
        ExitCode := 1;
      end
      else if FailCount > 0 then
      begin
        WriteLn('FAILED: ', FailCount, ' of ', TableCount, ' tables without CREATE TABLE statement');
        ExitCode := 1;
      end
      else
      begin
        TestSelectedSQLExport(Model);
        TestSafeModelSave;
        TestModelRoundTrip(Model);
        TestSelectionClipboard(Model);
        WriteLn('SUCCESS: SQL export test complete, ', TableCount, ' tables');
      end;
    finally
      ParentForm.Free;
    end;
  except
    on E: Exception do
    begin
      WriteLn('FAILED: ', E.ClassName, ': ', E.Message);
      ExitCode := 1;
    end;
  end;
end.
