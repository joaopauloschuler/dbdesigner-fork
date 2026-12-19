program TestSQLiteRoundTrip;
{$I DBDesigner4.inc}

// In-memory SQLite round trips through the application's data modules.
// From the repository root:
//   lazbuild tests/TestSQLiteRoundTrip.lpi
//   xvfb-run -a ./bin/TestSQLiteRoundTrip

uses
  {$IFDEF UNIX}cthreads,{$ENDIF}
  Interfaces, Classes, SysUtils, Forms, InterfaceBase, DB, MainDM, DBDM;

procedure Check(Condition: Boolean; const MessageText: string);
begin
  if not Condition then
    raise Exception.Create(MessageText);
end;

// Fail instead of waiting for a click when application code reports an error.
function TestPromptDialog(const DialogCaption, DialogMessage: string;
  DialogType: Longint; Buttons: PLongint;
  ButtonCount, DefaultIndex, EscapeResult: Longint;
  UseDefaultPos: Boolean; X, Y: Longint): Longint;
begin
  WriteLn('FAILED: ', DialogMessage);
  Halt(1);
  Result := EscapeResult;
end;

procedure ExecuteScript(const SQL: string);
var
  Errors: TStringList;
begin
  Errors := TStringList.Create;
  try
    DMDB.ExecuteSQLCmdScript(SQL, Errors);
    Check(Errors.Count = 0, Errors.Text);
  finally
    Errors.Free;
  end;
end;

procedure CheckInserts(const Source, Inserts: string);
begin
  WriteLn('Testing ', Source);
  DMDB.SQLConn.ExecuteDirect('DELETE FROM txt');
  ExecuteScript(Inserts);

  // Check in SQLite, where NULL, zero and empty strings are distinct.
  DMDB.OutputQry.SQL.Text :=
    'SELECT COUNT(*) FROM txt WHERE ' +
    '(id = 1 AND title IS NULL AND score IS NULL AND tm IS NULL AND note IS NULL) OR ' +
    '(id = 2 AND title = ''NULL'' AND score = 0 AND tm = ''2024-01-02 03:04:05'' AND note = ''NULL'') OR ' +
    '(id = 3 AND title = '''' AND score = 7 AND tm IS NULL AND note = ''O''''Brien'') OR ' +
    '(id = 4 AND title IS NULL AND score IS NULL AND tm IS NULL AND note = '''')';
  DMDB.OutputQry.Open;
  try
    Check(DMDB.OutputQry.Fields[0].AsInteger = 4,
      Source + ' changed values during the round trip' + LineEnding + Inserts);
  finally
    DMDB.OutputQry.Close;
  end;
end;

procedure CheckEmptyMemo(DataSet: TDataSet);
var
  Note: TField;
begin
  DataSet.Last;
  Note := DataSet.FieldByName('note');
  Check((Note.DataType = ftMemo) and not Note.IsNull and (Note.AsString = ''),
    DataSet.Name + ' did not preserve the empty TEXT value');
  DataSet.First;
end;

procedure TestInsertNulls;
const
  SelectSQL = 'SELECT * FROM txt ORDER BY id';
var
  ClientInserts, QueryInserts: string;
begin
  DMDB.SQLConn.ExecuteDirect('CREATE TABLE txt(id INTEGER PRIMARY KEY, ' +
    'title VARCHAR(40), score INTEGER, tm DATETIME, note TEXT)');
  DMDB.SQLConn.ExecuteDirect('INSERT INTO txt VALUES ' +
    '(1, NULL, NULL, NULL, NULL), ' +
    '(2, ''NULL'', 0, ''2024-01-02 03:04:05'', ''NULL''), ' +
    '(3, '''', 7, NULL, ''O''''Brien''), ' +
    '(4, NULL, NULL, NULL, '''')');

  // Capture both exports before replacing the original rows.
  DMDB.OutputQry.SQL.Text := SelectSQL;
  DMDB.OutputQry.Open;
  try
    CheckEmptyMemo(DMDB.OutputQry);
    QueryInserts := DMDB.GetRecordsAsInsertsTSQLQuery(SelectSQL, DMDB.OutputQry);
  finally
    DMDB.OutputQry.Close;
  end;

  DMDB.OutputClientDataSet.Open;
  try
    CheckEmptyMemo(DMDB.OutputClientDataSet);
    ClientInserts := DMDB.GetRecordsAsInserts(SelectSQL, DMDB.OutputClientDataSet);

    // Outside the provider fetch, an explicit Clear must still set NULL.
    DMDB.OutputClientDataSet.ReadOnly := False;
    DMDB.OutputClientDataSet.Last;
    DMDB.OutputClientDataSet.Edit;
    DMDB.OutputClientDataSet.FieldByName('note').Clear;
    DMDB.OutputClientDataSet.Post;
    Check(DMDB.OutputClientDataSet.FieldByName('note').IsNull,
      'Clearing the buffered empty memo did not set NULL');
  finally
    DMDB.OutputClientDataSet.Close;
    DMDB.OutputClientDataSet.ReadOnly := True;
  end;

  CheckInserts('GetRecordsAsInserts', ClientInserts);
  CheckInserts('GetRecordsAsInsertsTSQLQuery', QueryInserts);
  DMDB.SQLConn.ExecuteDirect('DROP TABLE txt');
end;

procedure CheckInsertTarget(const SelectSQL, Target: string);
var
  Inserts: string;
begin
  WriteLn('Testing ', SelectSQL);
  DMDB.OutputQry.SQL.Text := SelectSQL;
  DMDB.OutputClientDataSet.Open;
  try
    Inserts := DMDB.GetRecordsAsInserts(SelectSQL, DMDB.OutputClientDataSet);
    if DMDB.OutputQry.ParseSQL then
      Check(DMDB.GetRecordsAsInserts('SELECT * FROM other', DMDB.OutputClientDataSet) = Inserts,
        'Editing the SQL changed the target for buffered rows');
  finally
    DMDB.OutputClientDataSet.Close;
  end;
  Check(Pos('INSERT INTO ' + Target + '(', Inserts) = 1,
    'Wrong INSERT target for ' + SelectSQL + LineEnding + Inserts);

  DMDB.SQLConn.ExecuteDirect('DELETE FROM ' + Target);
  ExecuteScript(Inserts);
  DMDB.OutputQry.SQL.Text := 'SELECT id FROM ' + Target;
  DMDB.OutputQry.Open;
  try
    Check(DMDB.OutputQry.Fields[0].AsInteger = 42, 'Failed to restore row in ' + Target);
  finally
    DMDB.OutputQry.Close;
  end;
end;

procedure TestInsertTargets;
begin
  DMDB.SQLConn.ExecuteDirect('CREATE TABLE txt(id INTEGER PRIMARY KEY)');
  DMDB.SQLConn.ExecuteDirect('INSERT INTO txt VALUES (42)');
  CheckInsertTarget('SELECT * FROM txt', 'txt');
  CheckInsertTarget('SELECT * FROM txt;', 'txt');
  CheckInsertTarget('select * from'#9'  txt'#10'WHERE id = 42', 'txt');
  CheckInsertTarget('SELECT * FROM'#13#10'  txt'#13#10'ORDER BY id', 'txt');
  DMDB.SQLConn.ExecuteDirect('ALTER TABLE txt RENAME TO "some text"');
  CheckInsertTarget('SELECT * FROM "some text" WHERE id = 42', '"some text"');
  // Without provider table metadata the export must use the SQL text.
  DMDB.OutputQry.ParseSQL := False;
  try
    CheckInsertTarget('SELECT * FROM "some text";', '"some text"');
  finally
    DMDB.OutputQry.ParseSQL := True;
  end;
  DMDB.SQLConn.ExecuteDirect('DROP TABLE "some text"');
end;

begin
  Application.Initialize;
  PromptDialogFunction := @TestPromptDialog;
  try
    SettingsReadOnly := True;
    DMMain := TDMMain.Create(Application);
    DMMain.SettingsPath := ExtractFilePath(Application.ExeName) + 'Data' + PathDelim;
    DMMain.ProgName := 'DBDesignerFork';
    DMDB := TDMDB.Create(Application);
    DMDB.SQLConn.DriverName := 'SQLite';
    DMDB.SQLConn.Params.Values['Database'] := ':memory:';
    DMDB.SQLConn.Open;

    TestInsertNulls;
    TestInsertTargets;

    WriteLn('SUCCESS: SQLite round trips complete');
  except
    on E: Exception do
    begin
      WriteLn('FAILED: ', E.ClassName, ': ', E.Message);
      ExitCode := 1;
    end;
  end;
end.
