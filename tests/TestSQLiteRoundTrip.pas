program TestSQLiteRoundTrip;
{$I DBDesigner4.inc}

// In-memory SQLite round trips through the application's data modules.
// From the repository root:
//   lazbuild tests/TestSQLiteRoundTrip.lpi
//   xvfb-run -a ./bin/TestSQLiteRoundTrip

uses
  {$IFDEF UNIX}cthreads,{$ENDIF}
  Interfaces, Classes, SysUtils, Forms, StdCtrls, InterfaceBase, DB,
  MainDM, DBDM, DBEERDM, EERModel, EERDM;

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

function ImportTables(ParentForm: TForm; const TableNames: string;
  StdInserts: Boolean = False; GuessByPK: Boolean = False): TEERModel;
var
  Tables: TStringList;
begin
  Result := TEERModel.Create(ParentForm);
  Result.Parent := ParentForm;
  Tables := TStringList.Create;
  try
    Tables.CommaText := TableNames;
    DMDBEER.EERSQLiteReverseEngineer(Result, nil, Tables, 3, True, GuessByPK, nil,
      TLabel.Create(ParentForm), StdInserts);
  finally
    Tables.Free;
  end;
end;

function SQLiteDDL(Table: TEERTable; StdInserts: Boolean = False): string;
begin
  Result := Table.GetSQLCreateCode(True, True, True, True, StdInserts, False, True,
    True, False, False, False, False, False, 'SQLite');
end;

procedure TestTextDefaults;
var
  ParentForm: TForm;
  Model: TEERModel;
  Table: TEERTable;
  SavedAddQuotes, AddQuotes: Boolean;
  DDL: string;
begin
  DMDB.SQLConn.ExecuteDirect('CREATE TABLE text_defaults(' +
    'spaced TEXT NOT NULL DEFAULT ''A    B'', author TEXT DEFAULT ''O''''Brien'', ' +
    'blank TEXT DEFAULT '''', literal TEXT DEFAULT ''NULL'', missing TEXT DEFAULT NULL)');
  SavedAddQuotes := DMEER.AddQuotesToDefVals;
  ParentForm := TForm.Create(nil);
  try
    Model := ImportTables(ParentForm, 'text_defaults');
    Table := TEERTable(Model.GetEERObjectByName(EERTable, 'text_defaults'));
    Check(Table <> nil, 'Missing table with text defaults');
    DMDB.SQLConn.ExecuteDirect('DROP TABLE text_defaults');
    for AddQuotes := False to True do
    begin
      WriteLn('Testing text defaults with AddQuotesToDefVals=', AddQuotes);
      DMEER.AddQuotesToDefVals := AddQuotes;
      DDL := SQLiteDDL(Table);
      ExecuteScript(DDL);
      DMDB.SQLConn.ExecuteDirect('INSERT INTO text_defaults DEFAULT VALUES');
      DMDB.OutputQry.SQL.Text :=
        'SELECT COUNT(*) FROM text_defaults WHERE spaced = ''A    B'' AND ' +
        'author = ''O''''Brien'' AND blank = '''' AND literal = ''NULL'' AND missing IS NULL';
      DMDB.OutputQry.Open;
      try
        Check(DMDB.OutputQry.Fields[0].AsInteger = 1,
          'Export changed text defaults' + LineEnding + DDL);
      finally
        DMDB.OutputQry.Close;
      end;
      DMDB.SQLConn.ExecuteDirect('DROP TABLE text_defaults');
    end;
  finally
    DMEER.AddQuotesToDefVals := SavedAddQuotes;
    ParentForm.Free;
  end;
end;

procedure TestCompositeForeignKey(const PrimaryKey, Target, Mapping, ChildValues: string);
var
  ParentForm: TForm;
  Model: TEERModel;
  ParentTable, ChildTable: TEERTable;
  Relation: TEERRel;
begin
  WriteLn('Testing PRIMARY KEY', PrimaryKey, ' with REFERENCES parent', Target);
  DMDB.SQLConn.ExecuteDirect('CREATE TABLE parent(a INTEGER, b INTEGER, c INTEGER, ' +
    'PRIMARY KEY' + PrimaryKey + ')');
  DMDB.SQLConn.ExecuteDirect('CREATE TABLE child(x INTEGER, y INTEGER, z INTEGER, ' +
    'FOREIGN KEY(x,y,z) REFERENCES parent' + Target + ')');
  ParentForm := TForm.Create(nil);
  try
    Model := ImportTables(ParentForm, 'parent,child');
    ParentTable := TEERTable(Model.GetEERObjectByName(EERTable, 'parent'));
    ChildTable := TEERTable(Model.GetEERObjectByName(EERTable, 'child'));
    Check((ParentTable <> nil) and (ChildTable <> nil), 'Missing imported table');
    Check(ChildTable.RelEnd.Count = 1, 'Expected one foreign key');
    Relation := TEERRel(ChildTable.RelEnd[0]);
    Check(Relation.FKFields.CommaText = Mapping, 'Wrong foreign key mapping: ' +
      Relation.FKFields.CommaText);
    Check(ChildTable.Columns.Count = 3, 'Import added unexpected child columns');

    DMDB.SQLConn.ExecuteDirect('DROP TABLE child');
    DMDB.SQLConn.ExecuteDirect('DROP TABLE parent');
    ExecuteScript(SQLiteDDL(ParentTable));
    ExecuteScript(SQLiteDDL(ChildTable));
    DMDB.SQLConn.ExecuteDirect('INSERT INTO parent(a,b,c) VALUES (1,2,3)');
    DMDB.SQLConn.ExecuteDirect('INSERT INTO child(x,y,z) VALUES ' + ChildValues);
    DMDB.OutputQry.SQL.Text :=
      'SELECT (SELECT COUNT(*) FROM pragma_foreign_key_list(''child'')), ' +
      '(SELECT COUNT(*) FROM pragma_foreign_key_check(''child''))';
    DMDB.OutputQry.Open;
    try
      Check(DMDB.OutputQry.Fields[0].AsInteger = 3, 'Incomplete exported foreign key');
      Check(DMDB.OutputQry.Fields[1].AsInteger = 0, 'Exported foreign key rejected matching row');
    finally
      DMDB.OutputQry.Close;
    end;
    DMDB.SQLConn.ExecuteDirect('DROP TABLE child');
    DMDB.SQLConn.ExecuteDirect('DROP TABLE parent');
  finally
    ParentForm.Free;
  end;
end;

procedure TestNonPrimaryForeignKey(GuessByPK: Boolean);
var
  ParentForm: TForm;
  Model: TEERModel;
  ChildTable, DetailTable: TEERTable;
  Code: TEERColumn;
  Relation: TEERRel;
begin
  WriteLn('Testing a UNIQUE target with GuessByPK=', GuessByPK);
  // Both heuristics would guess a relation in either direction.
  DMDB.SQLConn.ExecuteDirect('CREATE TABLE parent(id INTEGER PRIMARY KEY, ' +
    'code TEXT UNIQUE, idchild INTEGER)');
  DMDB.SQLConn.ExecuteDirect('CREATE TABLE child(id INTEGER PRIMARY KEY, ' +
    'idparent INTEGER, parent_code TEXT REFERENCES parent(code))');
  DMDB.SQLConn.ExecuteDirect('CREATE INDEX by_code ON child(parent_code)');
  DMDB.SQLConn.ExecuteDirect('CREATE TABLE detail(parent_id INTEGER PRIMARY KEY REFERENCES parent(id))');
  ParentForm := TForm.Create(nil);
  try
    Model := ImportTables(ParentForm, 'parent,child,detail', False, GuessByPK);
    ChildTable := TEERTable(Model.GetEERObjectByName(EERTable, 'child'));
    DetailTable := TEERTable(Model.GetEERObjectByName(EERTable, 'detail'));
    Check((ChildTable <> nil) and (DetailTable <> nil), 'Missing imported child table');
    Code := TEERColumn(ChildTable.GetColumnByName('parent_code'));
    Check((ChildTable.Columns.Count = 3) and (Code <> nil) and not Code.IsForeignKey,
      'Import changed child columns or marked a skipped foreign key');
    Check((ChildTable.RelStart.Count = 0) and (ChildTable.RelEnd.Count = 0),
      'Import substituted a guessed relation for the UNIQUE target');
    Check(DetailTable.RelEnd.Count = 1, 'Missing identifying relation');
    Relation := TEERRel(DetailTable.RelEnd[0]);
    Check((Relation.RelKind = rk_1n) and (Relation.FKFields.CommaText = 'id=parent_id'),
      'Wrong identifying relation');

    DMDB.SQLConn.ExecuteDirect('DROP TABLE child');
    ExecuteScript(SQLiteDDL(ChildTable));
    DMDB.OutputQry.SQL.Text :=
      'SELECT (SELECT group_concat(name) FROM pragma_index_info(''by_code'')), ' +
      '(SELECT COUNT(*) FROM pragma_foreign_key_list(''child''))';
    DMDB.OutputQry.Open;
    try
      Check(DMDB.OutputQry.Fields[0].AsString = 'parent_code', 'Lost the child index');
      Check(DMDB.OutputQry.Fields[1].AsInteger = 0, 'Export invented a foreign key');
    finally
      DMDB.OutputQry.Close;
    end;
    DMDB.SQLConn.ExecuteDirect('DROP TABLE child');
    DMDB.SQLConn.ExecuteDirect('DROP TABLE detail');
    DMDB.SQLConn.ExecuteDirect('DROP TABLE parent');
  finally
    ParentForm.Free;
  end;
end;

procedure TestSelfReference(const Target: string);
var
  ParentForm: TForm;
  Model: TEERModel;
  Table: TEERTable;
  Relation: TEERRel;
begin
  WriteLn('Testing self-reference with REFERENCES node', Target);
  DMDB.SQLConn.ExecuteDirect('CREATE TABLE node(id INTEGER PRIMARY KEY, ' +
    'parent_id INTEGER REFERENCES node' + Target + ' ON UPDATE CASCADE ON DELETE SET NULL, ' +
    'code INTEGER UNIQUE, parent_code INTEGER REFERENCES node(code))');
  ParentForm := TForm.Create(nil);
  try
    Model := ImportTables(ParentForm, 'node');
    Table := TEERTable(Model.GetEERObjectByName(EERTable, 'node'));
    Check(Table <> nil, 'Missing node table');
    Check((Table.RelStart.Count = 1) and (Table.RelEnd.Count = 1),
      'Expected only the primary key self-reference');
    Relation := TEERRel(Table.RelEnd[0]);
    Check((Relation.SrcTbl = Table) and (Relation.DestTbl = Table) and
      (Relation.FKFields.CommaText = 'id=parent_id'), 'Wrong node self-reference');
    Check((Table.Columns.Count = 4) and
      TEERColumn(Table.GetColumnByName('parent_id')).IsForeignKey and
      not TEERColumn(Table.GetColumnByName('parent_code')).IsForeignKey,
      'Import changed node columns or marked a skipped foreign key');

    DMDB.SQLConn.ExecuteDirect('DROP TABLE node');
    ExecuteScript(SQLiteDDL(Table));
    DMDB.OutputQry.SQL.Text :=
      'SELECT (SELECT group_concat(name) FROM (SELECT name FROM pragma_table_info(''node'') ORDER BY cid)), ' +
      '(SELECT COUNT(*) FROM pragma_foreign_key_list(''node'')), ' +
      '(SELECT COUNT(*) FROM pragma_foreign_key_list(''node'') WHERE "table" = ''node'' ' +
      'AND "from" = ''parent_id'' AND "to" = ''id'' ' +
      'AND on_update = ''CASCADE'' AND on_delete = ''SET NULL'')';
    DMDB.OutputQry.Open;
    try
      Check(DMDB.OutputQry.Fields[0].AsString = 'id,parent_id,code,parent_code',
        'Export changed node columns');
      Check((DMDB.OutputQry.Fields[1].AsInteger = 1) and
        (DMDB.OutputQry.Fields[2].AsInteger = 1), 'Wrong exported self-reference or actions');
    finally
      DMDB.OutputQry.Close;
    end;
    DMDB.SQLConn.ExecuteDirect('DROP TABLE node');
  finally
    ParentForm.Free;
  end;
end;

procedure TestCompositeSelfReference;
var
  ParentForm: TForm;
  Model: TEERModel;
  Table: TEERTable;
begin
  WriteLn('Testing complete, overlapping and partial self-references');
  DMDB.SQLConn.ExecuteDirect('CREATE TABLE node(id INTEGER UNIQUE, scope INTEGER, ' +
    'parent_scope INTEGER, parent_id INTEGER, PRIMARY KEY(scope,id), ' +
    'FOREIGN KEY(parent_scope,parent_id) REFERENCES node, ' +
    'FOREIGN KEY(scope,parent_id) REFERENCES node(scope,id), ' +
    'FOREIGN KEY(parent_id) REFERENCES node(id))');
  ParentForm := TForm.Create(nil);
  try
    Model := ImportTables(ParentForm, 'node');
    Table := TEERTable(Model.GetEERObjectByName(EERTable, 'node'));
    Check((Table <> nil) and (Table.Columns.Count = 4) and (Table.RelEnd.Count = 1),
      'Expected one safe composite self-reference and no extra columns');
    Check(TEERRel(Table.RelEnd[0]).FKFields.CommaText = 'scope=parent_scope,id=parent_id',
      'Wrong composite self-reference');
    DMDB.SQLConn.ExecuteDirect('DROP TABLE node');
  finally
    ParentForm.Free;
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

procedure CheckInsertRow(const TableName, Condition: string);
var
  SelectSQL, ClientInserts, QueryInserts: string;

  procedure Replay(const Source, Inserts: string);
  begin
    WriteLn('Testing ', Source, ' for ', TableName);
    DMDB.SQLConn.ExecuteDirect('DELETE FROM ' + TableName);
    ExecuteScript(Inserts);
    DMDB.OutputQry.SQL.Text := 'SELECT COUNT(*) FROM ' + TableName + ' WHERE ' + Condition;
    DMDB.OutputQry.Open;
    try
      Check(DMDB.OutputQry.Fields[0].AsInteger = 1,
        Source + ' changed values in ' + TableName + LineEnding + Inserts);
    finally
      DMDB.OutputQry.Close;
    end;
  end;

begin
  SelectSQL := 'SELECT * FROM ' + TableName;
  DMDB.OutputQry.SQL.Text := SelectSQL;
  DMDB.OutputQry.Open;
  try
    QueryInserts := DMDB.GetRecordsAsInsertsTSQLQuery(SelectSQL, DMDB.OutputQry);
  finally
    DMDB.OutputQry.Close;
  end;
  DMDB.OutputClientDataSet.Open;
  try
    ClientInserts := DMDB.GetRecordsAsInserts(SelectSQL, DMDB.OutputClientDataSet);
  finally
    DMDB.OutputClientDataSet.Close;
  end;
  Replay('GetRecordsAsInserts', ClientInserts);
  Replay('GetRecordsAsInsertsTSQLQuery', QueryInserts);
end;

procedure TestMultilineInserts;
const
  Note = 'O''Brien' + LineEnding + LineEnding + '  ' + LineEnding +
    '-- still text' + LineEnding + '// also text;' + LineEnding +
    'INSERT INTO notes VALUES (9, NULL);' + LineEnding + 'end';
begin
  DMDB.SQLConn.ExecuteDirect('CREATE TABLE notes(id INTEGER PRIMARY KEY, note TEXT)');
  DMDB.SQLConn.ExecuteDirect('INSERT INTO notes VALUES (1, ' + QuotedStr(Note) +
    '), (2, ''next'')');
  CheckInsertRow('notes', 'id = 1 AND note = ' + QuotedStr(Note) +
    ' AND EXISTS (SELECT 1 FROM notes WHERE id = 2 AND note = ''next'')' +
    ' AND (SELECT COUNT(*) FROM notes) = 2');
  DMDB.SQLConn.ExecuteDirect('DROP TABLE notes');
end;

procedure TestMultilineSQLiteDDL;
const
  StoredNote = 'O''Brien  ' + LineEnding + LineEnding + LineEnding +
    '  ' + LineEnding + '-- still text';
  DefaultNote = 'default  ' + LineEnding + LineEnding + LineEnding + 'end';
var
  ParentForm: TForm;
  Model: TEERModel;
  Table: TEERTable;
  DDL: string;
begin
  WriteLn('Testing multiline standard inserts and defaults in SQLite DDL');
  DMDB.SQLConn.ExecuteDirect('CREATE TABLE notes(id INTEGER PRIMARY KEY, ' +
    'note TEXT DEFAULT ' + QuotedStr(DefaultNote) + ')');
  DMDB.SQLConn.ExecuteDirect('INSERT INTO notes VALUES (1, ' + QuotedStr(StoredNote) + ')');
  ParentForm := TForm.Create(nil);
  try
    Model := ImportTables(ParentForm, 'notes', True);
    Table := TEERTable(Model.GetEERObjectByName(EERTable, 'notes'));
    Check(Table <> nil, 'Missing notes table');
    DDL := SQLiteDDL(Table, True);
    DMDB.SQLConn.ExecuteDirect('DROP TABLE notes');
    ExecuteScript(DDL);
    DMDB.SQLConn.ExecuteDirect('INSERT INTO notes(id) VALUES (2)');
    DMDB.OutputQry.SQL.Text := 'SELECT note FROM notes ORDER BY id';
    DMDB.OutputQry.Open;
    try
      Check(DMDB.OutputQry.Fields[0].AsString = StoredNote,
        'Export changed the standard insert' + LineEnding + DDL);
      DMDB.OutputQry.Next;
      Check(DMDB.OutputQry.Fields[0].AsString = DefaultNote,
        'Export changed the multiline default' + LineEnding + DDL);
    finally
      DMDB.OutputQry.Close;
    end;
    Check(Pos(');'#13#10#13#10'INSERT INTO ', DDL) > 0,
      'Expected one blank line between CREATE TABLE and INSERT');
    DMDB.SQLConn.ExecuteDirect('DROP TABLE notes');
  finally
    ParentForm.Free;
  end;
end;

procedure TestMySQLScriptBoundaries;
var
  SQL: string;
begin
  // The line-based splitter can be tested without connecting to a server.
  DMDB.SQLConn.DriverName := 'MYSQL';
  SQL := 'SELECT ''O\''Brien'';' + LineEnding + 'SELECT "a\"b";' + LineEnding +
    'SELECT ''path\\'';' + LineEnding + '# isn''t SQL' + LineEnding + 'SELECT 1;';
  Check(DMDB.GetFirstSQLCmdFromScript(SQL) = 'SELECT ''O\''Brien''',
    'MySQL escaped apostrophe merged commands');
  Check(DMDB.GetFirstSQLCmdFromScript(SQL) = 'SELECT "a\"b"',
    'MySQL escaped double quote merged commands');
  Check(DMDB.GetFirstSQLCmdFromScript(SQL) = 'SELECT ''path\\''',
    'MySQL escaped backslash merged commands');
  Check(DMDB.GetFirstSQLCmdFromScript(SQL) = 'SELECT 1', 'Missing last MySQL command');
end;

procedure TestScriptBoundaries;
begin
  DMDB.SQLConn.ExecuteDirect('CREATE TABLE "O''Brien"(id INTEGER PRIMARY KEY)');
  ExecuteScript('INSERT INTO "O''Brien" VALUES (1);' + LineEnding +
    'INSERT INTO "O''Brien" VALUES (2);' + LineEnding +
    '-- header' + LineEnding +
    'INSERT INTO "O''Brien" -- don''t count quotes in comments' + LineEnding +
    'VALUES (3)' + LineEnding + LineEnding +
    '// comment' + LineEnding + 'INSERT INTO "O''Brien" /* it''s SQL */ VALUES (4);' +
    LineEnding + 'INSERT INTO "O''Brien" VALUES (5);');
  DMDB.OutputQry.SQL.Text := 'SELECT COUNT(*) FROM "O''Brien"';
  DMDB.OutputQry.Open;
  try
    Check(DMDB.OutputQry.Fields[0].AsInteger = 5, 'Lost a command after a quoted name');
  finally
    DMDB.OutputQry.Close;
  end;
  DMDB.SQLConn.ExecuteDirect('DROP TABLE "O''Brien"');
end;

procedure TestSQLiteScriptCommands;
var
  Errors: TStringList;
  SameLine, AfterComment: Integer;
  SQL: string;

  procedure CheckNotes(const Expected: string);
  begin
    DMDB.OutputQry.SQL.Text :=
      'SELECT group_concat(note) FROM (SELECT note FROM notes ORDER BY rowid)';
    DMDB.OutputQry.Open;
    try
      Check(DMDB.OutputQry.Fields[0].AsString = Expected,
        'Expected "' + Expected + '", got "' + DMDB.OutputQry.Fields[0].AsString + '"');
    finally
      DMDB.OutputQry.Close;
    end;
  end;

begin
  WriteLn('Testing SQLite script commands');
  DMDB.SQLConn.ExecuteDirect('CREATE TABLE notes(note TEXT)');
  Errors := TStringList.Create;
  try
    SameLine := DMDB.ExecuteSQLCmdScript(
      'INSERT INTO notes VALUES (''a;b''); INSERT INTO notes VALUES (''c'');', Errors);
    AfterComment := DMDB.ExecuteSQLCmdScript(
      'INSERT INTO notes VALUES (''d''); -- comment' + LineEnding +
      'INSERT INTO notes VALUES (''e'');', Errors);
    Check(Errors.Count = 0, Errors.Text);
    Check((SameLine = 2) and (AfterComment = 2),
      Format('Rows affected on one line: %d, with inline comment: %d', [SameLine, AfterComment]));
    CheckNotes('a;b,c,d,e');

    ExecuteScript('/* ; */ INSERT INTO notes VALUES (''f''); ; -- trailing ;' +
      LineEnding + '/* comment; */' + LineEnding + '// last line');
    ExecuteScript('-- no commands;');
    CheckNotes('a;b,c,d,e,f');

    SQL := 'SELECT ''one;two''; INSERT INTO notes VALUES (''ignored'');';
    Check(DMDB.GetFirstSQLCmdFromScript(SQL) = 'SELECT ''one;two''', 'Expected first SELECT only');
    Check(Trim(SQL) = 'INSERT INTO notes VALUES (''ignored'');', 'Missing script remainder');
    SQL := 'SELECT ''path\''; SELECT 1;';
    Check(DMDB.GetFirstSQLCmdFromScript(SQL) = 'SELECT ''path\''',
      'SQLite treated a backslash as an escape');
    SQL := 'SELECT 1; -- end' + LineEnding + '/* ; */;';
    Check((DMDB.GetFirstSQLCmdFromScript(SQL) = 'SELECT 1') and (SQL = ''),
      'Comments or empty statements left in script');

    Check(DMDB.ExecuteSQLCmdScript('INSERT INTO missing VALUES (1); ' +
      'INSERT INTO notes VALUES (''g'');', Errors) = 1, 'Expected one successful command');
    Check((Errors.Count = 1) and (Pos('INSERT INTO missing', Errors[0]) > 0) and
      (Pos('INSERT INTO notes', Errors[0]) = 0), 'Wrong script error: ' + Errors.Text);
    CheckNotes('a;b,c,d,e,f,g');
  finally
    Errors.Free;
  end;

  DMDB.SQLConn.ExecuteDirect('CREATE TABLE events(id INTEGER)');
  ExecuteScript('CREATE TEMP' + LineEnding + LineEnding +
    '-- header'#13'TRIGGER log_event AFTER INSERT ON events BEGIN' + LineEnding +
    'INSERT INTO notes VALUES (''first'');' + LineEnding + LineEnding +
    'INSERT INTO notes VALUES (''second''); END; INSERT INTO notes VALUES (''ready'');');
  CheckNotes('a;b,c,d,e,f,g,ready');
  DMDB.SQLConn.ExecuteDirect('INSERT INTO events VALUES (1)');
  CheckNotes('a;b,c,d,e,f,g,ready,first,second');
  DMDB.SQLConn.ExecuteDirect('DROP TABLE events');
  DMDB.SQLConn.ExecuteDirect('DROP TABLE notes');
end;

procedure TestInsertBooleans;
begin
  DMDB.SQLConn.ExecuteDirect('CREATE TABLE flags(enabled BOOLEAN, disabled BOOLEAN, missing BOOLEAN)');
  DMDB.SQLConn.ExecuteDirect('INSERT INTO flags VALUES (1, 0, NULL)');
  CheckInsertRow('flags',
    'enabled = 1 AND typeof(enabled) = ''integer'' AND ' +
    'disabled = 0 AND typeof(disabled) = ''integer'' AND ' +
    'missing IS NULL AND typeof(missing) = ''null''');
  DMDB.SQLConn.ExecuteDirect('DROP TABLE flags');
end;

procedure TestInsertNumbers;
var
  SavedSeparator, Separator: Char;
begin
  DMDB.SQLConn.ExecuteDirect('CREATE TABLE nums(measure REAL, amount DECIMAL(10,2), ' +
    'price CURRENCY, rate DECIMAL(16,8), precise REAL, label TEXT)');
  DMDB.SQLConn.ExecuteDirect('INSERT INTO nums VALUES ' +
    '(12.75, 45.63, -0.5, 0.12345678, 1.2345678901234567, ''12,75'')');
  SavedSeparator := DefaultFormatSettings.DecimalSeparator;
  try
    for Separator in ['.', ','] do
    begin
      WriteLn('Testing numeric INSERTs with decimal separator ', Separator);
      DefaultFormatSettings.DecimalSeparator := Separator;
      CheckInsertRow('nums',
        'measure = 12.75 AND typeof(measure) = ''real'' AND ' +
        'amount = 45.63 AND typeof(amount) = ''real'' AND ' +
        'price = -0.5 AND typeof(price) = ''real'' AND ' +
        'rate = 0.12345678 AND typeof(rate) = ''real'' AND ' +
        'precise = 1.2345678901234567 AND typeof(precise) = ''real'' AND ' +
        'label = ''12,75'' AND typeof(label) = ''text''');
    end;
  finally
    DefaultFormatSettings.DecimalSeparator := SavedSeparator;
  end;
  DMDB.SQLConn.ExecuteDirect('DROP TABLE nums');
end;

procedure TestInsertDateTimes;
var
  SavedSettings: TFormatSettings;
begin
  DMDB.SQLConn.ExecuteDirect('CREATE TABLE moments(at_time DATETIME PRIMARY KEY, ' +
    'tm TIME, stamp TIMESTAMP, day DATE)');
  // Truncating the fractional key would cause a duplicate on replay.
  DMDB.SQLConn.ExecuteDirect('INSERT INTO moments VALUES ' +
    '(''2025-01-02 03:04:05'', ''06:07:08'', ''2025-01-02 09:10:11'', NULL), ' +
    '(''2025-01-02 03:04:05.007'', ''06:07:08.123'', ''2025-01-02 09:10:11.456'', ''2025-01-02'')');
  SavedSettings := DefaultFormatSettings;
  try
    DefaultFormatSettings.DecimalSeparator := ',';
    DefaultFormatSettings.TimeSeparator := '.';
    CheckInsertRow('moments',
      'at_time = ''2025-01-02 03:04:05.007'' AND tm = ''06:07:08.123'' AND ' +
      'stamp = ''2025-01-02 09:10:11.456'' AND day = ''2025-01-02'' AND ' +
      'EXISTS (SELECT 1 FROM moments WHERE at_time = ''2025-01-02 03:04:05'' AND ' +
      'tm = ''06:07:08'' AND stamp = ''2025-01-02 09:10:11'' AND day IS NULL)');
  finally
    DefaultFormatSettings := SavedSettings;
  end;
  DMDB.SQLConn.ExecuteDirect('DROP TABLE moments');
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
    DMMain.LoadLanguageFromIniFile;
    DMMain.LoadTranslatedMessages;
    DMEER := TDMEER.Create(Application);
    DMDB := TDMDB.Create(Application);
    TestMySQLScriptBoundaries;
    DMDB.SQLConn.DriverName := 'SQLite';
    DMDB.SQLConn.Params.Values['Database'] := ':memory:';
    DMDB.SQLConn.Open;

    TestInsertNulls;
    TestMultilineInserts;
    TestMultilineSQLiteDDL;
    TestScriptBoundaries;
    TestSQLiteScriptCommands;
    TestInsertBooleans;
    TestInsertNumbers;
    TestInsertDateTimes;
    TestInsertTargets;
    TestTextDefaults;
    TestCompositeForeignKey('(a,b,c)', '', 'a=x,b=y,c=z', '(1,2,3)');
    TestCompositeForeignKey('(c,a,b)', '', 'c=x,a=y,b=z', '(3,1,2)');
    TestCompositeForeignKey('(c,a,b)', '(b,c,a)', 'b=x,c=y,a=z', '(2,3,1)');
    TestNonPrimaryForeignKey(False);
    TestNonPrimaryForeignKey(True);
    TestSelfReference('(id)');
    TestSelfReference('');
    TestCompositeSelfReference;

    WriteLn('SUCCESS: SQLite round trips complete');
  except
    on E: Exception do
    begin
      WriteLn('FAILED: ', E.ClassName, ': ', E.Message);
      ExitCode := 1;
    end;
  end;
end.
