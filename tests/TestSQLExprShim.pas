program TestSQLExprShim;

{$mode delphi}
{$H+}

uses
  {$IFDEF UNIX}cthreads,{$ENDIF}
  Classes, SysUtils, DB, SQLDB, SQLite3Conn,
  SqlExpr,  // Our shim!
  DBClient, Provider;  // TClientDataSet / TDataSetProvider shims

var
  Conn: SqlExpr.TSQLConnection;  // Our shim TSQLConnection
  DS: SqlExpr.TSQLDataSet;       // Our shim TSQLDataSet
  DBPath: string;
  Owner: TComponent;
  Prov: TDataSetProvider;
  CDS: TClientDataSet;
  Failed: Boolean;
  Writer: SqlExpr.TSQLConnection;

// A second connection (stands in for an external "sqlite3 db INSERT ...")
// must be able to write while the first connection is connected but idle;
// SQLDB otherwise keeps the read transaction and its SHARED lock open until
// Disconnect (sqlite-bug-catalog #13).
procedure CheckExternalWrite(const Stage: string; ExpectRows: Integer);
begin
  try
    Writer.ExecuteDirect('INSERT INTO customers VALUES (' + IntToStr(ExpectRows) +
      ', ''Ext'', ''ext@example.com'')');
  except
    on E: Exception do
    begin
      WriteLn('FAIL: external write blocked ', Stage, ': ', E.Message);
      Halt(1);
    end;
  end;
  DS.SQL.Text := 'SELECT COUNT(*) AS n FROM customers';
  DS.Open;
  if DS.Fields[0].AsInteger <> ExpectRows then
  begin
    WriteLn('FAIL: ', Stage, ': expected ', ExpectRows, ' rows, got ', DS.Fields[0].AsInteger);
    Halt(1);
  end;
  DS.Close;
  WriteLn('  external write ok ', Stage, ' (', ExpectRows, ' rows)');
end;

procedure CheckRowIdentity;

  procedure CheckValues(const Expected: string);
  begin
    DS.SQL.Text := 'SELECT group_concat(val) FROM (SELECT val FROM pairs ORDER BY rowid)';
    DS.Open;
    if DS.Fields[0].AsString <> Expected then
    begin
      WriteLn('FAIL: expected "', Expected, '", got "', DS.Fields[0].AsString, '"');
      Halt(1);
    end;
    DS.Close;
  end;

  procedure CheckRejected(const Columns, Reason: string; DeleteRow: Boolean);
  var
    Rejected: Boolean;
  begin
    DS.SQL.Text := 'SELECT ' + Columns + ' FROM pairs ORDER BY rowid';
    CDS.Open;
    if DeleteRow then
      CDS.Delete
    else
    begin
      CDS.Edit;
      CDS.FieldByName('val').AsString := 'changed';
      CDS.Post;
    end;
    Rejected := False;
    try
      CDS.ApplyUpdates(0);
    except
      on E: EDatabaseError do
      begin
        Rejected := Pos(Reason, LowerCase(E.Message)) > 0;
        WriteLn('  rejected change: ', E.Message);
      end;
    end;
    CDS.Close;
    CheckValues('one,two');
    if not Rejected then
    begin
      WriteLn('FAIL: expected error for ', Reason);
      Halt(1);
    end;
  end;

begin
  WriteLn('Testing client dataset updates by original primary key:');
  CDS.ReadOnly := False;
  Conn.ExecuteDirect('INSERT INTO pairs VALUES (3,1,''one''),(3,2,''two'')');
  CheckRejected('a,val', 'primary key', False);
  CheckRejected('a,val', 'primary key', True);

  // Changing a key must locate the original row, even with the key fields out of order.
  DS.SQL.Text := 'SELECT b,val,a FROM pairs ORDER BY b';
  CDS.Open;
  CDS.Edit;
  CDS.FieldByName('b').AsInteger := 4;
  CDS.FieldByName('val').AsString := 'changed';
  CDS.Post;
  CDS.ApplyUpdates(0);
  CDS.Close;
  CheckValues('changed,two');
  DS.SQL.Text := 'SELECT * FROM pairs WHERE b=4';
  CDS.Open;
  CDS.Delete;
  CDS.ApplyUpdates(0);
  CDS.Close;
  CheckValues('two');

  // SQLite allows multiple rows with the same NULL-bearing composite key.
  Conn.ExecuteDirect('DELETE FROM pairs');
  Conn.ExecuteDirect('INSERT INTO pairs VALUES (3,NULL,''one''),(3,NULL,''two'')');
  CheckRejected('*', 'null', False);
  CheckRejected('*', 'null', True);

  // INSERT needs no original key, including when the SELECT omits it.
  DS.SQL.Text := 'SELECT val FROM pairs';
  CDS.Open;
  CDS.Append;
  CDS.FieldByName('val').AsString := 'three';
  CDS.Post;
  CDS.ApplyUpdates(0);
  CDS.Close;
  CheckValues('one,two,three');

  DS.SQL.Text := 'SELECT id,name FROM customers ORDER BY id';
  CDS.Open;
  CDS.Next;
  CDS.Edit;
  CDS.FieldByName('name').AsString := 'Updated';
  CDS.Post;
  CDS.ApplyUpdates(0);
  CDS.Close;
  DS.SQL.Text := 'SELECT id FROM customers WHERE name=''Updated''';
  DS.Open;
  if (DS.RecordCount <> 1) or (DS.FieldByName('id').AsInteger <> 2) then
  begin
    WriteLn('FAIL: update by single-column primary key did not persist');
    Halt(1);
  end;
  DS.Close;
  CDS.ReadOnly := True;
end;

begin
  WriteLn('=== SQLExpr Shim Test (Delphi-compatible API → SQLDB) ===');
  WriteLn;

  DBPath := '/tmp/dbdesigner_shim_test.db';

  // Remove old test DB
  if FileExists(DBPath) then
    DeleteFile(DBPath);

  Conn := SqlExpr.TSQLConnection.Create(nil);
  DS := SqlExpr.TSQLDataSet.Create(nil);
  Writer := SqlExpr.TSQLConnection.Create(nil);
  try
    Writer.DriverName := 'SQLite';
    Writer.Params.Values['Database'] := DBPath;
    // Configure using Delphi-style DriverName + Params
    Conn.DriverName := 'SQLite';
    Conn.Params.Values['Database'] := DBPath;

    // Link the dataset BEFORE the connection is opened, exactly as the
    // .lfm streaming of DBDM.lfm (Database = SQLConn) does. SQLDB copies the
    // connection's transaction into the dataset at this moment, so the
    // connection must already own one (sqlite-bug-catalog #2).
    DS.SQLConnection := Conn;
    if DS.Transaction = nil then
    begin
      WriteLn('FAIL: dataset linked before Open has no transaction');
      Halt(1);
    end;

    // Open connection (shim maps DriverName→ConnectorType)
    Conn.Open;
    WriteLn('Connected via shim DriverName="SQLite" → ConnectorType="', Conn.ConnectorType, '"');
    WriteLn('Database: ', Conn.DatabaseName);

    // Create a table via ExecuteDirect
    Conn.ExecuteDirect('CREATE TABLE customers (id INTEGER PRIMARY KEY, name TEXT, email TEXT)');
    Conn.ExecuteDirect('CREATE TABLE pairs (a INTEGER, b INTEGER, val VARCHAR(12), PRIMARY KEY (a,b))');
    WriteLn('Created customers table');

    // Insert data
    Conn.ExecuteDirect('INSERT INTO customers VALUES (1, ''Alice'', ''alice@example.com'')');
    Conn.ExecuteDirect('INSERT INTO customers VALUES (2, ''Bob'', ''bob@example.com'')');
    Conn.ExecuteDirect('INSERT INTO customers VALUES (3, ''Charlie'', ''charlie@example.com'')');
    WriteLn('Inserted 3 rows');

    // Query using our TSQLDataSet shim (linked above)
    DS.SQL.Text := 'SELECT * FROM customers ORDER BY id';
    DS.Open;

    WriteLn;
    WriteLn('Query results via TSQLDataSet shim:');
    while not DS.EOF do
    begin
      WriteLn('  id=', DS.FieldByName('id').AsInteger,
              ' name=', DS.FieldByName('name').AsString,
              ' email=', DS.FieldByName('email').AsString);
      DS.Next;
    end;
    DS.Close;

    WriteLn;
    WriteLn('Testing that an idle connection does not lock the file:');
    Writer.Open;
    CheckExternalWrite('after a closed SELECT', 4);

    // Test SetSchemaInfo (table listing)
    WriteLn;
    WriteLn('Testing SetSchemaInfo(stTables):');
    DS.SetSchemaInfo(1 {stTables}, '', '');  // stTables = 1
    DS.Open;
    while not DS.EOF do
    begin
      // Column 3 is TABLE_NAME in our schema layout
      WriteLn('  Table: ', DS.Fields[3].AsString);
      DS.Next;
    end;
    DS.Close;

    // TClientDataSet fed by a TDataSetProvider, wired by name exactly like
    // EditorQuery.lfm (OutputQry -> OutputDataSetProvider -> OutputClientDataSet,
    // sqlite-bug-catalog #5): the client dataset must copy the rows and an
    // invalid statement must raise the SQL error, not the TBufDataset one.
    WriteLn;
    WriteLn('Testing TClientDataSet via ProviderName:');
    Owner := TComponent.Create(nil);
    try
      Prov := TDataSetProvider.Create(Owner);
      Prov.Name := 'OutputDataSetProvider';
      Prov.DataSet := DS;
      CDS := TClientDataSet.Create(Owner);
      CDS.Name := 'OutputClientDataSet';
      CDS.ProviderName := 'OutputDataSetProvider';
      CDS.ReadOnly := True;

      DS.SQL.Text := 'SELECT * FROM customers ORDER BY id';
      CDS.Open;
      if (CDS.RecordCount <> 4) or (CDS.FieldByName('name').AsString <> 'Alice') then
      begin
        WriteLn('FAIL: client dataset has ', CDS.RecordCount, ' rows, first name "',
          CDS.FieldByName('name').AsString, '" (expected 4 / Alice)');
        Halt(1);
      end;
      WriteLn('  ', CDS.RecordCount, ' rows copied, first row: ', CDS.FieldByName('name').AsString);
      // The provider closed the source query after the fetch (Delphi
      // semantics), so the file must be writable while the client dataset
      // stays open - Query mode leaves it open after Execute.
      if DS.Active then
      begin
        WriteLn('FAIL: source query still open after the client dataset fetch');
        Halt(1);
      end;
      CheckExternalWrite('while the client dataset is open', 5);
      CDS.Close;
      DS.Close;

      CheckRowIdentity;

      DS.SQL.Text := 'SELECT * FROM nosuch';
      Failed := False;
      try
        CDS.Open;
      except
        on E: Exception do
        begin
          Failed := Pos('nosuch', E.Message) > 0;
          WriteLn('  invalid statement raised: ', E.Message);
        end;
      end;
      if not Failed then
      begin
        WriteLn('FAIL: invalid statement did not raise the SQL error');
        Halt(1);
      end;
    finally
      Owner.Free;
    end;

    // Query mode "Execute SQL" runs DML through TSQLDataSet.ExecSQL; the
    // statement must be committed (dbExpress auto-commit) so that another
    // connection sees it while the first is still connected, and it must
    // survive Close (which rolls back the open transaction) - db-ui #7.
    WriteLn;
    WriteLn('Testing DML commit after TSQLDataSet.ExecSQL:');
    DS.SQL.Text := 'INSERT INTO customers VALUES (99, ''Query'', ''q@example.com'')';
    if DS.ExecSQL(True) <> 1 then
    begin
      WriteLn('FAIL: ExecSQL did not report 1 row affected');
      Halt(1);
    end;
    DS.SQL.Text := 'SELECT COUNT(*) AS n FROM customers WHERE id=99';
    DS.Open;
    if DS.Fields[0].AsInteger <> 1 then
    begin
      WriteLn('FAIL: inserted row not visible on own connection');
      Halt(1);
    end;
    DS.Close;
    // A second connection only sees the row once it is committed.
    Prov := nil;
    Owner := TComponent.Create(nil);
    try
      with SqlExpr.TSQLDataSet.Create(Owner) do
      begin
        SQLConnection := Writer;
        SQL.Text := 'SELECT COUNT(*) AS n FROM customers WHERE id=99';
        Open;
        if Fields[0].AsInteger <> 1 then
        begin
          WriteLn('FAIL: ExecSQL INSERT not committed: second connection sees ',
            Fields[0].AsInteger, ' rows with id=99');
          Halt(1);
        end;
        Close;
      end;
    finally
      Owner.Free;
    end;
    WriteLn('  INSERT via ExecSQL visible on a second connection');
    CheckExternalWrite('after ExecSQL', 7);
    DS.SQL.Text := 'DELETE FROM customers WHERE id=99';
    DS.ExecSQL(True);
    Conn.Close;
    Conn.Open;
    DS.SQL.Text := 'SELECT COUNT(*) AS n FROM customers WHERE id=99';
    DS.Open;
    if DS.Fields[0].AsInteger <> 0 then
    begin
      WriteLn('FAIL: ExecSQL DELETE rolled back by Close');
      Halt(1);
    end;
    DS.Close;
    WriteLn('  DELETE via ExecSQL survived Close/Open');

    Writer.Close;
    Conn.Close;
    WriteLn;
    WriteLn('SUCCESS: SQLExpr shim works correctly with SQLite!');
  finally
    DS.Free;
    Conn.Free;
    Writer.Free;
    // Cleanup
    if FileExists(DBPath) then
      DeleteFile(DBPath);
  end;
end.
