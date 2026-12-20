
unit DBClient;
{$mode delphi}
interface
uses Classes, DB, BufDataset, SysUtils, Variants;

type
  TCustomClientDataSet = class(TBufDataset)
  private
    FProviderName: string;
    FSourceDataSet: TDataSet;
    FSourceConnection: TDatabase;
    FSourceSession: IInterface;
    FCopyingProviderRows: Boolean;
    FHasAppliedRows: Boolean;
    FTableName: string;
    FPrimaryKeyFields: string;
    FSourceSQL: string;
    procedure SetProviderName(const Value: string);
    function FindProviderDataSet: TDataSet;
    procedure CopyProviderFlags;
    procedure CheckSourceConnection;
  protected
    procedure CreateFields; override;
    procedure DoBeforePost; override;
    procedure InternalClose; override;
    // Delphi's TDataSetProvider resolved the change log of the client dataset
    // into UPDATE/INSERT/DELETE statements on the provider's connection;
    // TBufDataset itself only raises "ApplyRecUpdate not supported"
    // (model-edit-bug-catalog #43). Done here with the table name and the
    // primary key that the source TSQLQuery worked out on Open.
    procedure ApplyRecUpdate(UpdateKind: DB.TUpdateKind); override;
  public
    procedure Open; reintroduce;
    procedure ApplyUpdates(MaxErrors: Integer); overload; override;
    property ProviderName: string read FProviderName write SetProviderName;
    property SourceTableName: string read FTableName;
  end;

  TClientDataSet = class(TCustomClientDataSet)
  published
    property ProviderName;
    property ReadOnly;
  end;

function FormatSQLDateTime(AType: TFieldType; const AValue: TDateTime): string;

implementation

uses Provider, FPSQLScanner, SqlExpr, SQLDB, SQLite3Dyn, StrUtils, DateUtils;

type
  // Access to the protected TableName of the source query.
  TSQLQueryAccess = class(TCustomSQLQuery);

function FormatSQLDateTime(AType: TFieldType; const AValue: TDateTime): string;
var
  Mask: string;
begin
  case AType of
    ftDate: Exit(FormatDateTime('yyyy"-"mm"-"dd', AValue));
    ftTime: Mask := 'hh":"nn":"ss';
    ftDateTime, ftTimeStamp: Mask := 'yyyy"-"mm"-"dd" "hh":"nn":"ss';
  else
    raise EDatabaseError.Create('Expected a date or time field.');
  end;
  // SQLite compares ISO text keys literally. Dropping milliseconds may
  // match a different row, and appending .000 would miss whole seconds.
  if MilliSecondOf(AValue) <> 0 then
    Mask := Mask + '"."zzz';
  Result := FormatDateTime(Mask, AValue);
end;

{ TCustomClientDataSet }

// SQLDB assigns pfInKey by result name, so even "2 AS id" can appear to be
// a primary key. Only trust a simple SELECT list of source columns or '*'.
// Let SQLDB handle the table and filters as usual.
function HasDirectProjection(const SQL: string; Fields: TFields): Boolean;
var
  Input: TStringStream;
  Scanner: TSQLScanner;
  Token: TSQLToken;
  Column: string;
  i: Integer;
begin
  Result := False;
  Input := TStringStream.Create(SQL);
  Scanner := TSQLScanner.Create(Input);
  try
    try
      Scanner.Options := [soBackQuoteIdentifier, soReturnComments];
      if Scanner.FetchToken <> tsqlSelect then
        Exit;
      for i := 0 to Fields.Count - 1 do
      begin
        // A table or schema qualifier can precede the column name.
        repeat
          Token := Scanner.FetchToken;
          if Token = tsqlMul then
            Exit((i = 0) and (Scanner.FetchToken = tsqlFrom));
          if Token = tsqlSquareBraceOpen then
          begin
            Scanner.FetchToken;
            Column := Scanner.CurTokenString;
            if Scanner.FetchToken <> tsqlSquareBraceClose then
              Exit;
          end
          else if Token in [tsqlIdentifier, FirstKeyword..LastKeyword] then
          begin
            Column := Scanner.CurTokenString;
            // SQLite's bare datetime expressions have no parentheses or
            // alias. The scanner strips identifier quotes from the token.
            if MatchText(Column, ['CURRENT_DATE', 'CURRENT_TIME', 'CURRENT_TIMESTAMP']) and
              not MatchStr(Copy(Scanner.CurLine, Scanner.CurColumn, 1), ['"', '`']) then
              Exit;
          end
          else
            Exit;
          Token := Scanner.FetchToken;
        until Token <> tsqlDot;
        if not SameText(Column, Fields[i].FieldName) then
          Exit;
        if Token = tsqlFrom then
          Exit(i = Fields.Count - 1);
        if Token <> tsqlComma then
          Exit;
      end;
    except
      on E: ESQLScannerError do
        Result := False;
    end;
  finally
    Scanner.Free;
    Input.Free;
  end;
end;

procedure TCustomClientDataSet.CopyProviderFlags;
var
  i: Integer;
  SrcField: TField;
  Indexes: TServerIndexDefs;
begin
  FTableName := '';
  FPrimaryKeyFields := '';
  if not (FSourceDataSet is TCustomSQLQuery) then
    Exit;
  FSourceConnection := TCustomSQLQuery(FSourceDataSet).Database;
  if FSourceConnection is SqlExpr.TSQLConnection then
    FSourceSession := SqlExpr.TSQLConnection(FSourceConnection).SessionToken;
  FTableName := TSQLQueryAccess(FSourceDataSet).TableName;
  // SQLDB marks even a partial key with pfInKey. Keep the full definition
  // with the buffered rows, since the source query may close or be reused.
  Indexes := TSQLQueryAccess(FSourceDataSet).ServerIndexDefs;
  for i := 0 to Indexes.Count - 1 do
    if ixPrimary in Indexes[i].Options then
    begin
      FPrimaryKeyFields := Indexes[i].Fields;
      Break;
    end;
  // Only edits and deletes need to inspect the original SELECT list.
  FSourceSQL := TSQLQueryAccess(FSourceDataSet).SQL.Text;
  // CopyFromDataset only copies the FieldDefs.
  for i := 0 to Fields.Count - 1 do
  begin
    SrcField := FSourceDataSet.FindField(Fields[i].FieldName);
    if SrcField <> nil then
      Fields[i].ProviderFlags := SrcField.ProviderFlags;
  end;
end;

procedure TCustomClientDataSet.InternalClose;
begin
  inherited InternalClose;
  FHasAppliedRows := False;
  FSourceConnection := nil;
  FSourceSession := nil;
end;

procedure TCustomClientDataSet.CheckSourceConnection;
begin
  // The provider query may have been reused since the fetch. Its SQL text
  // can change, but writes must still go to the original live connection.
  if (FSourceConnection <> nil) and
    ((FSourceDataSet = nil) or (FindProviderDataSet <> FSourceDataSet) or
     (TCustomSQLQuery(FSourceDataSet).Database <> FSourceConnection) or
     not FSourceConnection.Connected or
     ((FSourceConnection is SqlExpr.TSQLConnection) and
      (SqlExpr.TSQLConnection(FSourceConnection).SessionToken <> FSourceSession))) then
    raise EDatabaseError.Create('The database connection has changed or closed. ' +
      'Copy your unsaved edits before using Discard Changes to reload the data.');
end;

procedure TCustomClientDataSet.ApplyUpdates(MaxErrors: Integer);
const
  PartialSave = 'Some changes were already saved. Copy any unsaved edits before using Discard Changes to reload the data.';
begin
  // FPC 3.2.2 clears each successful row's bookmark but keeps the entire
  // change log if another row fails. Replaying a cleared bookmark can crash
  // and discard the remaining edits. Leave the buffer available for copying.
  if FHasAppliedRows then
    raise EDatabaseError.Create(PartialSave);
  // With a nonzero error allowance TBufDataset can swallow row errors.
  if (MaxErrors <> 0) and ((ChangeCount <> 0) or Modified) then
    CheckSourceConnection;
  try
    inherited ApplyUpdates(MaxErrors);
    // With MaxErrors = -1 the inherited method silently skips failed rows.
    if not ManualMergeChangeLog and (ChangeCount <> 0) then
      raise EDatabaseError.Create('One or more changes could not be saved.');
    FHasAppliedRows := False;
  except
    on E: EDatabaseError do
    begin
      if FHasAppliedRows then
        E.Message := E.Message + LineEnding + PartialSave;
      raise;
    end;
  end;
end;

procedure TCustomClientDataSet.ApplyRecUpdate(UpdateKind: DB.TUpdateKind);
const
  // Use field indexes in separate parameter names for current values and
  // original keys. A real column such as OLD_id must never alias the key id.
  ValuePrefix = 'V';
  KeyPrefix = 'K';
var
  Src: TCustomSQLQuery;
  Conn: TSQLConnection;
  Qry: TSQLQuery;
  Trans: TSQLTransaction;
  IsSQLite: Boolean;
  P: TParam;
  i: Integer;
  F: TField;
  QuotedName, SetPart, ColPart, ValPart, SQL: string;

  function KeyWhere: string;
  var
    KeyPos: Integer;
    KeyName: string;
    KeyField: TField;
    Original: Variant;
  begin
    if FPrimaryKeyFields = '' then
      raise EDatabaseError.Create('Cannot apply changes: the table ' + FTableName + ' has no known primary key.');
    if not HasDirectProjection(FSourceSQL, Fields) then
      raise EDatabaseError.Create('Cannot verify the original primary key. Select columns directly without expressions or aliases.');
    Result := '';
    KeyPos := 1;
    while KeyPos <= Length(FPrimaryKeyFields) do
    begin
      KeyName := ExtractFieldName(FPrimaryKeyFields, KeyPos);
      KeyField := FindField(KeyName);
      if (KeyField = nil) or (KeyField.FieldKind <> fkData) or not (pfInKey in KeyField.ProviderFlags) then
        raise EDatabaseError.Create('Cannot apply changes: the result must include primary key field ' + KeyName + '.');
      Original := KeyField.OldValue;
      if VarIsNull(Original) or VarIsEmpty(Original) then
        raise EDatabaseError.Create('Cannot apply changes: original primary key field ' + KeyName + ' is NULL.');
      if Result <> '' then
        Result := Result + ' and ';
      Result := Result + '(' + Conn.FieldNameQuoteChars[0] + KeyField.FieldName + Conn.FieldNameQuoteChars[1] +
        '=:' + KeyPrefix + IntToStr(KeyField.Index) + ')';
    end;
  end;

  // Date / time values go to the server as ISO text: TSQLite3Connection binds a
  // date parameter as a Julian day double (sqlite3conn.pp), which stored
  // 2453528.5 in a column the schema script created as DATE text
  // (model-edit #45); MySQL and SQLite both accept the quoted ISO literal.
  procedure AssignParam(P: TParam; AField: TField; const V: Variant);
  begin
    if VarIsNull(V) or VarIsEmpty(V) then
      P.AssignFieldValue(AField, V)
    else
      case AField.DataType of
        ftDate, ftTime, ftDateTime, ftTimeStamp:
          P.AsString := FormatSQLDateTime(AField.DataType, VarToDateTime(V));
      else
        P.AssignFieldValue(AField, V);
      end;
  end;

begin
  CheckSourceConnection;
  if not (FSourceDataSet is TCustomSQLQuery) then
    raise EDatabaseError.Create('Cannot apply changes: the result is not bound to a SQL query.');
  Src := TCustomSQLQuery(FSourceDataSet);
  if (FTableName = '') or not (Src.DataBase is TSQLConnection) then
    raise EDatabaseError.Create('Cannot apply changes: the statement is not a single-table SELECT.');
  Conn := TSQLConnection(Src.DataBase);

  SetPart := ''; ColPart := ''; ValPart := '';
  for i := 0 to Fields.Count - 1 do
  begin
    F := Fields[i];
    if F.FieldKind <> fkData then
      Continue;
    QuotedName := Conn.FieldNameQuoteChars[0] + F.FieldName + Conn.FieldNameQuoteChars[1];
    case UpdateKind of
      DB.ukModify:
        if (pfInUpdate in F.ProviderFlags) and not F.ReadOnly then
          SetPart := SetPart + QuotedName + '=:' + ValuePrefix + IntToStr(i) + ',';
      DB.ukInsert:
        if (pfInUpdate in F.ProviderFlags) and not F.ReadOnly and not F.IsNull then
        begin
          ColPart := ColPart + QuotedName + ',';
          ValPart := ValPart + ':' + ValuePrefix + IntToStr(i) + ',';
        end;
    end;
  end;

  case UpdateKind of
    DB.ukModify:
      begin
        if SetPart = '' then
          raise EDatabaseError.Create('Cannot apply changes: no updatable fields.');
        SQL := 'update ' + FTableName + ' set ' + Copy(SetPart, 1, Length(SetPart) - 1) + ' where ' + KeyWhere;
      end;
    DB.ukInsert:
      begin
        if ColPart = '' then
          raise EDatabaseError.Create('Cannot apply changes: the new record has no values.');
        SQL := 'insert into ' + FTableName + ' (' + Copy(ColPart, 1, Length(ColPart) - 1) + ') values (' +
          Copy(ValPart, 1, Length(ValPart) - 1) + ')';
      end;
    DB.ukDelete:
      SQL := 'delete from ' + FTableName + ' where ' + KeyWhere;
  end;

  Qry := TSQLQuery.Create(nil);
  try
    Qry.DataBase := Conn;
    Qry.Transaction := Src.Transaction;
    Qry.ParseSQL := False;
    Qry.SQL.Text := SQL;
    for i := 0 to Qry.Params.Count - 1 do
    begin
      P := Qry.Params[i];
      F := Fields[StrToInt(Copy(P.Name, 2, MaxInt))];
      if P.Name[1] = KeyPrefix then
        AssignParam(P, F, F.OldValue)
      else
        AssignParam(P, F, F.Value);
    end;
    IsSQLite := (Conn is TSQLConnector) and SameText(TSQLConnector(Conn).ConnectorType, 'SQLite3');
    Trans := TSQLTransaction(Qry.Transaction);
    if (Trans <> nil) and not Trans.Active then
      Trans.StartTransaction;
    try
      Qry.ExecSQL;
      // SQLite counts even unchanged matches. Zero means the original row
      // disappeared or SQLite ignored the write (e.g. ON CONFLICT IGNORE).
      if IsSQLite and (Qry.RowsAffected = 0) then
        raise EDatabaseError.Create('This change affected no rows in ' + FTableName +
          '. The original row may be missing or SQLite may have ignored the write.');
      // Match dbExpress auto-commit without closing other datasets.
      if (Trans <> nil) and Trans.Active then
        Trans.CommitRetaining;
    except
      on E: EDatabaseError do
      begin
        // A failed statement or COMMIT can leave SQLite holding a write
        // lock. Rolling back this row preserves earlier committed rows.
        if IsSQLite and (Trans <> nil) and Trans.Active and Conn.Connected then
          try
            // ON CONFLICT ROLLBACK ends SQLite's transaction itself.
            // Restore the deferred transaction SQLDB still considers active.
            if sqlite3_get_autocommit(Conn.Handle) <> 0 then
              Conn.ExecuteDirect('BEGIN', Trans)
            else
              Trans.RollbackRetaining;
          except
            on CleanupError: Exception do
              E.Message := E.Message + LineEnding + CleanupError.Message;
          end;
        raise;
      end;
    end;
    FHasAppliedRows := True;
  finally
    Qry.Free;
  end;
end;

procedure TCustomClientDataSet.SetProviderName(const Value: string);
begin
  FProviderName := Value;
  FSourceDataSet := nil; // Reset cached reference
end;

function TCustomClientDataSet.FindProviderDataSet: TDataSet;
var
  i: Integer;
  Comp: TComponent;
begin
  Result := nil;
  if (FProviderName = '') or (Owner = nil) then
    Exit;

  // Find the TDataSetProvider by name in our owner
  for i := 0 to Owner.ComponentCount - 1 do
  begin
    Comp := Owner.Components[i];
    if (Comp is TDataSetProvider) and (SameText(Comp.Name, FProviderName)) then
    begin
      Result := TDataSetProvider(Comp).DataSet;
      Exit;
    end;
  end;
end;

procedure TCustomClientDataSet.CreateFields;
var
  i: Integer;
begin
  // TBufDataset.Post renumbers a TAutoIncField on every Append, including
  // the rows fetched by CopyFromDataset. Keep the provider's IDs as ordinary
  // integers and allow NULL on a new row so INSERT leaves the key to the server.
  if FSourceDataSet <> nil then
    for i := 0 to FieldDefs.Count - 1 do
      if FieldDefs[i].DataType = ftAutoInc then
      begin
        FieldDefs[i].DataType := ftInteger;
        FieldDefs[i].Required := False;
      end;
  inherited CreateFields;
end;

procedure TCustomClientDataSet.DoBeforePost;
var
  i: Integer;
  Field: TField;
  EmptyMemo: TBufBlobField;
begin
  // CopyFromDataset writes memos through a stream. FPC treats a zero-byte
  // write as Clear, but the provider is still on this row and knows whether
  // the memo was NULL. Restore empty strings before posting the copied row.
  if FCopyingProviderRows then
    for i := 0 to Fields.Count - 1 do
    begin
      Field := Fields[i];
      if (Field.DataType = ftMemo) and Field.IsNull and
        not FSourceDataSet.FieldByName(Field.FieldName).IsNull then
      begin
        EmptyMemo := Default(TBufBlobField);
        EmptyMemo.BlobBuffer := GetNewBlobBuffer;
        SetFieldData(Field, @EmptyMemo);
      end;
    end;
  inherited DoBeforePost;
end;

procedure TCustomClientDataSet.Open;
var
  WasReadOnly, SourceWasActive: Boolean;
begin
  if Active then
    Exit;

  // If we have a provider, resolve the source dataset before opening
  FSourceDataSet := FindProviderDataSet;

  if FSourceDataSet = nil then
  begin
    inherited Open;
    Exit;
  end;

  // Open the provider's dataset; its exception (SQL error, no connection,
  // ...) must reach the caller - silently opening an empty buffer would only
  // give TBufDataset's "Missing (compatible) underlying dataset".
  SourceWasActive := FSourceDataSet.Active;
  if not SourceWasActive then
    FSourceDataSet.Open;

  // CopyFromDataset builds the FieldDefs from the source fields, calls
  // CreateDataset, opens the buffer and appends every source row (which needs
  // the buffer to be writable); afterwards the cursor sits on the last row.
  WasReadOnly := ReadOnly;
  ReadOnly := False;
  try
    FCopyingProviderRows := True;
    try
      CopyFromDataset(FSourceDataSet, True);
    finally
      FCopyingProviderRows := False;
    end;
    // The Append/Post of every copied row went into the change log; without
    // the merge each fetched row is a pending insert and ApplyUpdates would
    // INSERT the whole result again ("Duplicate entry ... for key PRIMARY").
    MergeChangeLog;
    CopyProviderFlags;
  finally
    ReadOnly := WasReadOnly;
    // Like Delphi's TDataSetProvider: a source dataset the provider opened
    // for the fetch is closed again afterwards (the rows live in this
    // buffer), so no statement/lock stays behind (sqlite-bug-catalog #13).
    if not SourceWasActive then
      FSourceDataSet.Close;
  end;
  First;
end;

initialization
  RegisterClass(TClientDataSet);

end.
