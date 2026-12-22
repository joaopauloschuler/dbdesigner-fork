unit FindInModel;

{$I DBDesigner4.inc}

interface

uses
  Classes, Controls, Forms, StdCtrls, EERModel;

type
  TFindInModelForm = class(TForm)
    SearchLabel: TLabel;
    SearchEdit: TEdit;
    Results: TListBox;
    MatchCount: TLabel;
    ShowButton: TButton;
    CancelButton: TButton;
    procedure SearchEditChange(Sender: TObject);
    procedure FormKeyDown(Sender: TObject; var Key: Word; Shift: TShiftState);
    procedure ResultsDblClick(Sender: TObject);
  private
    Tables, Relations: TList;
  public
    function Execute(Model: TEERModel): TEERObj;
  end;

implementation

uses
  SysUtils, LazUTF8, LCLType, MainDM;

{$R *.lfm}

function TFindInModelForm.Execute(Model: TEERModel): TEERObj;
begin
  Result:=nil;
  DMMain.InitForm(Self);
  Tables:=TList.Create;
  Relations:=TList.Create;
  try
    Model.GetEERObjectList([EERTable], Tables);
    Model.GetEERObjectList([EERRelation], Relations);
    Model.SortEERObjectListByObjName(Tables);
    Model.SortEERObjectListByObjName(Relations);
    SearchEditChange(nil);
    if (ShowModal=mrOK) and (Results.ItemIndex>=0) then
      Result:=TEERObj(Results.Items.Objects[Results.ItemIndex]);
  finally
    Relations.Free;
    Tables.Free;
  end;
end;

procedure TFindInModelForm.SearchEditChange(Sender: TObject);
var
  Query, Description: string;
  Table: TEERTable;
  Relation: TEERRel;
  I, J: Integer;

  procedure AddMatch(const Kind, QualifiedName: string; Target: TEERObj);
  begin
    if (Query='') or (Pos(Query, UTF8LowerCase(QualifiedName))>0) then
      Results.Items.AddObject(Kind+'    '+QualifiedName, Target);
  end;

begin
  Query:=UTF8LowerCase(Trim(SearchEdit.Text));
  Results.Items.BeginUpdate;
  try
    Results.Clear;
    for I:=0 to Tables.Count-1 do
      AddMatch('Table', TEERTable(Tables[I]).ObjName, TEERTable(Tables[I]));

    for I:=0 to Tables.Count-1 do
    begin
      Table:=TEERTable(Tables[I]);
      for J:=0 to Table.Columns.Count-1 do
        AddMatch('Column', Table.ObjName+'.'+TEERColumn(Table.Columns[J]).ColName, Table);
    end;

    for I:=0 to Relations.Count-1 do
    begin
      Relation:=TEERRel(Relations[I]);
      Description:=Relation.ObjName+' ('+Relation.SrcTbl.ObjName+' -> '+Relation.DestTbl.ObjName+')';
      if Relation.Invisible then
        Description:=Description+' [hidden]';
      AddMatch('Relationship', Description, Relation);
    end;
  finally
    Results.Items.EndUpdate;
  end;

  ShowButton.Enabled:=Results.Count>0;
  if ShowButton.Enabled then
  begin
    Results.ItemIndex:=0;
    MatchCount.Caption:='Matches: '+IntToStr(Results.Count);
  end
  else
    MatchCount.Caption:='No matches';
end;

procedure TFindInModelForm.FormKeyDown(Sender: TObject; var Key: Word;
  Shift: TShiftState);
begin
  if (Key=Ord('F')) and (Shift=[ssCtrl]) then
  begin
    SearchEdit.SetFocus;
    SearchEdit.SelectAll;
  end
  else if Shift<>[] then Exit
  else if Key=VK_ESCAPE then
    ModalResult:=mrCancel
  else if (Key=VK_RETURN) and (ActiveControl=Results) then
    ResultsDblClick(Results)
  else if (ActiveControl=SearchEdit) and (Key in [VK_UP, VK_DOWN]) then
  begin
    if (Key=VK_UP) and (Results.ItemIndex>0) then
      Results.ItemIndex:=Results.ItemIndex-1;
    if (Key=VK_DOWN) and (Results.ItemIndex<Results.Count-1) then
      Results.ItemIndex:=Results.ItemIndex+1;
    Results.MakeCurrentVisible;
  end
  else Exit;
  Key:=0;
end;

procedure TFindInModelForm.ResultsDblClick(Sender: TObject);
begin
  if Results.ItemIndex>=0 then ModalResult:=mrOK;
end;

end.
