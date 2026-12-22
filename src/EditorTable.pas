unit EditorTable;

//----------------------------------------------------------------------------------------------------------------------
//
// This file is part of fabFORCE DBDesigner4.
// Copyright (C) 2002 Michael G. Zinner, www.fabFORCE.net
//
// DBDesigner4 is free software; you can redistribute it and/or modify
// it under the terms of the GNU General Public License as published by
// the Free Software Foundation; either version 2 of the License, or
// (at your option) any later version.
//
// DBDesigner4 is distributed in the hope that it will be useful,
// but WITHOUT ANY WARRANTY; without even the implied warranty of
// MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
// GNU General Public License for more details.
//
// You should have received a copy of the GNU General Public License
// along with DBDesigner4; if not, write to the Free Software
// Foundation, Inc., 59 Temple Place, Suite 330, Boston, MA  02111-1307  USA
//
//----------------------------------------------------------------------------------------------------------------------
//
// Unit EditorString.pas
// ---------------------
// Version 1.2, 21.03.2003, Mike
// Description
//   Editor for the tables
//
// Changes:
//   Version 1.2, 21.03.2003, Mike
//     Get only one GlobalID for the index in NewIndexBtnClick
//   Version 1.1, 20.03.2003, Mike
//     added popupmenu to IndexColumns to change length parameter
//     and EditIndexColumnLengthMIClick procedure
//   Version 1.0, 13.03.2003, Mike
//     initial version
//
//----------------------------------------------------------------------------------------------------------------------


{$I DBDesigner4.inc}

interface

uses
  SysUtils, Types, Classes, Graphics, Controls, Forms, Dialogs,
  StdCtrls, ImgList, ComCtrls, Grids, Qt, EERModel, ExtCtrls,
  CheckLst, Buttons, Math, Menus, LCLType, StrUtils, Clipbrd,
  EditorTableFieldDatatypeInplace, MaskEdit;

type
  TEditorTableForm = class(TForm)
    DatatypesImgList: TImageList;
    ColPopupMenu: TPopupMenu;
    DeleteColumnMI: TMenuItem;
    OptionsPnl: TPanel;
    TablePageControl: TPageControl;
    IndexSheet: TTabSheet;
    NewIndexBtn: TSpeedButton;
    DelIndexBtn: TSpeedButton;
    IndexGroupbox: TGroupBox;
    DeleteColFromIndexBtn: TSpeedButton;
    IndexTypeCBox: TComboBox;
    Label11: TLabel;
    IndexNameEd: TEdit;
    IndexColListBox: TListBox;
    IndexListBox: TListBox;
    StdInsertsSheet: TTabSheet;
    StdInsertMemo: TMemo;
    TblOptionsSheet: TTabSheet;
    Label4: TLabel;
    NextAutoIncEd: TEdit;
    Label5: TLabel;
    TblPasswordEd: TEdit;
    PackKeysCBox: TCheckBox;
    GroupBox1: TGroupBox;
    Label7: TLabel;
    AverageRowLengthEd: TEdit;
    RowChecksumCBox: TCheckBox;
    Label9: TLabel;
    MaxRowNumberEd: TEdit;
    Label8: TLabel;
    MinRowNumberEd: TEdit;
    RowFormatLU: TComboBox;
    Label14: TLabel;
    DelayKeyTblUpdatesCBox: TCheckBox;
    Label16: TLabel;
    TabSheet1: TTabSheet;
    RaidPnl: TGroupBox;
    RaidTypeLU: TComboBox;
    ChunksEd: TEdit;
    ChunkSizeEd: TEdit;
    ChunksLbl: TLabel;
    ChunksizeLbl: TLabel;
    UseRaidCBox: TCheckBox;
    Label15: TLabel;
    Label18: TLabel;
    Label6: TLabel;
    TblDataDirEd: TEdit;
    Label10: TLabel;
    TblIndexDirEd: TEdit;
    StdInsertsPopupMenu: TPopupMenu;
    PasteSQLInsertMI: TMenuItem;
    TopPnl: TPanel;
    Label1: TLabel;
    TableNameEd: TEdit;
    MidPnl: TPanel;
    MidLeftPnl: TPanel;
    Panel5: TPanel;
    ColumnGrid: TDrawGrid;
    MouseEditTmr: TTimer;
    CommentsSheet: TTabSheet;
    CommentsMemo: TMemo;
    TemporaryCBox: TCheckBox;
    IndexColumnsPopupMenu: TPopupMenu;
    EditIndexColumnLengthMI: TMenuItem;
    N1: TMenuItem;
    DeleteColumnFromIndexMI: TMenuItem;
    BottomPnl: TPanel;
    PageControlTreeView: TTreeView;
    PageControlTitlePnl: TPanel;
    PageControlTitleLbl: TLabel;
    IndexColumnsLbl: TLabel;
    IndexDragHintLbl: TLabel;
    BottomRightPnl: TPanel;
    SubmitBtn: TSpeedButton;
    ReadOnlyLbl: TLabel;
    AbortBtn: TSpeedButton;
    N2: TMenuItem;
    ClearAllSQLInsertsMI: TMenuItem;
    TopRightPnl: TPanel;
    Label3: TLabel;
    TableTypeCBox: TComboBox;
    Label17: TLabel;
    TablePrefixComboBox: TComboBox;
    nmTableCBox: TCheckBox;
    Label19: TLabel;
    OptionSplitter: TSplitter;
    PageControlTitleShape: TShape;
    N3: TMenuItem;
    AddColPrefixMI: TMenuItem;
    AddColPostfixMI: TMenuItem;
    N4: TMenuItem;
    AddColumnstoSelectedIndexMI: TMenuItem;
    MoveRowupMI: TMenuItem;
    MoveRowdownMI: TMenuItem;
    N5: TMenuItem;
    SetDatatypeMI: TMenuItem;
    N6: TMenuItem;

    procedure FormClose(Sender: TObject; var Action: TCloseAction);
    procedure ApplyChanges;

    procedure FormCreate(Sender: TObject);
    procedure ColumnGridDrawCell(Sender: TObject; ACol, ARow: Integer;
      Rect: TRect; State: TGridDrawState);
    procedure ColumnGridDragOver(Sender, Source: TObject; X, Y: Integer;
      State: TDragState; var Accept: Boolean);
    procedure ColumnGridSelectCell(Sender: TObject; ACol, ARow: Integer;
      var CanSelect: Boolean);
    procedure ColumnGridDragDrop(Sender, Source: TObject; X, Y: Integer);
    procedure ColumnGridHeaderSized(Sender: TObject; IsColumn: Boolean; Index: Integer);
    procedure ColumnGridKeyDown(Sender: TObject; var Key: Word;
      Shift: TShiftState);
    procedure ColumnGridMouseDown(Sender: TObject; Button: TMouseButton;
      Shift: TShiftState; X, Y: Integer);

    procedure SetTable(theTable: TEERTable);
    procedure TableNameEdKeyDown(Sender: TObject; var Key: Word;
      Shift: TShiftState);
    procedure TableNameEdExit(Sender: TObject);
    procedure TablePageCBoxCloseUp(Sender: TObject);
    procedure ColumnGridMouseUp(Sender: TObject; Button: TMouseButton;
      Shift: TShiftState; X, Y: Integer);

    procedure DeleteColumnMIClick(Sender: TObject);
    procedure NewIndexBtnClick(Sender: TObject);

    procedure CheckPrimaryIndex;
    procedure ShowIndex(index_id: integer);
    procedure IndexColListBoxDragOver(Sender, Source: TObject; X,
      Y: Integer; State: TDragState; var Accept: Boolean);
    procedure IndexColListBoxDragDrop(Sender, Source: TObject; X,
      Y: Integer);
    procedure DeleteColFromIndexBtnClick(Sender: TObject);

    procedure RefreshCurrentIndex;

    procedure IndexListBoxClick(Sender: TObject);
    procedure IndexListBoxDblClick(Sender: TObject);
    procedure IndexTypeCBoxCloseUp(Sender: TObject);
    procedure IndexColListBoxMouseDown(Sender: TObject;
      Button: TMouseButton; Shift: TShiftState; X, Y: Integer);
    procedure DelIndexBtnClick(Sender: TObject);

    procedure EditDatatype;
    procedure ApplyDatatype(theDatatype: TEERDatatype; ARow: integer);
    procedure BuildSetDatatypeMenu;
    procedure EditCellStr(NewName: string = '');
    procedure ColumnGridDblClick(Sender: TObject);
    procedure PasteSQLInsertMIClick(Sender: TObject);
    procedure FormShow(Sender: TObject);
    procedure FormDestroy(Sender: TObject);
    procedure MouseEditTmrTimer(Sender: TObject);
    procedure FormKeyDown(Sender: TObject; var Key: Word;
      Shift: TShiftState);
    procedure FormDeactivate(Sender: TObject);
    procedure EditIndexColumnLengthMIClick(Sender: TObject);
    procedure SubmitBtnClick(Sender: TObject);
    procedure AbortBtnClick(Sender: TObject);
    procedure PageControlTreeViewChange(Sender: TObject; Node: TTreeNode);
    procedure FormResize(Sender: TObject);
    procedure ClearAllSQLInsertsMIClick(Sender: TObject);
    procedure OptionSplitterMoved(Sender: TObject);
    procedure OptionSplitterCanResize(Sender: TObject;
      var NewSize: Integer; var Accept: Boolean);
    procedure GetTranslations;
    procedure AddColPrefixMIClick(Sender: TObject);
    procedure AddColumnstoSelectedIndexMIClick(Sender: TObject);
    procedure InsertColumn;
    procedure MoveRowupMIClick(Sender: TObject);
    procedure MoveRowdownMIClick(Sender: TObject);
    procedure ColPopupMenuPopup(Sender: TObject);
    procedure SetDatatypeMIClick(Sender: TObject);
  private
    { Private declarations }
    //True for linked objects and read-only models: the editor shows the
    //table but no change can be applied (OK hidden, FormClose discards)
    TableReadOnly: Boolean;
    DiscardChanges: Boolean;

    DragStartRow: integer;
    IndexDragStartRow: integer;
    LastClickedCol: integer;
    CustomColumnWidths: Boolean;
    FDoCellEdit: Boolean;

    ColumnGridColumnCaptions: TStringList;

    procedure NextOptionRect(var Bounds: TRect; Datatype: TEERDatatype; Index: Integer);
    procedure SelectColumnName(ARow: Integer);
    function EditableColumnRow(ARow: Integer): Boolean;
    function CanMoveColumnRow(Delta: Integer): Boolean;
    function GetColumnDrop(Source: TObject; X, Y: Integer; out ARow: Integer;
      out Datatype: TEERDatatype): Boolean;
    function CanDropOnIndex(Source: TObject): Boolean;
    procedure SetDoCellEdit(Value: Boolean);
    procedure ColumnGridViewChanged(Sender: TObject);
  public
    { Public declarations }
    EERModel: TEERModel;
    EERTable, SourceEERTable: TEERTable;

    EditorTableFieldEdit: TEdit;
    EditorTableFieldDatatypeInplaceEditor: TEditorTableFieldDatatypeInplaceEditor;

    property DoCellEdit: Boolean read FDoCellEdit write SetDoCellEdit;
    procedure PositionCellEditor(Editor: TControl; ACol, ARow: Integer;
      Reveal: Boolean = True);
  end;

var
  EditorTableForm: TEditorTableForm;

implementation

uses MainDM, EERDM, GUIDM, EditorTableField;

const
  SelectableGridColumns = [1, 3, 7, 8];

type
  //Gives access to the protected SelectActive of the column grid
  //(model-edit #22: the LCL keeps it True after a Shift+click / Shift+Down
  //range, and every later Row:= would re-extend the range from the pivot)
  TColumnGridAccess = class(TDrawGrid);

{$R *.lfm}

procedure TEditorTableForm.FormCreate(Sender: TObject);
begin
  DMMain.InitForm(self, True);

  DiscardChanges:=False;

  EERModel:=nil;
  EERTable:=nil;
  SourceEERTable:=nil;

  EditorTableFieldEdit:=TEditorTableFieldEdit.Create(self);
  EditorTableFieldDatatypeInplaceEditor:=TEditorTableFieldDatatypeInplaceEditor.Create(self);
  {EditorTableFieldEdit.Parent:=self;
  EditorTableFieldEdit.Visible:=False;}

  {Left:=(Screen.Width-Width) div 2-40;
  Top:=(Screen.Height-Height) div 2;}
  //DMMain.RestoreWinPos(self, True);

  ColumnGrid.Font.Name:=Font.Name;
  ColumnGrid.Font.Size:=Font.Size;
  ColumnGrid.Canvas.Font.Name:=Font.Name;
  ColumnGrid.Canvas.Font.Size:=Font.Size;

  ColumnGrid.ColCount:=9;
  //Otherwise MouseToCell maps whitespace to the last row or column.
  ColumnGrid.AllowOutboundEvents:=False;
  ColumnGrid.OnTopLeftChanged:=ColumnGridViewChanged;
  ColumnGrid.OnChangeBounds:=ColumnGridViewChanged;
  IndexDragStartRow:=-1;
  //Column Icon
  ColumnGrid.ColWidths[0]:=20;
  //Column Name
  ColumnGrid.ColWidths[1]:=104;
  //Datatype Icon
  ColumnGrid.ColWidths[2]:=20;
  //Datatype
  ColumnGrid.ColWidths[3]:=115;
  //Not Null
  ColumnGrid.ColWidths[4]:=20;
  //Auto Inc
  ColumnGrid.ColWidths[5]:=20;
  //Options
  ColumnGrid.ColWidths[6]:=160;
  //Default Val
  ColumnGrid.ColWidths[7]:=80;
  //Comments
  ColumnGrid.ColWidths[8]:=100;

  ColumnGrid.Col:=1;
  ColumnGrid.Row:=1;

  ColumnGrid.RowCount:=2;

  PageControlTreeView.FullExpand;
  TablePageControl.ActivePageIndex:=0;

  IndexListBox.Clear;

  DoCellEdit:=False;

  IndexDragHintLbl.Font.Color:=clGray;
  PageControlTitleLbl.Font.Style:=[fsBold];

  ColumnGridColumnCaptions:=TStringList.Create;

  //Get translated strings
  GetTranslations;

  StdInsertMemo.Font.Name:=DMGUI.SQLTextFont;
  StdInsertMemo.Font.Size:=DMGUI.SQLTextFontSize;

  OptionsPnl.Height:=DMEER.TableSplitterPos;
  OptionSplitterMoved(self);

  BottomPnl.Top:=1000;
end;

procedure TEditorTableForm.FormDestroy(Sender: TObject);
begin
  DMMain.SaveWinPos(self, True);

  if(Assigned(EERTable))then
    EERTable.Free;

  ColumnGridColumnCaptions.Free;
end;

procedure TEditorTableForm.GetTranslations;
var theStrings: TStringList;
  i: integer;
begin
  //Translate ColumnGridColumn Captions
  ColumnGridColumnCaptions.Clear;

  DMMain.GetFormResourceStrings(self, 'ColumnGrid', ColumnGridColumnCaptions);

  if(ColumnGridColumnCaptions.Count=0)then
  begin
    ColumnGridColumnCaptions.Add('Column Name');
    ColumnGridColumnCaptions.Add('DataType');
    ColumnGridColumnCaptions.Add('NN');
    ColumnGridColumnCaptions.Add('AI');
    ColumnGridColumnCaptions.Add('Flags');
    ColumnGridColumnCaptions.Add('Default Value');
    ColumnGridColumnCaptions.Add('Comments');
  end;

  theStrings:=TStringList.Create;
  try
    //-------------------------------------
    //Translate PageControlTreeView Items
    DMMain.GetFormResourceStrings(self, 'PageControlTreeView', theStrings);

    for i:=0 to PageControlTreeView.Items.Count-1 do
      if(i<theStrings.Count)then
        PageControlTreeView.Items[i].Text:=theStrings[i];

    //-------------------------------------
    //Translate TableTypeCBox Items
    DMMain.GetFormResourceStrings(self, 'TableTypeCBox', theStrings);

    for i:=0 to TableTypeCBox.Items.Count-1 do
      if(i<theStrings.Count)then
        TableTypeCBox.Items[i]:=theStrings[i];
  finally
    theStrings.Free;
  end;

  //Translate PageControlTreeView Items
  PageControlTreeView.Items[0].Text:=DMMain.GetTranslatedMessage('Indices', 257);
  PageControlTreeView.Items[1].Text:=DMMain.GetTranslatedMessage('Table Options', 258);
  PageControlTreeView.Items[2].Text:=DMMain.GetTranslatedMessage('Advanced', 259);
  PageControlTreeView.Items[3].Text:=DMMain.GetTranslatedMessage('Standard Inserts', 260);
  PageControlTreeView.Items[4].Text:=DMMain.GetTranslatedMessage('Comments', 261);
end;


procedure TEditorTableForm.SetTable(theTable: TEERTable);
var i: integer;
  theLinkedModel: TEERLinkedModel;
  s: string;
begin
  SourceEERTable:=theTable;
  EERModel:=theTable.ParentEERModel;

  if(Assigned(EERTable))then
    EERTable.Free;
  EERTable:=TEERTable.Create(self, SourceEERTable.ObjName,
    EERModel.DefModelFont, EERModel.DefaultTableType,
    EERModel.DefaultTablePrefix, nil);

  //copy to temporary EERTable
  EERTable.Assign(SourceEERTable);
  //EERTable.Parent:=EERModel;

  EditorTableForm.TableNameEd.Text:=EERTable.ObjName;

  TablePrefixComboBox.Items.Assign(EERModel.TablePrefix);
  TablePrefixComboBox.ItemIndex:=EERModel.DefaultTablePrefix;

  BuildSetDatatypeMenu;

  PageControlTreeView.Selected:=PageControlTreeView.Items[EERModel.LastTableEditorPage];
  TablePageControl.ActivePageIndex:=EERModel.LastTableEditorPage;

  ColumnGrid.RowCount:=EERTable.Columns.Count+2;

  if(EERTable.Columns.Count=0)then
    TableNameEd.SelectAll;

  if(EERTable.Indices.Count>0)then
    ShowIndex(TEERIndex(EERTable.Indices[0]).obj_id);

  TablePrefixComboBox.ItemIndex:=EERTable.TablePrefix;
  TableTypeCBox.ItemIndex:=EERTable.TableType;

  nmTableCBox.Checked:=EERTable.GetnmTableStatus;

  TemporaryCBox.Checked:=EERTable.Temporary;

  StdInsertMemo.Text:=EERTable.StandardInserts.Text;

  //---------------------------------------------
  //TableOptions
  NextAutoIncEd.Text:=EERTable.TableOptions.Values['NextAutoIncVal'];
  TblPasswordEd.Text:=EERTable.TableOptions.Values['TblPassword'];
  DelayKeyTblUpdatesCBox.Checked:=(EERTable.TableOptions.Values['DelayKeyTblUpdates']='1');
  PackKeysCBox.Checked:=(EERTable.TableOptions.Values['PackKeys']='1');
  //  RowSettings
  AverageRowLengthEd.Text:=EERTable.TableOptions.Values['AverageRowLength'];
  RowChecksumCBox.Checked:=(EERTable.TableOptions.Values['RowChecksum']='1');
  MinRowNumberEd.Text:=EERTable.TableOptions.Values['MinRowNumber'];
  MaxRowNumberEd.Text:=EERTable.TableOptions.Values['MaxRowNumber'];
  if(EERTable.TableOptions.Values['RowFormat']<>'')then
    RowFormatLU.ItemIndex:=StrToInt(EERTable.TableOptions.Values['RowFormat']);

  TblDataDirEd.Text:=EERTable.TableOptions.Values['TblDataDir'];
  TblIndexDirEd.Text:=EERTable.TableOptions.Values['TblIndexDir'];
  //  Raid
  UseRaidCBox.Checked:=(EERTable.TableOptions.Values['UseRaid']='1');
  if(EERTable.TableOptions.Values['RaidType']<>'')then
    RaidTypeLU.ItemIndex:=StrToInt(EERTable.TableOptions.Values['RaidType']);

  ChunksEd.Text:=EERTable.TableOptions.Values['Chunks'];
  ChunkSizeEd.Text:=EERTable.TableOptions.Values['ChunkSize'];


  //---------------------------------------------
  //Comments
  CommentsMemo.Text:=EERTable.Comments;


  //Store previous tablename
  if(EERTable.PrevTableName='')then
    EERTable.PrevTableName:=EERTable.ObjName;


  //Store previous colname for DB-Sync
  for i:=0 to EERTable.Columns.Count-1 do
    if(TEERColumn(EERTable.Columns[i]).PrevColName='')then
      TEERColumn(EERTable.Columns[i]).PrevColName:=TEERColumn(EERTable.Columns[i]).ColName;

  //Linked objects (tables placed from a linked model, e.g. News/Employee in
  //Examples/order.xml) and read-only models cannot be edited: the OK button
  //is hidden and FormClose discards everything. Say so in the dialog instead
  //of silently dropping the button (model-edit-bug-catalog #8), set the
  //state explicitly in both directions and refuse the in-place edits.
  TableReadOnly:=(EERModel.ReadOnly)or(EERTable.IsLinkedObject);
  SubmitBtn.Visible:=Not(TableReadOnly);
  ReadOnlyLbl.Visible:=TableReadOnly;
  if(EERModel.ReadOnly)then
    ReadOnlyLbl.Caption:=DMMain.GetTranslatedMessage(
      'The model is read only - changes cannot be applied.', -1)
  else if(EERTable.IsLinkedObject)then
  begin
    theLinkedModel:=EERModel.GetPlacedModelByID(EERTable.IDLinkedModel);
    if(theLinkedModel<>nil)then
      s:=theLinkedModel.ModelName
    else
      s:='?';
    ReadOnlyLbl.Caption:=DMMain.GetTranslatedMessage(
      'Linked object from model "%s" - read only, changes cannot be applied.', -1, s);
  end;
  TableNameEd.ReadOnly:=TableReadOnly;
end;

procedure TEditorTableForm.FormClose(Sender: TObject;
  var Action: TCloseAction);
begin
  if(Not(DiscardChanges))and
    (Not(EERModel.ReadOnly))and
    (Not(EERTable.IsLinkedObject))then
    ApplyChanges;

  EERModel.LastTableEditorPage:=PageControlTreeView.Selected.AbsoluteIndex;
  DMEER.TableSplitterPos:=OptionsPnl.Height;

  Screen.Cursor:=crDefault;

  Action:=caFree;

  Application.MainForm.SetFocus;
end;

function CanRenameFK(Rel: TEERRel; FieldIndex: Integer; FK: TEERColumn;
  const NewName: string): Boolean;
var i, j: Integer;
  OtherCol: TEERColumn;
  Incoming: TEERRel;
  MappedName: string;
begin
  Result:=False;
  //An identifying FK may itself be referenced by further relations.
  if FK.PrimaryKey and (Rel.DestTbl.RelStart.Count>0) then
    Exit;

  //CheckAllRelations matches names case-insensitively. Neither name may
  //belong to another column or mapping, including another key in this FK.
  for i:=0 to Rel.DestTbl.Columns.Count-1 do
  begin
    OtherCol:=TEERColumn(Rel.DestTbl.Columns[i]);
    if (OtherCol<>FK) and (SameText(OtherCol.ColName, FK.ColName) or
      SameText(OtherCol.ColName, NewName)) then
      Exit;
  end;
  for i:=0 to Rel.DestTbl.RelEnd.Count-1 do
  begin
    Incoming:=TEERRel(Rel.DestTbl.RelEnd[i]);
    for j:=0 to Incoming.FKFields.Count-1 do
    begin
      if (Incoming=Rel) and (j=FieldIndex) then
        Continue;
      MappedName:=Incoming.FKFields.ValueFromIndex[j];
      if SameText(MappedName, FK.ColName) or SameText(MappedName, NewName) then
        Exit;
    end;
  end;
  Result:=True;
end;

procedure RenameGeneratedFKs(Source: TEERTable; const OldTableName: string;
  BeforeEdit: TStringList);
var i, j: Integer;
  Rel: TEERRel;
  Child: TEERTable;
  PK, FK: TEERColumn;
  OldName, NewName: string;

  procedure RememberEdit(Obj: TEERObj);
  begin
    if BeforeEdit.IndexOfObject(Obj)=-1 then
      BeforeEdit.AddObject(Obj.GetObjAsXMLModel, Obj);
  end;

begin
  for i:=0 to Source.RelStart.Count-1 do
  begin
    Rel:=TEERRel(Source.RelStart[i]);
    Child:=Rel.DestTbl;
    if (Rel.SrcTbl<>Source) or Rel.IsLinkedObject or (Child=nil) or
      Child.IsLinkedObject or (Child.RelEnd.IndexOf(Rel)=-1) then
      Continue;

    for j:=0 to Rel.FKFields.Count-1 do
    begin
      PK:=Source.GetColumnByName(Rel.FKFields.Names[j]);
      if (PK=nil) or not PK.PrimaryKey then
        Continue;
      OldName:=Rel.DefaultFKName(OldTableName, PK.ColName);
      if Rel.FKFields.ValueFromIndex[j]<>OldName then
        Continue;
      FK:=Child.GetColumnByName(OldName);
      NewName:=Rel.DefaultFKName(Source.ObjName, PK.ColName);
      if (FK=nil) or not FK.IsForeignKey or (NewName=OldName) or
        not CanRenameFK(Rel, j, FK, NewName) then
        Continue;

      RememberEdit(Child);
      RememberEdit(Rel);
      if FK.PrevColName='' then
        FK.PrevColName:=OldName
      else if FK.PrevColName=NewName then
        FK.PrevColName:='';
      FK.ColName:=NewName;
      Rel.FKFields.ValueFromIndex[j]:=NewName;
    end;
  end;
end;

procedure TEditorTableForm.ApplyChanges;
var i: integer;
  s, originalTableName: string;
  BeforeEdit: TStringList;
  Obj: TEERObj;
begin
  if(DoCellEdit)then
  begin
    if(EditorTableFieldEdit.Visible)then
      TEditorTableFieldEdit(EditorTableFieldEdit).ApplyChanges(-1);
    if(EditorTableFieldDatatypeInplaceEditor.Visible)then
      EditorTableFieldDatatypeInplaceEditor.ApplyChanges(-1);
  end;

  EERTable.PrimaryColumnsFirst;

  //Update Table Name
  if(ActiveControl=TableNameEd)then
    TableNameEdExit(self)
  else
    EERTable.ObjName:=TableNameEd.Text;

  EERTable.TableType:=TableTypeCBox.ItemIndex;
  EERTable.TablePrefix:=TablePrefixComboBox.ItemIndex;

  EERTable.SetnmTableStatus(nmTableCBox.Checked);

  EERTable.Temporary:=TemporaryCBox.Checked;

  //Remove returns from the end of the stdinserts
  s:=StdInsertMemo.Text;
  while(Copy(s, Length(s), 1)=#10)or(Copy(s, Length(s), 1)=#13)do
    s:=Copy(s, 1, Length(s)-1);

  EERTable.StandardInserts.Text:=s+#13#10;


  //---------------------------------------------
  //TableOptions
  try
    if(NextAutoIncEd.Text<>'')then
      EERTable.TableOptions.Values['NextAutoIncVal']:=IntToStr(StrToIntDef(NextAutoIncEd.Text, 0))
    else
      EERTable.TableOptions.Values['NextAutoIncVal']:='';
  except
  end;
  EERTable.TableOptions.Values['TblPassword']:=TblPasswordEd.Text;
  EERTable.TableOptions.Values['DelayKeyTblUpdates']:=IntToStr(Ord(DelayKeyTblUpdatesCBox.Checked));
  EERTable.TableOptions.Values['PackKeys']:=IntToStr(Ord(PackKeysCBox.Checked));

  //  RowSettings
  try
    if(AverageRowLengthEd.Text<>'')then
      EERTable.TableOptions.Values['AverageRowLength']:=IntToStr(StrToIntDef(AverageRowLengthEd.Text, 0))
    else
      EERTable.TableOptions.Values['AverageRowLength']:='';
  except
  end;
  EERTable.TableOptions.Values['RowChecksum']:=IntToStr(Ord(RowChecksumCBox.Checked));
  try
    if(MinRowNumberEd.Text<>'')then
      EERTable.TableOptions.Values['MinRowNumber']:=IntToStr(StrToIntDef(MinRowNumberEd.Text, 0))
    else
      EERTable.TableOptions.Values['MinRowNumber']:='';
  except
  end;
  try
    if(MaxRowNumberEd.Text<>'')then
      EERTable.TableOptions.Values['MaxRowNumber']:=IntToStr(StrToIntDef(MaxRowNumberEd.Text, 0))
    else
      EERTable.TableOptions.Values['MaxRowNumber']:='';
  except
  end;

  EERTable.TableOptions.Values['RowFormat']:=IntToStr(RowFormatLU.ItemIndex);

  EERTable.TableOptions.Values['TblDataDir']:=TblDataDirEd.Text;
  EERTable.TableOptions.Values['TblIndexDir']:=TblIndexDirEd.Text;
  //  Raid
  EERTable.TableOptions.Values['UseRaid']:=IntToStr(Ord(UseRaidCBox.Checked));
  EERTable.TableOptions.Values['RaidType']:=IntToStr(RaidTypeLU.ItemIndex);

  try
    if(ChunksEd.Text<>'')then
      EERTable.TableOptions.Values['Chunks']:=IntToStr(StrToIntDef(ChunksEd.Text, 0))
    else
      EERTable.TableOptions.Values['Chunks']:='';
  except
    EERTable.TableOptions.Values['Chunks']:='2';
  end;

  try
    if(ChunkSizeEd.Text<>'')then
      EERTable.TableOptions.Values['ChunkSize']:=IntToStr(StrToIntDef(ChunkSizeEd.Text, 0))
    else
      EERTable.TableOptions.Values['ChunkSize']:='';
  except
    EERTable.TableOptions.Values['ChunkSize']:='64';
  end;


  EERTable.Comments:=CommentsMemo.Text;

  //Store previous tablename for DB-Sync only after change
  if(EERTable.PrevTableName=EERTable.ObjName)then
    EERTable.PrevTableName:='';

  //Store previous colname for DB-Sync only after change
  for i:=0 to EERTable.Columns.Count-1 do
    if(TEERColumn(EERTable.Columns[i]).PrevColName=TEERColumn(EERTable.Columns[i]).ColName)then
      TEERColumn(EERTable.Columns[i]).PrevColName:='';



  //-------------------------------------------

  try
    BeforeEdit:=TStringList.Create;
    try
      if not SourceEERTable.ObjIsEqualTo(EERTable) then
        BeforeEdit.AddObject(SourceEERTable.GetObjAsXMLModel, SourceEERTable);

      //PrevTableName tracks DB sync and can span several edits.
      originalTableName:=SourceEERTable.ObjName;
      SourceEERTable.Assign(EERTable);
      if EERModel.TableNameInRefs and (originalTableName<>SourceEERTable.ObjName) then
        RenameGeneratedFKs(SourceEERTable, originalTableName, BeforeEdit);

      //Rebuild mappings for edited PKs before CheckAllRelations creates
      //replacement FK columns and removes orphans (model-edit #8).
      SourceEERTable.RefreshRelations;
      EERModel.CheckAllRelations;

      SourceEERTable.RefreshStrechedImg:=True;
      SourceEERTable.RefreshObj;
      SourceEERTable.Invalidate;
      DMEER.RefreshPalettes;

      if BeforeEdit.Count>0 then
      begin
        EERModel.StartSubActionLog(at_EditObj);
        try
          for i:=0 to BeforeEdit.Count-1 do
          begin
            Obj:=TEERObj(BeforeEdit.Objects[i]);
            EERModel.LogSubAction(at_EditObj, Obj.Obj_id,
              'BeforeEdit='+BeforeEdit[i]+#13#10+
              'AfterEdit='+Obj.GetObjAsXMLModel+#13#10);
          end;
        finally
          EERModel.EndSubAction;
        end;
      end;
    finally
      BeforeEdit.Free;
    end;
  except
    on x: Exception do
    begin
      s:=DMMain.GetTranslatedMessage('Changes cannot be applied to object.'+#13#10+
        'The object may have been deleted.', 1);
      //Don't display access violation
      if(Copy(x.Message, 1, 10)<>'Access vio')then
        s:=s+#13#10#13#10+x.Message;

      MessageDlg(s, mtError, [mbOK], 0);
    end;
  end;
end;

//Start with the cell rectangle and advance past each checkbox and caption.
procedure TEditorTableForm.NextOptionRect(var Bounds: TRect; Datatype: TEERDatatype;
  Index: Integer);
begin
  if Index=0 then
    Inc(Bounds.Left, 3)
  else
    Bounds.Left:=Bounds.Right+10;
  Bounds.Right:=Bounds.Left+DatatypesImgList.Width+
    ColumnGrid.Canvas.TextWidth(Datatype.Options[Index]);
end;

procedure TEditorTableForm.ColumnGridDrawCell(Sender: TObject; ACol,
  ARow: Integer; Rect: TRect; State: TGridDrawState);
var i: integer;
  OptionRect: TRect;
  theDatatype: TEERDatatype;
begin
  with ColumnGrid.Canvas do
  begin
    if(ARow>0)then
    begin
      if(gdSelected in State)or(gdFocused in State)then
      begin
        Brush.Color:=$00FFF3E8;
        Pen.Style:=psClear;

        if(gdFocused in State)then
        begin
          Pen.Style:=psSolid;
          Pen.Color:=$00FF8A00;
        end;
      end
      else
      begin
        Pen.Style:=psClear;
        Brush.Color:=clWhite;
      end;

      //Draw Selection
      Brush.Style:=bsSolid;
      Rectangle(Rect.Left, Rect.Top, Rect.Right{-1}, Rect.Bottom-1);

      if(ARow<=EERTable.Columns.Count)then
      begin
        case ACol of
          0:
            //Primary Key or Normal Field Icon
            if(TEERColumn(EERTable.Columns[ARow-1]).PrimaryKey)then
              DatatypesImgList.Draw(ColumnGrid.Canvas,
                Rect.Left+1, Rect.Top+1, 7)
            else if(TEERColumn(EERTable.Columns[ARow-1]).IsForeignKey)then
              DatatypesImgList.Draw(ColumnGrid.Canvas,
                Rect.Left+1, Rect.Top+1, 12)
            else
              DatatypesImgList.Draw(ColumnGrid.Canvas,
                Rect.Left+1, Rect.Top+1, 6);
          1:
            //Column Name
            TextOut(Rect.Left+3, Rect.Top+2, TEERColumn(EERTable.Columns[ARow-1]).ColName);
          2:
            //Datatype Icon
            DatatypesImgList.Draw(ColumnGrid.Canvas,
              Rect.Left+3, Rect.Top+1, EERModel.GetDataTypeGroup(TEERColumn(EERTable.Columns[ARow-1]).idDatatype));
          3:
            //Datatype
            TextOut(Rect.Left+1, Rect.Top+2, EERModel.GetDataTypeName(TEERColumn(EERTable.Columns[ARow-1]).idDatatype)+
              TEERColumn(EERTable.Columns[ARow-1]).DatatypeParams);
          4:
            //Not Null
            if(TEERColumn(EERTable.Columns[ARow-1]).NotNull=True)then
              DatatypesImgList.Draw(ColumnGrid.Canvas,
                Rect.Left+1, Rect.Top+1, 8)
            else
            begin
              Brush.Color:=clWhite;
              FillRect(Rect);
            end;
          5:
            //Auto Inc
            if(TEERColumn(EERTable.Columns[ARow-1]).AutoInc=True)then
              DatatypesImgList.Draw(ColumnGrid.Canvas,
                Rect.Left+1, Rect.Top+1, 8)
            else
            begin
              Brush.Color:=clWhite;
              FillRect(Rect);
            end;
          6:
            //Options
            begin
              OptionRect:=Rect;
              theDatatype:=TEERDatatype(EERModel.GetDataType(TEERColumn(EERTable.Columns[ARow-1]).idDatatype));

              for i:=0 to theDatatype.OptionCount-1 do
              begin
                NextOptionRect(OptionRect, theDatatype, i);
                if(TEERColumn(EERTable.Columns[ARow-1]).OptionSelected[i])then
                  DatatypesImgList.Draw(ColumnGrid.Canvas,
                    OptionRect.Left, Rect.Top+1, 11)
                else
                  DatatypesImgList.Draw(ColumnGrid.Canvas,
                    OptionRect.Left, Rect.Top+1, 9);

                TextOut(OptionRect.Left+DatatypesImgList.Width, Rect.Top+2, theDatatype.Options[i]);
              end;
            end;
          7:
            //Default value
            TextOut(Rect.Left+3, Rect.Top+2, TEERColumn(EERTable.Columns[ARow-1]).DefaultValue);
          8:
            //Comments
            TextOut(Rect.Left+3, Rect.Top+2, TEERColumn(EERTable.Columns[ARow-1]).Comments);
        end;
      end
      else
        if(ACol=0)then
          DatatypesImgList.Draw(ColumnGrid.Canvas,
            Rect.Left+1, Rect.Top+1, 5);

      //Draw Bottom Line
      Pen.Style:=psSolid;
      Pen.Color:=clGray;
      MoveTo(Rect.Left, Rect.Bottom-1);
      LineTo(Rect.Right-1{$IFDEF LINUX}+1{$ENDIF}, Rect.Bottom-1);
    end
    //Draw Header
    else
    begin
      Brush.Color:=clBtnFace;
      Brush.Style:=bsSolid;
      FillRect(Rect);

      Pen.Color:=clWhite;
      MoveTo(Rect.Left, Rect.Top+1);
      LineTo(Rect.Right, Rect.Top+1);

      Pen.Color:=clGray;
      MoveTo(Rect.Left, Rect.Bottom-2);
      LineTo(Rect.Right-1{$IFDEF LINUX}+1{$ENDIF}, Rect.Bottom-2);
      if(ACol<>0)and(ACol<>2)then
      begin
        MoveTo(Rect.Right-2, Rect.Bottom-2);
        LineTo(Rect.Right-2, Rect.Top+1);
      end;

      Pen.Color:=clBtnShadow;
      MoveTo(Rect.Left, Rect.Bottom-1);
      LineTo(Rect.Right-1{$IFDEF LINUX}+1{$ENDIF}, Rect.Bottom-1);
      if(ACol<>0)and(ACol<>2)then
        LineTo(Rect.Right-1{$IFDEF LINUX}+1{$ENDIF}, Rect.Top);

      if(ColumnGridColumnCaptions.Count=7)then
      begin
        Case ACol of
          1:
            TextOut(Rect.Left+1, Rect.Top+2, ColumnGridColumnCaptions[0]);
          3:
            TextOut(Rect.Left+1, Rect.Top+2, ColumnGridColumnCaptions[1]);
          4:
            TextOut(Rect.Left+1, Rect.Top+2, ColumnGridColumnCaptions[2]);
          5:
            TextOut(Rect.Left+4, Rect.Top+2, ColumnGridColumnCaptions[3]);
          6:
            TextOut(Rect.Left+3, Rect.Top+2, ColumnGridColumnCaptions[4]);
          7:
            TextOut(Rect.Left+3, Rect.Top+2, ColumnGridColumnCaptions[5]);
          8:
            TextOut(Rect.Left+3, Rect.Top+2, ColumnGridColumnCaptions[6]);
        end;
      end;
    end;
  end;
end;

procedure TEditorTableForm.ColumnGridSelectCell(Sender: TObject; ACol,
  ARow: Integer; var CanSelect: Boolean);
begin
  CanSelect:=(ARow>0) and (ACol in SelectableGridColumns);
end;

procedure TEditorTableForm.SelectColumnName(ARow: Integer);
begin
  //Selection alone leaves the keyboard cursor behind. SetColRow also
  //collapses a range without scrolling the clicked flag out from under
  //the mouse before MouseUp tests it.
  TColumnGridAccess(ColumnGrid).SelectActive:=False;
  TColumnGridAccess(ColumnGrid).SetColRow(1, ARow, False);
  ColumnGrid.Invalidate;
end;

function TEditorTableForm.EditableColumnRow(ARow: Integer): Boolean;
begin
  Result:=(not TableReadOnly)and(ARow>0)and(ARow<=EERTable.Columns.Count);
end;

function TEditorTableForm.CanMoveColumnRow(Delta: Integer): Boolean;
begin
  Result:=EditableColumnRow(ColumnGrid.Row) and
    EditableColumnRow(ColumnGrid.Row+Delta);
end;

//Use the same checks for the drag cursor and for the actual drop.
function TEditorTableForm.GetColumnDrop(Source: TObject; X, Y: Integer;
  out ARow: Integer; out Datatype: TEERDatatype): Boolean;
var ACol: Longint;
begin
  Result:=False;
  Datatype:=nil;
  ColumnGrid.MouseToCell(X, Y, ACol, ARow);
  if not PtInRect(ColumnGrid.ClientRect, Point(X, Y)) or
    not EditableColumnRow(ARow) then
    Exit;

  if Source=ColumnGrid then
    Exit(EditableColumnRow(DragStartRow));

  if (Source is TListView)and(TListView(Source).Name='CommonDataTypesListView')and
    (TListView(Source).Selected<>nil) then
    Datatype:=TEERDatatype(TListView(Source).Selected.Data)
  else if (Source is TTreeView)and(TTreeView(Source).Name='AllDataTypesTV')and
    (TTreeView(Source).Selected<>nil) then
    Datatype:=TEERDatatype(TTreeView(Source).Selected.Data);

  Result:=Assigned(Datatype);
end;

procedure TEditorTableForm.ColumnGridDragOver(Sender, Source: TObject; X,
  Y: Integer; State: TDragState; var Accept: Boolean);
var ARow: Integer;
  Datatype: TEERDatatype;
begin
  Accept:=GetColumnDrop(Source, X, Y, ARow, Datatype);
end;

procedure TEditorTableForm.ColumnGridDragDrop(Sender, Source: TObject; X,
  Y: Integer);
var ARow: Integer;
  Datatype: TEERDatatype;
  theCol: TEERColumn;
begin
  if not GetColumnDrop(Source, X, Y, ARow, Datatype) then
    Exit;

  if Assigned(Datatype) then
    ApplyDatatype(Datatype, ARow)
  else if ARow<>DragStartRow then
  begin
    if (ssShift in GetKeyShiftState)and(ssCtrl in GetKeyShiftState) then
    begin
      //When Ctrl+Shift is pressed assign the same datatype.
      theCol:=TEERColumn(EERTable.Columns[ARow-1]);
      theCol.idDatatype:=TEERColumn(EERTable.Columns[DragStartRow-1]).idDatatype;
      theCol.DatatypeParams:=TEERColumn(EERTable.Columns[DragStartRow-1]).DatatypeParams;
    end
    else
    begin
      EERTable.Columns.Move(DragStartRow-1, ARow-1);
      //Row alone leaves a Shift selection intact if the destination
      //already has focus (e.g. dragging a flag cell).
      TColumnGridAccess(ColumnGrid).SelectActive:=False;
      ColumnGrid.Row:=ARow;
      ColumnGrid.Selection:=Rect(ColumnGrid.Col, ARow, ColumnGrid.Col, ARow);
    end;

    ColumnGrid.Invalidate;
  end;

  //The LCL still sends MouseUp after a drop, even on the same row.
  //Consume the press so the release cannot toggle a flag or option.
  if Source=ColumnGrid then
    DragStartRow:=0;
end;

procedure TEditorTableForm.TableNameEdKeyDown(Sender: TObject;
  var Key: Word; Shift: TShiftState);
begin
  if(Key=VK_RETURN)then
  begin
    ColumnGrid.SetFocus;
    EditCellStr;
  end;
end;

procedure TEditorTableForm.ColumnGridKeyDown(Sender: TObject;
  var Key: Word; Shift: TShiftState);
begin
  //The in-place editors forward Tab and Shift+Tab as Tab and Left directly
  //to this handler. Move here and consume the key for native grid events too.
  if Key in [VK_TAB, VK_LEFT, VK_RIGHT] then
  begin
    //Do not extend a prior Shift+Down selection into the append row.
    if (Key=VK_TAB)or not (ssShift in Shift) then
      TColumnGridAccess(ColumnGrid).SelectActive:=False;

    if (Key=VK_LEFT)or((Key=VK_TAB)and(ssShift in Shift)) then
      case ColumnGrid.Col of
        1: ColumnGrid.Col:=8;
        3: ColumnGrid.Col:=1;
        7: ColumnGrid.Col:=3;
        8: ColumnGrid.Col:=7;
      end
    else
      case ColumnGrid.Col of
        1: ColumnGrid.Col:=3;
        3: ColumnGrid.Col:=7;
        7: ColumnGrid.Col:=8;
        8:
          begin
            ColumnGrid.Col:=1;
            //Only forward Tab advances to the next row.
            if Key=VK_TAB then
            begin
              if ColumnGrid.Row<ColumnGrid.RowCount-1 then
                ColumnGrid.Row:=ColumnGrid.Row+1;
              if ColumnGrid.Row=ColumnGrid.RowCount-1 then
                EditCellStr;
            end;
          end;
      end;
    Key:=0;
  end;

  //Use StringEditor
  if(Key=VK_RETURN)then
  begin
    if(ColumnGrid.Col=1)or(ColumnGrid.Col=7)or(ColumnGrid.Col=8)then
      EditCellStr;

    if(ColumnGrid.Col=3)then
      EditDatatype;

    //The key that opened the editor must not reach it (see below)
    Key:=0;
  end;

  if((Not(DoCellEdit))and
    ((Key>=Ord('a'))and(Key<=Ord('z')))or
    ((Key>=Ord('A'))and(Key<=Ord('Z'))))then
  begin
    if(ColumnGrid.Col=1)or(ColumnGrid.Col=7)or(ColumnGrid.Col=8)then
    begin
      if(Shift=[ssShift])then
        EditCellStr(Chr(Key))
      else
        EditCellStr(Chr(Key-Ord('A')+Ord('a')));

      //EditCellStr moved the focus to EditorTableFieldEdit; the GTK toplevel
      //re-dispatches an unhandled key press to the *current* focus widget, so
      //without consuming it here the same character was typed a second time
      //into the editor ("abc" -> "aabc", db-ui-bug-catalog #16).
      Key:=0;
    end;
  end;

  if(Key=VK_DELETE)then
  begin
    DeleteColumnMIClick(self);
  end;

  if(Key=VK_INSERT)then
  begin
    InsertColumn;
  end;
end;

procedure TEditorTableForm.InsertColumn;
var theColumn: TEERColumn;
  i: integer;
begin
  if(TableReadOnly)then
    Exit;

  //Insert new column
  theColumn:=TEERColumn.Create(EERTable);
  try
    theColumn.ColName:='';
    theColumn.PrevColName:='';
    theColumn.Obj_id:=DMMain.GetNextGlobalID;
    theColumn.Pos:=ColumnGrid.Row-1;
    theColumn.idDatatype:=TEERModel(EERModel).DefaultDataType;
    theColumn.DatatypeParams:='';
    theColumn.Width:=-1;
    theColumn.Prec:=-1;
    theColumn.PrimaryKey:=(ColumnGrid.Row=0);
    theColumn.NotNull:=(ColumnGrid.Row=0);
    theColumn.AutoInc:=False;
    theColumn.IsForeignKey:=False;

    if(TEERModel(EERModel).GetDataType(theColumn.idDatatype)=nil)then
      raise EInOutError.Create('The Datatype of the column cannot be found. '#13#10+
        'idDatatype: '+IntToStr(theColumn.idDatatype));

    //Get Option Defaults
    for i:=0 to TEERDatatype(TEERModel(EERModel).GetDataType(theColumn.idDatatype)).OptionCount-1 do
      theColumn.OptionSelected[i]:=
        TEERDatatype(TEERModel(EERModel).GetDataType(theColumn.idDatatype)).OptionDefaults[i];

    theColumn.DefaultValue:='';

    EERTable.Columns.Insert(ColumnGrid.Row-1, theColumn);

    //Add an empty row an go down there
    ColumnGrid.RowCount:=ColumnGrid.RowCount+1;
  except
    theColumn.Free;
  end;

  ColumnGrid.Refresh;

  EditCellStr('');
end;

procedure TEditorTableForm.SetDoCellEdit(Value: Boolean);
begin
  FDoCellEdit:=Value;
  if Value then
  begin
    //Keep the current range but stop extending it. After Shift+Down, Tab
    //or Down in an editor could otherwise select through the append row.
    TColumnGridAccess(ColumnGrid).SelectActive:=False;
    //The default wheel action moves the grid cursor underneath the editor.
    ColumnGrid.MouseWheelOption:=mwGrid;
  end
  else
    ColumnGrid.MouseWheelOption:=mwCursor;
end;

procedure TEditorTableForm.PositionCellEditor(Editor: TControl; ACol, ARow: Integer;
  Reveal: Boolean);
var Cell, View: TRect;
  P: TPoint;
begin
  Cell:=ColumnGrid.CellRect(ACol, ARow);
  View:=ColumnGrid.ClientRect;
  View.Top:=ColumnGrid.CellRect(0, 0).Bottom;
  if Reveal then
  begin
    //An edit can start with the target outside the current viewport.
    if (Cell.Left<View.Left)or(Cell.Right>View.Right) then
      ColumnGrid.LeftCol:=ACol;
    if (Cell.Top<View.Top)or(Cell.Bottom>View.Bottom) then
      ColumnGrid.TopRow:=ARow;
    Cell:=ColumnGrid.CellRect(ACol, ARow);
  end;
  if Editor=EditorTableFieldEdit then
    InflateRect(Cell, -1, -1);
  //Clip to the data area. Hiding an editor on scroll would fire OnExit,
  //and GTK gives even a zero-sized control a pixel over the header.
  if not IntersectRect(Cell, Cell, View) then
  begin
    Editor.Left:=-Editor.Width;
    Exit;
  end;
  P:=ColumnGrid.ClientToParent(Cell.TopLeft, Editor.Parent);
  Editor.SetBounds(P.X, P.Y, Cell.Width, Cell.Height);
end;

procedure TEditorTableForm.ColumnGridViewChanged(Sender: TObject);
var Edit: TEditorTableFieldEdit;
begin
  if not DoCellEdit then
    Exit;
  Edit:=TEditorTableFieldEdit(EditorTableFieldEdit);
  if Edit.Visible then
    PositionCellEditor(Edit, Edit.Col, Edit.Row+1, False)
  else if EditorTableFieldDatatypeInplaceEditor.Visible then
    PositionCellEditor(EditorTableFieldDatatypeInplaceEditor, 3,
      EERTable.Columns.IndexOf(EditorTableFieldDatatypeInplaceEditor.TableColumn)+1, False);
end;

procedure TEditorTableForm.EditDatatype;
begin
  if(TableReadOnly)then
    Exit;

  if(ColumnGrid.Row<=EERTable.Columns.Count)then
  begin
    //User must not edit datatype of FK Column
    if(Not(TEERColumn(EERTable.Columns[ColumnGrid.Row-1]).IsForeignKey))or
      (Not(DMEER.SyncDatatypesOfForeignKeys))then
    begin

      DoCellEdit:=False;

      //After naming a new column the grid cursor is still on Column Name.
      PositionCellEditor(EditorTableFieldDatatypeInplaceEditor, 3, ColumnGrid.Row);
      EditorTableFieldDatatypeInplaceEditor.SetData(EERModel, self,
        TEERColumn(EERTable.Columns[ColumnGrid.Row-1]),
        EERModel.GetDataType(TEERColumn(EERTable.Columns[ColumnGrid.Row-1]).idDatatype),
        TEERColumn(EERTable.Columns[ColumnGrid.Row-1]).DatatypeParams);

      DoCellEdit:=True;
    end;
  end;
end;

// Assigns theDatatype to the column in grid row ARow, or - when the
// datatype needs no parameters and several rows are selected - to all
// selected (non-FK) columns. Shared by the palette drop (ColumnGridDragDrop)
// and the "Set Datatype" popup submenu (SetDatatypeMIClick), so both paths
// behave identically.
procedure TEditorTableForm.ApplyDatatype(theDatatype: TEERDatatype; ARow: integer);
var i, j: integer;
  theCol: TEERColumn;
begin
  if(TableReadOnly)or(theDatatype=nil)then
    Exit;

  if(ARow<1)or(ARow>EERTable.Columns.Count)then
    Exit;

  //If not ParamRequired, assign datatype to all selected
  if(theDatatype.ParamRequired)or
    (ColumnGrid.Selection.Top=ColumnGrid.Selection.Bottom)then
  begin
    //Assign Datatype to the Column
    TEERColumn(EERTable.Columns[ARow-1]).idDatatype:=
      theDatatype.id;

    //Clear DatatypeParams
    TEERColumn(EERTable.Columns[ARow-1]).DatatypeParams:='';

    //Get Option Defaults
    for i:=0 to theDatatype.OptionCount-1 do
      TEERColumn(EERTable.Columns[ARow-1]).OptionSelected[i]:=
        theDatatype.OptionDefaults[i];
  end
  else
  begin
    for i:=ColumnGrid.Selection.Top-1 to ColumnGrid.Selection.Bottom-1 do
    begin
      if(i>=EERTable.Columns.Count)then
        break;

      theCol:=TEERColumn(EERTable.GetColumnByIndex(i));

      if(theCol=nil)then
        continue;

      if(theCol.IsForeignKey)then
        continue;

      theCol.idDatatype:=theDatatype.id;
      theCol.DatatypeParams:='';

      for j:=0 to theDatatype.OptionCount-1 do
        theCol.OptionSelected[j]:=
          theDatatype.OptionDefaults[j];
    end;
  end;

  ColumnGrid.Col:=3;
  ColumnGrid.Row:=ARow;

  ColumnGrid.Invalidate;

  if(theDatatype.ParamRequired)then
    EditDatatype;
end;

// Fills the "Set Datatype" submenu of the column grid popup with one
// submenu per datatype group of the model (same source as the Datatypes
// palette). Item.Tag carries the datatype id. Replacement for the palette
// drag, which cannot reach the modal Table Editor under LCL/GTK2.
procedure TEditorTableForm.BuildSetDatatypeMenu;
var i, j: integer;
  theGroupMI, theMI: TMenuItem;
  theDatatype: TEERDatatype;
begin
  SetDatatypeMI.Clear;

  if(EERModel=nil)then
    Exit;

  for i:=0 to EERModel.DatatypeGroups.Count-1 do
  begin
    theGroupMI:=TMenuItem.Create(SetDatatypeMI);
    theGroupMI.Caption:=TEERDatatypeGroup(EERModel.DatatypeGroups[i]).GroupName;

    for j:=0 to EERModel.Datatypes.Count-1 do
    begin
      theDatatype:=TEERDatatype(EERModel.Datatypes[j]);
      if(theDatatype.group<>i)then
        continue;

      theMI:=TMenuItem.Create(theGroupMI);
      theMI.Caption:=theDatatype.TypeName;
      theMI.Tag:=theDatatype.id;
      theMI.OnClick:=SetDatatypeMIClick;
      theGroupMI.Add(theMI);
    end;

    //Skip empty groups (e.g. User defined Types)
    if(theGroupMI.Count>0)then
      SetDatatypeMI.Add(theGroupMI)
    else
      theGroupMI.Free;
  end;
end;

procedure TEditorTableForm.ColPopupMenuPopup(Sender: TObject);
var ACol, ARow: Longint;
  thePos: TPoint;
begin
  //A right click on a row outside the selection selects that row, so the
  //popup items (Set Datatype, Delete, ...) act on the clicked row
  thePos:=ColumnGrid.ScreenToClient(Mouse.CursorPos);
  ColumnGrid.MouseToCell(thePos.X, thePos.Y, ACol, ARow);
  if(ARow>0)and(ARow<=EERTable.Columns.Count)and
    ((ARow<ColumnGrid.Selection.Top)or(ARow>ColumnGrid.Selection.Bottom))then
    SelectColumnName(ARow);

  SetDatatypeMI.Enabled:=EditableColumnRow(ColumnGrid.Row) and (SetDatatypeMI.Count>0);
  MoveRowupMI.Enabled:=CanMoveColumnRow(-1);
  MoveRowdownMI.Enabled:=CanMoveColumnRow(1);
end;

procedure TEditorTableForm.SetDatatypeMIClick(Sender: TObject);
begin
  if(Sender is TMenuItem)then
    ApplyDatatype(TEERDatatype(EERModel.GetDataType(TMenuItem(Sender).Tag)),
      ColumnGrid.Row);
end;

procedure TEditorTableForm.EditCellStr(NewName: string = '');
var doIt: Boolean;
begin
  DoCellEdit:=False;

  if(TableReadOnly)then
    Exit;

  if(ColumnGrid.Row<=EERTable.Columns.Count)or
    ((ColumnGrid.Row>EERTable.Columns.Count)and(ColumnGrid.Col=1))then
  begin
    doIt:=True;

    //User must not edit name of FK Column
    if(ColumnGrid.Row<=EERTable.Columns.Count)and(ColumnGrid.Col=1)then
      if(TEERColumn(EERTable.Columns[ColumnGrid.Row-1]).IsForeignKey)then
        doIt:=False;

    if(doIt)then
    begin
      TEditorTableFieldEdit(EditorTableFieldEdit).SetData(self, ColumnGrid.Col, ColumnGrid.Row-1, NewName);
      EditorTableFieldEdit.Show;
      EditorTableFieldEdit.BringToFront;
      EditorTableFieldEdit.SetFocus;
      if(NewName<>'')then
      begin
        EditorTableFieldEdit.SelStart:=Length(NewName);
        EditorTableFieldEdit.SelLength:=0;
      end;

      DoCellEdit:=True;
    end;
  end;
end;

procedure TEditorTableForm.ColumnGridMouseDown(Sender: TObject;
  Button: TMouseButton; Shift: TShiftState; X, Y: Integer);
var ACol, ARow: Longint;
begin
  ColumnGrid.MouseToCell(X, Y, ACol, ARow);

  if(DoCellEdit=False)and(Button=mbLeft)then
    TEditorTableFieldEdit(EditorTableFieldEdit).ApplyChanges;

  //Leave header sizing to the grid. A release over a data cell still
  //needs to know whether the press was on an editable row.
  if (Button=mbLeft)and((ARow<1)or(ACol<0)) then
  begin
    DragStartRow:=0;
    LastClickedCol:=-1;
    //GTK can deliver a press without a preceding mouse move. Refresh the
    //native divider hit test before TCustomGrid.MouseDown chooses its mode.
    if ARow=0 then
      TColumnGridAccess(ColumnGrid).MouseMove(Shift, X, Y);
    Exit;
  end;

  //Activate Windows like edit of cell
  if(Button=mbLeft)then
  begin
    if(MouseEditTmr.Enabled=True)and(DragStartRow=ARow)and(LastClickedCol=ACol)then
    begin
      DoCellEdit:=True;
    end
    else
    begin
      if(Not(ssShift in Shift))then
      begin
        if ACol in SelectableGridColumns then
          ColumnGrid.Selection:=Rect(ACol, ARow, ACol, ARow)
        else
          SelectColumnName(ARow);
      end;

      //The append row can be selected and edited, but has no model column.
      LastClickedCol:=ACol;
      DragStartRow:=0;
      if not EditableColumnRow(ARow) then
        Exit;

      DragStartRow:=ARow;
      ColumnGrid.BeginDrag(False, 5);

      //Drop goRangeSelect so a mouse drag moves rows instead of selecting a
      //range - but not on a Shift+click: the LCL TCustomGrid.MouseDown runs
      //OnMouseDown before it evaluates the Shift range and would find the
      //option gone (model-edit #22). MouseUp restores it either way.
      if(Not(ssShift in Shift))then
        ColumnGrid.Options:=ColumnGrid.Options-[goRangeSelect];

      //Activate Windows like edit of cell > DISABLED
      //MouseEditTmr.Enabled:=True;
    end;
  end;
end;


procedure TEditorTableForm.TableNameEdExit(Sender: TObject);
var i, j: integer;
begin
  if(EERTable.ObjName<>TableNameEd.Text)and
    (TableNameEd.Text<>'')then
  begin
    //Check Reserved Words
    if(EERModel.CheckReservedWord(TableNameEd.Text))then
      TableNameEd.Text:=TableNameEd.Text+'_2';

    //Check other Tables for same name
    j:=0;
    while(j=0)do
    begin
      j:=1;
      for i:=0 to EERModel.ComponentCount-1 do
        if(EERModel.Components[i].ClassnameIs('TEERTable'))then
        begin
          //Skip the editor's working copy and the model's own table
          //(model-edit #19: renaming back to the original name must not
          //count the table being edited as a clash)
          if(TEERTable(EERModel.Components[i]).ObjName=TableNameEd.Text)and
            (TEERTable(EERModel.Components[i])<>EERTable)and
            (TEERTable(EERModel.Components[i])<>SourceEERTable)then
          begin
            try
              TableNameEd.Text:=LeftStr(TableNameEd.Text, Length(TableNameEd.Text)-1)+IntToStr(StrToInt(RightStr(TableNameEd.Text, 1))+1)
            except
              TableNameEd.Text:=TableNameEd.Text+'_2';
            end;

            j:=0;
            break;
          end;
        end;
    end;

    EERTable.ObjName:=TableNameEd.Text;
    EERTable.Invalidate;
  end;
end;

procedure TEditorTableForm.TablePageCBoxCloseUp(Sender: TObject);
begin
  //TablePageControl.ActivePageIndex:=TablePageCBox.ItemIndex;
end;

procedure TEditorTableForm.ColumnGridMouseUp(Sender: TObject;
  Button: TMouseButton; Shift: TShiftState; X, Y: Integer);
var ACol, ARow: Longint;
  i: integer;
  OptionRect: TRect;
  theDatatype: TEERDatatype;
  SetAutoInc: Boolean;
begin
  if(Not(goRangeSelect in ColumnGrid.Options))then
    ColumnGrid.Options:=ColumnGrid.Options+[goRangeSelect];

  //The range (if any) is final now - stop the grid's range mode so that
  //a later Row:= (popup on another row, keyboard) does not extend it again
  TColumnGridAccess(ColumnGrid).SelectActive:=False;

  ColumnGrid.MouseToCell(X, Y, ACol, ARow);

  if (Button<>mbLeft)or(DragStartRow=0) then
    Exit;
  DragStartRow:=0;

  if PtInRect(ColumnGrid.ClientRect, Point(X, Y)) and EditableColumnRow(ARow) then
  begin
    //Keep the grid's Shift range on the name column.
    if (ACol=1) and (ssShift in Shift) then
      ColumnGrid.Selection:=Rect(1, ColumnGrid.Selection.Top, 1, ColumnGrid.Selection.Bottom);

    //Primary Key
    if(ACol=0)then
    begin
      //Not with FK Column
      if(Not(TEERColumn(EERTable.Columns[ARow-1]).IsForeignKey))then
      begin
        TEERColumn(EERTable.Columns[ARow-1]).PrimaryKey:=
          Not(TEERColumn(EERTable.Columns[ARow-1]).PrimaryKey);

        ColumnGrid.Invalidate;

        CheckPrimaryIndex;
      end;
    end;

    //NotNull
    if(ACol=4)then
    begin
      if(TEERColumn(EERTable.Columns[ARow-1]).PrimaryKey)then
        MessageDlg(DMMain.GetTranslatedMessage('Columns of a primary key must not be NULL.', 95),
          mtError, [mbOK], 0)
      else
        TEERColumn(EERTable.Columns[ARow-1]).NotNull:=
          Not(TEERColumn(EERTable.Columns[ARow-1]).NotNull);

      ColumnGrid.Invalidate;
    end;

    //Auto Inc
    if(ACol=5)then
    begin
      //There can only be one AutoInc column
      SetAutoInc:=Not(TEERColumn(EERTable.Columns[ARow-1]).AutoInc);

      for i:=0 to EERTable.Columns.Count-1 do
        TEERColumn(EERTable.Columns[i]).AutoInc:=False;

      TEERColumn(EERTable.Columns[ARow-1]).AutoInc:=SetAutoInc;

      ColumnGrid.Invalidate;
    end;

    //Options
    if(ACol=6)then
    begin
      //Not with FK Column
      if(Not(TEERColumn(EERTable.Columns[ARow-1]).IsForeignKey))then
      begin
        theDatatype:=TEERDatatype(EERModel.GetDataType(TEERColumn(EERTable.Columns[ARow-1]).idDatatype));
        OptionRect:=ColumnGrid.CellRect(ACol, ARow);

        for i:=0 to theDatatype.OptionCount-1 do
        begin
          NextOptionRect(OptionRect, theDatatype, i);
          if PtInRect(OptionRect, Point(X, Y)) then
          begin
            TEERColumn(EERTable.Columns[ARow-1]).OptionSelected[i]:=
              Not(TEERColumn(EERTable.Columns[ARow-1]).OptionSelected[i]);
            ColumnGrid.Invalidate;
            Break;
          end;
        end;
      end;
    end;
  end;
end;

procedure TEditorTableForm.DeleteColumnMIClick(Sender: TObject);
var theCol: TEERColumn;
 i: integer;
begin
  if(TableReadOnly)then
    Exit;

  for i:=ColumnGrid.Selection.Top to ColumnGrid.Selection.Bottom do
  begin
    //Always take the first selected column, not i
    //because each DeleteColumn will remove one column from
    //the list
    if(ColumnGrid.Selection.Top-1>=EERTable.Columns.Count)then
      break;

    theCol:=TEERColumn(EERTable.GetColumnByIndex(ColumnGrid.Selection.Top-1));

    if(theCol=nil)then
      continue;

    if(theCol.IsForeignKey)then
      if(MessageDlg(DMMain.GetTranslatedMessage('%s is a Foreign Key Column and '+
        'was created automatically by a Relation. When this Editor is closed '+
        'the Column will be added again.'+#13#10#13#10+
        'To delete this Column permanently you have to remove the appropriate '+
        'Relation.'+#13#10#13#10+
        'Are you sure you want to delete the Column?', 2, theCol.ColName), mtConfirmation,
        [mbYes, mbNo], 0)<>mrYes)then
        continue;

    EERTable.DeleteColumn(ColumnGrid.Selection.Top-1);
  end;

  ColumnGrid.RowCount:=EERTable.Columns.Count+2;

  ColumnGrid.Repaint;

  ShowIndex(EERTable.CheckPrimaryIndex);
end;

procedure TEditorTableForm.NewIndexBtnClick(Sender: TObject);
var theName: string;
  theIndex: TEERIndex;
  theID: integer;
begin
  if(TableReadOnly)then
    Exit;

  theID:=DMMain.GetNextGlobalID;
  theName:=EERTable.ObjName+'_index'+IntToStr(theID);
  if(DMMain.ShowStringEditor(DMMain.GetTranslatedMessage('Please enter the Index Name:', 96),
    DMMain.GetTranslatedMessage('Name of Index:', 97),
    theName, Length(EERTable.ObjName)+1))then
  begin
    //new(theIndex);
    theIndex:=TEERIndex.Create(EERTable);

    theIndex.Obj_id:=theID;
    theIndex.IndexName:=theName;
    theIndex.IndexKind:=ik_INDEX;
    EERTable.Indices.Add(theIndex);
    theIndex.Pos:=EERTable.Indices.Count-1;

    ShowIndex(theIndex.Obj_id);
  end;
end;

procedure TEditorTableForm.CheckPrimaryIndex;
begin
  ShowIndex(EERTable.CheckPrimaryIndex);
end;

procedure TEditorTableForm.ShowIndex(index_id: integer);
var i, j: integer;
  s: string;
  theEERColumn: TEERColumn;
begin
  //Reset Fields
  IndexListBox.Items.Clear;
  IndexNameEd.Text:='';
  IndexTypeCBox.ItemIndex:=-1;
  IndexColListBox.Clear;

  //Display the Index
  for i:=0 to EERTable.Indices.Count-1 do
  begin
    IndexListBox.Items.Add(TEERIndex(EERTable.Indices[i]).IndexName);

    if(TEERIndex(EERTable.Indices[i]).Obj_id=index_id)then
    begin
      IndexListBox.ItemIndex:=i;

      IndexNameEd.Text:=TEERIndex(EERTable.Indices[i]).IndexName;
      IndexTypeCBox.ItemIndex:=TEERIndex(EERTable.Indices[i]).IndexKind;

      j:=0;
      while(j<TEERIndex(EERTable.Indices[i]).Columns.Count)do
      begin
        s:=TEERIndex(EERTable.Indices[i]).ColumnParams.Values[TEERIndex(EERTable.Indices[i]).Columns[j]];

        //Check if column still exists
        theEERColumn:=EERTable.GetColumnByID(StrToInt(TEERIndex(EERTable.Indices[i]).Columns[j]));
        if(theEERColumn<>nil)then
        begin
          if(s<>'')then
            s:=TEERColumn(theEERColumn).ColName+'('+s+')'
          else
            s:=TEERColumn(theEERColumn).ColName;

          IndexColListBox.Items.Add(s);

          inc(j);
        end
        //if not, delete it
        else
          TEERIndex(EERTable.Indices[i]).Columns.Delete(j);
      end;

      if(CompareText(TEERIndex(EERTable.Indices[i]).IndexName, 'PRIMARY')=0)then
      begin
        IndexNameEd.Enabled:=False;
        IndexTypeCBox.Enabled:=False;
      end
      else
      begin
        IndexNameEd.Enabled:=True;
        IndexTypeCBox.Enabled:=True;
      end;

      //Do not assign an explicit window colour here: under GTK2 the LCL
      //applies it to the NORMAL, ACTIVE and PRELIGHT states of the tree
      //view, and the selected row of an unfocused list is drawn in the
      //ACTIVE state (white text) - the pre-selected first column became
      //white-on-white (model-edit-bug-catalog #1). clDefault/clBtnFace
      //keep the theme colours.
      if(TEERIndex(EERTable.Indices[i]).FKRefDef_Obj_id>-1)then
      begin
        IndexColListBox.Enabled:=False;
        IndexColListBox.Color:=clBtnFace;
      end
      else
      begin
        IndexColListBox.Enabled:=True;
        IndexColListBox.Color:=clDefault;
      end;
    end;
  end;

  if(index_id=-1)and(IndexTypeCBox.Items.Count>0)then
    IndexTypeCBox.ItemIndex:=0;

  if(IndexColListBox.Items.Count>0)then
    IndexColListBox.ItemIndex:=0;
end;


function TEditorTableForm.CanDropOnIndex(Source: TObject): Boolean;
begin
  Result:=(not TableReadOnly)and IndexColListBox.Enabled and
    (IndexListBox.ItemIndex>=0)and(IndexListBox.ItemIndex<EERTable.Indices.Count)and
    (((Source=ColumnGrid)and EditableColumnRow(DragStartRow))or
     ((Source=IndexColListBox)and(IndexDragStartRow>=0)and
      (IndexDragStartRow<IndexColListBox.Items.Count)));
end;

procedure TEditorTableForm.IndexColListBoxDragOver(Sender, Source: TObject;
  X, Y: Integer; State: TDragState; var Accept: Boolean);
begin
  Accept:=CanDropOnIndex(Source);
end;

procedure TEditorTableForm.IndexColListBoxDragDrop(Sender, Source: TObject;
  X, Y: Integer);
var theIndex: TEERIndex;
  theCol: TEERColumn;
  newPos: integer;
  s: string;
begin
  if not CanDropOnIndex(Source) then
    Exit;

  theIndex:=TEERIndex(EERTable.Indices[IndexListBox.ItemIndex]);
  if Source=ColumnGrid then
  begin
    theCol:=TEERColumn(EERTable.Columns[DragStartRow-1]);
    DragStartRow:=0;
    if theIndex.Columns.IndexOf(IntToStr(theCol.Obj_id))=-1 then
    begin
      theIndex.Columns.Add(IntToStr(theCol.Obj_id));
      if CompareText(theIndex.IndexName, 'PRIMARY')=0 then
      begin
        theCol.PrimaryKey:=True;
        ColumnGrid.Invalidate;
      end;
      ShowIndex(theIndex.Obj_id);
    end;
  end
  else
    with IndexColListBox do
    begin
      newPos:=ItemAtPos(Point(X, Y), True);
      if (newPos>-1)and(newPos<>IndexDragStartRow) then
      begin
        s:=Items[IndexDragStartRow];
        Items.Delete(IndexDragStartRow);
        Items.Insert(newPos, s);

        s:=theIndex.Columns[IndexDragStartRow];
        theIndex.Columns.Delete(IndexDragStartRow);
        theIndex.Columns.Insert(newPos, s);
      end;
    end;
end;

procedure TEditorTableForm.DeleteColFromIndexBtnClick(Sender: TObject);
var theIndex: TEERIndex;
begin
  if(TableReadOnly)then
    Exit;

  if(IndexColListBox.ItemIndex>-1)and(IndexColListBox.Enabled)then
  begin
    theIndex:=TEERIndex(EERTable.Indices[IndexListBox.ItemIndex]);

    if(CompareText(theIndex.IndexName, 'PRIMARY')=0)then
    begin
      TEERColumn(EERTable.GetColumnByID(StrToInt(theIndex.Columns[IndexColListBox.ItemIndex]))).PrimaryKey:=False;

      ColumnGrid.Invalidate;
    end;

    theIndex.Columns.Delete(theIndex.Columns.IndexOf(theIndex.Columns[IndexColListBox.ItemIndex]));

    ShowIndex(theIndex.Obj_id);
  end;
end;

procedure TEditorTableForm.RefreshCurrentIndex;
begin
  if(IndexListBox.ItemIndex>-1)then
    ShowIndex(TEERIndex(EERTable.Indices[IndexListBox.ItemIndex]).Obj_id);
end;

procedure TEditorTableForm.IndexListBoxClick(Sender: TObject);
begin
  RefreshCurrentIndex;
end;

procedure TEditorTableForm.IndexListBoxDblClick(Sender: TObject);
var theName: string;
begin
  if(TableReadOnly)then
    Exit;

  if(IndexListBox.ItemIndex>-1)then
  begin
    theName:=IndexListBox.Items[IndexListBox.ItemIndex];

    if(CompareText(theName, 'PRIMARY')<>0)then
    begin
      if(DMMain.ShowStringEditor(DMMain.GetTranslatedMessage('Please enter the Index Name:', 3), DMMain.GetTranslatedMessage('Name of Index:', 4),
        theName))then
      begin
        TEERIndex(EERTable.Indices[IndexListBox.ItemIndex]).IndexName:=theName;

        RefreshCurrentIndex;
      end;
    end;
  end;
end;

procedure TEditorTableForm.IndexTypeCBoxCloseUp(Sender: TObject);
begin
  if(TableReadOnly)then
    Exit;

  if(IndexTypeCBox.ItemIndex>0)then
    TEERIndex(EERTable.Indices[IndexListBox.ItemIndex]).IndexKind:=
      IndexTypeCBox.ItemIndex;

  if(IndexTypeCBox.ItemIndex=0)then
    IndexTypeCBox.ItemIndex:=
      TEERIndex(EERTable.Indices[IndexListBox.ItemIndex]).IndexKind;
end;

procedure TEditorTableForm.IndexColListBoxMouseDown(Sender: TObject;
  Button: TMouseButton; Shift: TShiftState; X, Y: Integer);
begin
  if(Button=mbLeft)then
  begin
    IndexDragStartRow:=IndexColListBox.ItemAtPos(Point(X, Y), True);
    if (not TableReadOnly)and(IndexDragStartRow>-1) then
      IndexColListBox.BeginDrag(False, 5);
  end
  else if(Button=mbRight)then
  begin
    IndexColumnsPopupMenu.Popup(Mouse.CursorPos.X, Mouse.CursorPos.Y);
  end;

end;

procedure TEditorTableForm.DelIndexBtnClick(Sender: TObject);
var //theIndex: TEERIndex;
  i: integer;
  doIt: Boolean;
begin
  if(TableReadOnly)then
    Exit;

  if(IndexListBox.ItemIndex>-1)then
  begin
    if(MessageDlg(DMMain.GetTranslatedMessage('Do you really want to delete the selected index?', 5),
      mtConfirmation, [mbYes, mbNo], 0)=mrYes)then
    begin
      if(CompareText(IndexListBox.Items[IndexListBox.ItemIndex], 'PRIMARY')<>0)then
      begin
        //ask again if the index is a FKRefDefIndex
        if(TEERIndex(EERTable.Indices[IndexListBox.ItemIndex]).FKRefDef_Obj_id>-1)then
        begin
          doIt:=False;

          if(MessageDlg(DMMain.GetTranslatedMessage('The selected Index was created automatically '+
            'and will be recreated after this editor is closed if the '+
            '[Automatically create Index on FK Fields] option is enabled. '+#13#10#13#10+
            'To disable automatical Index creation please check the model''s '+
            'edit options.'+#13#10#13#10+
            'Are you sure you want to delete the selected index?', 6),
            mtConfirmation, [mbYes, mbNo], 0)=mrYes)then
          begin
            //Check all relations and set FKRefDefIndex_Obj_id=-1
            for i:=0 to EERModel.ComponentCount-1 do
              if(EERModel.Components[i].ClassNameIs('TEERRel'))then
                if(TEERRel(EERModel.Components[i]).Obj_id=
                  TEERIndex(EERTable.Indices[IndexListBox.ItemIndex]).FKRefDef_Obj_id)then
                begin
                  TEERRel(EERModel.Components[i]).FKRefDefIndex_Obj_id:=-1;
                  doIt:=True;
                  break;
                end;
          end;
        end
        else
          doIt:=True;

        if(doIt)then
        begin
          EERTable.Indices.Delete(IndexListBox.ItemIndex);

          if(EERTable.Indices.Count>0)then
            ShowIndex(TEERIndex(EERTable.Indices[EERTable.Indices.Count-1]).Obj_id)
          else
            ShowIndex(-1);
        end;
      end
      else
      begin
        for i:=0 to EERTable.Columns.Count-1 do
          TEERColumn(EERTable.Columns[i]).PrimaryKey:=False;

        CheckPrimaryIndex;

        ColumnGrid.Invalidate;
      end;
    end;
  end;
end;

procedure TEditorTableForm.ColumnGridDblClick(Sender: TObject);
begin
  if (LastClickedCol<0)or(ColumnGrid.Row=0) then
    Exit;

  //Use StringEditor
  if((ColumnGrid.Col=1)and(LastClickedCol=1))or(ColumnGrid.Col=7)or(ColumnGrid.Col=8)then
    EditCellStr;

  if(ColumnGrid.Col=3)then
    EditDatatype;
end;

procedure TEditorTableForm.PasteSQLInsertMIClick(Sender: TObject);
var s, s2: string;
  i: integer;
begin
  //store Clipboard
  s2:=Clipboard.AsText;

  s:=EERTable.GetSQLInsertCode;

  for i:=0 to EERTable.Columns.Count-1 do
  begin
    if(i<EERTable.Columns.Count-1)then
      s:=s+', ';
  end;

  s:=s+');'+#13#10#13#10;

  StdInsertMemo.SelText:=s;
  StdInsertMemo.SelStart:=StdInsertMemo.SelStart+StdInsertMemo.SelLength;
  StdInsertMemo.SelLength:=0;

  Clipboard.AsText:=s2;
end;

procedure TEditorTableForm.FormShow(Sender: TObject);
begin
  DMMain.RestoreWinPos(self, True);
end;

procedure TEditorTableForm.MouseEditTmrTimer(Sender: TObject);
begin
  {//Simulate delayed double click
  if(DoCellEdit)then
    EditCellStr;

  MouseEditTmr.Enabled:=False;}
end;

procedure TEditorTableForm.FormKeyDown(Sender: TObject; var Key: Word;
  Shift: TShiftState);
begin
  if(Key=VK_F1)then
    DMMain.ShowHelp('editors', 'table');

  if(Key=VK_ESCAPE)then
  begin
    if(ActiveControl=EditorTableFieldEdit)or
      (ActiveControl=EditorTableFieldDatatypeInplaceEditor.DatatypeCBox)then
      SetFocus
    else
      AbortBtnClick(self);
  end;
end;

procedure TEditorTableForm.FormDeactivate(Sender: TObject);
begin
  {if(DoCellEdit)then
  begin
    if(EditorTableFieldEdit.Visible)then
      TEditorTableFieldEdit(EditorTableFieldEdit).ApplyChanges(-1);
    if(EditorTableFieldDatatypeInplaceEditor.Visible)then
      EditorTableFieldDatatypeInplaceEditor.ApplyChanges(-1);
  end;}

  if(Not(DMMain.IsFormStayingOnTop(self)))then
    sendCLXEvent(Application.MainForm.Handle, QCustomEvent_create(QEventType_RestoreStayOnTopForms, self));
end;

procedure TEditorTableForm.EditIndexColumnLengthMIClick(Sender: TObject);
var theIndex: TEERIndex;
  s: string;
begin
  if(TableReadOnly)then
    Exit;

  if(IndexColListBox.ItemIndex>-1)then
  begin
    theIndex:=TEERIndex(EERTable.Indices[IndexListBox.ItemIndex]);

    //Look for ID in the Params
    s:=theIndex.ColumnParams.Values[theIndex.Columns[IndexColListBox.ItemIndex]];

    if(DMMain.ShowStringEditor(DMMain.GetTranslatedMessage('Please enter the Length Parameter:', 7), DMMain.GetTranslatedMessage('Length:', 8), s))then
    begin
      if(s<>'')then
        theIndex.ColumnParams.Values[theIndex.Columns[IndexColListBox.ItemIndex]]:=s
      else
        if(theIndex.ColumnParams.IndexOfName(theIndex.Columns[IndexColListBox.ItemIndex])>=0)then
          theIndex.ColumnParams.Delete(theIndex.ColumnParams.IndexOfName(theIndex.Columns[IndexColListBox.ItemIndex]));
    end;

    ShowIndex(theIndex.Obj_id);
  end;
end;

procedure TEditorTableForm.SubmitBtnClick(Sender: TObject);
begin
  Close;
end;

procedure TEditorTableForm.AbortBtnClick(Sender: TObject);
begin
  DiscardChanges:=True;

  Close;
end;

procedure TEditorTableForm.PageControlTreeViewChange(Sender: TObject;
  Node: TTreeNode);
begin
  TablePageControl.ActivePageIndex:=PageControlTreeView.Selected.AbsoluteIndex;
  PageControlTitleLbl.Caption:=PageControlTreeView.Selected.Text;
end;

procedure TEditorTableForm.ColumnGridHeaderSized(Sender: TObject; IsColumn: Boolean;
  Index: Integer);
var MinWidth: Integer;
begin
  if not IsColumn then
    Exit;

  //Keep room for a divider and a usable icon or text editor.
  if Index in [0, 2, 4, 5] then
    MinWidth:=20
  else
    MinWidth:=48;
  if ColumnGrid.ColWidths[Index]<MinWidth then
    ColumnGrid.ColWidths[Index]:=MinWidth;
  CustomColumnWidths:=True;
  ColumnGridViewChanged(Sender);
end;

procedure TEditorTableForm.FormResize(Sender: TObject);
begin
  //TableNameEd
  TableNameEd.Width:=Width-(702-164);

  //After a manual resize, widening the form should reveal more columns.
  if not CustomColumnWidths then
  begin
    ColumnGrid.ColWidths[1]:=(Width-702) div 4+104;
    ColumnGrid.ColWidths[8]:=(Width-702) div 4*3+100;
    ColumnGridViewChanged(Sender);
  end;

  //PageControlTitle
  PageControlTitleShape.Width:=Width-(702-533);
  PageControlTitlePnl.Width:=Width-(702-531);

  //PageControl
  TablePageControl.Width:=Width-(702-541);

  //Index page
  IndexListBox.Width:=Width-(702-121);
  NewIndexBtn.Left:=Width-702+121;
  DelIndexBtn.Left:=Width-702+121;
  IndexGroupbox.Left:=156+Width-702;
  IndexColumnsLbl.Left:=322+Width-702;
  IndexDragHintLbl.Left:=366+Width-702;
end;

procedure TEditorTableForm.ClearAllSQLInsertsMIClick(Sender: TObject);
begin
  StdInsertMemo.Lines.Clear;
end;

procedure TEditorTableForm.OptionSplitterMoved(Sender: TObject);
begin
  PageControlTreeView.Height:=OptionsPnl.Height-(172-155);
  TablePageControl.Height:=OptionsPnl.Height-(172-135);
end;

procedure TEditorTableForm.OptionSplitterCanResize(Sender: TObject;
  var NewSize: Integer; var Accept: Boolean);
begin
  if(NewSize<172)then
    Accept:=False;
end;

procedure TEditorTableForm.AddColPrefixMIClick(Sender: TObject);
var s: string;
  theCol: TEERColumn;
  i: integer;
  s1, s2: string;
  DoPrefix: Boolean;
begin
  DoPrefix:=True;

  if(Sender.ClassNameIs('TMenuItem'))then
    if(TMenuItem(Sender).Name='AddColPostfixMI')then
      DoPrefix:=False;

  if(DoPrefix)then
  begin
    s1:=DMMain.GetTranslatedMessage('Enter a Prefix for the selected columns ...', 98);
    s2:=DMMain.GetTranslatedMessage('Prefix:', 99);
  end
  else
  begin
    s1:=DMMain.GetTranslatedMessage('Enter a Postfix for the selected columns ...', 100);
    s2:=DMMain.GetTranslatedMessage('Postfix:', 101);
  end;


  if(DMMain.ShowStringEditor(s1, s2, s))then
    if(s<>'')then
    begin
      for i:=ColumnGrid.Selection.Top-1 to ColumnGrid.Selection.Bottom-1 do
      begin
        if(i>=EERTable.Columns.Count)then
          break;

        theCol:=TEERColumn(EERTable.GetColumnByIndex(i));

        if(theCol=nil)then
          continue;

        if(theCol.IsForeignKey)then
          if(MessageDlg(DMMain.GetTranslatedMessage('%s is a Foreign Key Column and '+
            'cannot be edited.', 102, theCol.ColName), mtConfirmation,
            [mbYes, mbNo], 0)<>mrYes)then
            continue;

        if(DoPrefix)then
          theCol.ColName:=s+theCol.ColName
        else
          theCol.ColName:=theCol.ColName+s;
      end;

      //ColumnGrid.RowCount:=EERTable.Columns.Count+2;

      ColumnGrid.Repaint;

      ShowIndex(EERTable.CheckPrimaryIndex);
    end;
end;

procedure TEditorTableForm.AddColumnstoSelectedIndexMIClick(
  Sender: TObject);
var i: integer;
  theCol: TEERColumn;
  theIndex: TEERIndex;
begin
  if(TableReadOnly)then
    Exit;

  if(IndexListBox.ItemIndex>-1)and
    (IndexListBox.ItemIndex<=EERTable.Indices.Count-1)then
  begin
    theIndex:=TEERIndex(EERTable.Indices[IndexListBox.ItemIndex]);

    for i:=ColumnGrid.Selection.Top-1 to ColumnGrid.Selection.Bottom-1 do
    begin
      if(i>=EERTable.Columns.Count)then
        break;

      theCol:=TEERColumn(EERTable.GetColumnByIndex(i));

      if(theCol=nil)then
        continue;

      if(theIndex.Columns.IndexOf(IntToStr(theCol.Obj_id))=-1)then
      begin
        theIndex.Columns.Add(IntToStr(theCol.Obj_id));

        if(CompareText(theIndex.IndexName, 'PRIMARY')=0)then
        begin
          theCol.PrimaryKey:=True;

          ColumnGrid.Invalidate;
        end;

        ShowIndex(theIndex.Obj_id);
      end;
    end;
  end;
end;

procedure TEditorTableForm.MoveRowupMIClick(Sender: TObject);
begin
  if CanMoveColumnRow(-1) then
  begin
    EERTable.Columns.Move(ColumnGrid.Row-1, ColumnGrid.Row-2);
    ColumnGrid.Row:=ColumnGrid.Row-1;

    ColumnGrid.Invalidate;
  end;
end;

procedure TEditorTableForm.MoveRowdownMIClick(Sender: TObject);
begin
  if CanMoveColumnRow(1) then
  begin
    EERTable.Columns.Move(ColumnGrid.Row-1, ColumnGrid.Row);
    ColumnGrid.Row:=ColumnGrid.Row+1;

    ColumnGrid.Invalidate;
  end;
end;

end.
