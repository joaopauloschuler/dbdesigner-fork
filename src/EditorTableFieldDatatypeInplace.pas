unit EditorTableFieldDatatypeInplace;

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

// You should have received a copy of the GNU General Public License
// along with DBDesigner4; if not, write to the Free Software
// Foundation, Inc., 59 Temple Place, Suite 330, Boston, MA  02111-1307  USA
//
//----------------------------------------------------------------------------------------------------------------------
//
// Unit EditorTableFieldParamInplace.pas
// -------------------------------------
// Version 1.0, 13.01.2003, Mike
// Description
//   Is used by the table editor to edit table fields
//
// Changes:
//   Version 1.0, 13.01.2003, Mike
//     initial version
//
//----------------------------------------------------------------------------------------------------------------------


{$I DBDesigner4.inc}

interface

uses
  LCLType, SysUtils, Types, Classes, Graphics, Controls, Forms, Dialogs,
  StdCtrls, EERModel, MaskEdit, ExtCtrls, Qt;

type
  TEditorTableFieldDatatypeInplaceEditor = class(TPanel)
    DatatypeCBox: TComboBox;

    constructor Create(Sender: TComponent); override;
    procedure DoKeyDown(Sender: TObject; var Key: Word;
      Shift: TShiftState);
    procedure SetData(theEERModel: TEERModel; theTableEditor: TForm; theTableColumn: TEERColumn; theDatatype: TEERDatatype;
      DatatypeParams: string);
    function GetDatatype: TEERDatatype;
    function GetParams: string;
    procedure ApplyChanges(mode: integer = -1);
    procedure HideEdit(FocusGrid: Boolean = True);
    procedure DoTheExit(Sender: TObject);
    procedure DoTheCloseUp(Sender: TObject);
  private
    TableEditor: TForm;
    EERModel: TEERModel;
    InitialText: string;
  public
    { Public declarations }
    Datatype: TEERDatatype;
    TableColumn: TEERColumn;
    ParentForm: TForm;
  end;

  const
    goExit=0;
    goUp=1;
    goDown=2;
    goLeft=3;
    goRight=4;
    goNowhereDontClose=5;

implementation

uses MainDM, EditorTable;

constructor TEditorTableFieldDatatypeInplaceEditor.Create(Sender: TComponent);
begin
  inherited Create(Sender);
  Visible:=False;

  Color:=$00E6E7FF;
  BorderStyle:=bsNone;
  BevelInner:=bvNone;
  BevelOuter:=bvNone;

  DatatypeCBox:=TComboBox.Create(Sender);
  DatatypeCBox.Parent:=self;
  DatatypeCBox.AutoSize:=False;
  DatatypeCBox.Align:=alClient;
  DatatypeCBox.Style:=csDropDown;
  DatatypeCBox.AutoComplete:=True;

  DatatypeCBox.OnKeyDown:=DoKeyDown;
  DatatypeCBox.OnExit:=DoTheExit;
{$IFDEF LINUX}
  DatatypeCBox.OnCloseUp:=DoTheCloseUp;
{$ENDIF}

  Parent:=TWinControl(Sender);
end;

procedure TEditorTableFieldDatatypeInplaceEditor.SetData(theEERModel: TEERModel; theTableEditor: TForm; theTableColumn: TEERColumn; theDatatype: TEERDatatype;
  DatatypeParams: string);
var
  i: integer;
begin
  EERModel:=theEERModel;
  Datatype:=theDatatype;
  TableEditor:=theTableEditor;
  TableColumn:=theTableColumn;

  //Add datatypes
  DatatypeCBox.Items.Clear;
  for i:=0 to EERModel.Datatypes.Count-1 do
    DatatypeCBox.Items.Add(TEERDatatype(EERModel.Datatypes[i]).TypeName);
  DatatypeCBox.Sorted := True;

  DatatypeCBox.Text:=theDatatype.TypeName+DatatypeParams;

  if(theDatatype.ParamRequired)and(Pos('(', DatatypeCBox.Text)=0)then
    DatatypeCBox.Text:=DatatypeCBox.Text+'()';
  InitialText:=DatatypeCBox.Text;

  Show;
  BringToFront;
  try
    if(DatatypeCBox.CanFocus)then
      DatatypeCBox.SetFocus;
  except
  end;

  if(Pos('(', DatatypeCBox.Text)>0)then
  begin
    DatatypeCBox.SelStart:=Pos('(', DatatypeCBox.Text);
    DatatypeCBox.SelLength:=Pos(')', DatatypeCBox.Text)-Pos('(', DatatypeCBox.Text)-1;
  end;
end;

procedure TEditorTableFieldDatatypeInplaceEditor.DoKeyDown(Sender: TObject;
  var Key: Word; Shift: TShiftState);
var GridKey: Word;
begin
  if(Key=VK_RETURN)or(Key=VK_RETURN)then
    ApplyChanges;

  if(Key=VK_UP)then
    ApplyChanges(goUp);

  if(Key=VK_DOWN)then
    ApplyChanges(goDown);

  if(Key=VK_ESCAPE)then
    HideEdit;

  //Tab/Shift+Tab: commit the datatype and move on like the grid's Tab/Left
  //(the same convention as in the Column Name editor, see EditorTableField)
  if(Key=VK_TAB)then
  begin
    ApplyChanges;

    //ApplyChanges opens the name editor of a new row after the last column;
    //otherwise move the grid cursor (DataType -> Default Value / <- Column Name)
    with TEditorTableForm(TableEditor) do
    begin
      if(EditorTableFieldEdit.Visible)and(ssShift in Shift)then
      begin
        //Going back: close that new-row editor again and return to the name
        DoCellEdit:=False;
        EditorTableFieldEdit.Hide;
        ColumnGrid.Row:=ColumnGrid.Row-1;
        ColumnGrid.Col:=1;
        ColumnGrid.SetFocus;
      end
      else if(Not(EditorTableFieldEdit.Visible))then
      begin
        if(ssShift in Shift)then
          GridKey:=VK_LEFT
        else
          GridKey:=VK_TAB;
        ColumnGridKeyDown(ColumnGrid, GridKey, []);
      end;
    end;

    Key:=0;
    Exit;
  end;

  //If the user presses ( he want's to accept the autocompletion
  if(Key=Ord('('))then
  begin
    DatatypeCBox.Text:=DatatypeCBox.Text+'()';
    DatatypeCBox.SelStart:=Length(DatatypeCBox.Text)-1;
    DatatypeCBox.SelLength:=0;

    Key:=0;
  end;

  //When user presses a Alpha Key instead of a num option
  //he wants to enter a new datatype
  if(Key>=Ord('A'))and(Key<=Ord('Z'))and(DatatypeCBox.SelStart>1)then
  begin
    if(Pos('(', Copy(DatatypeCBox.Text, 1, DatatypeCBox.SelStart))>0)then
    begin
      if(DMMain.GetSubStringCountInString(Copy(DatatypeCBox.Text, 1, DatatypeCBox.SelStart), '''') mod 2=0)then
      begin
        DatatypeCBox.Text:='';
      end;
    end;
  end;

  if(DatatypeCBox.SelLength=Length(DatatypeCBox.Text))then
    DatatypeCBox.Text:='';
end;

function TEditorTableFieldDatatypeInplaceEditor.GetDatatype: TEERDatatype;
begin
  if(Pos('(', DatatypeCBox.Text)>0)then
    GetDatatype:=EERModel.GetDataTypeByName(Copy(DatatypeCBox.Text, 1, Pos('(', DatatypeCBox.Text)-1))
  else
    GetDatatype:=EERModel.GetDataTypeByName(DatatypeCBox.Text);
end;

function TEditorTableFieldDatatypeInplaceEditor.GetParams: string;
var Value: string;
begin
  if(Pos('(', DatatypeCBox.Text)>0)then
    Value:=Copy(DatatypeCBox.Text, Pos('(', DatatypeCBox.Text), Length(DatatypeCBox.Text))
  else
    Value:='';

  GetParams:=Value;
end;

procedure TEditorTableFieldDatatypeInplaceEditor.ApplyChanges(mode: integer = -1);
var theDatatype: TEERDatatype;
  i: Integer;
begin
  //Parentheses can belong to the type name itself (e.g. Varchar(45)).
  //Only parse edited text so an unchanged type keeps its ID and options.
  theDatatype:=nil;
  if DatatypeCBox.Text<>InitialText then
    theDatatype:=GetDatatype;

  if(theDatatype<>nil)and
    (theDatatype<>Datatype)then
  begin
    TableColumn.idDatatype:=theDatatype.id;
    for i:=0 to 5 do
      TableColumn.OptionSelected[i]:=theDatatype.OptionDefaults[i];
  end;

  if(theDatatype<>nil)then
    TableColumn.DatatypeParams:=GetParams;

  //OnExit should leave focus on the clicked control.
  HideEdit(mode<>goExit);
  if mode=goExit then
    Exit;

  //If this is the last datatype, create new row
  if(TEditorTableForm(TableEditor).ColumnGrid.Row=
    TEditorTableForm(TableEditor).ColumnGrid.RowCount-2)then
  begin
    TEditorTableForm(TableEditor).ColumnGrid.Row:=
      TEditorTableForm(TableEditor).ColumnGrid.RowCount-1;

    TEditorTableForm(TableEditor).ColumnGrid.Col:=1;

    TEditorTableForm(TableEditor).EditCellStr;
  end;

end;

procedure TEditorTableFieldDatatypeInplaceEditor.HideEdit(FocusGrid: Boolean);
begin
  TEditorTableForm(TableEditor).DoCellEdit:=False;
  if FocusGrid then
    TEditorTableForm(TableEditor).ColumnGrid.SetFocus;
  Hide;
  //The type icon and options can change even when focus leaves the grid.
  TEditorTableForm(TableEditor).ColumnGrid.Invalidate;
end;

procedure TEditorTableFieldDatatypeInplaceEditor.DoTheExit(Sender: TObject);
begin
  if TEditorTableForm(TableEditor).DoCellEdit then
    ApplyChanges(goExit);
end;

procedure TEditorTableFieldDatatypeInplaceEditor.DoTheCloseUp(Sender: TObject);
begin
  Show;
  BringToFront;

  try
    if(DatatypeCBox.CanFocus)then
      DatatypeCBox.SetFocus;
  except
  end;
end;

end.
