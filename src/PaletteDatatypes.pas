unit PaletteDatatypes;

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
// Unit PaletteDatatypes.pas
// -------------------------
// Version 1.0, 13.03.2003, Mike
// Description
//   Contains the datatype palette form class
//
// Changes:
//   Version 1.0, 13.03.2003, Mike
//     initial version
//
//----------------------------------------------------------------------------------------------------------------------


{$I DBDesigner4.inc}

interface

uses
  SysUtils, Types, Classes, Graphics, Controls, Forms, Dialogs,
  StdCtrls, ExtCtrls, ComCtrls, ImgList, EERModel, Buttons,
  Menus, LCLType, Qt, EERDM;

type
  TPaletteDataTypesForm = class(TForm)
    DatatypesImgList: TImageList;
    DatatypesPopupMenu: TPopupMenu;
    AddDatatypetoCommonMI: TMenuItem;
    DeleteDatatypeMI: TMenuItem;
    EditDatatypeMI: TMenuItem;
    N1: TMenuItem;
    AddnewDatatype1: TMenuItem;
    N2: TMenuItem;
    DelDatatypefromCommonDatatypesMI: TMenuItem;
    N3: TMenuItem;
    ReinitialMI: TMenuItem;
    ReplaceDatatypeMI: TMenuItem;
    MainPnl: TPanel;
    PageControl: TPageControl;
    CommonDatatypesSheet: TTabSheet;
    CommonDataTypesListView: TListView;
    AllDataTypesSheet: TTabSheet;
    Shape1: TShape;
    AllDataTypesTV: TTreeView;
    TabsPnl: TPanel;
    Tabs2Img: TImage;
    TabsImg: TImage;
    OptionsImg: TImage;
    CommonDatatypesPBox: TPaintBox;
    AllDatatypesPBox: TPaintBox;
    procedure FormResize(Sender: TObject);
    procedure FormCreate(Sender: TObject);

    procedure DisplayDataTypes(theModel: TEERModel);
    procedure CommonDataTypesListViewCustomDrawItem(
      Sender: TCustomListView; Item: TListItem;
      State: TCustomDrawState; var DefaultDraw: Boolean);
    procedure CommonDataTypesListViewDblClick(Sender: TObject);
    procedure CommonDataTypesListViewMouseDown(Sender: TObject;
      Button: TMouseButton; Shift: TShiftState; X, Y: Integer);
    procedure FormCloseQuery(Sender: TObject; var CanClose: Boolean);
    procedure FormDestroy(Sender: TObject);
    procedure FormShow(Sender: TObject);
    procedure DelSBtnClick(Sender: TObject);
    procedure AddSBtnClick(Sender: TObject);
    procedure OptionsImgClick(Sender: TObject);
    procedure CommonDataTypesListViewDragDrop(Sender, Source: TObject; X,
      Y: Integer);
    procedure CommonDataTypesListViewDragOver(Sender, Source: TObject; X,
      Y: Integer; State: TDragState; var Accept: Boolean);
    procedure AddDatatypetoCommonMIShow(Sender: TObject);
    procedure DelDatatypefromCommonDatatypesMIShow(Sender: TObject);
    procedure EditDatatypeMIShow(Sender: TObject);
    procedure DelDatatypefromCommonDatatypesMIClick(Sender: TObject);
    function GetActiveDatatype: TEERDatatype;
    procedure DeleteDatatypeMIClick(Sender: TObject);
    procedure AddDatatypetoCommonMIClick(Sender: TObject);
    procedure ReinitialMIClick(Sender: TObject);
    procedure ReplaceDatatypeMIClick(Sender: TObject);
    procedure FormDeactivate(Sender: TObject);
    procedure CommonDataTypesListViewMouseEnter(Sender: TObject);
    procedure AllDataTypesTVMouseEnter(Sender: TObject);
    procedure AllDataTypesTVMouseDown(Sender: TObject;
      Button: TMouseButton; Shift: TShiftState; X, Y: Integer);
    procedure CommonDatatypesPBoxPaint(Sender: TObject);
    procedure CommonDatatypesPBoxClick(Sender: TObject);
    procedure AllDatatypesPBoxClick(Sender: TObject);
  private
    FCommonModelIndices: array of Integer;
    procedure LayoutTabs;
    function CommonModelIndex(Item: TListItem): Integer;
    function GetCommonDrop(Source: TObject; X, Y: Integer;
      out FromIndex, ToIndex: Integer): Boolean;
  protected
    procedure FontChanged(Sender: TObject); override;
  public
    { Public declarations }
    EERModel: TEERModel;
  end;

var
  PaletteDataTypesForm: TPaletteDataTypesForm;

implementation

uses EditorDatatype, Main, MainDM, PaletteDataTypesReplace, LazUTF8, Math;

{$R *.lfm}

procedure TPaletteDataTypesForm.FormCreate(Sender: TObject);
begin
  DMMain.InitForm(self);

  PageControl.ShowTabs := False; // was tsNoTabs
  LayoutTabs;
  CommonDatatypesPBoxClick(self);
end;

procedure TPaletteDataTypesForm.FontChanged(Sender: TObject);
begin
  inherited FontChanged(Sender);
  if Assigned(AllDatatypesPBox) and not (csLoading in ComponentState) then
    LayoutTabs;
end;

procedure TPaletteDataTypesForm.FormResize(Sender: TObject);
begin
  OptionsImg.Left:=Width-OptionsImg.Width-1;
  OptionsImg.BringToFront;
end;

function DatatypeCaption(Datatype: TEERDatatype): string;
var i: Integer;
  Params: string;
begin
  Result:=Datatype.TypeName;
  if (Datatype.ParamCount<=0) or (Datatype.ParamCount>Length(Datatype.Param)) then
    Exit;

  Params:='(';
  for i:=0 to Datatype.ParamCount-1 do
  begin
    if i>0 then
      Params:=Params+', ';
    Params:=Params+UTF8Copy(Datatype.Param[i], 1, 3);
  end;
  Params:=Params+')';
  if not Datatype.ParamRequired then
    Params:='['+Params+']';
  Result:=Result+Params;
end;

procedure TPaletteDataTypesForm.DisplayDataTypes(theModel: TEERModel);
var i, j: integer;
  TheGroupNode, TheTypeNode: TTreeNode;
  TheListItem: TListItem;
  theDatatype: TEERDatatype;
  ExpandedNodes: TStringList;
begin
  ExpandedNodes:=TStringList.Create;
  try
    if(EERModel=theModel)then
    begin
      //Store expanded nodes
      for i:=0 to AllDataTypesTV.Items.Count-1 do
      begin
        if(AllDataTypesTV.Items[i].Expanded)then
          ExpandedNodes.Add(AllDataTypesTV.Items[i].Text);
      end;
    end
    else
      EERModel:=theModel;

    AllDataTypesTV.Items.Clear;

    CommonDataTypesListView.Items.Clear;

    if(theModel=nil)then
    begin
      {AddSBtn.Enabled:=False;
      DelSBtn.Enabled:=False;}
      Exit;
    end
    else
    begin
      {AddSBtn.Enabled:=True;
      DelSBtn.Enabled:=True;}
    end;

    //IDs can repeat and unresolved IDs have no row. Keep each row's model index.
    SetLength(FCommonModelIndices, theModel.CommonDataType.Count);
    for i:=0 to theModel.CommonDataType.Count-1 do
    begin
      theDatatype:=theModel.GetDataType(StrToInt(theModel.CommonDataType[i]));

      if(Assigned(theDatatype))then
      begin
        TheListItem:=CommonDataTypesListView.Items.Add;
        FCommonModelIndices[TheListItem.Index]:=i;
        TheListItem.Caption:=theDatatype.TypeName;
        TheListItem.ImageIndex:=theDatatype.group;
        TheListItem.Data:=theDatatype;
      end;
    end;

    //Display all Datatypes
    for i:=0 to theModel.DatatypeGroups.Count-1 do
    begin

      TheGroupNode:=AllDataTypesTV.Items.Add(nil, TEERDatatypeGroup(theModel.DatatypeGroups[i]).GroupName);
      TheGroupNode.ImageIndex:=TEERDatatypeGroup(theModel.DatatypeGroups[i]).IconNr-1;
      TheGroupNode.SelectedIndex:=TEERDatatypeGroup(theModel.DatatypeGroups[i]).IconNr-1;
      TheGroupNode.Data:=nil;

      for j:=0 to theModel.Datatypes.Count-1 do
      begin
        theDatatype:=TEERDatatype(theModel.Datatypes[j]);
        if theDatatype.group=i then
        begin
          TheTypeNode:=AllDataTypesTV.Items.AddChild(TheGroupNode, DatatypeCaption(theDatatype));
          TheTypeNode.ImageIndex:=TheGroupNode.ImageIndex;
          TheTypeNode.SelectedIndex:=TheGroupNode.SelectedIndex;
          TheTypeNode.Data:=theDatatype;
        end;
      end;
    end;

    //Re-expand tree
    if(ExpandedNodes.Count>0)then
      for i:=0 to ExpandedNodes.Count-1 do
      begin
        for j:=0 to AllDataTypesTV.Items.Count-1 do
          if(ExpandedNodes[i]=AllDataTypesTV.Items[j].Text)and
            (Not(AllDataTypesTV.Items[j].Expanded))then
            begin
              AllDataTypesTV.Items[j].Expanded:=True;
              break;
            end;
      end;
  finally
    ExpandedNodes.Free;
  end;
end;

procedure TPaletteDataTypesForm.CommonDataTypesListViewCustomDrawItem(
  Sender: TCustomListView; Item: TListItem;
  State: TCustomDrawState; var DefaultDraw: Boolean);
var
  Canvas: TCanvas;
  Rect: TRect;
begin
  Canvas := CommonDataTypesListView.Canvas;
  Rect := Item.DisplayRect(drBounds);

  with Canvas do
  begin
    Pen.Color:=clWhite;
    MoveTo(0, Rect.Top);
    LineTo(Rect.Right, Rect.Top);
    Pen.Color:=clBtnShadow;
    MoveTo(0, Rect.Bottom-1);
    LineTo(AllDataTypesTV.Width+30, Rect.Bottom-1);
  end;
end;

procedure TPaletteDataTypesForm.CommonDataTypesListViewDblClick(
  Sender: TObject);
begin
  if(GetActiveDatatype<>nil)then
  begin
    EditorDatatypeForm:=TEditorDatatypeForm.Create(Application.Mainform);
    try
      //Call the Datatype Editor
      EditorDatatypeForm.SetDataType(EERModel, GetActiveDatatype);

      EditorDatatypeForm.ShowModal;

      DisplayDataTypes(EERModel);
    finally
      EditorDatatypeForm.Free;
    end;

    Application.MainForm.SetFocus;
  end;


end;

procedure TPaletteDataTypesForm.CommonDataTypesListViewMouseDown(
  Sender: TObject; Button: TMouseButton; Shift: TShiftState; X,
  Y: Integer);
var theItem: TListItem;
begin
  theItem:=CommonDataTypesListView.GetItemAt(X, Y);
  if CommonModelIndex(theItem)<0 then
    theItem:=nil;

  // Double-click and menu actions use the selection, so clear it on a miss.
  CommonDataTypesListView.Selected:=theItem;
  if (Button=mbLeft) and (theItem<>nil) then
    CommonDataTypesListView.BeginDrag(False, 5);
end;

procedure TPaletteDataTypesForm.FormCloseQuery(Sender: TObject;
  var CanClose: Boolean);
begin
  CanClose:=False;

  Hide;

  TMainForm(Application.MainForm).DatatypesMI.Checked:=False;
end;

procedure TPaletteDataTypesForm.FormDestroy(Sender: TObject);
begin
  DMMain.SaveWinPos(self, False);
end;

procedure TPaletteDataTypesForm.FormShow(Sender: TObject);
begin
  DMMain.RestoreWinPos(self, False);
end;

procedure TPaletteDataTypesForm.DelSBtnClick(Sender: TObject);
begin
  if(PageControl.ActivePage=CommonDatatypesSheet)then
    DelDatatypefromCommonDatatypesMIClick(self)
  else if(PageControl.ActivePage=AllDataTypesSheet)then
    DeleteDatatypeMIClick(self);
end;

procedure TPaletteDataTypesForm.AddSBtnClick(Sender: TObject);
var newDT: TEERDatatype;
  i, newid: integer;
begin
  if(EERModel<>nil)then
  begin
    //Get next id
    newid:=1;
    for i:=0 to EERModel.Datatypes.Count-1 do
      if(newid<=TEERDatatype(EERModel.Datatypes[i]).id)then
        newid:=TEERDatatype(EERModel.Datatypes[i]).id+1;

    //add new Datatype
    //new(newDT);
    newDT:=TEERDatatype.Create(EERModel);
    try
      newDT.id:=newid;
      newDT.TypeName:=DMMain.GetTranslatedMessage('NewDatatype', 231);
      newDT.group:=4;
      newDT.description:=DMMain.GetTranslatedMessage('User defined Datatype.', 232);
      newDT.ParamCount:=0;
      newDT.OptionCount:=0;
      newDT.ParamRequired:=false;
      newDT.SynonymGroup:=0;
      EERModel.Datatypes.Add(newDT);
    except
      newDT.Free;
    end;

    if(PageControl.ActivePage=CommonDatatypesSheet)then
      EERModel.CommonDataType.Add(IntToStr(newid));

    DisplayDataTypes(EERModel);

    //Display new created datatype
    EditorDatatypeForm:=TEditorDatatypeForm.Create(Application.Mainform);
    try
      //Call the Datatype Editor
      EditorDatatypeForm.SetDataType(EERModel, newDT);

      EditorDatatypeForm.ShowModal;

      DisplayDataTypes(EERModel);
    finally
      EditorDatatypeForm.Free;
    end;

    Application.MainForm.SetFocus;
  end;
end;

procedure TPaletteDataTypesForm.OptionsImgClick(Sender: TObject);
begin
  DatatypesPopupMenu.Popup(Mouse.CursorPos.X, Mouse.CursorPos.Y);
end;

function TPaletteDataTypesForm.CommonModelIndex(Item: TListItem): Integer;
var Row, ID: Integer;
begin
  Result:=-1;
  if (EERModel=nil) or (Item=nil) or (Item.Data=nil) then
    Exit;

  Row:=Item.Index;
  if (Row<0) or (Row>=Length(FCommonModelIndices)) then
    Exit;

  Result:=FCommonModelIndices[Row];
  if (Result>=EERModel.CommonDataType.Count) or
    not TryStrToInt(EERModel.CommonDataType[Result], ID) or
    (EERModel.GetDataType(ID)<>Item.Data) then
    Result:=-1;
end;

function TPaletteDataTypesForm.GetCommonDrop(Source: TObject; X, Y: Integer;
  out FromIndex, ToIndex: Integer): Boolean;
var i: Integer;
begin
  Result:=False;
  if (Source<>CommonDataTypesListView) or
    not PtInRect(CommonDataTypesListView.ClientRect, Point(X, Y)) then
    Exit;

  FromIndex:=CommonModelIndex(CommonDataTypesListView.Selected);
  ToIndex:=CommonModelIndex(CommonDataTypesListView.GetItemAt(X, Y));
  if (FromIndex<0) or (ToIndex<0) then
    Exit;

  // Moving within a run of identical IDs leaves the saved order unchanged.
  for i:=Min(FromIndex, ToIndex) to Max(FromIndex, ToIndex)-1 do
    if EERModel.CommonDataType[i]<>EERModel.CommonDataType[i+1] then
      Exit(True);
end;

procedure TPaletteDataTypesForm.CommonDataTypesListViewDragDrop(Sender,
  Source: TObject; X, Y: Integer);
var FromIndex, ToIndex: Integer;
begin
  if not GetCommonDrop(Source, X, Y, FromIndex, ToIndex) then
    Exit;

  EERModel.CommonDataType.Move(FromIndex, ToIndex);
  EERModel.ModelHasChanged;
  DisplayDataTypes(EERModel);
end;

procedure TPaletteDataTypesForm.CommonDataTypesListViewDragOver(Sender,
  Source: TObject; X, Y: Integer; State: TDragState; var Accept: Boolean);
var FromIndex, ToIndex: Integer;
begin
  Accept:=GetCommonDrop(Source, X, Y, FromIndex, ToIndex);
end;

procedure TPaletteDataTypesForm.AddDatatypetoCommonMIShow(Sender: TObject);
begin
  if(PageControl.ActivePage=AllDataTypesSheet)and
    (AllDataTypesTV.Selected<>nil)then
    TMenuItem(Sender).Enabled:=Assigned(AllDataTypesTV.Selected.Data)
  else
    TMenuItem(Sender).Enabled:=False;
end;

procedure TPaletteDataTypesForm.DelDatatypefromCommonDatatypesMIShow(
  Sender: TObject);
begin
  TMenuItem(Sender).Enabled:=(PageControl.ActivePage=CommonDataTypesSheet);
end;

procedure TPaletteDataTypesForm.EditDatatypeMIShow(Sender: TObject);
begin
  if(PageControl.ActivePage=AllDataTypesSheet)and
    (AllDataTypesTV.Selected<>nil)then
    TMenuItem(Sender).Enabled:=Assigned(AllDataTypesTV.Selected.Data)
  else
    TMenuItem(Sender).Enabled:=False;

  if(PageControl.ActivePage=CommonDataTypesSheet)and
    (CommonDataTypesListView.Selected<>nil)then
    TMenuItem(Sender).Enabled:=True;
end;

function TPaletteDataTypesForm.GetActiveDatatype: TEERDatatype;
begin
  GetActiveDatatype:=nil;

  //Get id if CommonDatatypesSheet is active
  if(PageControl.ActivePage=CommonDatatypesSheet)and
    (CommonDataTypesListView.Selected<>nil)then
  begin
    if(Assigned(CommonDataTypesListView.Selected.Data))then
      GetActiveDatatype:=TEERDatatype(CommonDataTypesListView.Selected.Data);
  end;

  //Get id if AllDatatypesSheet is active
  if(PageControl.ActivePage=AllDatatypesSheet)and
    (AllDataTypesTV.Selected<>nil)then
  begin
    if(Assigned(AllDataTypesTV.Selected.Data))then
      GetActiveDatatype:=TEERDatatype(AllDataTypesTV.Selected.Data);
  end;
end;

procedure TPaletteDataTypesForm.DelDatatypefromCommonDatatypesMIClick(
  Sender: TObject);
var p: integer;
  theDT: TEERDatatype;
begin
  if PageControl.ActivePage=CommonDatatypesSheet then
    p:=CommonModelIndex(CommonDataTypesListView.Selected)
  else
  begin
    // All Types identifies only the datatype, so remove its first occurrence.
    theDT:=GetActiveDatatype;
    if theDT=nil then
      Exit;
    p:=EERModel.CommonDataType.IndexOf(IntToStr(theDT.id));
  end;

  if p<0 then
    Exit;

  EERModel.CommonDataType.Delete(p);
  EERModel.ModelHasChanged;
  DisplayDataTypes(EERModel);
end;

procedure TPaletteDataTypesForm.DeleteDatatypeMIClick(Sender: TObject);
var theDT: TEERDatatype;
  id, CommonID, i, j: integer;
begin
  theDT:=GetActiveDatatype;

  if(theDT<>nil)then
  begin
    if(theDT.id=EERModel.DefaultDataType)then
      ShowMessage(DMMain.GetTranslatedMessage('You cannot delete the default datatype of the model. '+#13#10+
        'Change the default datatype in the Model Options.', 233))
    else if(MessageDlg(DMMain.GetTranslatedMessage('Do you really want to delete the selected datatype %s?'+#13#10+
      'The datatype will be replaced by the default datatype if it is used in existing tables.', 234, theDT.TypeName),
      mtConfirmation, [mbYes, mbNo], 0)=mrYes)then
    begin
      id:=theDT.id;

      // Deleting the datatype invalidates every occurrence in Common.
      for i:=EERModel.CommonDataType.Count-1 downto 0 do
        if TryStrToInt(EERModel.CommonDataType[i], CommonID) and (CommonID=id) then
          EERModel.CommonDataType.Delete(i);

      //Replace datatype in Tables
      for i:=0 to EERModel.ComponentCount-1 do
      begin
        if(EERModel.Components[i].ClassnameIs('TEERTable'))then
        begin
          for j:=0 to TEERTable(EERModel.Components[i]).Columns.Count-1 do
          begin
            if(TEERColumn(TEERTable(EERModel.Components[i]).Columns[j]).idDatatype=id)then
              TEERColumn(TEERTable(EERModel.Components[i]).Columns[j]).idDatatype:=EERModel.DefaultDataType;
          end;
        end;
      end;

      //Remove from Datatypes
      EERModel.Datatypes.Delete(EERModel.Datatypes.IndexOf(theDT));
      EERModel.ModelHasChanged;

      DisplayDataTypes(EERModel);
      EERModel.Refresh;
    end;
  end;
end;

procedure TPaletteDataTypesForm.AddDatatypetoCommonMIClick(
  Sender: TObject);
begin
  if(PageControl.ActivePage=AllDatatypesSheet)then
  begin
    if(GetActiveDatatype<>nil)then
    begin
      EERModel.CommonDataType.Add(IntToStr(GetActiveDatatype.id));
      EERModel.ModelHasChanged;

      DisplayDataTypes(EERModel);
    end;
  end;
end;

procedure TPaletteDataTypesForm.ReinitialMIClick(Sender: TObject);
var i, j: integer;
begin
  if(MainForm.FActiveEERForm<>nil)then
    if(MessageDlg(DMMain.GetTranslatedMessage('Do you really want to reset the datatypes '+
        'to the initial configuration?'+#13#10+
        'Manual added datatypes will be replaced by the default datatype if they are used in existing tables.', 235),
        mtConfirmation, [mbYes, mbNo], 0)=mrYes)then
    begin
      EERModel.LoadDataTypesFromIniFile;

      //Replace datatype in Tables
      for i:=0 to EERModel.ComponentCount-1 do
      begin
        if(EERModel.Components[i].ClassnameIs('TEERTable'))then
        begin
          for j:=0 to TEERTable(EERModel.Components[i]).Columns.Count-1 do
          begin
            if(EERModel.GetDataType(TEERColumn(TEERTable(EERModel.Components[i]).Columns[j]).idDatatype)=nil)then
              TEERColumn(TEERTable(EERModel.Components[i]).Columns[j]).idDatatype:=EERModel.DefaultDataType;
          end;
        end;
      end;

      DisplayDataTypes(EERModel);
      EERModel.Refresh;
    end;
end;

procedure TPaletteDataTypesForm.ReplaceDatatypeMIClick(Sender: TObject);
begin
  if(MainForm.FActiveEERForm<>nil)then
  begin
    PaletteDataTypesReplaceForm:=TPaletteDataTypesReplaceForm.Create(Application.MainForm);
    try
      PaletteDataTypesReplaceForm.SetModel(EERModel);
      PaletteDataTypesReplaceForm.ShowModal;
    finally
      PaletteDataTypesReplaceForm.Free;
    end;
  end;
end;

procedure TPaletteDataTypesForm.FormDeactivate(Sender: TObject);
begin
  if(Visible)then
    if(Not(DMMain.IsFormStayingOnTop(self)))then
      sendCLXEvent(Application.MainForm.Handle, QCustomEvent_create(QEventType_RestoreStayOnTopForms, self));
end;

procedure TPaletteDataTypesForm.CommonDataTypesListViewMouseEnter(
  Sender: TObject);
begin
  CommonDataTypesListView.SetFocus;
end;

procedure TPaletteDataTypesForm.AllDataTypesTVMouseEnter(Sender: TObject);
begin
  AllDataTypesTV.SetFocus;
end;

procedure TPaletteDataTypesForm.AllDataTypesTVMouseDown(Sender: TObject;
  Button: TMouseButton; Shift: TShiftState; X, Y: Integer);
var theItem: TTreeNode;
begin
  theItem:=AllDataTypesTV.GetNodeAt(X, Y);
  if theItem<>nil then
    theItem.MakeVisible;
  AllDataTypesTV.Selected:=theItem;

  if (Button=mbLeft) and (theItem<>nil) and (theItem.Data<>nil) then
    AllDataTypesTV.BeginDrag(False, 5);
end;

procedure TPaletteDataTypesForm.LayoutTabs;
const
  // Both bitmaps use the same tab edges. Only blank background follows x=137.
  TabLeft = 4;
  TabSplit = 68;
  TabRight = 137;
  TabWidth = TabSplit-TabLeft;
var
  CommonSize, AllSize: TSize;
  W, H: Integer;

  function ScaledX(X: Integer): Integer;
  begin
    Result:=X*W div TabWidth;
  end;

begin
  CommonSize:=Canvas.TextExtent(DMMain.GetTranslatedMessage('', CommonDatatypesPBox.Tag));
  AllSize:=Canvas.TextExtent(DMMain.GetTranslatedMessage('', AllDatatypesPBox.Tag));
  // Leave room for the sloping edges and keep the last tab clear of Options.
  W:=EnsureRange(Max(CommonSize.cx, AllSize.cx)+20, TabWidth,
    OptionsImg.Left*TabWidth div TabRight);
  // The original strip has 12 pixels of text between the raised borders.
  H:=Max(TabsImg.Picture.Height, Max(CommonSize.cy, AllSize.cy)*TabsImg.Picture.Height div 12);
  TabsPnl.Height:=H;
  OptionsImg.Top:=(H-OptionsImg.Height) div 2;
  TabsImg.SetBounds(0, 0, ScaledX(TabsImg.Picture.Width), H);
  Tabs2Img.BoundsRect:=TabsImg.BoundsRect;
  CommonDatatypesPBox.SetBounds(ScaledX(TabLeft), 0, W, H);
  AllDatatypesPBox.SetBounds(ScaledX(TabSplit), 0, ScaledX(TabRight)-ScaledX(TabSplit), H);
end;

procedure TPaletteDataTypesForm.CommonDatatypesPBoxPaint(Sender: TObject);
var
  Tab: TPaintBox;
  S: string;
  Size: TSize;
begin
  Tab:=TPaintBox(Sender);
  S:=DMMain.GetTranslatedMessage('', Tab.Tag);
  Tab.Canvas.Brush.Style:=bsClear;
  Tab.Canvas.Font.Color:=clBlack;
  Size:=Tab.Canvas.TextExtent(S);
  while (Size.cx>Tab.Width-16) and (Tab.Canvas.Font.Size>1) do
  begin
    Tab.Canvas.Font.Size:=Tab.Canvas.Font.Size-1;
    Size:=Tab.Canvas.TextExtent(S);
  end;
  Tab.Canvas.TextOut((Tab.Width-Size.cx) div 2-4, (Tab.Height-Size.cy) div 2, S);
end;

procedure TPaletteDataTypesForm.CommonDatatypesPBoxClick(Sender: TObject);
begin
  TabsImg.BringToFront;
  CommonDatatypesPBox.BringToFront;
  AllDatatypesPBox.BringToFront;
  PageControl.ActivePage:=CommonDatatypesSheet;

  OptionsImg.BringToFront;
end;

procedure TPaletteDataTypesForm.AllDatatypesPBoxClick(Sender: TObject);
begin
  Tabs2Img.BringToFront;
  CommonDatatypesPBox.BringToFront;
  AllDatatypesPBox.BringToFront;
  PageControl.ActivePage:=AllDataTypesSheet;

  OptionsImg.BringToFront;
end;

end.
