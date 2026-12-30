unit frmWebsiteSettings;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, WebsiteModules, WebsiteModulesSettings, VirtualPropertyGrid,
  frmCustomColor, Forms, LCLType, Controls, PairSplitter, EditBtn, VirtualTrees,
  uBaseUnit, Graphics, uCustomControls;

type

  { TWebsiteSettingsEditItem }

  { working copy of the settings of one module, the grid edits this copy and
    it is committed to the live module settings only when the options dialog's
    "Apply" button is pressed }
  TWebsiteSettingsEditItem = class
  public
    Module: TModuleContainer;
    EditSettings: TWebsiteModuleSettings;
    constructor Create(const AModule: TModuleContainer);
    destructor Destroy; override;
  end;

  { TWebsiteSettingsForm }

  TWebsiteSettingsForm = class(TForm)
    edSearch: TCustomEditButton;
    edSearchProperty: TCustomEditButton;
    spMain: TPairSplitter;
    spList: TPairSplitterSide;
    spProps: TPairSplitterSide;
    vtWebsite: TVirtualStringTree;
    procedure edSearchButtonClick(Sender: TObject);
    procedure edSearchChange(Sender: TObject);
    procedure edSearchPropertyButtonClick(Sender: TObject);
    procedure edSearchPropertyChange(Sender: TObject);
    procedure FormCreate(Sender: TObject);
    procedure FormDestroy(Sender: TObject);
    procedure vtWebsiteBeforeCellPaint(Sender: TBaseVirtualTree;
      TargetCanvas: TCanvas; Node: PVirtualNode; Column: TColumnIndex;
      CellPaintMode: TVTCellPaintMode; CellRect: TRect; var ContentRect: TRect);
    procedure vtWebsiteCompareNodes(Sender: TBaseVirtualTree;
      Node1, Node2: PVirtualNode; Column: TColumnIndex; var Result: Integer);
    procedure vtWebsiteFocusChanged(Sender: TBaseVirtualTree;
      Node: PVirtualNode; Column: TColumnIndex);
    procedure vtWebsiteGetText(Sender: TBaseVirtualTree; Node: PVirtualNode;
      Column: TColumnIndex; TextType: TVSTTextType; var CellText: String);
    procedure SettingsViewPaintText(Sender: TBaseVirtualTree; const TargetCanvas: TCanvas;
      Node: PVirtualNode; Column: TColumnIndex; TextType: TVSTTextType);
    procedure SettingsViewKeyAction(Sender: TBaseVirtualTree; var CharCode: Word;
      var Shift: TShiftState; var DoDefault: Boolean);
    procedure SettingsViewMouseUp(Sender: TObject; Button: TMouseButton;
      Shift: TShiftState; X, Y: Integer);
  private 
    FWebsiteSettingsNode: PVirtualNode;
    FEditItems: TFPList;
    function GetEditSettings(AModule: TModuleContainer): TWebsiteModuleSettings;
    function FindEditSettings(AModule: TModuleContainer): TWebsiteModuleSettings;
    procedure ClearEditItems;
  public
    SettingsView: TVirtualPropertyGrid;
    procedure LoadWebsiteSettings;
    procedure ApplySettings;
  end;

var
  WebsiteSettingsForm: TWebsiteSettingsForm;

implementation

uses FMDOptions;

{$R *.lfm}

{ TWebsiteSettingsForm }

procedure TWebsiteSettingsForm.FormCreate(Sender: TObject);
begin
  FEditItems := TFPList.Create;
  AddVT(vtWebsite);
  SettingsView := TVirtualPropertyGrid.Create(Self);
  with SettingsView do
  begin
    Parent := spProps;
    Align := alClient;
    OnPaintText := @SettingsViewPaintText;
    OnKeyAction := @SettingsViewKeyAction;
    OnMouseUp := @SettingsViewMouseUp;;
    AutoFullExpand := True;
    CleanEnumName := True;
    Header.Columns[0].Width := 300;
  end;
end;

procedure TWebsiteSettingsForm.edSearchChange(Sender: TObject);
begin
  FilterVST(vtWebsite, edSearch.Text);
end;

procedure TWebsiteSettingsForm.edSearchPropertyButtonClick(Sender: TObject);
begin
  edSearchProperty.Clear;
end;

procedure TWebsiteSettingsForm.edSearchPropertyChange(Sender: TObject);
begin
  FilterVST(SettingsView, edSearchProperty.Text);
end;

procedure TWebsiteSettingsForm.edSearchButtonClick(Sender: TObject);
begin
  edSearch.Clear;
end;

procedure TWebsiteSettingsForm.FormDestroy(Sender: TObject);
begin
  ClearEditItems;
  FEditItems.Free;
  RemoveVT(vtWebsite);
end;

{ TWebsiteSettingsEditItem }

constructor TWebsiteSettingsEditItem.Create(const AModule: TModuleContainer);
begin
  inherited Create;
  Module := AModule;
  EditSettings := CloneWebsiteModuleSettings(AModule.Settings);
end;

destructor TWebsiteSettingsEditItem.Destroy;
begin
  EditSettings.Free;
  inherited Destroy;
end;

function TWebsiteSettingsForm.GetEditSettings(
  AModule: TModuleContainer): TWebsiteModuleSettings;
var
  item: TWebsiteSettingsEditItem;
begin
  Result := FindEditSettings(AModule);
  if Result <> nil then Exit;
  if AModule = nil then Exit;
  item := TWebsiteSettingsEditItem.Create(AModule);
  FEditItems.Add(item);
  Result := item.EditSettings;
end;

function TWebsiteSettingsForm.FindEditSettings(
  AModule: TModuleContainer): TWebsiteModuleSettings;
var
  i: Integer;
begin
  Result := nil;
  if AModule = nil then Exit;
  for i := 0 to FEditItems.Count - 1 do
    if TWebsiteSettingsEditItem(FEditItems[i]).Module = AModule then
      Exit(TWebsiteSettingsEditItem(FEditItems[i]).EditSettings);
end;

procedure TWebsiteSettingsForm.ClearEditItems;
var
  i: Integer;
begin
  for i := 0 to FEditItems.Count - 1 do
    TWebsiteSettingsEditItem(FEditItems[i]).Free;
  FEditItems.Clear;
end;

procedure TWebsiteSettingsForm.ApplySettings;
var
  i: Integer;
  m: TModuleContainer;
begin
  // commit the pending edits into the live module settings, this is the point
  // where they actually take effect
  for i := 0 to FEditItems.Count - 1 do
    with TWebsiteSettingsEditItem(FEditItems[i]) do
      if (Module <> nil) and (Module.Settings <> nil) and (EditSettings <> nil) then
        AssignWebsiteModuleSettings(EditSettings, Module.Settings);
  // drop the working copies, they are re-created from the now updated live
  // settings the next time a module is focused
  ClearEditItems;
  SettingsView.TIObject := nil;
  if FWebsiteSettingsNode <> nil then
  begin
    m := PModuleContainer(vtWebsite.GetNodeData(FWebsiteSettingsNode))^;
    SettingsView.TIObject := GetEditSettings(m);
  end;
end;

procedure TWebsiteSettingsForm.vtWebsiteBeforeCellPaint(
  Sender: TBaseVirtualTree; TargetCanvas: TCanvas; Node: PVirtualNode;
  Column: TColumnIndex; CellPaintMode: TVTCellPaintMode; CellRect: TRect;
  var ContentRect: TRect);
var
  module: PModuleContainer;
  s: TWebsiteModuleSettings;
begin
  if not(CellPaintMode = cpmPaint) then Exit;
  module := PModuleContainer(Sender.GetNodeData(Node));
  if Assigned(module) then
  begin
    // show the pending state of the dialog: the edit copy is what "Apply"
    // will commit, modules without an edit copy use the live settings
    s := FindEditSettings(module^);
    if ((s <> nil) and s.Enabled) or ((s = nil) and module^.Settings.Enabled) then
    begin
      TargetCanvas.Brush.Color := CL_BSEnabledWebsiteSettings;
      TargetCanvas.FillRect(CellRect);
    end;
  end;
end;

procedure TWebsiteSettingsForm.vtWebsiteCompareNodes(Sender: TBaseVirtualTree;
  Node1, Node2: PVirtualNode; Column: TColumnIndex; var Result: Integer);
begin
  Result := AnsiCompareStr(PModuleContainer(Sender.GetNodeData(Node1))^.Name,
    PModuleContainer(Sender.GetNodeData(Node2))^.Name);
end;

procedure TWebsiteSettingsForm.SettingsViewPaintText(Sender: TBaseVirtualTree;
  const TargetCanvas: TCanvas; Node: PVirtualNode; Column: TColumnIndex;
  TextType: TVSTTextType);
var
  s: TWebsiteModuleSettings;
begin
  // the grid edits a working copy of the settings, so the grey state must
  // follow that copy and not the live settings, otherwise the text stays
  // greyed until "Apply" commits the pending edit
  if SettingsView.TIObject is TWebsiteModuleSettings then
    s := TWebsiteModuleSettings(SettingsView.TIObject)
  else
    s := nil;
  if (s <> nil) and s.Enabled then
    TargetCanvas.Font.Color := clWindowText
  else
    TargetCanvas.Font.Color := clGrayText;
end;

procedure TWebsiteSettingsForm.SettingsViewKeyAction(Sender: TBaseVirtualTree;
  var CharCode: Word; var Shift: TShiftState; var DoDefault: Boolean);
begin
  if (CharCode = VK_SPACE) or (CharCode = VK_RETURN) then
  begin
    SettingsView.Invalidate;
    vtWebsite.Invalidate; // row highlight follows the pending state too
  end;
end;

procedure TWebsiteSettingsForm.SettingsViewMouseUp(Sender: TObject;
  Button: TMouseButton; Shift: TShiftState; X, Y: Integer);
var
  HitInfo: THitInfo;
begin
  if Button = mbLeft then
  begin
    SettingsView.GetHitTestInfoAt(X, Y, True, HitInfo);

    if (HitInfo.HitNode <> nil) and (HitInfo.HitNode^.CheckType = ctCheckBox) then
    begin
      SettingsView.Invalidate;
      vtWebsite.Invalidate; // row highlight follows the pending state too
    end;
  end;
end;

procedure TWebsiteSettingsForm.vtWebsiteFocusChanged(Sender: TBaseVirtualTree;
  Node: PVirtualNode; Column: TColumnIndex);
begin
  FWebsiteSettingsNode := Node;
  if Node = nil then
    SettingsView.TIObject := nil
  else
    // the grid edits a working copy of the settings, the changes are committed
    // to the live module settings when the options "Apply" button is pressed
    SettingsView.TIObject := GetEditSettings(PModuleContainer(Sender.GetNodeData(Node))^);
end;

procedure TWebsiteSettingsForm.vtWebsiteGetText(Sender: TBaseVirtualTree;
  Node: PVirtualNode; Column: TColumnIndex; TextType: TVSTTextType; var CellText: String);
begin
  CellText := PModuleContainer(Sender.GetNodeData(Node))^.Name;
end;

procedure TWebsiteSettingsForm.LoadWebsiteSettings;
var
  i: Integer;
  items: TStringList;
begin
  items := TStringList.Create;
  try
    items.OwnsObjects := False;
    items.Duplicates := dupIgnore;
    for i := Modules.Count - 1 downto 0 do
      if items.IndexOf(Modules[i].ID) = -1 then
        items.AddObject(Modules[i].ID, Modules[i]);

    vtWebsite.NodeDataSize := SizeOf(TModuleContainer);
    vtWebsite.BeginUpdate;
    for i := 0 to items.Count - 1 do
      vtWebsite.AddChild(nil, items.Objects[i]);
    vtWebsite.Sort(nil, 0, sdAscending, False);
    vtWebsite.EndUpdate;
  finally
    items.Free;
  end;
end;


end.
