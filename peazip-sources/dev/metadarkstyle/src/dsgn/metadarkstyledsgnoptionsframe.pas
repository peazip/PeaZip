unit MetaDarkStyleDSGNOptionsFrame;

{$mode ObjFPC}{$H+}

interface

uses
  Classes, SysUtils, Forms, Controls, StdCtrls, ComCtrls, ExtCtrls,
  IDEOptionsIntf,IDEOptEditorIntf,
  MetaDarkStyleDSGNOptions,uDarkStyleSchemes,uDarkStyleParams,uControlBordersFrame;

resourceString
  RSDarkStyleDSGNOptionsFrame='Dark style';


type

  { TDarkStyleDSGNOptionsFrame }

  TDarkStyleDSGNOptionsFrame = class(TAbstractIDEOptionsEditor)
    AppAppearanceGroup: TRadioGroup;
    ColorSchemeLabel: TLabel;
    CSComboBox: TComboBox;
    ButtonIndicatorGroup: TRadioGroup;
    CheckMarkGroup: TRadioGroup;
    PopupMenuBorderGroup: TRadioGroup;
    ControlBorderGroup: TRadioGroup;
    RestartLabel: TLabel;
    SettingsPages: TPageControl;
    AppearanceTab, BordersTab, PerControlBordersTab: TTabSheet;
    BorderScroll: TScrollBox;
    BorderSettings: TControlBordersFrame;
    TabSurfaceGroup: TRadioGroup;
    AlwaysUseNativeCheckBox: TCheckBox;
    LightFormDesignerCheckBox: TCheckBox;
    procedure IndicatorStyleChange(Sender: TObject);
    procedure NativeStyleChange(Sender: TObject);
  public
    function GetTitle: String; override;
    procedure Setup({%H-}ADialog: TAbstractOptionsEditorDialog); override;
    procedure ReadSettings({%H-}AOptions: TAbstractIDEOptions); override;
    procedure WriteSettings({%H-}AOptions: TAbstractIDEOptions); override;
    procedure RestoreSettings({%H-}AOptions: TAbstractIDEOptions); override;
    class function SupportedOptionsClass: TAbstractIDEOptionsClass; override;
  end;

implementation

{$R *.lfm}

function TDarkStyleDSGNOptionsFrame.GetTitle: String;
begin
  result:=RSDarkStyleDSGNOptionsFrame;
end;

procedure TDarkStyleDSGNOptionsFrame.IndicatorStyleChange(Sender: TObject);
var
  Scheme: TDSColors;
begin
  Scheme:=GetScheme(CSComboBox.Text);
  CheckMarkGroup.Enabled:=(ButtonIndicatorGroup.ItemIndex=Ord(bisWindows)) or
    ((ButtonIndicatorGroup.ItemIndex=Ord(bisScheme)) and
      not Scheme.DrawControl.CustomDrawCheckBoxRadioButtons);
end;

procedure TDarkStyleDSGNOptionsFrame.NativeStyleChange(Sender: TObject);
begin
  TabSurfaceGroup.Enabled:=not AlwaysUseNativeCheckBox.Checked;
end;

procedure TDarkStyleDSGNOptionsFrame.Setup({%H-}ADialog: TAbstractOptionsEditorDialog);
var
  i:TAppModeOpt;
  Style:TButtonIndicatorStyle;
  CheckMark:TMetaDarkStyleCheckMark;
  PopupBorder:TPopupMenuBorderSetting;
  Border:TDarkControlBorderStyle;
  TabSurface:TTabSurfaceStyle;
  itr:TSchemes.TIterator;
begin
  {$IFNDEF LCLWin32}
  LightFormDesignerCheckBox.Enabled:=False;
  {$ENDIF}
  AppAppearanceGroup.Items.Clear;
  for i:=low(AppModeOptStr) to high(AppModeOptStr) do
    AppAppearanceGroup.Items.Add(AppModeOptLocalizedStr[i]);
  ButtonIndicatorGroup.Items.Clear;
  for Style:=Low(TButtonIndicatorStyle) to High(TButtonIndicatorStyle) do
    ButtonIndicatorGroup.Items.Add(ButtonIndicatorStyleNames[Style]);
  CheckMarkGroup.Items.Clear;
  for CheckMark:=Low(TMetaDarkStyleCheckMark) to High(TMetaDarkStyleCheckMark) do
    CheckMarkGroup.Items.Add(CheckMarkNames[CheckMark]);
  PopupMenuBorderGroup.Items.Clear;
  for PopupBorder:=Low(TPopupMenuBorderSetting) to High(TPopupMenuBorderSetting) do
    PopupMenuBorderGroup.Items.Add(PopupMenuBorderSettingNames[PopupBorder]);
  ControlBorderGroup.Items.Clear;
  for Border:=Low(TDarkControlBorderStyle) to High(TDarkControlBorderStyle) do
    ControlBorderGroup.Items.Add(ControlBorderStyleNames[Border]);
  TabSurfaceGroup.Items.Clear;
  for TabSurface:=Low(TTabSurfaceStyle) to High(TTabSurfaceStyle) do
    TabSurfaceGroup.Items.Add(TabSurfaceStyleNames[TabSurface]);
  CSComboBox.Items.Clear;
  CSComboBox.Items.Add('Dark');
  if Schemes<>nil then begin
    itr:=Schemes.Min;
    if itr<>nil then repeat
      CSComboBox.Items.Add(itr.Data.Value.Name);
    until not itr.Next;
    itr.free;
  end;
end;

procedure TDarkStyleDSGNOptionsFrame.ReadSettings({%H-}AOptions: TAbstractIDEOptions);
begin
  RestoreSettings(AOptions);
end;

procedure TDarkStyleDSGNOptionsFrame.WriteSettings({%H-}AOptions: TAbstractIDEOptions);
begin
  if AppAppearanceGroup.ItemIndex >= 0 then
    MetaDarkStyleDSGNOpt.AppMode:=TAppModeOpt(AppAppearanceGroup.ItemIndex);
  if CSComboBox.ItemIndex >= 0 then
    MetaDarkStyleDSGNOpt.ColorScheme:=CSComboBox.Items[CSComboBox.ItemIndex];
  if ButtonIndicatorGroup.ItemIndex >= 0 then
    MetaDarkStyleDSGNOpt.ButtonIndicatorStyle:=TButtonIndicatorStyle(ButtonIndicatorGroup.ItemIndex);
  if CheckMarkGroup.ItemIndex >= 0 then
    MetaDarkStyleDSGNOpt.CheckMark:=TMetaDarkStyleCheckMark(CheckMarkGroup.ItemIndex);
  if PopupMenuBorderGroup.ItemIndex >= 0 then
    MetaDarkStyleDSGNOpt.PopupMenuBorderSetting:=TPopupMenuBorderSetting(PopupMenuBorderGroup.ItemIndex);
  if ControlBorderGroup.ItemIndex >= 0 then
    MetaDarkStyleDSGNOpt.ControlBorderStyle:=TDarkControlBorderStyle(ControlBorderGroup.ItemIndex);
  MetaDarkStyleDSGNOpt.ControlBorders:=BorderSettings.Styles;
  if TabSurfaceGroup.ItemIndex >= 0 then
    MetaDarkStyleDSGNOpt.TabSurfaceStyle:=TTabSurfaceStyle(TabSurfaceGroup.ItemIndex);
  MetaDarkStyleDSGNOpt.AlwaysUseNative:=AlwaysUseNativeCheckBox.Checked;
  MetaDarkStyleDSGNOpt.LightFormDesigner:=LightFormDesignerCheckBox.Checked;
  if MetaDarkStyleDSGNOpt.Modified then
    MetaDarkStyleDSGNOpt.SaveSafe;
end;

procedure TDarkStyleDSGNOptionsFrame.RestoreSettings({%H-}AOptions: TAbstractIDEOptions);
begin
  AppAppearanceGroup.ItemIndex:=ord(MetaDarkStyleDSGNOpt.AppMode);
  ButtonIndicatorGroup.ItemIndex:=Ord(MetaDarkStyleDSGNOpt.ButtonIndicatorStyle);
  CheckMarkGroup.ItemIndex:=Ord(MetaDarkStyleDSGNOpt.CheckMark);
  PopupMenuBorderGroup.ItemIndex:=Ord(MetaDarkStyleDSGNOpt.PopupMenuBorderSetting);
  ControlBorderGroup.ItemIndex:=Ord(MetaDarkStyleDSGNOpt.ControlBorderStyle);
  BorderSettings.Styles:=MetaDarkStyleDSGNOpt.ControlBorders;
  TabSurfaceGroup.ItemIndex:=Ord(MetaDarkStyleDSGNOpt.TabSurfaceStyle);
  AlwaysUseNativeCheckBox.Checked:=MetaDarkStyleDSGNOpt.AlwaysUseNative;
  LightFormDesignerCheckBox.Checked:=MetaDarkStyleDSGNOpt.LightFormDesigner;
  CSComboBox.ItemIndex:=CSComboBox.Items.IndexOf(MetaDarkStyleDSGNOpt.ColorScheme);
  if CSComboBox.ItemIndex < 0 then
    CSComboBox.ItemIndex:=0;
  IndicatorStyleChange(nil);
  NativeStyleChange(nil);
end;

class function TDarkStyleDSGNOptionsFrame.SupportedOptionsClass: TAbstractIDEOptionsClass;
begin
  Result:=IDEEditorGroups.GetByIndex(GroupEnvironment)^.GroupClass;
end;

end.

