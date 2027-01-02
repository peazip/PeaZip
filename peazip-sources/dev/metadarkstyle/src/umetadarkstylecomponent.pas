unit uMetaDarkStyleComponent;

{$mode objfpc}{$H+}

{$IF DEFINED(LCLWin32) OR (DEFINED(WINDOWS) AND (DEFINED(LCLQt5) OR DEFINED(LCLQt6)))}
{$DEFINE MDS_COMPONENT_SUPPORTED}
{$ENDIF}

interface

uses
  Classes, SysUtils, Graphics, LCLType, uDarkStyleParams;

type
  TMetaDarkStyleScheme = (mdsDark, mdsCustomDark);
  TMetaDarkStyleCheckMark = uDarkStyleParams.TMetaDarkStyleCheckMark;
  TMetaDarkStyleOverride = (mdoInherit, mdoEnabled, mdoDisabled);
  TMetaDarkStyleExpandSign = (mesInherit, mesControl, mesTheme, mesPlusMinus,
    mesArrow, mesArrowFill, mesAngleBracket);

const
  mcmScheme = uDarkStyleParams.mcmScheme;
  mcmRegular = uDarkStyleParams.mcmRegular;
  mcmBold = uDarkStyleParams.mcmBold;

type
  TMetaDarkStyle = class;

  TMetaDarkStyleColors = class(TPersistent)
  private
    FOwner: TMetaDarkStyle;
    FValues: TSysColors;
    function GetColor(Index: Integer): TColor;
    procedure SetColor(Index: Integer; Value: TColor);
    procedure ApplyTo(var Scheme: TDSColors);
  public
    constructor Create(AOwner: TMetaDarkStyle = nil);
    procedure Assign(Source: TPersistent); override;
    property Owner: TMetaDarkStyle read FOwner;
  published
    property Scrollbar: TColor index COLOR_SCROLLBAR read GetColor write SetColor default clDefault;
    property Desktop: TColor index COLOR_BACKGROUND read GetColor write SetColor default clDefault;
    property ActiveTitleBar: TColor index COLOR_ACTIVECAPTION read GetColor write SetColor default clDefault;
    property InactiveTitleBar: TColor index COLOR_INACTIVECAPTION read GetColor write SetColor default clDefault;
    property Menu: TColor index COLOR_MENU read GetColor write SetColor default clDefault;
    property ControlBackground: TColor index COLOR_WINDOW read GetColor write SetColor default clDefault;
    property WindowFrame: TColor index COLOR_WINDOWFRAME read GetColor write SetColor default clDefault;
    property MenuText: TColor index COLOR_MENUTEXT read GetColor write SetColor default clDefault;
    property ControlText: TColor index COLOR_WINDOWTEXT read GetColor write SetColor default clDefault;
    property ActiveTitleText: TColor index COLOR_CAPTIONTEXT read GetColor write SetColor default clDefault;
    property ControlOutline: TColor index COLOR_ACTIVEBORDER read GetColor write SetColor default clDefault;
    property InactiveWindowOutline: TColor index COLOR_INACTIVEBORDER read GetColor write SetColor default clDefault;
    property Workspace: TColor index COLOR_APPWORKSPACE read GetColor write SetColor default clDefault;
    property Selection: TColor index COLOR_HIGHLIGHT read GetColor write SetColor default clDefault;
    property SelectionText: TColor index COLOR_HIGHLIGHTTEXT read GetColor write SetColor default clDefault;
    property ButtonFace: TColor index COLOR_BTNFACE read GetColor write SetColor default clDefault;
    property ButtonShadow: TColor index COLOR_BTNSHADOW read GetColor write SetColor default clDefault;
    property DisabledText: TColor index COLOR_GRAYTEXT read GetColor write SetColor default clDefault;
    property ButtonText: TColor index COLOR_BTNTEXT read GetColor write SetColor default clDefault;
    property InactiveTitleText: TColor index COLOR_INACTIVECAPTIONTEXT read GetColor write SetColor default clDefault;
    property LightEdge: TColor index COLOR_BTNHIGHLIGHT read GetColor write SetColor default clDefault;
    property DeepShadow: TColor index COLOR_3DDKSHADOW read GetColor write SetColor default clDefault;
    property RaisedEdge: TColor index COLOR_3DLIGHT read GetColor write SetColor default clDefault;
    property TooltipText: TColor index COLOR_INFOTEXT read GetColor write SetColor default clDefault;
    property TooltipBackground: TColor index COLOR_INFOBK read GetColor write SetColor default clDefault;
    property ReservedColor25: TColor index 25 read GetColor write SetColor default clDefault;
    property HotLink: TColor index COLOR_HOTLIGHT read GetColor write SetColor default clDefault;
    property ActiveTitleGradient: TColor index COLOR_GRADIENTACTIVECAPTION read GetColor write SetColor default clDefault;
    property InactiveTitleGradient: TColor index COLOR_GRADIENTINACTIVECAPTION read GetColor write SetColor default clDefault;
    property MenuHighlight: TColor index COLOR_MENUHILIGHT read GetColor write SetColor default clDefault;
    property MenuBar: TColor index COLOR_MENUBAR read GetColor write SetColor default clDefault;
    property FormBackground: TColor index COLOR_FORM read GetColor write SetColor default clDefault;
  end;

  TMetaDarkStyleControlBorders = class(TPersistent)
  private
    FStyles: TControlBorderStyles;
    function GetStyle(Index: Integer): TDarkControlBorderStyle;
    procedure SetStyle(Index: Integer; Value: TDarkControlBorderStyle);
  public
    procedure Assign(Source: TPersistent); override;
    property Styles: TControlBorderStyles read FStyles write FStyles;
  published
    property Edits: TDarkControlBorderStyle index Ord(cbkEdit)
      read GetStyle write SetStyle default cbrsDefault;
    property SpinEdits: TDarkControlBorderStyle index Ord(cbkSpinEdit)
      read GetStyle write SetStyle default cbrsDefault;
    property Memos: TDarkControlBorderStyle index Ord(cbkMemo)
      read GetStyle write SetStyle default cbrsDefault;
    property ComboBoxes: TDarkControlBorderStyle index Ord(cbkComboBox)
      read GetStyle write SetStyle default cbrsDefault;
    property ComboDropdowns: TDarkControlBorderStyle index Ord(cbkComboList)
      read GetStyle write SetStyle default cbrsDefault;
    property ListBoxes: TDarkControlBorderStyle index Ord(cbkListBox)
      read GetStyle write SetStyle default cbrsDefault;
    property ListViews: TDarkControlBorderStyle index Ord(cbkListView)
      read GetStyle write SetStyle default cbrsDefault;
    property TreeViews: TDarkControlBorderStyle index Ord(cbkTreeView)
      read GetStyle write SetStyle default cbrsDefault;
    property ScrollBoxes: TDarkControlBorderStyle index Ord(cbkScrollBox)
      read GetStyle write SetStyle default cbrsDefault;
    property Grids: TDarkControlBorderStyle index Ord(cbkGrid)
      read GetStyle write SetStyle default cbrsDefault;
    property GroupBoxes: TDarkControlBorderStyle index Ord(cbkGroupBox)
      read GetStyle write SetStyle default cbrsDefault;
    property Tabs: TDarkControlBorderStyle index Ord(cbkTabs)
      read GetStyle write SetStyle default cbrsDefault;
    property OtherControls: TDarkControlBorderStyle index Ord(cbkOther)
      read GetStyle write SetStyle default cbrsDefault;
  end;

  TMetaDarkStyleControls = class(TPersistent)
  private
    FCustomScrollbars: TMetaDarkStyleOverride;
    FCustomPushButtons: TMetaDarkStyleOverride;
    FCustomComboBoxes: TMetaDarkStyleOverride;
    FCustomTreeSelection: TMetaDarkStyleOverride;
    FKeepTreeSelectionWithoutFocus: TMetaDarkStyleOverride;
    FHideOriginalContainerBorders: TMetaDarkStyleOverride;
    FTreeExpandSign: TMetaDarkStyleExpandSign;
    procedure ApplyTo(var Settings: TDrawControl);
  public
    procedure Assign(Source: TPersistent); override;
  published
    property CustomScrollbars: TMetaDarkStyleOverride read FCustomScrollbars
      write FCustomScrollbars default mdoInherit;
    property CustomPushButtons: TMetaDarkStyleOverride read FCustomPushButtons
      write FCustomPushButtons default mdoInherit;
    property CustomComboBoxes: TMetaDarkStyleOverride read FCustomComboBoxes
      write FCustomComboBoxes default mdoInherit;
    property CustomTreeSelection: TMetaDarkStyleOverride read FCustomTreeSelection
      write FCustomTreeSelection default mdoInherit;
    property KeepTreeSelectionWithoutFocus: TMetaDarkStyleOverride read FKeepTreeSelectionWithoutFocus
      write FKeepTreeSelectionWithoutFocus default mdoInherit;
    property HideOriginalContainerBorders: TMetaDarkStyleOverride read FHideOriginalContainerBorders
      write FHideOriginalContainerBorders default mdoInherit;
    property TreeExpandSign: TMetaDarkStyleExpandSign read FTreeExpandSign
      write FTreeExpandSign default mesInherit;
  end;

  TMetaDarkStyle = class(TComponent)
  private
    FEnabled: Boolean;
    FAppMode: TPreferredAppMode;
    FColorScheme: TMetaDarkStyleScheme;
    FColors: TMetaDarkStyleColors;
    FSchemeFile: TFileName;
    FAlwaysUseNative: Boolean;
    FCheckBoxRadioButtonStyle: TButtonIndicatorStyle;
    FCheckMark: TMetaDarkStyleCheckMark;
    FControlBorderStyle: TDarkControlBorderStyle;
    FControlBorders: TMetaDarkStyleControlBorders;
    FControls: TMetaDarkStyleControls;
    FTabSurfaceStyle: TTabSurfaceStyle;
    FPopupMenuBorderStyle: TPopupMenuBorderSetting;
    procedure SetControlBorders(Value: TMetaDarkStyleControlBorders);
    procedure SetColors(Value: TMetaDarkStyleColors);
    procedure SetControls(Value: TMetaDarkStyleControls);
    procedure ReadButtonIndicatorStyle(Reader: TReader);
  protected
    procedure DefineProperties(Filer: TFiler); override;
    procedure Loaded; override;
  public
    constructor Create(AOwner: TComponent); override;
    destructor Destroy; override;
    procedure Apply;
    function BaseScheme(out Error: string; const ExecutableDirectory: string = ''): TDSColors;
    function ResolveScheme(out Error: string; const ExecutableDirectory: string = ''): TDSColors;
    property ButtonIndicatorStyle: TButtonIndicatorStyle read FCheckBoxRadioButtonStyle
      write FCheckBoxRadioButtonStyle; deprecated 'Use CheckBoxRadioButtonStyle';
  published
    property Enabled: Boolean read FEnabled write FEnabled default True;
    property AppMode: TPreferredAppMode read FAppMode write FAppMode default pamAllowDark;
    property ColorScheme: TMetaDarkStyleScheme read FColorScheme write FColorScheme default mdsDark;
    property Colors: TMetaDarkStyleColors read FColors write SetColors;
    property Controls: TMetaDarkStyleControls read FControls write SetControls;
    property SchemeFile: TFileName read FSchemeFile write FSchemeFile;
    property AlwaysUseNative: Boolean read FAlwaysUseNative write FAlwaysUseNative default False;
    property CheckBoxRadioButtonStyle: TButtonIndicatorStyle read FCheckBoxRadioButtonStyle
      write FCheckBoxRadioButtonStyle default bisScheme;
    property CheckMark: TMetaDarkStyleCheckMark read FCheckMark write FCheckMark default mcmScheme;
    property ControlBorderStyle: TDarkControlBorderStyle read FControlBorderStyle
      write FControlBorderStyle default cbrsDefault;
    property ControlBorders: TMetaDarkStyleControlBorders read FControlBorders write SetControlBorders;
    property TabSurfaceStyle: TTabSurfaceStyle read FTabSurfaceStyle
      write FTabSurfaceStyle default tssDefault;
    property PopupMenuBorderStyle: TPopupMenuBorderSetting read FPopupMenuBorderStyle
      write FPopupMenuBorderStyle default pmbScheme;
  end;

procedure Register;

implementation

uses
  ComCtrls, LazFileUtils, LazUTF8, uDarkStyleSchemes, uDarkStyleSchemesLoader,
  uDarkStyleSchemesAdditional,
{$IFDEF MDS_COMPONENT_SUPPORTED}
  LazLoggerBase, uMetaDarkStyle,
{$ENDIF}
  TypInfo;

constructor TMetaDarkStyleColors.Create(AOwner: TMetaDarkStyle);
var
  Index: Integer;
begin
  inherited Create;
  FOwner := AOwner;
  for Index := Low(FValues) to High(FValues) do
    FValues[Index] := clDefault;
end;

function TMetaDarkStyleColors.GetColor(Index: Integer): TColor;
begin
  Result := FValues[Index];
end;

procedure TMetaDarkStyleColors.SetColor(Index: Integer; Value: TColor);
begin
  if Value = clNone then Value := clDefault;
  FValues[Index] := Value;
end;

procedure TMetaDarkStyleColors.ApplyTo(var Scheme: TDSColors);
var
  Index: Integer;
begin
  for Index := Low(FValues) to High(FValues) do
    if FValues[Index] <> clDefault then
      Scheme.SysColor[Index] := ColorToRGB(FValues[Index]);
end;

procedure TMetaDarkStyleColors.Assign(Source: TPersistent);
begin
  if Source is TMetaDarkStyleColors then
    FValues := TMetaDarkStyleColors(Source).FValues
  else
    inherited Assign(Source);
end;

function TMetaDarkStyleControlBorders.GetStyle(Index: Integer): TDarkControlBorderStyle;
begin
  Result := FStyles[TControlBorderKind(Index)];
end;

procedure TMetaDarkStyleControlBorders.SetStyle(Index: Integer; Value: TDarkControlBorderStyle);
begin
  FStyles[TControlBorderKind(Index)] := Value;
end;

procedure TMetaDarkStyleControlBorders.Assign(Source: TPersistent);
begin
  if Source is TMetaDarkStyleControlBorders then
    FStyles := TMetaDarkStyleControlBorders(Source).FStyles
  else
    inherited Assign(Source);
end;

procedure TMetaDarkStyleControls.ApplyTo(var Settings: TDrawControl);

  procedure ApplyOverride(var Setting: Boolean; Override: TMetaDarkStyleOverride);
  begin
    if Override <> mdoInherit then Setting := Override = mdoEnabled;
  end;

begin
  ApplyOverride(Settings.CustomDrawScrollbars, CustomScrollbars);
  ApplyOverride(Settings.CustomDrawPushButtons, CustomPushButtons);
  ApplyOverride(Settings.CustomDrawComboBoxs, CustomComboBoxes);
  ApplyOverride(Settings.CustomDrawTreeViews, CustomTreeSelection);
  ApplyOverride(Settings.TreeViewDisableHideSelection, KeepTreeSelectionWithoutFocus);
  ApplyOverride(Settings.BorderStyleOverride, HideOriginalContainerBorders);
  if TreeExpandSign <> mesInherit then
    Settings.TreeViewExpandSignOverride := TreeExpandSign <> mesControl;
  case TreeExpandSign of
    mesTheme: Settings.TreeViewExpandSignValue := tvestTheme;
    mesPlusMinus: Settings.TreeViewExpandSignValue := tvestPlusMinus;
    mesArrow: Settings.TreeViewExpandSignValue := tvestArrow;
    mesArrowFill: Settings.TreeViewExpandSignValue := tvestArrowFill;
    mesAngleBracket: Settings.TreeViewExpandSignValue :=
      {$if declared(tvestAngleBracket)}tvestAngleBracket{$else}tvestArrow{$endif};
  end;
end;

procedure TMetaDarkStyleControls.Assign(Source: TPersistent);
begin
  if Source is TMetaDarkStyleControls then
    with TMetaDarkStyleControls(Source) do
    begin
      Self.FCustomScrollbars := FCustomScrollbars;
      Self.FCustomPushButtons := FCustomPushButtons;
      Self.FCustomComboBoxes := FCustomComboBoxes;
      Self.FCustomTreeSelection := FCustomTreeSelection;
      Self.FKeepTreeSelectionWithoutFocus := FKeepTreeSelectionWithoutFocus;
      Self.FHideOriginalContainerBorders := FHideOriginalContainerBorders;
      Self.FTreeExpandSign := FTreeExpandSign;
    end
  else
    inherited Assign(Source);
end;

constructor TMetaDarkStyle.Create(AOwner: TComponent);
begin
  inherited Create(AOwner);
  FColors := TMetaDarkStyleColors.Create(Self);
  FControlBorders := TMetaDarkStyleControlBorders.Create;
  FControls := TMetaDarkStyleControls.Create;
  FEnabled := True;
  FAppMode := pamAllowDark;
end;

destructor TMetaDarkStyle.Destroy;
begin
  FControls.Free;
  FControlBorders.Free;
  FColors.Free;
  inherited Destroy;
end;

procedure TMetaDarkStyle.SetColors(Value: TMetaDarkStyleColors);
begin
  FColors.Assign(Value);
end;

procedure TMetaDarkStyle.SetControlBorders(Value: TMetaDarkStyleControlBorders);
begin
  FControlBorders.Assign(Value);
end;

procedure TMetaDarkStyle.SetControls(Value: TMetaDarkStyleControls);
begin
  FControls.Assign(Value);
end;

procedure TMetaDarkStyle.ReadButtonIndicatorStyle(Reader: TReader);
var
  StyleName: string;
  Index: Integer;
begin
  StyleName := Reader.ReadIdent;
  Index := GetEnumValue(TypeInfo(TButtonIndicatorStyle), StyleName);
  if Index < 0 then
    raise EReadError.CreateFmt('Invalid checkbox and radio button style "%s".', [StyleName]);
  FCheckBoxRadioButtonStyle := TButtonIndicatorStyle(Index);
end;

procedure TMetaDarkStyle.DefineProperties(Filer: TFiler);
begin
  inherited DefineProperties(Filer);
  Filer.DefineProperty('ButtonIndicatorStyle', @ReadButtonIndicatorStyle, nil, False);
end;

procedure TMetaDarkStyle.Loaded;
begin
  inherited Loaded;
  Apply;
end;

function TMetaDarkStyle.BaseScheme(out Error: string;
  const ExecutableDirectory: string): TDSColors;
var
  FileScheme: TDSColors;
  Filename: string;
begin
  Error := '';
  case ColorScheme of
    mdsDark: Result := DefaultDark;
    mdsCustomDark:
      begin
        LoadLResources;
        Result := GetScheme('CustomDark');
      end;
  end;

  if SchemeFile <> '' then
  begin
    Filename := SchemeFile;
    if not FilenameIsAbsolute(Filename) then
      if ExecutableDirectory <> '' then
        Filename := AppendPathDelim(ExecutableDirectory) + Filename
      else
        Filename := ExtractFilePath(ParamStrUTF8(0)) + Filename;
    if ParseColorsFile(Filename, FileScheme, Error) then
      Result := FileScheme
    else
      Error := Format('Could not read "%s".%s%s', [Filename, LineEnding, Error]);
  end;
end;

function TMetaDarkStyle.ResolveScheme(out Error: string;
  const ExecutableDirectory: string): TDSColors;
begin
  Result := BaseScheme(Error, ExecutableDirectory);
  FControls.ApplyTo(Result.DrawControl);
  ApplyStyleOverrides(Result, CheckBoxRadioButtonStyle, CheckMark, ControlBorderStyle,
    PopupMenuBorderStyle, TabSurfaceStyle);
  ApplyControlBorderOverrides(Result, ControlBorders.Styles);
  Colors.ApplyTo(Result);
end;

procedure TMetaDarkStyle.Apply;
{$IFDEF MDS_COMPONENT_SUPPORTED}
var
  Scheme: TDSColors;
  Error: string;
{$ENDIF}
begin
{$IFDEF MDS_COMPONENT_SUPPORTED}
  if not Enabled or (csDesigning in ComponentState) then Exit;
  Scheme := ResolveScheme(Error);
  if Error <> '' then DebugLn(Error);
  ApplyMetaDarkStyle(Scheme, AppMode, AlwaysUseNative);
{$ENDIF}
end;

procedure Register;
begin
{$IFDEF MDS_COMPONENT_SUPPORTED}
  RegisterComponents('MetaDarkStyle', [TMetaDarkStyle]);
{$ENDIF}
end;

end.
