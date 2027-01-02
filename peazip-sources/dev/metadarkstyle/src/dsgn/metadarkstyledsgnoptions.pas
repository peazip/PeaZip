unit MetaDarkStyleDSGNOptions;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils,
  LazConfigStorage, LazFileUtils, LazFileCache,
  LazLoggerBase, ComCtrls, Graphics,
  BaseIDEIntf,uDarkStyleParams;

const
  amOptAllowDarkName='Allow dark';
  amOptForceDarkName='Force dark';
  amOptForceLightName='Force light';
resourcestring
  RSamOptAllowDarkName='Follow Windows';
  RSamOptForceDarkName='Dark';
  RSamOptForceLightName='Light';
  RSIndicatorScheme='Use color scheme';
  RSIndicatorWindows='Windows';
  RSIndicatorMetaDarkStyle='MetaDarkStyle';
  RSCheckMarkRegular='Regular';
  RSCheckMarkBold='Bold';
  RSBorderNative='Native';
  RSBorderPalette='Palette';
  RSBorderNone='None';
  RSBorderOriginal='Original';
  RSSurfaceLightFill='Light fill';
  RSSurfaceDarkFill='Dark fill';
  RSSurfaceNoFill='Original (no fill)';

type
  TAppModeOpt=(amOptAllowDark,amOptForceDark,amOptForceLight);

const
  AppModeOptStr:array[TAppModeOpt] of String=(amOptAllowDarkName,amOptForceDarkName,amOptForceLightName);
  AppModeOptLocalizedStr:array[TAppModeOpt] of String=(RSamOptAllowDarkName,RSamOptForceDarkName,RSamOptForceLightName);
  ButtonIndicatorStyleNames:array[TButtonIndicatorStyle] of String=(
    RSIndicatorScheme,RSIndicatorWindows,RSIndicatorMetaDarkStyle);
  CheckMarkNames:array[TMetaDarkStyleCheckMark] of String=(
    RSIndicatorScheme,RSCheckMarkRegular,RSCheckMarkBold);
  PopupMenuBorderSettingNames:array[TPopupMenuBorderSetting] of String=(
    RSIndicatorScheme,RSBorderNative,RSBorderPalette,RSBorderNone);
  ControlBorderStyleNames:array[TDarkControlBorderStyle] of String=(
    RSIndicatorScheme,RSBorderNative,RSBorderPalette,RSBorderNone,RSBorderOriginal);
  TabSurfaceStyleNames:array[TTabSurfaceStyle] of String=(
    RSIndicatorScheme,RSSurfaceLightFill,RSSurfaceDarkFill,RSSurfaceNoFill);

type

  TMetaDarkStyleDSGNOptions=class
  private
    const
      DefaultAppMode:TAppModeOpt=amOptAllowDark;
      DefaultColorScheme:String='Dark';
      DefaultButtonIndicatorStyle:TButtonIndicatorStyle=bisScheme;
      DefaultCheckMark:TMetaDarkStyleCheckMark=mcmScheme;
      DefaultPopupMenuBorderSetting:TPopupMenuBorderSetting=pmbScheme;
      DefaultControlBorderStyle:TDarkControlBorderStyle=cbrsDefault;
      DefaultTabSurfaceStyle:TTabSurfaceStyle=tssDefault;
    var
      FAppMode:TAppModeOpt;
      FColorScheme:String;
      FButtonIndicatorStyle:TButtonIndicatorStyle;
      FCheckMark:TMetaDarkStyleCheckMark;
      FPopupMenuBorderSetting:TPopupMenuBorderSetting;
      FControlBorderStyle:TDarkControlBorderStyle;
      FControlBorders:TControlBorderStyles;
      FTabSurfaceStyle:TTabSurfaceStyle;
      FAlwaysUseNative:Boolean;
      FLightFormDesigner:Boolean;
      FChangeStamp:Integer;
      FLastSavedChangeStamp:Integer;
    procedure SetAppMode(AValue:TAppModeOpt);
    procedure SetColorScheme(AValue:String);
    procedure SetButtonIndicatorStyle(AValue:TButtonIndicatorStyle);
    procedure SetCheckMark(AValue:TMetaDarkStyleCheckMark);
    procedure SetPopupMenuBorderSetting(AValue:TPopupMenuBorderSetting);
    procedure SetControlBorderStyle(AValue:TDarkControlBorderStyle);
    procedure SetControlBorders(const AValue:TControlBorderStyles);
    procedure SetTabSurfaceStyle(AValue:TTabSurfaceStyle);
    procedure SetAlwaysUseNative(AValue:Boolean);
    procedure SetLightFormDesigner(AValue:Boolean);
    function GetModified:Boolean;
    procedure SetModified(AValue: Boolean);
    function Str2AppModeOpt(str:string):TAppModeOpt;
  public
    constructor Create;
    procedure SaveSafe;
    procedure LoadSafe;
    procedure SaveToFile(AFilename:String);
    procedure LoadFromFile(AFilename:String);
    procedure IncreaseChangeStamp;
  public
    property ChangeStamp:Integer read FChangeStamp;
    property Modified:Boolean read GetModified write SetModified;

    property AppMode:TAppModeOpt read FAppMode write SetAppMode;
    property ColorScheme:String  read FColorScheme write SetColorScheme;
    property ButtonIndicatorStyle:TButtonIndicatorStyle read FButtonIndicatorStyle write SetButtonIndicatorStyle;
    property CheckMark:TMetaDarkStyleCheckMark read FCheckMark write SetCheckMark;
    property PopupMenuBorderSetting:TPopupMenuBorderSetting read FPopupMenuBorderSetting write SetPopupMenuBorderSetting;
    property ControlBorderStyle:TDarkControlBorderStyle read FControlBorderStyle write SetControlBorderStyle;
    property ControlBorders:TControlBorderStyles read FControlBorders write SetControlBorders;
    property TabSurfaceStyle:TTabSurfaceStyle read FTabSurfaceStyle write SetTabSurfaceStyle;
    property AlwaysUseNative:Boolean read FAlwaysUseNative write SetAlwaysUseNative;
    property LightFormDesigner:Boolean read FLightFormDesigner write SetLightFormDesigner;
  end;

const
  MetaDarkStyleDSGNFileName='metadarkstyledsgnoptions.xml';

var
  MetaDarkStyleDSGNOpt: TMetaDarkStyleDSGNOptions = nil;

implementation

uses
  TypInfo;

{ TDockedOptions }

function TMetaDarkStyleDSGNOptions.GetModified:Boolean;
begin
  Result:=FLastSavedChangeStamp<>FChangeStamp;
end;

procedure TMetaDarkStyleDSGNOptions.SetModified(AValue:Boolean);
begin
  if AValue then
    IncreaseChangeStamp
  else
    FLastSavedChangeStamp:=FChangeStamp;
end;

procedure TMetaDarkStyleDSGNOptions.SetAppMode(AValue:TAppModeOpt);
begin
  if FAppMode=AValue then Exit;
  FAppMode:=AValue;
  IncreaseChangeStamp;
end;

procedure TMetaDarkStyleDSGNOptions.SetColorScheme(AValue:String);
begin
  if FColorScheme=AValue then Exit;
  FColorScheme:=AValue;
  IncreaseChangeStamp;
end;

procedure TMetaDarkStyleDSGNOptions.SetButtonIndicatorStyle(AValue:TButtonIndicatorStyle);
begin
  if FButtonIndicatorStyle=AValue then Exit;
  FButtonIndicatorStyle:=AValue;
  IncreaseChangeStamp;
end;

procedure TMetaDarkStyleDSGNOptions.SetCheckMark(AValue:TMetaDarkStyleCheckMark);
begin
  if FCheckMark=AValue then Exit;
  FCheckMark:=AValue;
  IncreaseChangeStamp;
end;

procedure TMetaDarkStyleDSGNOptions.SetPopupMenuBorderSetting(AValue:TPopupMenuBorderSetting);
begin
  if FPopupMenuBorderSetting=AValue then Exit;
  FPopupMenuBorderSetting:=AValue;
  IncreaseChangeStamp;
end;

procedure TMetaDarkStyleDSGNOptions.SetControlBorderStyle(AValue:TDarkControlBorderStyle);
begin
  if FControlBorderStyle=AValue then Exit;
  FControlBorderStyle:=AValue;
  IncreaseChangeStamp;
end;

procedure TMetaDarkStyleDSGNOptions.SetControlBorders(const AValue:TControlBorderStyles);
begin
  if CompareMem(@FControlBorders,@AValue,SizeOf(FControlBorders)) then Exit;
  FControlBorders:=AValue;
  IncreaseChangeStamp;
end;

procedure TMetaDarkStyleDSGNOptions.SetTabSurfaceStyle(AValue:TTabSurfaceStyle);
begin
  if FTabSurfaceStyle=AValue then Exit;
  FTabSurfaceStyle:=AValue;
  IncreaseChangeStamp;
end;

procedure TMetaDarkStyleDSGNOptions.SetAlwaysUseNative(AValue:Boolean);
begin
  if FAlwaysUseNative=AValue then Exit;
  FAlwaysUseNative:=AValue;
  IncreaseChangeStamp;
end;

procedure TMetaDarkStyleDSGNOptions.SetLightFormDesigner(AValue:Boolean);
begin
  if FLightFormDesigner=AValue then Exit;
  FLightFormDesigner:=AValue;
  IncreaseChangeStamp;
end;

constructor TMetaDarkStyleDSGNOptions.Create;
begin
  FAppMode:=DefaultAppMode;
  FColorScheme:=DefaultColorScheme;
  FButtonIndicatorStyle:=DefaultButtonIndicatorStyle;
  FCheckMark:=DefaultCheckMark;
  FPopupMenuBorderSetting:=DefaultPopupMenuBorderSetting;
  FControlBorderStyle:=DefaultControlBorderStyle;
  FTabSurfaceStyle:=DefaultTabSurfaceStyle;
  FChangeStamp:=LUInvalidChangeStamp+1;
  FLastSavedChangeStamp:=FChangeStamp;
end;

procedure TMetaDarkStyleDSGNOptions.SaveSafe;
begin
  try
    SaveToFile(MetaDarkStyleDSGNFileName);
    Modified:=False;
  except
    on E: Exception do
      DebugLn(['Error: (lazarus) [TMetaDarkStyleDSGNOptions.SaveSafe] ', E.Message]);
  end;
end;

procedure TMetaDarkStyleDSGNOptions.LoadSafe;
begin
  try
    LoadFromFile(MetaDarkStyleDSGNFileName);
  except
    on E: Exception do
      DebugLn(['Error: (lazarus) [TMetaDarkStyleDSGNOptions.LoadSafe] ', E.Message]);
  end;
  Modified:=False;
end;

procedure TMetaDarkStyleDSGNOptions.SaveToFile(AFilename: String);
var
  Cfg: TConfigStorage;
  Kind: TControlBorderKind;
begin
  Cfg:=GetIDEConfigStorage(AFilename,False);
  try
    Cfg.SetDeleteValue('AppMode/Value',AppModeOptStr[AppMode],AppModeOptStr[DefaultAppMode]);
    Cfg.SetDeleteValue('ColorScheme/Value',ColorScheme,DefaultColorScheme);
    Cfg.SetDeleteValue('ButtonIndicatorStyle/Value',Ord(ButtonIndicatorStyle),Ord(DefaultButtonIndicatorStyle));
    Cfg.SetDeleteValue('CheckMark/Value',Ord(CheckMark),Ord(DefaultCheckMark));
    Cfg.DeletePath('BoldCheckBoxMark');
    Cfg.SetDeleteValue('PopupMenuBorderStyle/Value',Ord(PopupMenuBorderSetting),Ord(DefaultPopupMenuBorderSetting));
    Cfg.SetDeleteValue('ControlBorderStyle/Value',Ord(ControlBorderStyle),Ord(DefaultControlBorderStyle));
    for Kind:=Low(Kind) to High(Kind) do
      Cfg.SetDeleteValue('ControlBorders/'+GetEnumName(TypeInfo(TControlBorderKind),Ord(Kind)),
        Ord(FControlBorders[Kind]),Ord(cbrsDefault));
    Cfg.SetDeleteValue('TabSurfaceStyle/Value',Ord(TabSurfaceStyle),Ord(DefaultTabSurfaceStyle));
    Cfg.SetDeleteValue('AlwaysUseNative/Value',AlwaysUseNative,False);
    Cfg.SetDeleteValue('LightFormDesigner/Value',LightFormDesigner,False);
  finally
    Cfg.Free;
  end;
end;

function TMetaDarkStyleDSGNOptions.Str2AppModeOpt(str:string):TAppModeOpt;
var
  i:TAppModeOpt;
begin
  for i:=low(AppModeOptStr) to high(AppModeOptStr) do
    if AppModeOptStr[i]=str then
      exit(i);
  result:=DefaultAppMode;
end;

procedure TMetaDarkStyleDSGNOptions.LoadFromFile(AFilename: String);
var
  Cfg: TConfigStorage;
  IndicatorStyle: Integer;
  CheckMarkIndex: Integer;
  BorderSetting: Integer;
  BorderStyle: Integer;
  Borders: TControlBorderStyles;
  Kind: TControlBorderKind;
  TabSurface: Integer;
  LegacyCheckMark: String;
begin
  Cfg := GetIDEConfigStorage(AFilename,True);
  try
    AppMode:= Str2AppModeOpt(Cfg.GetValue('AppMode/Value',AppModeOptStr[DefaultAppMode]));
    ColorScheme:= Cfg.GetValue('ColorScheme/Value',DefaultColorScheme);
    AlwaysUseNative:= Cfg.GetValue('AlwaysUseNative/Value',False);
    LightFormDesigner:= Cfg.GetValue('LightFormDesigner/Value',False);
    CheckMarkIndex:= Cfg.GetValue('CheckMark/Value',-1);
    CheckMark:=DefaultCheckMark;
    if (CheckMarkIndex >= Ord(Low(TMetaDarkStyleCheckMark))) and
       (CheckMarkIndex <= Ord(High(TMetaDarkStyleCheckMark))) then
      CheckMark:=TMetaDarkStyleCheckMark(CheckMarkIndex)
    else if CheckMarkIndex = -1 then
    begin
      LegacyCheckMark:=Cfg.GetValue('BoldCheckBoxMark/Value','');
      if SameText(LegacyCheckMark,'True') then
        CheckMark:=mcmBold
      else if SameText(LegacyCheckMark,'False') then
        CheckMark:=mcmRegular;
    end;
    IndicatorStyle:= Cfg.GetValue('ButtonIndicatorStyle/Value',Ord(DefaultButtonIndicatorStyle));
    if (IndicatorStyle >= Ord(Low(TButtonIndicatorStyle))) and
       (IndicatorStyle <= Ord(High(TButtonIndicatorStyle))) then
      ButtonIndicatorStyle:= TButtonIndicatorStyle(IndicatorStyle)
    else
      ButtonIndicatorStyle:= DefaultButtonIndicatorStyle;
    BorderSetting:= Cfg.GetValue('PopupMenuBorderStyle/Value',Ord(DefaultPopupMenuBorderSetting));
    if (BorderSetting >= Ord(Low(TPopupMenuBorderSetting))) and
       (BorderSetting <= Ord(High(TPopupMenuBorderSetting))) then
      PopupMenuBorderSetting:= TPopupMenuBorderSetting(BorderSetting)
    else
      PopupMenuBorderSetting:= DefaultPopupMenuBorderSetting;
    BorderStyle:= Cfg.GetValue('ControlBorderStyle/Value',Ord(DefaultControlBorderStyle));
    if (BorderStyle >= Ord(Low(TDarkControlBorderStyle))) and
       (BorderStyle <= Ord(High(TDarkControlBorderStyle))) then
      ControlBorderStyle:= TDarkControlBorderStyle(BorderStyle)
    else
      ControlBorderStyle:= DefaultControlBorderStyle;
    for Kind:=Low(Kind) to High(Kind) do
    begin
      BorderStyle:=Cfg.GetValue('ControlBorders/'+GetEnumName(TypeInfo(TControlBorderKind),Ord(Kind)),
        Ord(cbrsDefault));
      if (BorderStyle>=Ord(Low(TDarkControlBorderStyle))) and
         (BorderStyle<=Ord(High(TDarkControlBorderStyle))) then
        Borders[Kind]:=TDarkControlBorderStyle(BorderStyle)
      else
        Borders[Kind]:=cbrsDefault;
    end;
    ControlBorders:=Borders;
    TabSurface:= Cfg.GetValue('TabSurfaceStyle/Value',Ord(DefaultTabSurfaceStyle));
    if (TabSurface >= Ord(Low(TTabSurfaceStyle))) and
       (TabSurface <= Ord(High(TTabSurfaceStyle))) then
      TabSurfaceStyle:= TTabSurfaceStyle(TabSurface)
    else
      TabSurfaceStyle:= DefaultTabSurfaceStyle;
  finally
    Cfg.Free;
  end;
end;

procedure TMetaDarkStyleDSGNOptions.IncreaseChangeStamp;
begin
  LUIncreaseChangeStamp(FChangeStamp);
end;

end.

