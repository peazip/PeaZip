{
  Double Commander
  -------------------------------------------------------------------------
  Windows dark style widgetset implementation

  Copyright (C) 2021-2024 Alexander Koblov (alexx2000@mail.ru)

  This library is free software; you can redistribute it and/or
  modify it under the terms of the GNU Lesser General Public
  License as published by the Free Software Foundation; either
  version 2.1 of the License, or (at your option) any later version
  with the following modification:

  As a special exception, the copyright holders of this library give you
  permission to link this library with independent modules to produce an
  executable, regardless of the license terms of these independent modules,and
  to copy and distribute the resulting executable under terms of your choice,
  provided that you also meet, for each linked independent module, the terms
  and conditions of the license of that module. An independent module is a
  module which is not derived from or based on this library. If you modify
  this library, you may extend this exception to your version of the library,
  but you are not obligated to do so. If you do not wish to do so, delete this
  exception statement from your version.

  This library is distributed in the hope that it will be useful,
  but WITHOUT ANY WARRANTY; without even the implied warranty of
  MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the GNU
  Lesser General Public License for more details.

  You should have received a copy of the GNU Lesser General Public
  License along with this program. If not, see <http://www.gnu.org/licenses/>.
}

unit uWin32WidgetSetDark;

{$mode objfpc}{$H+}
{$modeswitch advancedrecords}

interface

uses
  Controls,
  LCLVersion, uDarkStyleParams, uDarkStyleSchemes;

procedure ApplyDarkStyle;
procedure DarkFormChanged(Form: TObject);
procedure Initialize(const CS:TDSColors; AlwaysUseNative: Boolean = False;
  LightFormDesigner: Boolean = False);
procedure SetColorsScheme(Scheme:TDSColors);
procedure TryEnforceDarkStyleForCtrl(AWinControl: TWinControl);

implementation

uses
  Types, JwaWinUser, Classes, SysUtils, Win32Int, WSLCLClasses, Forms, Windows, Win32Proc, Menus,
  LCLType, Win32WSComCtrls, ComCtrls, LMessages, Win32WSStdCtrls,
  WSStdCtrls, Win32WSControls, StdCtrls, WSControls, Graphics, Themes, LazUTF8,
  UxTheme, Win32Themes, ExtCtrls, WSMenus, JwaWinGDI, FPImage, Math, uDarkStyle,
  WSComCtrls, CommCtrl, uImport, WSForms, Win32WSButtons, Buttons, Win32Extra,
  Win32WSForms, Win32WSSpin, WSSpin, Spin, Win32WSMenus, Dialogs, GraphUtil,
  gmap, gutil, TmSchema, InterfaceBase, Grids;

type
  TCustomGroupBoxDark = class(TCustomGroupBox);
  TCustomGridAccess = class(TCustomGrid);

type

    { TWin32WSWinControlDark }

    TWin32WSWinControlDark = class(TWin32WSWinControl)
    published
      class function CreateHandle(const AWinControl: TWinControl;
            const AParams: TCreateParams): HWND; override;
    end;

    { TWin32WSStatusBarDark }

    TWin32WSStatusBarDark = class(TWin32WSStatusBar)
    published
      class function CreateHandle(const AWinControl: TWinControl;
            const AParams: TCreateParams): HWND; override;
    end;

    { TWin32WSCustomComboBoxDark }

    TWin32WSCustomComboBoxDark = class(TWin32WSCustomComboBox)
    published
      class function CreateHandle(const AWinControl: TWinControl;
            const AParams: TCreateParams): HWND; override;
      class function GetDefaultColor(const AControl: TControl;
            const ADefaultColorType: TDefaultColorType): TColor; override;
    end;

    TWin32WSCustomEditDark = class(TWin32WSCustomEdit)
    published
      class function CreateHandle(const AWinControl: TWinControl;
            const AParams: TCreateParams): HWND; override;
    end;

    TWin32WSCustomFloatSpinEditDark = class(TWin32WSCustomFloatSpinEdit)
    published
      class function CreateHandle(const AWinControl: TWinControl;
            const AParams: TCreateParams): HWND; override;
    end;

    { TWin32WSCustomMemoDark }

    TWin32WSCustomMemoDark = class(TWin32WSCustomMemo)
    published
      class function CreateHandle(const AWinControl: TWinControl;
            const AParams: TCreateParams): HWND; override;
    end;

    { TWin32WSCustomListBoxDark }

    TWin32WSCustomListBoxDark = class(TWin32WSCustomListBox)
    published
      class function CreateHandle(const AWinControl: TWinControl;
            const AParams: TCreateParams): HWND; override;
    end;

    { TWin32WSCustomListViewDark }

    TWin32WSCustomListViewDark = class(TWin32WSCustomListView)
    published
      class function CreateHandle(const AWinControl: TWinControl;
            const AParams: TCreateParams): HWND; override;
    end;

    { TWin32WSScrollBoxDark }

    TWin32WSScrollBoxDark = class(TWin32WSScrollBox)
    published
      class function CreateHandle(const AWinControl: TWinControl;
            const AParams: TCreateParams): HWND; override;
    end;

    { TWin32WSCustomFormDark }

    TWin32WSCustomFormDark = class(TWin32WSCustomForm)
    published
      class function CreateHandle(const AWinControl: TWinControl;
            const AParams: TCreateParams): HWND; override;
    end;

    { TWin32WSTrackBarDark }

    TWin32WSTrackBarDark = class(TWin32WSTrackBar)
    published
      class function CreateHandle(const AWinControl: TWinControl;
            const AParams: TCreateParams): HWND; override;
      class procedure DefaultWndHandler(const AWinControl: TWinControl;
         var AMessage); override;
    end;

    TWin32WSCustomTabControlDark = class(TWin32WSCustomTabControl)
    published
      class function CreateHandle(const AWinControl: TWinControl;
            const AParams: TCreateParams): HWND; override;
    end;

    { TWin32WSPopupMenuDark }

    TWin32WSPopupMenuDark = class(TWin32WSPopupMenu)
    published
      class procedure Popup(const APopupMenu: TPopupMenu; const X, Y: integer); override;
    end;

const
  ID_SUB_LISTBOX     = 2;
  ID_SUB_COMBOBOX    = 3;
  ID_SUB_STATUSBAR   = 4;
  ID_SUB_TRACKBAR    = 5;
  ID_SUB_LISTVIEW    = 6;
  ID_SUB_CONTROLBORDER = 7;
  ID_SUB_COMBOLISTBORDER = 9;
  ID_SUB_LIGHTDESIGNER = 10;
  ID_SUB_TABCONTROL = 11;

const
  themelib = 'uxtheme.dll';

const
  VSCLASS_DARK_EDIT      = 'DarkMode_CFD::Edit';
  VSCLASS_DARK_TAB1      = 'BrowserTab::Tab';
  VSCLASS_DARK_TAB2      = 'DarkMode_DarkTheme::Tab';
  VSCLASS_DARK_BUTTON    = 'DarkMode_Explorer::Button';
  VSCLASS_DARK_COMBOBOX  = 'DarkMode_CFD::Combobox';
  VSCLASS_DARK_SCROLLBAR = 'DarkMode_Explorer::ScrollBar';
  VSCLASS_DARK_HEADER    = 'Header';
  VSCLASS_PROGRESS_INDER = 'Indeterminate::Progress';

const
  MDL_MENU_SUBMENU     = #$EE#$A5#$B0; // $E970

  MDL_RADIO_FILLED     = #$EE#$A8#$BB; // $EA3B
  MDL_RADIO_CHECKED    = #$EE#$A4#$95; // $E915
  MDL_RADIO_OUTLINE    = #$EE#$A8#$BA; // $EA3A

  MDL_CHECKBOX_FILLED  = #$EE#$9C#$BB; // $E73B
  MDL_CHECKBOX_CHECKED = #$EE#$9C#$BE; // $E73E
  MDL_CHECKBOX_GRAYED  = #$EE#$9C#$BC; // $E73C
  MDL_CHECKBOX_OUTLINE = #$EE#$9C#$B9; // $E739

  MDL_SCROLLBOX_BTNLEFT  = #$EE#$B7#$99; // $E00E
  MDL_SCROLLBOX_BTNRIGHT = #$EE#$B7#$9A; // $E00F
  MDL_SCROLLBOX_BTNUP    = #$EE#$B7#$9B; // $E010
  MDL_SCROLLBOX_BTNDOWN  = #$EE#$B7#$9C; // $E011

  MDL_COMBOBOX_BTNDOWN  = #$EE#$A5#$B2; // $E972

type
  TThemeClassMap = specialize TMap<HTHEME, LPCWSTR, specialize TLess<HTHEME>>;
  TLightDesigner = class
    procedure AttachWindow(Data: PtrInt);
  end;

var
  ThemeClass: TThemeClassMap = nil;
  Win32Theme: TWin32ThemeServices;
  OldUpDownWndProc: Windows.WNDPROC;
  CustomFormWndProc: Windows.WNDPROC;
  SysColor: TSysColors;
  SysColorBrush: array[0..COLOR_ENDCOLORS] of HBRUSH;
  DrawControl: TDrawControl;
  UseNativeDrawing: Boolean;
  LightDesigner: TLightDesigner;
  DefSubclassProc: function(hWnd: HWND; uMsg: UINT; wParam: WPARAM; lParam: LPARAM): LRESULT; stdcall;
  SetWindowSubclass: function(hWnd: HWND; pfnSubclass: SUBCLASSPROC; uIdSubclass: UINT_PTR; dwRefData: DWORD_PTR): BOOL; stdcall;
  RemoveWindowSubclass: function(hWnd: HWND; pfnSubclass: SUBCLASSPROC; uIdSubclass: UINT_PTR): BOOL; stdcall;
  VSCLASS_DARK_TAB:PWideChar;

var
  TrampolineOpenThemeData: function(hwnd: HWND; pszClassList: LPCWSTR): HTHEME; stdcall =  nil;
  TrampolineOpenNCThemeData: function(hwnd: HWND; pszClassList: LPCWSTR): HTHEME; stdcall =  nil;
  TrampolineDrawThemeText: function(hTheme: HTHEME; hdc: HDC; iPartId, iStateId: Integer; pszText: LPCWSTR; iCharCount: Integer;
                                    dwTextFlags, dwTextFlags2: DWORD; const pRect: TRect): HRESULT; stdcall = nil;
  TrampolineDrawThemeBackground: function(hTheme: HTHEME; hdc: HDC; iPartId, iStateId: Integer; const pRect: TRect; pClipRect: Pointer): HRESULT; stdcall =  nil;
  NativeDrawEdge: function(DC: HDC; var Bounds: TRect; Edge, Flags: UINT): BOOL; stdcall;
  NativeDrawFrameControl: function(DC: HDC; Bounds: PRect; FrameType, Flags: UINT): BOOL; stdcall;
  NativeGetSysColor: function(Index: Integer): DWORD; stdcall;
  NativeGetSysColorBrush: function(Index: Integer): HBRUSH; stdcall;
  NativeSelectObject: function(DC: HDC; Obj: HGDIOBJ): HGDIOBJ; stdcall;
  NativeFillRect: function(DC: HDC; const Bounds: TRect; Brush: HBRUSH): Integer; stdcall;
  NativeFrameRect: function(DC: HDC; const Bounds: TRect; Brush: HBRUSH): Integer; stdcall;

threadvar
  PaintingLightDesigner: Boolean;
  LightBackgroundForm: TCustomForm;
  PaintingTabControl: TCustomTabControl;

function IsLightDesignerControl(Control: TControl): Boolean;
begin
  Result:= Assigned(LightDesigner) and Assigned(Control) and
    ((Control.ComponentState * [csDesigning, csDesignInstance] <> []) or
     ((Control is TCustomForm) and Assigned(TCustomForm(Control).Designer)));
end;

function IsLightDesignerWindow(Window: HWND): Boolean;
var
  Info: PWin32WindowInfo;
begin
  if Assigned(LightDesigner) then
    while Window <> 0 do
    begin
      Info:= GetWin32WindowInfo(Window);
      if Assigned(Info) and IsLightDesignerControl(Info^.WinControl) then Exit(True);
      Window:= GetAncestor(Window, GA_PARENT);
    end;
  Result:= False;
end;

function LightSystemBrush(Brush: HBRUSH): HBRUSH;
var
  Index: Integer;
begin
  if PaintingLightDesigner and (Brush <> 0) then
    for Index:= Low(SysColorBrush) to High(SysColorBrush) do
      if Brush = SysColorBrush[Index] then
        Exit(NativeGetSysColorBrush(Index));
  Result:= Brush;
end;

function SelectObjectForPaint(DC: HDC; Obj: HGDIOBJ): HGDIOBJ; stdcall;
begin
  Result:= NativeSelectObject(DC, LightSystemBrush(Obj));
end;

function FillRectForPaint(DC: HDC; const Bounds: TRect; Brush: HBRUSH): Integer; stdcall;
var
  ColorIndex: Integer;
begin
  if Assigned(LightBackgroundForm) and (Bounds.Left = 0) and (Bounds.Top = 0) and
     (Bounds.Right = LightBackgroundForm.Width) and (Bounds.Bottom = LightBackgroundForm.Height) and
     (LightBackgroundForm.Brush.Style = bsSolid) then
  begin
    ColorIndex:= SysColorToSysColorIndex(LightBackgroundForm.Brush.Color);
    if ColorIndex = COLOR_FORM then ColorIndex:= COLOR_BTNFACE;
    if (ColorIndex >= 0) and (ColorIndex < COLOR_FORM) then
      Exit(NativeFillRect(DC, Bounds, NativeGetSysColorBrush(ColorIndex)));
  end;
  Result:= NativeFillRect(DC, Bounds, LightSystemBrush(Brush));
end;

function FrameRectForPaint(DC: HDC; const Bounds: TRect; Brush: HBRUSH): Integer; stdcall;
begin
  Result:= NativeFrameRect(DC, Bounds, LightSystemBrush(Brush));
end;

function LightDesignerWindowProc(Window: HWND; Msg: UINT; wParam: Windows.WPARAM;
  lParam: Windows.LPARAM; uISubClass: UINT_PTR; dwRefData: DWORD_PTR): LRESULT; stdcall;
var
  WasLight: Boolean;
  PreviousForm: TCustomForm;
  Control: TWinControl;
begin
  case Msg of
    WM_ERASEBKGND, WM_PAINT, WM_PRINT, WM_PRINTCLIENT,
    WM_CTLCOLORMSGBOX..WM_CTLCOLORSTATIC: ;
    WM_NCDESTROY:
      begin
        RemoveWindowSubclass(Window, @uWin32WidgetSetDark.LightDesignerWindowProc, uISubClass);
        Exit(DefSubclassProc(Window, Msg, wParam, lParam));
      end;
    else
      Exit(DefSubclassProc(Window, Msg, wParam, lParam));
  end;
  WasLight:= PaintingLightDesigner;
  PreviousForm:= LightBackgroundForm;
  PaintingLightDesigner:= True;
  try
    case Msg of
      WM_ERASEBKGND, WM_PAINT, WM_PRINT, WM_PRINTCLIENT:
        begin
          Control:= GetWin32WindowInfo(Window)^.WinControl;
          if Control is TCustomForm then
            LightBackgroundForm:= TCustomForm(Control)
          else
            LightBackgroundForm:= nil;
        end;
    end;
    Result:= DefSubclassProc(Window, Msg, wParam, lParam);
    if (Msg >= WM_CTLCOLORMSGBOX) and (Msg <= WM_CTLCOLORSTATIC) then
      Result:= LightSystemBrush(HBRUSH(Result));
  finally
    LightBackgroundForm:= PreviousForm;
    PaintingLightDesigner:= WasLight;
  end;
end;

procedure TLightDesigner.AttachWindow(Data: PtrInt);
var
  Window: HWND;
begin
  Window:= HWND(Data);
  if IsLightDesignerWindow(Window) then
    SetWindowSubclass(Window, @LightDesignerWindowProc, ID_SUB_LIGHTDESIGNER, 0);
end;

function GetSysColorBrushDark(nIndex: longint): HBRUSH; stdcall; forward;

const
  TabDefaultProcProperty = 'MetaDarkStyle.TabDefaultProc';

function PaintTabBackground(Window: HWND; DC: HDC; DefaultProc: Windows.WNDPROC): Boolean;
var
  Bounds, Clip: TRect;
  PaintDC: HDC;
  Buffer: HPAINTBUFFER;
  Brush: HBRUSH;
begin
  Result:= False;
  if not GetClientRect(Window, Bounds) or (GetClipBox(DC, Clip) = ERROR) then Exit;
  if not IntersectRect(Bounds, Bounds, Clip) then Exit(True);

  Brush:= GetSysColorBrushDark(COLOR_BTNFACE);
  if SendMessage(Window, TCM_GETITEMCOUNT, 0, 0) = 0 then
    Exit(Windows.FillRect(DC, Bounds, Brush) <> 0);

  if not Assigned(BeginBufferedPaint) then Exit;
  Buffer:= BeginBufferedPaint(DC, @Bounds, BPBF_COMPATIBLEBITMAP, nil, PaintDC);
  if Buffer = 0 then Exit;
  try
    Result:= Windows.FillRect(PaintDC, Bounds, Brush) <> 0;
    if Result then
      CallWindowProcW(DefaultProc, Window, WM_PRINTCLIENT, PaintDC, PRF_CLIENT);
  finally
    EndBufferedPaint(Buffer, Result);
  end;
end;

function TabControlDefaultProc(Window: HWND; Msg: UINT; wParam: Windows.WPARAM;
  lParam: Windows.LPARAM): LRESULT; stdcall;
var
  TabControl: TCustomTabControl;
  DefaultProc: Windows.WNDPROC;
begin
  DefaultProc:= Windows.WNDPROC(GetPropW(Window, TabDefaultProcProperty));
  if (Msg = WM_ERASEBKGND) and (wParam <> 0) and
     not PaintingLightDesigner and ThemeServices.ThemesEnabled then
  begin
    TabControl:= TCustomTabControl(GetWin32WindowInfo(Window)^.WinControl);
    if not IsLightDesignerControl(TabControl) and
       PaintTabBackground(Window, HDC(wParam), DefaultProc) then Exit(1);
  end;
  Result:= CallWindowProcW(DefaultProc, Window, Msg, wParam, lParam);
end;

function TabControlPaintProc(Window: HWND; Msg: UINT; wParam: Windows.WPARAM;
  lParam: Windows.LPARAM; uISubClass: UINT_PTR; dwRefData: DWORD_PTR): LRESULT; stdcall;
var
  PreviousTabControl: TCustomTabControl;
  DefaultProc: Windows.WNDPROC;
begin
  case Msg of
    WM_PAINT, WM_PRINT, WM_PRINTCLIENT, WM_ERASEBKGND:
      begin
        PreviousTabControl:= PaintingTabControl;
        PaintingTabControl:= TCustomTabControl(dwRefData);
        try
          Exit(DefSubclassProc(Window, Msg, wParam, lParam));
        finally
          PaintingTabControl:= PreviousTabControl;
        end;
      end;
    WM_NCDESTROY:
      begin
        DefaultProc:= Windows.WNDPROC(RemovePropW(Window, TabDefaultProcProperty));
        if Assigned(DefaultProc) then
          GetWin32WindowInfo(Window)^.DefWndProc:= DefaultProc;
        RemoveWindowSubclass(Window, @uWin32WidgetSetDark.TabControlPaintProc, uISubClass);
      end;
  end;
  Result:= DefSubclassProc(Window, Msg, wParam, lParam);
end;

class function TWin32WSCustomTabControlDark.CreateHandle(
  const AWinControl: TWinControl; const AParams: TCreateParams): HWND;
var
  Info: PWin32WindowInfo;
begin
  Result:= inherited CreateHandle(AWinControl, AParams);
  if Result = 0 then Exit;
  if not SetWindowSubclass(Result, @TabControlPaintProc, ID_SUB_TABCONTROL,
    DWORD_PTR(AWinControl)) then Exit;

  if (AWinControl is TTabControl) or (TCustomTabControl(AWinControl).TabPosition = tpTop) or
     IsLightDesignerControl(AWinControl) then Exit;

  Info:= GetWin32WindowInfo(Result);
  if Assigned(Info^.DefWndProc) and
     SetPropW(Result, TabDefaultProcProperty, THandle(Info^.DefWndProc)) then
    Info^.DefWndProc:= @TabControlDefaultProc;
end;

function TabStripVisible(DC: HDC): Boolean;
var
  TabControl: TCustomTabControl;
  Window: HWND;
  Info: PWin32WindowInfo;
begin
  TabControl:= PaintingTabControl;
  if TabControl = nil then
  begin
    Window:= WindowFromDC(DC);
    while Window <> 0 do
    begin
      Info:= GetWin32WindowInfo(Window);
      if Assigned(Info) and (Info^.WinControl is TCustomTabControl) then
      begin
        TabControl:= TCustomTabControl(Info^.WinControl);
        Break;
      end;
      Window:= GetAncestor(Window, GA_PARENT);
    end;
  end;
  Result:= (TabControl = nil) or
    (TabControl.ShowTabs and (TabControl.TabToPageIndex(0) < TabControl.PageCount));
end;

procedure EnableDarkStyle(Window: HWND);
begin
  AllowDarkModeForWindow(Window, True);
  SetWindowTheme(Window, 'DarkMode_Explorer', nil);
  SendMessageW(Window, WM_THEMECHANGED, 0, 0);
end;

procedure TryEnforceDarkStyleForCtrl(AWinControl:TWinControl);
begin
  if (AWinControl <> nil) and not IsLightDesignerControl(AWinControl) then begin
     AWinControl.Color := clWindow;
     EnableDarkStyle(AWinControl.Handle);
  end;
end;

procedure AllowDarkStyle(var Window: HWND);
begin
  if (Window <> 0) then
  begin
    AllowDarkModeForWindow(Window, True);
    Window:= 0;
  end;
end;

function HSVToColor(H, S, V: Double): TColor;
var
  R, G, B: Integer;
begin
  HSVtoRGB(H, S, V, R, G, B);
  R := Min(MAXBYTE, R);
  G := Min(MAXBYTE, G);
  B := Min(MAXBYTE, B);
  Result:= RGBToColor(R, G, B);
end;

function Darker(Color: TColor; Factor: Integer): TColor; forward;

function Lighter(Color: TColor; Factor: Integer): TColor;
var
  H, S, V: Double;
begin
  // Invalid factor
  if (Factor <= 0) then
    Exit(Color);
  // Makes color darker
  if (Factor < 100) then begin
    Exit(darker(Color, 10000 div Factor));
  end;

  ColorToHSV(Color, H, S, V);

  V:= (Factor * V) / 100;
  if (V > High(Word)) then
  begin
    // Overflow, adjust saturation
    S -= V - High(Word);
    if (S < 0) then
      S := 0;
    V:= High(Word);
  end;

  Result:= HSVToColor(H, S, V);
end;

function Darker(Color: TColor; Factor: Integer): TColor;
var
  H, S, V: Double;
begin
  // Invalid factor
  if (Factor <= 0) then
    Exit(Color);
  // Makes color lighter
  if (Factor < 100) then
    Exit(lighter(Color, 10000 div Factor));

  ColorToHSV(Color, H, S, V);
  V := (V * 100) / Factor;

  Result:= HSVToColor(H, S, V);
end;

{
  Fill rectangle gradient
}
function FillGradient(hDC: HDC; Start, Finish: TColor; ARect: TRect; dwMode: ULONG): Boolean;
var
  cc: TFPColor;
  gRect: GRADIENT_RECT;
  vert: array[0..1] of TRIVERTEX;
begin
  cc:= TColorToFPColor(Start);

  vert[0].x      := ARect.Left;
  vert[0].y      := ARect.Top;
  vert[0].Red    := cc.red;
  vert[0].Green  := cc.green;
  vert[0].Blue   := cc.blue;
  vert[0].Alpha  := cc.alpha;

  cc:= TColorToFPColor(ColorToRGB(Finish));

  vert[1].x      := ARect.Right;
  vert[1].y      := ARect.Bottom;
  vert[1].Red    := cc.red;
  vert[1].Green  := cc.green;
  vert[1].Blue   := cc.blue;
  vert[1].Alpha  := cc.alpha;

  gRect.UpperLeft  := 0;
  gRect.LowerRight := 1;
  Result:= JwaWinGDI.GradientFill(hDC, vert, 2, @gRect, 1, dwMode);
end;

function GetNonClientMenuBorderRect(Window: HWND): TRect;
var
  R, W: TRect;
begin
  GetClientRect(Window, @R);
  // Map to screen coordinate space
  MapWindowPoints(Window, 0, @R, 2);
  GetWindowRect(Window, @W);
  OffsetRect(R, -W.Left, -W.Top);
  Result:= Classes.Rect(R.Left, R.Top - 1, R.Right, R.Top);
end;

{
  Set menu background color
}
procedure SetMenuBackground(Menu: HMENU);
var
  MenuInfo: TMenuInfo;
begin
  MenuInfo:= Default(TMenuInfo);
  MenuInfo.cbSize:= SizeOf(MenuInfo);
  MenuInfo.fMask:= MIM_BACKGROUND or MIM_APPLYTOSUBMENUS;
  MenuInfo.hbrBack:= GetSysColorBrushDark(COLOR_MENU);
  SetMenuInfo(Menu, @MenuInfo);
end;

{
  Set control colors
}
procedure SetControlColors(Control: TControl; Canvas: HDC);
var
  Color: TColor;
begin
  if not (csDesigning in Control.ComponentState) then begin

    // Set background color
    Color:= Control.Color;
    if Color = clDefault then
    begin
      Color:= Control.GetDefaultColor(dctBrush);
    end;
    SetBkColor(Canvas, ColorToRGB(Color));

    // Set text color
    Color:= Control.Font.Color;
    if Color = clDefault then
    begin
      Color:= Control.GetDefaultColor(dctFont);
    end;
    SetTextColor(Canvas, ColorToRGB(Color));

  end;
end;

{ TWin32WSUpDownControlDark }

procedure DrawUpDownArrow(Window: HWND; Canvas: TCanvas; ARect: TRect; AType: TUDAlignButton);
var
  j: integer;
  ax, ay, ah, aw: integer;

  procedure Calculate(var a, b: Integer);
  var
    tmp: Double;
  begin
    tmp:= Double(a + 1) / 2;
    if (tmp > b) then
    begin
      a:= 2 * b - 1;
      b:= (a + 1) div 2;
    end
    else begin
      b:= Round(tmp);
      a:= 2 * b - 1;
    end;
    b:= Max(b, 3);
    a:= Max(a, 5);
  end;

begin
  aw:= ARect.Width div 2;
  ah:= ARect.Height div 2;

  if IsWindowEnabled(Window) then
    Canvas.Pen.Color:= clBtnText
  else begin
    Canvas.Pen.Color:= clGrayText;
  end;
  if (AType in [udLeft, udRight]) then
    Calculate(ah, aw)
  else begin
    Calculate(aw, ah);
  end;
  ax:= ARect.Left + (ARect.Width - aw) div 2;
  ay:= ARect.Top + (ARect.Height - ah) div 2;

  case AType of
    udLeft:
      begin
        for j:= 0 to ah div 2 do
        begin
          Canvas.MoveTo(ax + aw - j - 2, ay + j);
          Canvas.LineTo(ax + aw - j - 2, ay + ah - j - 1);
        end;
      end;
    udRight:
      begin
        for j:= 0 to ah div 2 do
        begin
          Canvas.MoveTo(ax + j, ay + j);
          Canvas.LineTo(ax + j, ay + ah - j - 1);
        end;
      end;
    udTop:
      begin
        for j:= 0 to aw div 2 do
        begin
          Canvas.MoveTo(ax + j, ay + ah - j - 1);
          Canvas.LineTo(ax + aw - j, ay + ah - j - 1);
        end;
      end;
    udBottom:
    begin
      for j:= 0 to aw div 2 do
      begin
        Canvas.MoveTo(ax + j, ay + j);
        Canvas.LineTo(ax + aw - j, ay + j);
      end;
    end;
  end;
end;

function UpDownWndProc(Window: HWND; Msg: UINT; wParam: Windows.WPARAM; lParam: Windows.LPARAM): LRESULT; stdcall;
var
  DC: HDC;
  L, R: TRect;
  rcDst: TRect;
  ARect: TRect;
  PS: PAINTSTRUCT;
  LCanvas : TCanvas;
  LButton, RButton: TUDAlignButton;
begin
  if PaintingLightDesigner or IsLightDesignerWindow(Window) then
    Exit(CallWindowProc(OldUpDownWndProc, Window, Msg, wParam, lParam));
  case Msg of
    WM_PAINT:
    begin
      DC := BeginPaint(Window, @ps);
      LCanvas := TCanvas.Create;
      try
        LCanvas.Handle:= DC;

        GetClientRect(Window, @ARect);

        LCanvas.Brush.Color:= SysColor[COLOR_BTNFACE];
        LCanvas.FillRect(ps.rcPaint);

        L:= ARect;
        R:= ARect;

        if (GetWindowLongPtr(Window, GWL_STYLE) and UDS_HORZ <> 0) then
        begin
          LButton:= udLeft;
          RButton:= udRight;
          R.Left:= R.Width div 2;
          L.Right:= L.Right - L.Width div 2;
        end
        else begin
          LButton:= udTop;
          RButton:= udBottom;
          R.Top:= R.Height div 2;
          L.Bottom:= L.Bottom - L.Height div 2;
        end;

        if (IntersectRect(rcDst, L, PS.rcPaint)) then
        begin
          LCanvas.Pen.Color:= SysColor[COLOR_BTNSHADOW];//RGBToColor(38, 38, 38);
          LCanvas.RoundRect(L, 4, 4);
          InflateRect(L, -1, -1);
          LCanvas.Pen.Color:= SysColor[COLOR_BTNHIGHLIGHT];//RGBToColor(92, 92, 92);
          LCanvas.RoundRect(L, 4, 4);
          DrawUpDownArrow(Window, LCanvas, L, LButton);
        end;

        if (IntersectRect(rcDst, R, PS.rcPaint)) then
        begin
          LCanvas.Pen.Color:= SysColor[COLOR_BTNSHADOW];//RGBToColor(38, 38, 38);
          LCanvas.RoundRect(R, 4, 4);
          InflateRect(R, -1, -1);
          LCanvas.Pen.Color:= SysColor[COLOR_BTNHIGHLIGHT];//RGBToColor(92, 92, 92);
          LCanvas.RoundRect(R, 4, 4);
          DrawUpDownArrow(Window, LCanvas, R, RButton);
        end;
      finally
        LCanvas.Handle:= 0;
        LCanvas.Free;
      end;
      EndPaint(Window, @ps);
      Result:= 0;
    end;
  WM_ERASEBKGND:
    begin
      Exit(1);
    end;
    else begin
      Result:= CallWindowProc(OldUpDownWndProc, Window, Msg, WParam, LParam);
    end;
  end;
end;

{ TWin32WSTrackBarDark }

function TrackBarWindowProc(Window: HWND; Msg: UINT; wParam: Windows.WPARAM; lParam: Windows.LPARAM; uISubClass: UINT_PTR; dwRefData: DWORD_PTR): LRESULT; stdcall;
begin
  if Msg = WM_ERASEBKGND then
    Result := 1
  else
    Result := DefSubclassProc(Window, Msg, WParam, LParam);
end;

class function TWin32WSTrackBarDark.CreateHandle(
  const AWinControl: TWinControl; const AParams: TCreateParams): HWND;
begin
  if IsLightDesignerControl(AWinControl) then
    Exit(inherited CreateHandle(AWinControl, AParams));
  AWinControl.Color:= SysColor[COLOR_BTNFACE];
  Result:= inherited CreateHandle(AWinControl, AParams);
  SetWindowSubclass(Result, @TrackBarWindowProc, ID_SUB_TRACKBAR, 0);
end;

class procedure TWin32WSTrackBarDark.DefaultWndHandler(
  const AWinControl: TWinControl; var AMessage);
var
  NMHdr: PNMHDR;
  NMCustomDraw: PNMCustomDraw;
begin
  if IsLightDesignerControl(AWinControl) then
  begin
    inherited DefaultWndHandler(AWinControl, AMessage);
    Exit;
  end;
  with TLMessage(AMessage) do
    case Msg of
      CN_NOTIFY:
        begin
          NMHdr := PNMHDR(LParam);
          if NMHdr^.code = NM_CUSTOMDRAW then
          begin
            NMCustomDraw:= PNMCustomDraw(LParam);
            case NMCustomDraw^.dwDrawStage of
              CDDS_PREPAINT:
              begin
                Result := CDRF_NOTIFYITEMDRAW;
              end;
              CDDS_ITEMPREPAINT:
              begin
                case NMCustomDraw^.dwItemSpec of
                  TBCD_CHANNEL:
                    begin
                      Result:= CDRF_SKIPDEFAULT;
                      SelectObject(NMCustomDraw^.hdc, GetStockObject(DC_PEN));
                      SetDCPenColor(NMCustomDraw^.hdc, SysColor[COLOR_BTNSHADOW]);
                      SelectObject(NMCustomDraw^.hdc, GetStockObject(DC_BRUSH));
                      SetDCBrushColor(NMCustomDraw^.hdc, SysColor[COLOR_BTNFACE]);
                      with NMCustomDraw^.rc do
                        RoundRect(NMCustomDraw^.hdc, Left, Top, Right, Bottom, 6, 6);
                    end;
                  else begin
                    Result:= CDRF_DODEFAULT;
                  end;
                end;
              end;
            end;
          end;
        end
      else
        inherited DefaultWndHandler(AWinControl, AMessage);
    end;
end;

type
  TControlBorderPaint = (cbpPlain, cbpEdit, cbpScrollBox, cbpOriginalEdit);

procedure ApplyControlBorder(Window: HWND; const Control: TWinControl;
  Kind: TControlBorderKind; DefaultStyle: TDarkControlBorderStyle; Paint: TControlBorderPaint); forward;

function BorderColorIndex(Focused, Enabled: Boolean): Integer;
begin
  if not Enabled then
    Result:= COLOR_BTNSHADOW
  else if Focused then
    Result:= COLOR_HIGHLIGHT
  else
    Result:= COLOR_ACTIVEBORDER;
end;

{ TWin32WSScrollBoxDark }

class function TWin32WSScrollBoxDark.CreateHandle(
  const AWinControl: TWinControl; const AParams: TCreateParams): HWND;
begin
  Result:= inherited CreateHandle(AWinControl, AParams);
  if not (csDesigning in AWinControl.ComponentState) then begin
    EnableDarkStyle(Result);
    ApplyControlBorder(Result, AWinControl, cbkScrollBox, cbrsPalette, cbpScrollBox);
  end;
end;

{ TWin32WSPopupMenuDark }

const
  ID_SUB_POPUPMENU = 8;
  DWMWA_COLOR_NONE = COLORREF($FFFFFFFE);
  DWMWA_COLOR_DEFAULT = COLORREF($FFFFFFFF);

var
  PopupMenuHook: HHOOK;

function PaintPopupMenuBorder(Window: HWND; DC: HDC; DrawBorder: Boolean): Boolean;
var
  Info: Windows.TWindowInfo;
  SavedDC: Integer;
begin
  Info.cbSize:= SizeOf(Info);
  if (DC = 0) or not Windows.GetWindowInfo(Window, Info) then Exit(False);

  OffsetRect(Info.rcClient, -Info.rcWindow.Left, -Info.rcWindow.Top);
  OffsetRect(Info.rcWindow, -Info.rcWindow.Left, -Info.rcWindow.Top);
  SavedDC:= SaveDC(DC);
  if SavedDC = 0 then Exit(False);
  try
    with Info.rcClient do
      if ExcludeClipRect(DC, Left, Top, Right, Bottom) = ERROR then Exit(False);
    Result:= Windows.FillRect(DC, Info.rcWindow, GetSysColorBrushDark(COLOR_MENU)) <> 0;
    if Result and DrawBorder then
      Result:= Windows.FrameRect(DC, Info.rcWindow, GetSysColorBrushDark(COLOR_BTNSHADOW)) <> 0;
  finally
    RestoreDC(DC, SavedDC);
  end;
end;

function PopupMenuBorderProc(Window: HWND; Msg: UINT; wParam: Windows.WPARAM;
  lParam: Windows.LPARAM; uISubClass: UINT_PTR; dwRefData: DWORD_PTR): LRESULT; stdcall;
var
  DC: HDC;
begin
  if IsDarkModeEnabled then
    case Msg of
      WM_NCPAINT:
        begin
          DC:= GetWindowDC(Window);
          if DC <> 0 then
            try
              if PaintPopupMenuBorder(Window, DC, dwRefData = Ord(pmbsPalette)) then Exit(0);
            finally
              ReleaseDC(Window, DC);
            end;
        end;
      WM_PRINT:
        begin
          Result:= DefSubclassProc(Window, Msg, wParam, lParam);
          if (lParam and PRF_NONCLIENT <> 0) and
             ((lParam and PRF_CHECKVISIBLE = 0) or IsWindowVisible(Window)) then
            PaintPopupMenuBorder(Window, HDC(wParam), dwRefData = Ord(pmbsPalette));
          Exit;
        end;
      WM_WINDOWPOSCHANGED:
        begin
          Result:= DefSubclassProc(Window, Msg, wParam, lParam);
          if PWindowPos(lParam)^.flags and SWP_SHOWWINDOW <> 0 then
            Windows.RedrawWindow(Window, nil, 0, RDW_INVALIDATE or RDW_FRAME or RDW_NOCHILDREN);
          Exit;
        end;
    end;
  Result:= DefSubclassProc(Window, Msg, wParam, lParam);
end;

function WatchPopupMenus(Code: Integer; wParam: Windows.WPARAM;
  lParam: Windows.LPARAM): LRESULT; stdcall;
var
  Msg: PCWPSTRUCT;
  ClassName: array[0..31] of WideChar;
  Style: TPopupMenuBorderStyle;
  Color: COLORREF;
begin
  if (Code = HC_ACTION) and IsDarkModeEnabled and not PaintingLightDesigner then
  begin
    Msg:= PCWPSTRUCT(lParam);
    if ((Msg^.message = WM_CREATE) or
        ((Msg^.message = WM_WINDOWPOSCHANGING) and
         (PWindowPos(Msg^.lParam)^.flags and SWP_SHOWWINDOW <> 0))) and
       (GetClassNameW(Msg^.hwnd, @ClassName[0], Length(ClassName)) <> 0) and
       (lstrcmpW(@ClassName[0], '#32768') = 0) then
    begin
      Style:= DrawControl.PopupMenuBorderStyle;
      if Style = pmbsNative then
      begin
        if RemoveWindowSubclass(Msg^.hwnd, @PopupMenuBorderProc, ID_SUB_POPUPMENU) then
          SetPopupMenuBorderColor(Msg^.hwnd, DWMWA_COLOR_DEFAULT);
      end
      else
      begin
        if Style = pmbsNone then
          Color:= DWMWA_COLOR_NONE
        else
          Color:= ColorToRGB(SysColor[COLOR_BTNSHADOW]);
        SetPopupMenuBorderColor(Msg^.hwnd, Color);
        SetWindowSubclass(Msg^.hwnd, @PopupMenuBorderProc, ID_SUB_POPUPMENU, Ord(Style));
      end;
    end;
  end;
  Result:= CallNextHookEx(0, Code, wParam, lParam);
end;

class procedure TWin32WSPopupMenuDark.Popup(const APopupMenu: TPopupMenu;
  const X, Y: integer);
begin
  if not PaintingLightDesigner then
    SetMenuBackground(APopupMenu.Handle);

  inherited Popup(APopupMenu, X, Y);
end;

{ TWin32WSWinControlDark }

function IsVirtualTree(Control: TWinControl): Boolean;
var
  ControlClass: TClass;
begin
  ControlClass:= Control.ClassType;
  while ControlClass <> nil do
  begin
    if ControlClass.ClassNameIs('TBaseVirtualTree') then Exit(True);
    ControlClass:= ControlClass.ClassParent;
  end;
  Result:= False;
end;

class function TWin32WSWinControlDark.CreateHandle(
  const AWinControl: TWinControl; const AParams: TCreateParams): HWND;
var
  Kind: TControlBorderKind;
  Style: TDarkControlBorderStyle;
begin
  Kind:= cbkOther;
  if not (csDesigning in AWinControl.ComponentState) then begin
    if (AWinControl is TCustomTreeView) then
    begin
      Kind:= cbkTreeView;
      AWinControl.Color:= SysColor[COLOR_WINDOW];
      with TCustomTreeView(AWinControl) do begin
        if DrawControl.TreeViewExpandSignOverride and not UseNativeDrawing then
          ExpandSignType:=DrawControl.TreeViewExpandSignValue;
        TreeLineColor:= SysColor[COLOR_GRAYTEXT];
        ExpandSignColor:= SysColor[COLOR_GRAYTEXT];
      end;
    end
    else if IsVirtualTree(AWinControl) then
      Kind:= cbkTreeView;
    if AWinControl is TCustomGrid then
    begin
      Kind:= cbkGrid;
      Style:= ControlBorderFor(DrawControl, Kind);
      if (Style = cbrsDefault) and DrawControl.BorderStyleOverride then Style:= cbrsNone;
      if not UseNativeDrawing then
        with TCustomGridAccess(AWinControl) do
          if BorderStyle = bsSingle then
            case Style of
              cbrsPalette: if Flat then BorderColor:= clActiveBorder;
              cbrsNone: BorderStyle:= bsNone;
            end;
    end;
  end;

  Result:= inherited CreateHandle(AWinControl, AParams);

  if not (csDesigning in AWinControl.ComponentState) then begin
     EnableDarkStyle(Result);
     ApplyControlBorder(Result, AWinControl, Kind, cbrsNone, cbpPlain);
  end;
end;

{ TWin32WSCustomFormDark }

function FormWndProc2(Window: HWnd; Msg: UInt; WParam: Windows.WParam;
    LParam: Windows.LParam): LResult; stdcall;
var
  DC: HDC;
  R: TRect;
  Info: PWin32WindowInfo;
  Form: TCustomForm;
begin
  case Msg of
    WM_NCACTIVATE,
    WM_NCPAINT:
    begin
      Result:= CallWindowProc(CustomFormWndProc, Window, Msg, wParam, lParam);

      DC:= GetWindowDC(Window);
      R:= GetNonclientMenuBorderRect(Window);
      FillRect(DC, R, GetSysColorBrush(COLOR_WINDOW));
      ReleaseDC(Window, DC);
    end;
    WM_SHOWWINDOW:
    begin
      AllowDarkModeForWindow(Window, True);
      RefreshTitleBarThemeColor(Window);
      Result:= CallWindowProc(CustomFormWndProc, Window, Msg, wParam, lParam);
    end;
    WM_THEMECHANGED:
    begin
      Result:= CallWindowProc(CustomFormWndProc, Window, Msg, wParam, lParam);
      AllowDarkModeForWindow(Window, True);
      RefreshTitleBarThemeColor(Window);
      Info:= GetWin32WindowInfo(Window);
      if Assigned(Info) and Assigned(Info^.WinControl) and (Info^.WinControl is TCustomForm) then
      begin
        Form:= TCustomForm(Info^.WinControl);
        if Assigned(Form.Menu) then
        begin
          Form.Menu.OwnerDraw:= True;
          SetMenuBackground(GetMenu(Window));
          Form.Menu.OwnerDraw:= False;
        end;
      end;
      InvalidateRect(Window, nil, True);
    end
    else begin
      Result:= CallWindowProc(CustomFormWndProc, Window, Msg, wParam, lParam);
    end;
  end;
end;

class function TWin32WSCustomFormDark.CreateHandle(
  const AWinControl: TWinControl; const AParams: TCreateParams): HWND;
var
  Info: PWin32WindowInfo;
begin
  if IsLightDesignerControl(AWinControl) then
  begin
    Result:= inherited CreateHandle(AWinControl, AParams);
    LightDesigner.AttachWindow(PtrInt(Result));
    Exit;
  end;
  if not (csDesigning in AWinControl.ComponentState) then begin
    AWinControl.DoubleBuffered:= True;
    AWinControl.Color:= SysColor[COLOR_FORM];
    AWinControl.Brush.Color:= SysColor[COLOR_FORM];
  end;

  Result:= inherited CreateHandle(AWinControl, AParams);

    Info:= GetWin32WindowInfo(Result);

    Info^.DefWndProc:= @WindowProc;

    CustomFormWndProc:= Windows.WNDPROC(SetWindowLongPtrW(Result, GWL_WNDPROC, LONG_PTR(@FormWndProc2)));

  if not (csDesigning in AWinControl.ComponentState) then begin
    AWinControl.Color:= SysColor[COLOR_FORM];
    AWinControl.Font.Color:= SysColor[COLOR_BTNTEXT];
  end;
end;

{ TWin32WSCustomListBoxDark }

function EnableDarkListBox(Window: HWND; out Background: COLORREF): Boolean;
var
  Theme: HTHEME;
  Selection, Text: COLORREF;
begin
  Result:= False;
  if Window = 0 then Exit;

  Theme:= TrampolineOpenThemeData(0, 'DarkMode_DarkTheme::ListBox');
  if Theme = 0 then Exit;
  try
    if (GetThemeColor(Theme, LBCP_BORDER_NOSCROLL, LBPSN_NORMAL, TMT_FILLCOLOR, Background) <> S_OK) or
       (GetThemeColor(Theme, LBCP_ITEM, LBPSI_SELECTED, TMT_FILLCOLOR, Selection) <> S_OK) or
       (GetThemeColor(Theme, LBCP_ITEM, LBPSI_SELECTED, TMT_TEXTCOLOR, Text) <> S_OK) then Exit;

    if (Max(GetRValue(Background), Max(GetGValue(Background), GetBValue(Background))) >= 128) or
       (Max(GetRValue(Selection), Max(GetGValue(Selection), GetBValue(Selection))) >= 128) or
       (Min(GetRValue(Text), Min(GetGValue(Text), GetBValue(Text))) < 192) then Exit;
  finally
    CloseThemeData(Theme);
  end;

  AllowDarkModeForWindow(Window, True);
  Result:= SetWindowTheme(Window, 'DarkMode_DarkTheme', nil) = S_OK;
end;

function ListBoxWindowProc2(Window: HWND; Msg: UINT; wParam: Windows.WPARAM; lParam: Windows.LPARAM; uISubClass: UINT_PTR; dwRefData: DWORD_PTR): LRESULT; stdcall;
var
  PS: TPaintStruct;
begin
  if Msg = WM_PAINT then
  begin
    if SendMessage(Window, LB_GETCOUNT, 0, 0) = 0 then
    begin
      BeginPaint(Window, @ps);
      // ListBox:= TCustomListBox(GetWin32WindowInfo(Window)^.WinControl);
      // Windows.FillRect(DC, ps.rcPaint, ListBox.Brush.Reference.Handle);
      EndPaint(Window, @ps);
    end;
  end;
  Result:= DefSubclassProc(Window, Msg, WParam, LParam);
end;

class function TWin32WSCustomListBoxDark.CreateHandle(
  const AWinControl: TWinControl; const AParams: TCreateParams): HWND;
var
  Background: COLORREF;
begin
  Result:= inherited CreateHandle(AWinControl, AParams);

  if not (csDesigning in AWinControl.ComponentState) then begin
    if not EnableDarkListBox(Result, Background) then
      EnableDarkStyle(Result);
    ApplyControlBorder(Result, AWinControl, cbkListBox, cbrsNone, cbpPlain);
    SetWindowSubclass(Result, @ListBoxWindowProc2, ID_SUB_LISTBOX, 0);
    TCustomListBox(AWinControl).Color:= SysColor[COLOR_WINDOW];
    AWinControl.Font.Color:= SysColor[COLOR_WINDOWTEXT];
  end;
end;

{ TWin32WSCustomListViewDark }

function ListViewWindowProc(Window: HWND; Msg: UINT; wParam: Windows.WPARAM; lParam: Windows.LPARAM; uISubClass: UINT_PTR; dwRefData: DWORD_PTR): LRESULT; stdcall;
var NMHdr: PNMHDR; NMCustomDraw: PNMCustomDraw;
begin
  If Msg = WM_NOTIFY then begin
    NMHdr := PNMHDR(LParam);
    if NMHdr^.code = NM_CUSTOMDRAW then begin
      NMCustomDraw:= PNMCustomDraw(LParam);
      case NMCustomDraw^.dwDrawStage of
        CDDS_PREPAINT:
        begin
          Result := CDRF_NOTIFYITEMDRAW;
          exit;
        end;
        CDDS_ITEMPREPAINT:
        begin
          SetTextColor(NMCustomDraw^.hdc , SysColor[COLOR_HIGHLIGHTTEXT]);
          Result := CDRF_NEWFONT;
          exit;
        end;
      end;
    end;
  end;
  Result := DefSubclassProc(Window, Msg, WParam, LParam);
end;

class function TWin32WSCustomListViewDark.CreateHandle(
  const AWinControl: TWinControl; const AParams: TCreateParams): HWND;
begin
  Result:= inherited CreateHandle(AWinControl, AParams);
  if not IsLightDesignerControl(AWinControl) then
    SetWindowSubclass(Result, @ListViewWindowProc, ID_SUB_LISTVIEW, 0);
  if not (csDesigning in AWinControl.ComponentState) then begin
     EnableDarkStyle(Result);
     ApplyControlBorder(Result, AWinControl, cbkListView, cbrsNone, cbpPlain);
  end;
end;

{ TWin32WSCustomMemoDark }

class function TWin32WSCustomMemoDark.CreateHandle(
  const AWinControl: TWinControl; const AParams: TCreateParams): HWND;
begin

  if not (csDesigning in AWinControl.ComponentState) then begin
    AWinControl.Color:= SysColor[COLOR_WINDOW];
    AWinControl.Font.Color:= SysColor[COLOR_WINDOWTEXT];
  end;

  Result:= inherited CreateHandle(AWinControl, AParams);

  if not (csDesigning in AWinControl.ComponentState) then begin
    EnableDarkStyle(Result);
    ApplyControlBorder(Result, AWinControl, cbkMemo, cbrsNone, cbpEdit);
  end;
end;

{ TWin32WSCustomComboBoxDark }

function ComboListBorderProc(Window: HWND; Msg: UINT; wParam: Windows.WPARAM;
  lParam: Windows.LPARAM; uISubClass: UINT_PTR; dwRefData: DWORD_PTR): LRESULT; stdcall;
var
  DC: HDC;
  Bounds: TRect;
begin
  Result:= DefSubclassProc(Window, Msg, wParam, lParam);
  if (Msg <> WM_NCPAINT) and ((Msg <> WM_PRINT) or (lParam and PRF_NONCLIENT = 0) or
    ((lParam and PRF_CHECKVISIBLE <> 0) and not IsWindowVisible(Window))) then Exit;
  if GetWindowLongPtr(Window, GWL_STYLE) and WS_BORDER = 0 then Exit;
  if not Windows.GetWindowRect(Window, Bounds) then Exit;
  OffsetRect(Bounds, -Bounds.Left, -Bounds.Top);
  if Msg = WM_PRINT then
    DC:= HDC(wParam)
  else
    DC:= GetWindowDC(Window);
  if DC = 0 then Exit;
  try
    Windows.FrameRect(DC, Bounds, GetSysColorBrushDark(COLOR_HIGHLIGHT));
  finally
    if Msg = WM_NCPAINT then
      ReleaseDC(Window, DC);
  end;
end;

procedure ApplyComboListBorder(Window: HWND);
var
  Style: LONG_PTR;
begin
  if UseNativeDrawing then Exit;
  Style:= GetWindowLongPtr(Window, GWL_STYLE);
  if Style and WS_BORDER = 0 then Exit;
  case ControlBorderFor(DrawControl, cbkComboList) of
    cbrsPalette:
      SetWindowSubclass(Window, @ComboListBorderProc, ID_SUB_COMBOLISTBORDER, 0);
    cbrsNone:
      begin
        SetWindowLongPtr(Window, GWL_STYLE, Style and not WS_BORDER);
        SetWindowPos(Window, 0, 0, 0, 0, 0,
          SWP_NOMOVE or SWP_NOSIZE or SWP_NOZORDER or SWP_NOACTIVATE or SWP_FRAMECHANGED);
      end;
  end;
end;

function ComboBoxWindowProc(Window:HWND; Msg:UINT; wParam:Windows.WPARAM;lparam:Windows.LPARAM;uISubClass : UINT_PTR;dwRefData:DWORD_PTR):LRESULT; stdcall;
var
  DC: HDC;
  ComboBox: TCustomComboBox;
begin
  case Msg of
    WM_CTLCOLORLISTBOX:
    begin
      ComboBox:= TCustomComboBox(GetWin32WindowInfo(Window)^.WinControl);
      DC:= HDC(wParam);
      SetControlColors(ComboBox, DC);
      if dwRefData <> CLR_INVALID then
      begin
        SetBkColor(DC, COLORREF(dwRefData));
        SetDCBrushColor(DC, COLORREF(dwRefData));
        Exit(LResult(GetStockObject(DC_BRUSH)));
      end;
      Exit(LResult(ComboBox.Brush.Reference.Handle));
    end;
  end;
  Result:= DefSubclassProc(Window, Msg, wParam, lParam);
end;

class function TWin32WSCustomComboBoxDark.CreateHandle(
  const AWinControl: TWinControl; const AParams: TCreateParams): HWND;
var
  Info: TComboboxInfo;
  Background, PopupColor: COLORREF;
begin
  if not (csDesigning in AWinControl.ComponentState) then begin
    AWinControl.Color:= SysColor[COLOR_BTNFACE];
    AWinControl.Font.Color:= SysColor[COLOR_BTNTEXT];
  end;

  Result:= inherited CreateHandle(AWinControl, AParams);
  if Result = 0 then Exit;

  if not (csDesigning in AWinControl.ComponentState) then begin
    PopupColor:= CLR_INVALID;
    Info.cbSize:= SizeOf(Info);
    if Win32Extra.GetComboBoxInfo(Result, @Info) and (Info.hwndList <> 0) then
    begin
      if EnableDarkListBox(Info.hwndList, Background) then
      begin
        if UseNativeDrawing or not DrawControl.CustomDrawComboBoxs then
          PopupColor:= Background;
      end
      else
        EnableDarkStyle(Info.hwndList);
      if TCustomComboBox(AWinControl).Style = csSimple then
        ApplyControlBorder(Info.hwndList, AWinControl, cbkComboList, cbrsNative, cbpPlain)
      else
        ApplyComboListBorder(Info.hwndList);
    end;

    AllowDarkModeForWindow(Result, True);

    SetWindowSubclass(Result, @ComboBoxWindowProc, ID_SUB_COMBOBOX, PopupColor);
  end;
end;

class function TWin32WSCustomComboBoxDark.GetDefaultColor(
  const AControl: TControl; const ADefaultColorType: TDefaultColorType): TColor;
const
  DefColors: array[TDefaultColorType] of TColor = (
  { dctBrush } clBtnFace,
  { dctFont  } clBtnText
  );
begin
  Result:= DefColors[ADefaultColorType];
end;

{ TWin32WSStatusBarDark }

function StatusBarWndProc(Window: HWND; Msg: UINT; wParam: Windows.WPARAM; lParam: Windows.LPARAM; uISubClass: UINT_PTR; dwRefData: DWORD_PTR): LRESULT; stdcall;
var
  DC: HDC;
  X: Integer;
  Index: Integer;
  PS: TPaintStruct;
  LCanvas: TCanvas;
  APanel: TStatusPanel;
  StatusBar: TStatusBar;
  Info: PWin32WindowInfo;
  Detail:TThemedElementDetails;
  Rect:trect;
  gripSize: TSize;
  TextCenter:integer;
  TS: TTextStyle;
  OldCanvasHandle: HDC;
  SavedDC: Integer;
begin
  Info:= GetWin32WindowInfo(Window);
  if (Info = nil) or (Info^.WinControl = nil) then
  begin
    Result:= CallDefaultWindowProc(Window, Msg, WParam, LParam);
    Exit;
  end;

  {if Msg = WM_ERASEBKGND then
  begin
    StatusBar:= TStatusBar(Info^.WinControl);
    TWin32WSStatusBar.DoUpdate(StatusBar);
  end;}

  if ((Msg = WM_PAINT) Or (Msg = WM_ERASEBKGND)) then
  begin
    StatusBar:= TStatusBar(Info^.WinControl);
    TWin32WSStatusBar.DoUpdate(StatusBar);

    {if Msg<>WM_ERASEBKGND then
      TWin32WSStatusBar.DoUpdate(StatusBar);
    Result:= WindowProc(Window, Msg, WParam, LParam);
    exit;}

    DC:= BeginPaint(Window, @ps);

    LCanvas:= TCanvas.Create;
    try
      LCanvas.Handle:= DC;
      LCanvas.Brush.Color:= SysColor[COLOR_BTNHIGHLIGHT];
      LCanvas.FillRect(ps.rcPaint);

      X:= 1;
      LCanvas.Font.PixelsPerInch := Info^.WinControl.Font.PixelsPerInch;
      LCanvas.Font := Info^.WinControl.Font;
      LCanvas.Font.Color:= SysColor[COLOR_BTNTEXT];
      LCanvas.Pen.Color:= SysColor[COLOR_GRAYTEXT];
      TextCenter:= (StatusBar.Height - LCanvas.TextHeight('Ag')) div 2;
      if StatusBar.SimplePanel then
         LCanvas.TextOut(X+3, TextCenter, StatusBar.SimpleText)
      else
      for Index:= 0 to StatusBar.Panels.Count - 1 do
      begin
        APanel:= StatusBar.Panels[Index];
        Rect:=StatusBar.ClientRect;
        if APanel.Width>0 then begin
          case APanel.Style of
            psText:begin
              // Clip the text to the panel, so a longer text does not get
              // painted over the separator into the panel right to it
              Rect.Left:=X;
              Rect.Right:=X+APanel.Width;
              TS:= LCanvas.TextStyle;
              TS.Clipping:= True;
              LCanvas.TextRect(Rect, X+1, TextCenter, APanel.Text, TS);
            end;
            psOwnerDraw:begin
              Rect.Left:=X;
              Rect.Right:=x+APanel.Width;
              if Assigned(StatusBar.OnDrawPanel) then begin
                // Route the OnDrawPanel drawing into this paint DC, the same
                // way TStatusBar.LMDrawItem does for WM_DRAWITEM. A plain
                // StatusBar.Canvas would get its own DC over the whole
                // statusbar window instead, cached and reused across paint
                // cycles, and its state would not match the dark painting.
                if StatusBar.Canvas.HandleAllocated then
                  OldCanvasHandle:= StatusBar.Canvas.Handle
                else
                  OldCanvasHandle:= 0;
                SavedDC:= SaveDC(DC);
                if SavedDC <> 0 then begin
                  try
                    IntersectClipRect(DC, Rect.Left, Rect.Top, Rect.Right, Rect.Bottom);
                    StatusBar.Canvas.Handle:= DC;
                    StatusBar.OnDrawPanel(StatusBar, APanel, Rect);
                  finally
                    StatusBar.Canvas.Handle:= OldCanvasHandle;
                    RestoreDC(DC, SavedDC);
                  end;
                end;
              end;
            end;
          end;
          if Index<>(StatusBar.Panels.Count - 1)then begin
            X+= APanel.Width;
            LCanvas.Line(x-2, ps.rcPaint.Top+3, x-2, ps.rcPaint.Bottom-3);
          end;
        end;
      end;
      if StatusBar.SizeGrip then begin
        Rect:=StatusBar.ClientRect;
        Detail:=ThemeServices.GetElementDetails(tsGripper);
        GetThemePartSize(TWin32ThemeServices(ThemeServices).Theme[teStatus],
                         LCanvas.Handle, SP_GRIPPER, 0, @Rect, TS_DRAW, gripSize);
        Rect.Left:=Rect.Right-gripSize.cx;
        Rect.Top:=Rect.Bottom-gripSize.cy;
        ThemeServices.DrawElement(LCanvas.Handle,Detail,Rect);
      end;
    finally
      LCanvas.Handle:= 0;
      LCanvas.Free;
      EndPaint(Window, @ps);
    end;
    Result:= 0;
  end
  else
    Result:= DefSubclassProc(Window, Msg, WParam, LParam);
end;

class function TWin32WSStatusBarDark.CreateHandle(
  const AWinControl: TWinControl; const AParams: TCreateParams): HWND;
begin
  Result:= inherited CreateHandle(AWinControl, AParams);
  if not IsLightDesignerControl(AWinControl) then
    SetWindowSubclass(Result, @StatusBarWndProc, ID_SUB_STATUSBAR, 0);
end;

{
  Forward declared functions
}
function InterceptOpenThemeData(hwnd: hwnd; pszClassList: LPCWSTR): hTheme; stdcall; forward;
function DrawNativeDarkBackground(Theme: HTHEME; ClassName: PWideChar; DC: HDC;
  Part, State: Integer; const Bounds: TRect; ClipRect: PRECT): Boolean; forward;
procedure DrawButton(hTheme: HTHEME; hdc: HDC; iPartId, iStateId: Integer; const pRect: TRect; pClipRect: PRECT); forward;
procedure DrawEdit(hTheme: HTHEME; hdc: HDC; iPartId, iStateId: Integer; const pRect: TRect; pClipRect: PRECT); forward;
procedure DrawScrollBar(hTheme: HTHEME; hdc: HDC; iPartId, iStateId: Integer; const pRect: TRect; pClipRect: PRECT); forward;
procedure DrawReBar(hTheme: HTHEME; hdc: HDC; iPartId, iStateId: Integer; const pRect: TRect; pClipRect: PRECT); forward;
procedure DrawTreeSelection(DC: HDC; State: Integer; const Bounds: TRect; ClipRect: PRECT); forward;


{
  Checks whether hTheme is the theme of Element. Besides the screen-PPI handle
  (Win32Theme.Theme[Element]) this also recognizes the per-DPI handles the LCL
  uses on monitors with another DPI (per-monitor v2, e.g. the main menu bar at
  DPI > 96): ThemeForPPI caches one handle per PPI, and the LCL menu code
  requests it with the DPI of the form's monitor.
}
function IsTheme(hTheme: HTHEME; Element: TThemedElement): Boolean;
{$IF LCL_FULLVERSION >= 3000000}
var
  i: Integer;
{$ENDIF}
begin
  Result:= (hTheme = Win32Theme.Theme[Element]);
  {$IF LCL_FULLVERSION >= 3000000}
  if not Result then
    for i:= 0 to Screen.MonitorCount - 1 do
      if hTheme = Win32Theme.ThemeForPPI[Element, Screen.Monitors[i].PixelsPerInch] then
        Exit(True);
  {$ENDIF}
end;

function IsPaletteTreeSelection(Theme: HTHEME; Part, State: Integer): Boolean;
begin
  Result:= (Part = TVP_TREEITEM) and
    ((State = TREIS_SELECTEDNOTFOCUS) or
     ((State = TREIS_SELECTED) and
      (DrawControl.CustomDrawTreeViews or DrawControl.TreeViewDisableHideSelection))) and
    IsTheme(Theme, teTreeview);
end;

function LightThemeClass(Theme: HTHEME): PWideChar;
var
  ClassName: LPCWSTR;
begin
  Result:= nil;
  if not ThemeClass.TryGetValue(Theme, ClassName) then Exit;
  if lstrcmpiW(ClassName, VSCLASS_DARK_BUTTON) = 0 then
    Result:= VSCLASS_BUTTON
  else if lstrcmpiW(ClassName, VSCLASS_DARK_EDIT) = 0 then
    Result:= VSCLASS_EDIT
  else if lstrcmpiW(ClassName, VSCLASS_DARK_COMBOBOX) = 0 then
    Result:= VSCLASS_COMBOBOX
  else if lstrcmpiW(ClassName, VSCLASS_DARK_TAB) = 0 then
    Result:= VSCLASS_TAB
  else if lstrcmpiW(ClassName, VSCLASS_DARK_SCROLLBAR) = 0 then
    Result:= VSCLASS_SCROLLBAR;
end;

function OpenThemeForDC(ClassName: PWideChar; DC: HDC): HTHEME;
{$IF LCL_FULLVERSION >= 3000000}
var
  DPI: Integer;
{$ENDIF}
begin
  {$IF LCL_FULLVERSION >= 3000000}
  DPI:= Win32Int.GetDpiForWindow(WindowFromDC(DC));
  if DPI <> 0 then Exit(Win32Int.OpenThemeDataForDpi(0, ClassName, DPI));
  {$ENDIF}
  Result:= TrampolineOpenThemeData(0, ClassName);
end;

{
  Draws text using the color and font defined by the visual style
}
function DrawThemeTextDark(hTheme: HTHEME; hdc: HDC; iPartId, iStateId: Integer; pszText: LPCWSTR; iCharCount: Integer;
  dwTextFlags, dwTextFlags2: DWORD; const pRect: TRect): HRESULT; stdcall;
function needMenuGrayText(iPartId, iStateId: Integer):Boolean;
begin
  case iPartId of
    MENU_POPUPITEM: Result:= iStateId in [MPI_DISABLED, MPI_DISABLEDHOT];
    MENU_BARITEM: Result:= iStateId in [MBI_DISABLED, MBI_DISABLEDHOT, MBI_DISABLEDPUSHED];
    else
      Result:= False;
  end;
end;
var
  OldColor: COLORREF;
  ClassName: PWideChar;
  LightTheme: HTHEME;
begin
  if PaintingLightDesigner then
  begin
    ClassName:= LightThemeClass(hTheme);
    if Assigned(ClassName) then
    begin
      LightTheme:= OpenThemeForDC(ClassName, hdc);
      if LightTheme = 0 then Exit(E_FAIL);
      try
        Exit(TrampolineDrawThemeText(LightTheme, hdc, iPartId, iStateId, pszText,
          iCharCount, dwTextFlags, dwTextFlags2, pRect));
      finally
        CloseThemeData(LightTheme);
      end;
    end;
    Exit(TrampolineDrawThemeText(hTheme, hdc, iPartId, iStateId, pszText,
      iCharCount, dwTextFlags, dwTextFlags2, pRect));
  end;
  OldColor:= GetTextColor(hdc);
  if IsTheme(hTheme, teToolTip) then
    OldColor:= SysColor[COLOR_INFOTEXT]
  else if IsTheme(hTheme, teMenu) then begin
    if needMenuGrayText(iPartId, iStateId) then
      OldColor:= SysColor[COLOR_GRAYTEXT]
    else
      OldColor:= SysColor[COLOR_BTNTEXT]
  end
  else if (iPartId = EP_EDITTEXT) and (iStateId = ETS_CUEBANNER) and IsTheme(hTheme, teEdit) then
    OldColor:= SysColor[COLOR_GRAYTEXT]
  else if IsPaletteTreeSelection(hTheme, iPartId, iStateId) then
    OldColor:= SysColor[COLOR_HIGHLIGHTTEXT]
  else
    OldColor:= SysColor[COLOR_BTNTEXT];

  OldColor:= SetTextColor(hdc, OldColor);
  SetBkMode(hdc, TRANSPARENT);

  DrawTextExW(hdc, pszText, iCharCount, @pRect, dwTextFlags, nil);

  SetTextColor(hdc, OldColor);

  Result:= S_OK;
end;

function DrawTooltipBackground(hTheme: HTHEME; DC: HDC; Part, State: Integer;
  const Bounds: TRect; ClipRect: PRect): HRESULT;
var
  Region: HRGN;
  SavedDC: Integer;
begin
  if Part in [TTP_STANDARD, TTP_BALLOON, TTP_BALLOONSTEM] then
  begin
    Region:= 0;
    if GetThemeBackgroundRegion(hTheme, DC, Part, State, Bounds, Region) = S_OK then
    begin
      SavedDC:= SaveDC(DC);
      try
        if SavedDC <> 0 then
        begin
          if ClipRect <> nil then
            with ClipRect^ do
              IntersectClipRect(DC, Left, Top, Right, Bottom);
          if FillRgn(DC, Region, GetSysColorBrushDark(COLOR_INFOBK)) then
          begin
            if Part = TTP_STANDARD then
              FrameRgn(DC, Region, GetSysColorBrushDark(COLOR_BTNSHADOW), 1, 1);
            Exit(S_OK);
          end;
        end;
      finally
        if SavedDC <> 0 then RestoreDC(DC, SavedDC);
        DeleteObject(Region);
      end;
    end;
  end;
  Result:= TrampolineDrawThemeBackground(hTheme, DC, Part, State, Bounds, ClipRect);
end;

function DrawTabBackground(Theme: HTHEME; DC: HDC; Part, State: Integer;
  const Bounds: TRect; ClipRect: PRECT): HRESULT; forward;

{
  Draws the border and fill defined by the visual style for the specified control part
}
function DrawThemeBackgroundDark(hTheme: HTHEME; hdc: HDC; iPartId, iStateId: Integer; const pRect: TRect;
  pClipRect: PRECT): HRESULT; stdcall;
function needMenuHiglightBkg(iPartId, iStateId: Integer):Boolean;
begin
  case iPartId of
      MENU_POPUPITEM:Result:=iStateId = MDS_HOT;
    else
      Result:=(((iStateId = MDS_HOT)or(iStateId = MDS_PRESSED))and(iPartId<>MENU_BARBACKGROUND))or((iPartId=MENU_BARITEM)and(iStateId = MDS_CHECKED));
  end;
end;

var
  LRect: TRect;
  AColor: TColor;
  LCanvas: TCanvas;
  AStyle: TTextStyle;
  ClassName: PWideChar;
  LightTheme: HTHEME;
begin
  if PaintingLightDesigner then
  begin
    ClassName:= LightThemeClass(hTheme);
    if Assigned(ClassName) then
    begin
      LightTheme:= OpenThemeForDC(ClassName, hdc);
      if LightTheme = 0 then Exit(E_FAIL);
      try
        Exit(TrampolineDrawThemeBackground(LightTheme, hdc, iPartId, iStateId, pRect, pClipRect));
      finally
        CloseThemeData(LightTheme);
      end;
    end;
    Exit(TrampolineDrawThemeBackground(hTheme, hdc, iPartId, iStateId, pRect, pClipRect));
  end;
  if UseNativeDrawing and IsTheme(hTheme, teComboBox) and
     DrawNativeDarkBackground(0, VSCLASS_DARK_COMBOBOX, hdc, iPartId, iStateId, pRect, pClipRect) then
    Exit(S_OK);
  if IsTheme(hTheme, teScrollBar) then begin
    if UseNativeDrawing and not DrawNativeDarkBackground(0, VSCLASS_DARK_SCROLLBAR,
      hdc, iPartId, iStateId, pRect, pClipRect) then
      DrawScrollBar(hTheme, hdc, iPartId, iStateId, pRect, pClipRect);

  end else if IsTheme(hTheme, teHeader) or IsTheme(hTheme, teListView) then begin
    LCanvas:= TCanvas.Create;
    try
      LCanvas.Handle:= hdc;
      AColor:= SysColor[COLOR_BTNFACE];
      case iPartId of
        HP_HEADERITEM, HP_HEADERITEMLEFT, HP_HEADERITEMRIGHT:
        begin
          if iStateId in [HIS_HOT, HIS_SORTEDHOT, HIS_ICONHOT, HIS_ICONSORTEDHOT] then
            FillGradient(hdc, Lighter(AColor, 174), Lighter(AColor, 166), pRect, GRADIENT_FILL_RECT_V)
          else
            FillGradient(hdc, Lighter(AColor, 124), Lighter(AColor, 116), pRect, GRADIENT_FILL_RECT_V);

          LCanvas.Pen.Color:= SysColor[COLOR_BTNSHADOW];
          if iPartId <> HP_HEADERITEMRIGHT then
            LCanvas.Line(pRect.Right - 1, pRect.Top, pRect.Right - 1, pRect.Bottom);
          LCanvas.Line(pRect.Left, pRect.Bottom - 1, pRect.Right, pRect.Bottom - 1);
        end;
        0:
          FillGradient(hdc, Lighter(AColor, 102), Lighter(AColor, 94), pRect, GRADIENT_FILL_RECT_V);
        HP_HEADERSORTARROW:
        begin
          LCanvas.Pen.Color:= SysColor[COLOR_BTNTEXT];
          if iStateId = HSAS_SORTEDUP then
          begin
            LCanvas.Line(pRect.Left + 3, 4, pRect.Left + 7, 0);
            LCanvas.Line(pRect.Left + 6, 1, pRect.Left + 10, 5);
          end
          else if iStateId = HSAS_SORTEDDOWN then
          begin
            LCanvas.Line(pRect.Left + 3, 1, pRect.Left + 7, 5);
            LCanvas.Line(pRect.Left + 6, 4, pRect.Left + 10, 0);
          end;
        end;
      end;
    finally
      LCanvas.Handle:= 0;
      LCanvas.Free;
    end;
  end else if IsTheme(hTheme, teToolTip) then begin
    Exit(DrawTooltipBackground(hTheme, hdc, iPartId, iStateId, pRect, pClipRect));
  end else if IsTheme(hTheme, teMenu) then begin
    if iPartId in [MENU_BARBACKGROUND, MENU_BARITEM, MENU_POPUPITEM, MENU_POPUPGUTTER,
                   MENU_POPUPSUBMENU, MENU_POPUPSEPARATOR, MENU_POPUPCHECK,
                   MENU_POPUPCHECKBACKGROUND] then begin
      LCanvas:= TCanvas.Create;
      try
        LCanvas.Handle:= hdc;

        if not (iPartId in [MENU_POPUPSUBMENU, MENU_POPUPCHECK, MENU_POPUPCHECKBACKGROUND]) then
        begin
          if needMenuHiglightBkg(iPartId,iStateId) then
            LCanvas.Brush.Color:= SysColor[COLOR_MENUHILIGHT]
          else begin
            LCanvas.Brush.Color:= SysColor[COLOR_MENUBAR];//RGBToColor(45, 45, 45);
          end;
          LCanvas.FillRect(pRect);
        end;

        if iPartId = MENU_POPUPCHECK then
        begin
          AStyle:= LCanvas.TextStyle;
          AStyle.Layout:= tlCenter;
          AStyle.Alignment:= taCenter;
          LCanvas.Brush.Style:= bsClear;
          LCanvas.Font.Name:= 'Segoe MDL2 Assets';
          if iStateId in [MC_CHECKMARKDISABLED, MC_BULLETDISABLED] then
            LCanvas.Font.Color:= SysColor[COLOR_GRAYTEXT]
          else
            LCanvas.Font.Color:= SysColor[COLOR_MENUTEXT];
          LCanvas.TextRect(pRect, pRect.TopLeft.X, pRect.TopLeft.Y, MDL_CHECKBOX_CHECKED, AStyle);
        end;

        if iPartId = MENU_POPUPSEPARATOR then
        begin
         LRect:= pRect;
         LCanvas.Pen.Color:= SysColor[COLOR_GRAYTEXT];//RGBToColor(112, 112, 112);
         LRect.Top:= LRect.Top + (LRect.Height div 2);
         LRect.Bottom:= LRect.Top;

         LCanvas.Line(LRect);
        end;

        if (iPartId = MENU_POPUPCHECKBACKGROUND) then
        begin
          LRect:= pRect;
          InflateRect(LRect, -1, -1);
          LCanvas.Pen.Color:= SysColor[COLOR_MENU];//RGBToColor(45, 45, 45);
          if iStateId = MCB_DISABLED then
            LCanvas.Brush.Color:= SysColor[COLOR_MENU]
          else
            LCanvas.Brush.Color:= SysColor[COLOR_MENUHILIGHT];
          LCanvas.RoundRect(LRect, 6, 6);
        end;

        if iPartId = MENU_POPUPSUBMENU then
        begin
          LCanvas.Brush.Style:= bsClear;
          LCanvas.Font.Name:= 'Segoe MDL2 Assets';
          if iStateId in [MSM_DISABLED, MSM_DISABLED + 2] then
            LCanvas.Font.Color:= SysColor[COLOR_GRAYTEXT]
          else
            LCanvas.Font.Color:= SysColor[COLOR_MENUTEXT];
          LCanvas.TextOut(pRect.Left, pRect.Top, MDL_MENU_SUBMENU);
        end;
      finally
        LCanvas.Handle:= 0;
        LCanvas.Free;
      end;
    end;
  end else if (hTheme = Win32Theme.Theme[teToolBar]) then begin
    if iPartId in [TP_BUTTON, TP_SPLITBUTTON, TP_SPLITBUTTONDROPDOWN] then
    begin
      LCanvas:= TCanvas.Create;
      try
        LCanvas.Handle:= hdc;
        AColor:= SysColor[COLOR_BTNFACE];

        if iStateId = TS_HOT then
          LCanvas.Brush.Color:= Lighter(AColor, 116)
        else if iStateId = TS_PRESSED then
          LCanvas.Brush.Color:= Darker(AColor, 116)
        else begin
          LCanvas.Brush.Color:= AColor;
        end;
        LCanvas.FillRect(pRect);

        if iStateId <> TS_NORMAL then begin
          if iStateId = TS_CHECKED then begin
            LRect:= pRect;
            InflateRect(LRect, -2, -2);
            LCanvas.Brush.Color:= Lighter(AColor, 146);
            LCanvas.FillRect(LRect);
          end;

          LCanvas.Pen.Color:= Darker(AColor, 140);
          LCanvas.RoundRect(pRect, 6, 6);

          LRect:= pRect;

          LCanvas.Pen.Color:= Lighter(AColor, 140);
          InflateRect(LRect, -1, -1);
          LCanvas.RoundRect(LRect, 6, 6);
        end;

      finally
        LCanvas.Handle:= 0;
        LCanvas.Free;
      end;

    end
    else if iPartId in [TP_SEPARATOR, TP_SEPARATORVERT] then
    begin
      LCanvas:= TCanvas.Create;
      try
        LRect:= pRect;
        LCanvas.Handle:= hdc;
        LCanvas.Brush.Color:= SysColor[COLOR_BTNSHADOW];

        if (iPartId = TP_SEPARATOR) then
        begin
          if (LRect.Right - LRect.Left) > 4 then
          begin
            LRect.Left := (LRect.Left + LRect.Right) div 2 - 1;
            LRect.Right := LRect.Left + 1;
          end;
          LRect.Top:= LRect.Top + 2;
          LRect.Bottom:= LRect.Bottom - 2;
        end
        else begin
          if (LRect.Bottom - LRect.Top) > 4 then
          begin
            LRect.Top := (LRect.Top + LRect.Bottom) div 2 - 1;
            LRect.Bottom := LRect.Top + 1;
          end;
          LRect.Left:= LRect.Left + 2;
          LRect.Right:= LRect.Right - 2;
        end;

        LCanvas.FillRect(LRect);

      finally
        LCanvas.Handle:= 0;
        LCanvas.Free;
      end;

    end;
    if iPartId = TP_SPLITBUTTONDROPDOWN then
    begin
      LCanvas:= TCanvas.Create;
      try
        LCanvas.Handle:= hdc;
        DrawUpDownArrow(hDC, LCanvas, pRect, udBottom);
      finally
        LCanvas.Handle:= 0;
        LCanvas.Free;
      end;
    end;
  end else if IsTheme(hTheme, teButton) then
    DrawButton(hTheme, hdc, iPartId, iStateId, pRect, pClipRect)
  else if IsTheme(hTheme, teEdit) then
    DrawEdit(hTheme,hdc,iPartId,iStateId,pRect,pClipRect)
  else if (hTheme = Win32Theme.Theme[teRebar]) then
    DrawRebar(hTheme,hdc,iPartId,iStateId,pRect,pClipRect)
  else if (UseNativeDrawing or ((iPartId in [TABP_PANE, TABP_BODY]) and
          ((ControlBorderFor(DrawControl, cbkTabs) <> cbrsDefault) or
           (DrawControl.TabSurfaceStyle in [tssLighter, tssDarker])))) and IsTheme(hTheme, teTab) then
    Exit(DrawTabBackground(0, hdc, iPartId, iStateId, pRect, pClipRect))

  else if IsPaletteTreeSelection(hTheme, iPartId, iStateId) then
    DrawTreeSelection(hdc, iStateId, pRect, pClipRect)
  else
    Exit(TrampolineDrawThemeBackground(hTheme, hdc, iPartId, iStateId, pRect, pClipRect));
  Result:= S_OK;
end;

var
  __CreateWindowExW: function(dwExStyle: DWORD; lpClassName: LPCWSTR; lpWindowName: LPCWSTR; dwStyle: DWORD; X: longint; Y: longint; nWidth: longint; nHeight: longint; hWndParent: HWND; hMenu: HMENU; hInstance: HINST; lpParam: LPVOID): HWND; stdcall;

function _DrawEdge(hdc: HDC; var qrc: TRect; edge: UINT; grfFlags: UINT): BOOL; stdcall;
var
  Original: HGDIOBJ;
  ClientRect: TRect;
  ColorDark, ColorLight: TColorRef;

  procedure DrawLine(X1, Y1, X2, Y2: Integer);
  begin
    MoveToEx(hdc, X1, Y1, nil);
    LineTo(hdc, X2, Y2);
  end;

  procedure InternalDrawEdge(Outer: Boolean; const R: TRect);
  var
    X1, Y1, X2, Y2: Integer;
    ColorLeftTop, ColorRightBottom: TColor;
  begin
    X1:= R.Left;
    Y1:= R.Top;
    X2:= R.Right;
    Y2:= R.Bottom;

    ColorLeftTop:= clNone;
    ColorRightBottom:= clNone;

    if Outer then
    begin
      if Edge and BDR_RAISEDOUTER <> 0 then
      begin
        ColorLeftTop:= ColorLight;
        ColorRightBottom:= ColorDark;
      end
      else if Edge and BDR_SUNKENOUTER <> 0 then
      begin
        ColorLeftTop:= ColorDark;
        ColorRightBottom:= ColorLight;
      end;
    end
    else
    begin
      if Edge and BDR_RAISEDINNER <> 0 then
      begin
        ColorLeftTop:= ColorLight;
        ColorRightBottom:= ColorDark;
      end
      else if Edge and BDR_SUNKENINNER <> 0 then
      begin
        ColorLeftTop:= ColorDark;
        ColorRightBottom:= ColorLight;
      end;
    end;

    SetDCPenColor(hdc, ColorLeftTop);

    if grfFlags and BF_LEFT <> 0 then
      DrawLine(X1, Y1, X1, Y2);
    if grfFlags and BF_TOP <> 0 then
      DrawLine(X1, Y1, X2, Y1);

    SetDCPenColor(hdc, ColorRightBottom);

    if grfFlags and BF_RIGHT <> 0 then
      DrawLine(X2, Y1, X2, Y2);
    if grfFlags and BF_BOTTOM <> 0 then
      DrawLine(X1, Y2, X2, Y2);
  end;

begin
  if PaintingLightDesigner then Exit(NativeDrawEdge(hdc, qrc, edge, grfFlags));
  Result:= False;
  if IsRectEmpty(qrc) then
    Exit;

  ClientRect:= qrc;
  Dec(ClientRect.Right, 1);
  Dec(ClientRect.Bottom, 1);
  Original:= SelectObject(hdc, GetStockObject(DC_PEN));
  try
    ColorDark:= SysColor[COLOR_BTNSHADOW];
    ColorLight:= SysColor[COLOR_BTNHIGHLIGHT];

    if Edge and (BDR_SUNKENOUTER or BDR_RAISEDOUTER) <> 0 then
    begin
      InternalDrawEdge(True, ClientRect);
    end;

    InflateRect(ClientRect, -1, -1);

    if Edge and (BDR_SUNKENINNER or BDR_RAISEDINNER) <> 0 then
    begin
      InternalDrawEdge(False, ClientRect);
      InflateRect(ClientRect, -1, -1);
    end;

    Inc(ClientRect.Right);
    Inc(ClientRect.Bottom);

    if grfFlags and BF_ADJUST <> 0 then
    begin
      qrc:= ClientRect;
    end;

    Result:= True;
  finally
    SelectObject(hdc, Original);
  end;
end;

{
  Retrieves the current color of the specified display element
}
function GetSysColorDark(nIndex: longint): DWORD; stdcall;
begin
  if PaintingLightDesigner then Exit(NativeGetSysColor(nIndex));
  if (nIndex >= 0) and (nIndex <= COLOR_ENDCOLORS) then
    Result:= SysColor[nIndex]
  else begin
    Result:= 0;
  end;
end;

{
  Retrieves a handle identifying a logical brush that corresponds to the specified color index
}
function GetSysColorBrushDark(nIndex: longint): HBRUSH; stdcall;
begin
  if (nIndex >= 0) and (nIndex <= COLOR_ENDCOLORS) then
  begin
    if (SysColorBrush[nIndex] = 0) then
    begin
      SysColorBrush[nIndex]:= CreateSolidBrush(SysColor[nIndex]);
    end;
    Result:= SysColorBrush[nIndex];
  end
  else begin
    Result:= CreateSolidBrush(GetSysColorDark(nIndex));
  end;
end;

function ControlBorderWindowProc(Window: HWND; Msg: UINT; wParam: Windows.WPARAM;
  lParam: Windows.LPARAM; uISubClass: UINT_PTR; dwRefData: DWORD_PTR): LRESULT; stdcall;
var
  DC: HDC;
  Bounds: TRect;
  Info: Windows.TWindowInfo;
  BorderX, BorderY, BorderColor, FillColor, DCState: Integer;
begin
  Result:= DefSubclassProc(Window, Msg, wParam, lParam);
  case Msg of
    WM_SETFOCUS, WM_KILLFOCUS, WM_ENABLE:
      if dwRefData in [Ord(cbpEdit), Ord(cbpOriginalEdit)] then
        Windows.RedrawWindow(Window, nil, 0, RDW_INVALIDATE or RDW_FRAME);
    WM_NCPAINT, WM_PRINT:
      begin
        if (Msg = WM_PRINT) and ((lParam and PRF_NONCLIENT = 0) or
          ((lParam and PRF_CHECKVISIBLE <> 0) and not IsWindowVisible(Window))) then Exit;
        Info.cbSize:= SizeOf(Info);
        if not Windows.GetWindowInfo(Window, Info) then Exit;
        if (Info.dwExStyle and WS_EX_CLIENTEDGE = 0) and (Info.dwStyle and WS_BORDER = 0) then Exit;
        BorderX:= Min(Info.rcClient.Left - Info.rcWindow.Left, Info.rcWindow.Right - Info.rcClient.Right);
        BorderY:= Min(Info.rcClient.Top - Info.rcWindow.Top, Info.rcWindow.Bottom - Info.rcClient.Bottom);
        if (BorderX <= 0) or (BorderY <= 0) then Exit;
        Bounds:= Info.rcWindow;
        OffsetRect(Bounds, -Bounds.Left, -Bounds.Top);
        BorderColor:= BorderColorIndex(False, IsWindowEnabled(Window));
        FillColor:= COLOR_WINDOW;
        case TControlBorderPaint(dwRefData) of
          cbpEdit, cbpOriginalEdit:begin
            FillColor:= COLOR_BTNFACE;
            BorderColor:= BorderColorIndex(Windows.GetFocus = Window, IsWindowEnabled(Window));
            if (dwRefData = Ord(cbpOriginalEdit)) and (BorderColor = COLOR_ACTIVEBORDER) then
              BorderColor:= COLOR_GRAYTEXT;
          end;
          cbpScrollBox:begin
            BorderColor:= COLOR_BTNSHADOW;
            FillColor:= COLOR_BTNHIGHLIGHT;
          end;
        end;
        if Msg = WM_PRINT then
          DC:= HDC(wParam)
        else
          DC:= GetWindowDC(Window);
        if DC = 0 then Exit;
        DCState:= SaveDC(DC);
        try
          if DCState = 0 then Exit;
          if ExcludeClipRect(DC, BorderX, BorderY, Bounds.Right - BorderX, Bounds.Bottom - BorderY) = ERROR then Exit;
          Windows.FillRect(DC, Bounds, GetSysColorBrushDark(FillColor));
          Windows.FrameRect(DC, Bounds, GetSysColorBrushDark(BorderColor));
        finally
          if DCState <> 0 then RestoreDC(DC, DCState);
          if Msg = WM_NCPAINT then ReleaseDC(Window, DC);
        end;
      end;
  end;
end;

procedure ApplyControlBorder(Window: HWND; const Control: TWinControl;
  Kind: TControlBorderKind; DefaultStyle: TDarkControlBorderStyle; Paint: TControlBorderPaint);
var
  Style: TDarkControlBorderStyle;
  ExStyle, WindowStyle: LONG_PTR;
  RemoveWindowBorder: Boolean;
begin
  if (Window = 0) or (csDesigning in Control.ComponentState) or
     IsLightDesignerControl(Control) or UseNativeDrawing then Exit;
  ExStyle:= GetWindowLongPtr(Window, GWL_EXSTYLE);
  WindowStyle:= GetWindowLongPtr(Window, GWL_STYLE);
  if (ExStyle and WS_EX_CLIENTEDGE = 0) and (WindowStyle and WS_BORDER = 0) then Exit;
  Style:= ControlBorderFor(DrawControl, Kind);
  RemoveWindowBorder:= Style = cbrsNone;
  if Style = cbrsDefault then
  begin
    Style:= DefaultStyle;
    RemoveWindowBorder:= DrawControl.BorderStyleOverride;
    if Kind in [cbkEdit, cbkSpinEdit] then Paint:= cbpOriginalEdit;
  end
  else if Paint = cbpScrollBox then
    Paint:= cbpPlain;
  case Style of
    cbrsPalette:
      SetWindowSubclass(Window, @ControlBorderWindowProc, ID_SUB_CONTROLBORDER, Ord(Paint));
    cbrsNone:
      begin
        SetWindowLongPtr(Window, GWL_EXSTYLE, ExStyle and not WS_EX_CLIENTEDGE);
        if RemoveWindowBorder then
          SetWindowLongPtr(Window, GWL_STYLE, WindowStyle and not WS_BORDER);
        SetWindowPos(Window, 0, 0, 0, 0, 0,
          SWP_NOMOVE or SWP_NOSIZE or SWP_NOZORDER or SWP_NOACTIVATE or SWP_FRAMECHANGED);
      end;
  end;
end;

class function TWin32WSCustomEditDark.CreateHandle(
  const AWinControl: TWinControl; const AParams: TCreateParams): HWND;
begin
  Result:= inherited CreateHandle(AWinControl, AParams);
  ApplyControlBorder(Result, AWinControl, cbkEdit, cbrsPalette, cbpEdit);
end;

class function TWin32WSCustomFloatSpinEditDark.CreateHandle(
  const AWinControl: TWinControl; const AParams: TCreateParams): HWND;
begin
  Result:= inherited CreateHandle(AWinControl, AParams);
  ApplyControlBorder(Result, AWinControl, cbkSpinEdit, cbrsPalette, cbpEdit);
end;

const
  ClassNameW: PWideChar = 'TCustomForm';
  ClassNameTC: PWideChar = 'TTOTAL_CMD'; // for compatibility with plugins

function _CreateWindowExW(dwExStyle: DWORD; lpClassName: LPCWSTR; lpWindowName: LPCWSTR; dwStyle: DWORD; X: longint; Y: longint; nWidth: longint; nHeight: longint; hWndParent: HWND; hMenu: HMENU; hInstance: HINST; lpParam: LPVOID): HWND; stdcall;
var
  AParams: PNCCreateParams absolute lpParam;
  WasLight: Boolean;
begin
  if Assigned(LightDesigner) and (IsLightDesignerWindow(hWndParent) or
     ((hInstance = System.HInstance) and Assigned(AParams) and
      IsLightDesignerControl(AParams^.WinControl))) then
  begin
    WasLight:= PaintingLightDesigner;
    PaintingLightDesigner:= True;
    try
      Result:= __CreateWindowExW(dwExStyle, lpClassName, lpWindowName, dwStyle,
        X, Y, nWidth, nHeight, hWndParent, hMenu, hInstance, lpParam);
      if Result <> 0 then
      begin
        AllowDarkModeForWindow(Result, False);
        Application.QueueAsyncCall(@LightDesigner.AttachWindow, PtrInt(Result));
      end;
    finally
      PaintingLightDesigner:= WasLight;
    end;
    Exit;
  end;
  if IsDarkModeEnabled then
  begin
    if Assigned(AParams) and (AParams^.WinControl is TCustomForm) then
    begin
      if (hWndParent = 0) and AParams^.WinControl.ClassNameIs('TfrmMain') then
        lpClassName:= ClassNameTC
      else begin
        lpClassName:= ClassNameW;
      end;
    end else begin
      dwExStyle:= dwExStyle or WS_EX_CONTEXTHELP;
    end;
  end;
  Result:= __CreateWindowExW(dwExStyle, lpClassName, lpWindowName, dwStyle, X, Y, nWidth, nHeight, hWndParent, hMenu, hInstance, lpParam);
end;

type
  TQuestionDialogPlacement = class
    WorkArea: TRect;
    CenterRect: TRect;
    Handled: Boolean;
    procedure FormAdded(Sender: TObject; Form: TCustomForm);
    procedure FirstShow(Sender: TObject);
  end;

procedure TQuestionDialogPlacement.FormAdded(Sender: TObject; Form: TCustomForm);
begin
  if Handled or not Form.ClassNameIs('TQuestionDlg') then Exit;
  Handled:= True;
  Form.SetInitialBounds(WorkArea.Left, WorkArea.Top, Form.Width, Form.Height);
  Form.AddHandlerFirstShow(@FirstShow, True);
end;

procedure TQuestionDialogPlacement.FirstShow(Sender: TObject);
var
  Form: TCustomForm;
  Bounds: TRect;
  X, Y: Integer;
begin
  Form:= TCustomForm(Sender);
  if not Windows.GetWindowRect(Form.Handle, Bounds) then
    Bounds:= Form.BoundsRect;
  X:= CenterRect.Left + (CenterRect.Width - Bounds.Width) div 2;
  Y:= CenterRect.Top + (CenterRect.Height - Bounds.Height) div 2;
  X:= Max(WorkArea.Left, Min(WorkArea.Right - Bounds.Width, X));
  Y:= Max(WorkArea.Top, Min(WorkArea.Bottom - Bounds.Height, Y));
  Form.SetBounds(X, Y, Form.Width, Form.Height);
end;

function TaskDialogIndirectDark(const pTaskConfig: PTASKDIALOGCONFIG; pnButton: PInteger; pnRadioButton: PInteger; pfVerificationFlagChecked: PBOOL): HRESULT; stdcall;
const
  BTN_USER = $1000;
var
  Idx: Integer;
  Index: Integer;
  Button: TDialogButton;
  Buttons: TDialogButtons;
  DlgType: Integer = idDialogInfo;
  Monitor: TMonitor;
  OwnerRect: TRect;
  Placement: TQuestionDialogPlacement;
begin
  if pTaskConfig = nil then Exit(E_INVALIDARG);
  with pTaskConfig^ do
  begin
    if Assigned(pfCallback) or (cButtons = 0) or (dwCommonButtons <> 0) or
       (cRadioButtons <> 0) or (pszVerificationText <> nil) or (pszFooter <> nil) or
       (pszMainInstruction <> nil) or (pszExpandedInformation <> nil) then
      Exit(CommCtrl.TaskDialogIndirect(pTaskConfig, pnButton, pnRadioButton, pfVerificationFlagChecked));

    if (pszMainIcon = TD_INFORMATION_ICON) then
      DlgType:= idDialogInfo
    else if (pszMainIcon = TD_WARNING_ICON) then
      DlgType:= idDialogWarning
    else if (pszMainIcon = TD_ERROR_ICON) then
      DlgType:= idDialogError
    else if (pszMainIcon = TD_SHIELD_ICON) then
      DlgType:= idDialogShield
    else if (dwFlags and TDF_USE_HICON_MAIN <> 0) then
    begin
      if (hMainIcon = Windows.LoadIcon(0, IDI_QUESTION)) then
        DlgType:= idDialogConfirm;
    end;

    Buttons:= TDialogButtons.Create(TDialogButton);
    try
      for Index:= 0 to cButtons - 1 do
      begin
        Button:= Buttons.Add;
        Idx:= pButtons[Index].nButtonID;
        Button.ModalResult:= (Idx + BTN_USER);
        Button.Default:= (Idx = nDefaultButton);
        Button.Caption:= UTF8Encode(UnicodeString(pButtons[Index].pszButtonText));
      end;

      Placement:= nil;
      try
        if (hwndParent <> 0) and Windows.IsWindow(hwndParent) then
        begin
          Monitor:= Screen.MonitorFromWindow(hwndParent, mdNearest);
          if Assigned(Monitor) then
          begin
            Placement:= TQuestionDialogPlacement.Create;
            Placement.WorkArea:= Monitor.WorkAreaRect;
            Placement.CenterRect:= Placement.WorkArea;
            if (dwFlags and TDF_POSITION_RELATIVE_TO_WINDOW <> 0) and
               Windows.GetWindowRect(hwndParent, OwnerRect) then
              Placement.CenterRect:= OwnerRect;
            Screen.AddHandlerFormAdded(@Placement.FormAdded, True);
          end;
        end;
        Result:= DefaultQuestionDialog(UTF8Encode(UnicodeString(pszWindowTitle)),
                                       UTF8Encode(UnicodeString(pszContent)), DlgType, Buttons, 0);
      finally
        if Assigned(Placement) then
        begin
          Screen.RemoveHandlerFormAdded(@Placement.FormAdded);
          Placement.Free;
        end;
      end;

      if Assigned(pnButton) then
      begin
        if (Result < BTN_USER) then
          pnButton^:= Result
        else begin
          pnButton^:= Result - BTN_USER;
        end;
      end;
      if Assigned(pnRadioButton) then pnRadioButton^:= 0;
      if Assigned(pfVerificationFlagChecked) then pfVerificationFlagChecked^:= False;
    finally
      Buttons.Free;
    end;
  end;
  Result:= S_OK;
end;

procedure SubClassUpDown;
var
  Window: HWND;
begin
  Window:= CreateWindowW(UPDOWN_CLASSW, nil, 0, 0, 0, 200, 20, 0, 0, HINSTANCE, nil);
  OldUpDownWndProc:= Windows.WNDPROC(GetClassLongPtr(Window, GCLP_WNDPROC));

  SetClassLongPtr(Window, GCLP_WNDPROC, LONG_PTR(@UpDownWndProc));
  DestroyWindow(Window);
end;

procedure ScreenFormEvent(Self, Sender: TObject; Form: TCustomForm);
begin
  if Assigned(Form.Menu) and not IsLightDesignerControl(Form) then
  begin
    Form.Menu.OwnerDraw:= True;
    SetMenuBackground(GetMenu(Form.Handle));
    Form.Menu.OwnerDraw:= False;
  end;
end;

procedure DarkFormChanged(Form: TObject);
begin
  if not IsDarkModeEnabled then
    Exit;
  if Form is TForm then
    ScreenFormEvent(nil,nil,Form as TForm);
end;

procedure UpdateDefaultButtonColors;
begin
  if not Assigned(LightDesigner) then
  begin
    DefBtnColors[dctFont]:= SysColor[COLOR_BTNTEXT];
    DefBtnColors[dctBrush]:= SysColor[COLOR_BTNFACE];
  end;
end;

{
  Override several widgetset controls
}
procedure ApplyDarkStyle;
var
  Handler: TMethod;
  Index: TThemedElement;
begin
  if not IsDarkModeEnabled then
    Exit;

  SubClassUpDown;

  OpenThemeData:= @InterceptOpenThemeData;

  UpdateDefaultButtonColors;

  Handler.Code:= @ScreenFormEvent;
  Screen.AddHandlerFormVisibleChanged(TScreenFormEvent(Handler), True);

  with TWinControl.Create(nil) do Free;
  RegisterWSComponent(TWinControl, TWin32WSWinControlDark);

  WSComCtrls.RegisterStatusBar;
  RegisterWSComponent(TStatusBar, TWin32WSStatusBarDark);

  WSStdCtrls.RegisterCustomComboBox;
  RegisterWSComponent(TCustomComboBox, TWin32WSCustomComboBoxDark);

  WSStdCtrls.RegisterCustomEdit;
  RegisterWSComponent(TCustomEdit, TWin32WSCustomEditDark);

  WSSpin.RegisterCustomFloatSpinEdit;
  RegisterWSComponent(TCustomFloatSpinEdit, TWin32WSCustomFloatSpinEditDark);

  WSStdCtrls.RegisterCustomMemo;
  RegisterWSComponent(TCustomMemo, TWin32WSCustomMemoDark);

  WSStdCtrls.RegisterCustomListBox;
  RegisterWSComponent(TCustomListBox, TWin32WSCustomListBoxDark);

  WSComCtrls.RegisterCustomListView;
  RegisterWSComponent(TCustomListView, TWin32WSCustomListViewDark);

  WSForms.RegisterScrollingWinControl;

  WSForms.RegisterCustomForm;
  RegisterWSComponent(TCustomForm, TWin32WSCustomFormDark);

  WSMenus.RegisterMenu;
  WSMenus.RegisterPopupMenu;
  RegisterWSComponent(TPopupMenu, TWin32WSPopupMenuDark);
  if (PopupMenuHook = 0) and not UseNativeDrawing then
    PopupMenuHook:= SetWindowsHookEx(WH_CALLWNDPROC, @WatchPopupMenus, 0, GetCurrentThreadId);

  WSForms.RegisterScrollBox;
  RegisterWSComponent(TScrollBox, TWin32WSScrollBoxDark);

  ComCtrls.RegisterCustomTabControl;
  RegisterWSComponent(TCustomTabControl, TWin32WSCustomTabControlDark);

  RegisterCustomTrackBar;
  RegisterWSComponent(TCustomTrackBar, TWin32WSTrackBarDark);

  DrawThemeText:= @DrawThemeTextDark;
  DrawThemeBackground:= @DrawThemeBackgroundDark;

  DefaultWindowInfo.DefWndProc:= @WindowProc;

  TaskDialogIndirect:= @TaskDialogIndirectDark;

  Win32Theme:= TWin32ThemeServices(ThemeServices);
end;

function FormWndProc(Window: HWnd; Msg: UInt; WParam: Windows.WParam;
    LParam: Windows.LParam): LResult; stdcall;
var
  Info: PWin32WindowInfo;
begin
  if IsDarkModeEnabled then
  begin
    if Msg = WM_CREATE then
    begin
      AllowDarkModeForWindow(Window, True);
      RefreshTitleBarThemeColor(Window);
    end
    else if (Msg = WM_SETFONT) then
    begin
      Info := GetWin32WindowInfo(Window);
      if Assigned(Info) then
      begin
       Info^.DefWndProc:= @WindowProc;
      end;
      Result:= CallWindowProc(@WindowProc, Window, Msg, WParam, LParam);
      Exit;
    end;
  end;
  Result:= DefWindowProcW(Window, Msg, WParam, LParam);
end;

procedure DrawCheckBox(hTheme: HTHEME; hdc: HDC; iPartId, iStateId: Integer; const pRect: TRect;
  pClipRect: PRECT);
var
  LCanvas: TCanvas;
  AStyle: TTextStyle;
begin
  LCanvas:= TCanvas.Create;
  try
    LCanvas.Handle:= HDC;

    LCanvas.Brush.Color:= clBtnFace;
    LCanvas.FillRect(pRect);

    AStyle:= LCanvas.TextStyle;
    AStyle.Layout:= tlCenter;
    AStyle.ShowPrefix:= True;

    // Fill checkbox rect
    LCanvas.Font.Name:= 'Segoe MDL2 Assets';
    LCanvas.Font.Color:= SysColor[COLOR_WINDOW];
    LCanvas.TextRect(pRect, pRect.TopLeft.X, pRect.TopLeft.Y, MDL_CHECKBOX_FILLED, AStyle);

    // Draw checkbox border
    if iStateId in [CBS_UNCHECKEDHOT, CBS_MIXEDHOT, CBS_CHECKEDHOT] then
      LCanvas.Font.Color:= SysColor[COLOR_HIGHLIGHT]
    else begin
      LCanvas.Font.Color:= SysColor[COLOR_GRAYTEXT];//RGBToColor(192, 192, 192);
    end;
    LCanvas.TextRect(pRect, pRect.TopLeft.X, pRect.TopLeft.Y, MDL_CHECKBOX_OUTLINE, AStyle);

    // Draw checkbox state
    if iStateId in [CBS_MIXEDDISABLED, CBS_CHECKEDDISABLED] then
      LCanvas.Font.Color:= SysColor[COLOR_GRAYTEXT]
    else
      LCanvas.Font.Color:= SysColor[COLOR_WINDOWTEXT];
    if iStateId in [CBS_MIXEDNORMAL, CBS_MIXEDHOT,
                    CBS_MIXEDPRESSED, CBS_MIXEDDISABLED] then
      LCanvas.TextRect(pRect, pRect.TopLeft.X, pRect.TopLeft.Y, MDL_CHECKBOX_GRAYED, AStyle)
    else if iStateId in [CBS_CHECKEDNORMAL, CBS_CHECKEDHOT,
                         CBS_CHECKEDPRESSED, CBS_CHECKEDDISABLED] then
      LCanvas.TextRect(pRect, pRect.TopLeft.X, pRect.TopLeft.Y, MDL_CHECKBOX_CHECKED, AStyle);
  finally
    LCanvas.Handle:= 0;
    LCanvas.Free;
  end;
end;

function DrawNativeDarkBackground(Theme: HTHEME; ClassName: PWideChar; DC: HDC;
  Part, State: Integer; const Bounds: TRect; ClipRect: PRECT): Boolean;
var
  NativeTheme: HTHEME;
begin
  NativeTheme:= Theme;
  if NativeTheme = 0 then
    NativeTheme:= OpenThemeForDC(ClassName, DC);
  if NativeTheme = 0 then Exit(False);
  try
    Result:= IsThemePartDefined(NativeTheme, Part, 0) and
      (TrampolineDrawThemeBackground(NativeTheme, DC, Part, State, Bounds, ClipRect) = S_OK);
  finally
    if Theme = 0 then CloseThemeData(NativeTheme);
  end;
end;

function EditBorderKind(DC: HDC): TControlBorderKind;
var
  Window: HWND;
  Info: PWin32WindowInfo;
  Control: TWinControl;
begin
  Window:= WindowFromDC(DC);
  while Window <> 0 do
  begin
    Info:= GetWin32WindowInfo(Window);
    if Assigned(Info) then
    begin
      Control:= Info^.WinControl;
      if Control = nil then Control:= Info^.AWinControl;
      if Control is TCustomFloatSpinEdit then Exit(cbkSpinEdit);
      if Control is TCustomMemo then Exit(cbkMemo);
      if Control is TCustomComboBox then Exit(cbkComboBox);
      if Control is TCustomEdit then Break;
    end;
    Window:= GetAncestor(Window, GA_PARENT);
  end;
  Result:= cbkEdit;
end;

procedure DrawEdit(hTheme: HTHEME; hdc: HDC; iPartId, iStateId: Integer; const pRect: TRect;
  pClipRect: PRECT);
var
  DCState, BorderColor: Integer;
  Style: TDarkControlBorderStyle;
begin
  if UseNativeDrawing and
     DrawNativeDarkBackground(0, VSCLASS_DARK_EDIT, hdc, iPartId, iStateId, pRect, pClipRect) then Exit;
  if iPartId <> EP_EDITTEXT then
  begin
    TrampolineDrawThemeBackground(hTheme, hdc, iPartId, iStateId, pRect, pClipRect);
    Exit;
  end;
  Style:= ControlBorderFor(DrawControl, EditBorderKind(hdc));
  if Style = cbrsNone then Exit;
  if (Style = cbrsNative) and
     DrawNativeDarkBackground(0, VSCLASS_DARK_EDIT, hdc, iPartId, iStateId, pRect, pClipRect) then Exit;
  BorderColor:= BorderColorIndex(iStateId in [ETS_FOCUSED, ETS_SELECTED], iStateId <> ETS_DISABLED);
  if Style = cbrsDefault then
    case iStateId of
      ETS_HOT, ETS_FOCUSED, ETS_SELECTED: BorderColor:= COLOR_BTNTEXT;
      ETS_DISABLED, ETS_READONLY: BorderColor:= COLOR_BTNHIGHLIGHT;
    else
      BorderColor:= COLOR_GRAYTEXT;
    end;
  DCState:= SaveDC(hdc);
  if DCState = 0 then Exit;
  try
    if Assigned(pClipRect) then
      with pClipRect^ do IntersectClipRect(hdc, Left, Top, Right, Bottom);
    Windows.FrameRect(hdc, pRect, GetSysColorBrushDark(BorderColor));
  finally
    RestoreDC(hdc, DCState);
  end;
end;

procedure DrawReBar(hTheme: HTHEME; hdc: HDC; iPartId, iStateId: Integer; const pRect: TRect; pClipRect: PRECT);
var
  LCanvas: TCanvas;
begin
  // Draw only background, need fix it
  LCanvas:= TCanvas.Create;
  try
    LCanvas.Handle:= HDC;

    LCanvas.Brush.Style:= bsClear;
    LCanvas.Pen.Color:=SysColor[COLOR_BTNFACE];

    {case iStateId of
    end;}
    LCanvas.RoundRect(pRect, 0, 0);
  finally
    LCanvas.Handle:= 0;
    LCanvas.Free;
  end;
end;


procedure DrawRadionButton(hTheme: HTHEME; hdc: HDC; iPartId, iStateId: Integer; const pRect: TRect;
  pClipRect: PRECT);
var
  LCanvas: TCanvas;
  AStyle: TTextStyle;
begin
  LCanvas:= TCanvas.Create;
  try
    LCanvas.Handle:= hdc;

    LCanvas.Brush.Color:= SysColor[COLOR_BTNFACE];
    LCanvas.FillRect(pRect);

    AStyle:= LCanvas.TextStyle;
    AStyle.Layout:= tlCenter;
    AStyle.ShowPrefix:= True;

    // Draw radio circle
    LCanvas.Font.Name:= 'Segoe MDL2 Assets';
    LCanvas.Font.Color:= SysColor[COLOR_WINDOW];
    LCanvas.TextRect(pRect, pRect.TopLeft.X, pRect.TopLeft.Y, MDL_RADIO_FILLED, AStyle);

    // Draw radio button state
    if iStateId in [RBS_CHECKEDNORMAL, RBS_CHECKEDHOT,
                    RBS_CHECKEDPRESSED, RBS_CHECKEDDISABLED] then
    begin
      if iStateId = RBS_CHECKEDDISABLED then
        LCanvas.Font.Color:= SysColor[COLOR_GRAYTEXT]
      else
        LCanvas.Font.Color:= SysColor[COLOR_WINDOWTEXT];
      LCanvas.TextRect(pRect, pRect.TopLeft.X, pRect.TopLeft.Y, MDL_RADIO_CHECKED, AStyle );
    end;

    // Set outline circle color
    if iStateId in [RBS_UNCHECKEDPRESSED, RBS_CHECKEDPRESSED] then
      LCanvas.Font.Color:= SysColor[COLOR_HIGHLIGHT]//RGBToColor(83, 160, 237)
    else if iStateId in [RBS_UNCHECKEDHOT, RBS_CHECKEDHOT] then
      LCanvas.Font.Color:= SysColor[COLOR_HIGHLIGHT]
    else begin
      LCanvas.Font.Color:= SysColor[COLOR_GRAYTEXT];//RGBToColor(192, 192, 192);
    end;
    // Draw outline circle
    LCanvas.TextRect(pRect, pRect.TopLeft.X, pRect.TopLeft.Y, MDL_RADIO_OUTLINE, AStyle);
  finally
    LCanvas.Handle:= 0;
    LCanvas.Free;
  end;
end;

procedure DrawGroupBox(hTheme: HTHEME; hdc: HDC; iPartId, iStateId: Integer; const pRect: TRect;
  pClipRect: PRECT);
var
  LCanvas: TCanvas;
  DCState: Integer;
  Style: TDarkControlBorderStyle;
begin
  Style:= ControlBorderFor(DrawControl, cbkGroupBox);
  if Style = cbrsNone then Exit;
  if (Style = cbrsNative) and
     DrawNativeDarkBackground(0, VSCLASS_DARK_BUTTON, hdc, iPartId, iStateId, pRect, pClipRect) then Exit;
  DCState:= SaveDC(hdc);
  if DCState = 0 then Exit;
  LCanvas:= TCanvas.Create;
  try
    if Assigned(pClipRect) then
      with pClipRect^ do IntersectClipRect(hdc, Left, Top, Right, Bottom);
    LCanvas.Handle:= HDC;

    // Draw border
    LCanvas.Brush.Style:= bsClear;
    if Style = cbrsDefault then
      LCanvas.Pen.Color:= SysColor[COLOR_BTNHIGHLIGHT]
    else
      LCanvas.Pen.Color:= SysColor[BorderColorIndex(False, iStateId <> GBS_DISABLED)];
    LCanvas.RoundRect(pRect, 10, 10);
  finally
    LCanvas.Handle:= 0;
    LCanvas.Free;
    RestoreDC(hdc, DCState);
  end;
end;

procedure DrawScrollBar(hTheme: HTHEME; hdc: HDC; iPartId, iStateId: Integer; const pRect: TRect;
  pClipRect: PRECT);
var
  LCanvas: TCanvas;
  AStyle: TTextStyle;
  Arrow: string;
  Thumb: TRect;
  Hot: Boolean;
  SavedDC: Integer;
begin
  SavedDC:= SaveDC(hdc);
  if SavedDC = 0 then Exit;
  LCanvas:= TCanvas.Create;
  try
    if Assigned(pClipRect) then
      with pClipRect^ do IntersectClipRect(hdc, Left, Top, Right, Bottom);
    LCanvas.Handle:= hdc;
    LCanvas.Brush.Color:= SysColor[COLOR_SCROLLBAR];
    case iPartId of
      SBP_ARROWBTN:
      begin
        case iStateId of
          ABS_UPNORMAL, ABS_UPHOT, ABS_UPPRESSED, ABS_UPDISABLED, ABS_UPHOVER:
            Arrow:= MDL_SCROLLBOX_BTNUP;
          ABS_DOWNNORMAL, ABS_DOWNHOT, ABS_DOWNPRESSED, ABS_DOWNDISABLED, ABS_DOWNHOVER:
            Arrow:= MDL_SCROLLBOX_BTNDOWN;
          ABS_LEFTNORMAL, ABS_LEFTHOT, ABS_LEFTPRESSED, ABS_LEFTDISABLED, ABS_LEFTHOVER:
            Arrow:= MDL_SCROLLBOX_BTNLEFT;
          ABS_RIGHTNORMAL, ABS_RIGHTHOT, ABS_RIGHTPRESSED, ABS_RIGHTDISABLED, ABS_RIGHTHOVER:
            Arrow:= MDL_SCROLLBOX_BTNRIGHT;
          else Exit;
        end;
        Hot:= iStateId in [ABS_UPHOT, ABS_DOWNHOT, ABS_LEFTHOT, ABS_RIGHTHOT,
          ABS_UPPRESSED, ABS_DOWNPRESSED, ABS_LEFTPRESSED, ABS_RIGHTPRESSED];
        LCanvas.Font.Color:= SysColor[COLOR_BTNTEXT];
        if Hot then
        begin
          LCanvas.Brush.Color:= SysColor[COLOR_HIGHLIGHT];
          LCanvas.Font.Color:= SysColor[COLOR_HIGHLIGHTTEXT];
        end
        else if iStateId in [ABS_UPDISABLED, ABS_DOWNDISABLED, ABS_LEFTDISABLED, ABS_RIGHTDISABLED] then
          LCanvas.Font.Color:= SysColor[COLOR_GRAYTEXT];
        LCanvas.FillRect(pRect);
        AStyle:= LCanvas.TextStyle;
        AStyle.Alignment:= taCenter;
        AStyle.Layout:= tlCenter;
        LCanvas.Font.Name:= 'Segoe MDL2 Assets';
        LCanvas.TextRect(pRect, pRect.Left, pRect.Top, Arrow, AStyle);
      end;
      SBP_THUMBBTNHORZ, SBP_THUMBBTNVERT:
      begin
        LCanvas.FillRect(pRect);
        Thumb:= pRect;
        if iPartId = SBP_THUMBBTNHORZ then
          InflateRect(Thumb, 0, -Max(1, (Thumb.Bottom - Thumb.Top) div 5))
        else
          InflateRect(Thumb, -Max(1, (Thumb.Right - Thumb.Left) div 5), 0);
        Hot:= iStateId in [SCRBS_HOT, SCRBS_PRESSED];
        if Hot then
          LCanvas.Brush.Color:= SysColor[COLOR_HIGHLIGHT]
        else
          LCanvas.Brush.Color:= SysColor[COLOR_BTNHIGHLIGHT];
        LCanvas.FillRect(Thumb);
        LCanvas.Brush.Color:= SysColor[COLOR_ACTIVEBORDER];
        LCanvas.FrameRect(Thumb);
      end;
      SBP_GRIPPERHORZ, SBP_GRIPPERVERT: ;
      else LCanvas.FillRect(pRect);
    end;
  finally
    LCanvas.Handle:= 0;
    LCanvas.Free;
    RestoreDC(hdc, SavedDC);
  end;
end;

procedure DrawPushButton(hTheme: HTHEME; hdc: HDC; iPartId, iStateId: Integer; const pRect: TRect;
  pClipRect: PRECT);
var
  LCanvas: TCanvas;
begin
  LCanvas:= TCanvas.Create;
  try
    LCanvas.Handle:= HDC;

    LCanvas.Brush.Style:= bsClear;

    if iStateId in [PBS_NORMAL,PBS_DEFAULTED,PBS_DEFAULTED_ANIMATING] then begin
      LCanvas.Brush.Color:= SysColor[COLOR_BTNFACE];
      LCanvas.Pen.Color:= SysColor[COLOR_BTNHIGHLIGHT];
    end else if iStateId in [PBS_HOT] then begin
      LCanvas.Brush.Color:= SysColor[COLOR_BTNHIGHLIGHT];
      LCanvas.Pen.Color:= SysColor[COLOR_BTNHIGHLIGHT];
    end else if iStateId in [PBS_PRESSED] then begin
      LCanvas.Brush.Color:= SysColor[COLOR_BTNFACE];
      LCanvas.Pen.Color:= SysColor[COLOR_BTNHIGHLIGHT];
    end else begin
      LCanvas.Brush.Color:= SysColor[COLOR_3DDKSHADOW];
      LCanvas.Pen.Color:= SysColor[COLOR_BTNHIGHLIGHT];
    end;

    LCanvas.RoundRect(pRect, 10, 10);
  finally
    LCanvas.Handle:= 0;
    LCanvas.Free;
  end;
end;


procedure DrawNativeCheckBoxMark(Theme: HTHEME; DC: HDC; State: Integer;
  const Bounds: TRect; ClipRect: PRect);
var
  Image: Graphics.TBitmap;
  ImageDC: HDC;
  ImageBounds, Interior, PaintBounds: TRect;
  Size, MarkLeft, MarkTop, Radius, Coverage: Double;
  Width, Height, Inset, X, Y, SavedDC: Integer;
  Fill, Ink, Pixel: COLORREF;

  function Contrast(Color: COLORREF): Integer;
  begin
    Result:= Abs(Integer(GetRValue(Color)) - GetRValue(Fill)) +
             Abs(Integer(GetGValue(Color)) - GetGValue(Fill)) +
             Abs(Integer(GetBValue(Color)) - GetBValue(Fill));
  end;

  function SegmentDistanceSquared(PX, PY, AX, AY, BX, BY: Double): Double;
  var
    DX, DY, Position: Double;
  begin
    DX:= BX - AX;
    DY:= BY - AY;
    Position:= EnsureRange(((PX - AX) * DX + (PY - AY) * DY) / (Sqr(DX) + Sqr(DY)), 0.0, 1.0);
    Result:= Sqr(PX - AX - Position * DX) + Sqr(PY - AY - Position * DY);
  end;

  function MarkCoverage(PX, PY: Double): Double;
  var
    Distance: Double;
  begin
    PX:= (PX - MarkLeft) / Size;
    PY:= (PY - MarkTop) / Size;
    Distance:= Sqrt(Min(SegmentDistanceSquared(PX, PY, 0.27, 0.55, 0.39, 0.68),
                        SegmentDistanceSquared(PX, PY, 0.39, 0.68, 0.74, 0.33))) * Size;
    Result:= EnsureRange(Radius + 0.5 - Distance, 0.0, 1.0);
  end;

begin
  Width:= Bounds.Right - Bounds.Left;
  Height:= Bounds.Bottom - Bounds.Top;
  if Min(Width, Height) < 9 then Exit;
  Inset:= Max(2, Min(Width, Height) div 5);
  ImageBounds:= Types.Rect(0, 0, Width, Height);
  Interior:= Types.Rect(Inset, Inset, Width - Inset, Height - Inset);
  PaintBounds:= Bounds;
  if (ClipRect <> nil) and not Windows.IntersectRect(PaintBounds, PaintBounds, ClipRect^) then Exit;

  Image:= Graphics.TBitmap.Create;
  try
    Image.PixelFormat:= pf32bit;
    Image.SetSize(Width, Height);
    ImageDC:= Image.Canvas.Handle;
    if TrampolineDrawThemeBackground(Theme, ImageDC, BP_CHECKBOX, State, ImageBounds, nil) <> S_OK then Exit;
    Fill:= GetPixel(ImageDC, Width div 2, Interior.Top);
    if (Fill = CLR_INVALID) or (Fill <> GetPixel(ImageDC, Width div 2, Interior.Bottom - 1)) or
       (Fill <> GetPixel(ImageDC, Interior.Left, Height div 2)) or
       (Fill <> GetPixel(ImageDC, Interior.Right - 1, Height div 2)) then Exit;

    Ink:= Fill;
    for Y:= Interior.Top to Interior.Bottom - 1 do
      for X:= Interior.Left to Interior.Right - 1 do
      begin
        Pixel:= GetPixel(ImageDC, X, Y);
        if (Pixel <> CLR_INVALID) and (Contrast(Pixel) > Contrast(Ink)) then
          Ink:= Pixel;
      end;
    if Ink = Fill then Exit;

    SavedDC:= SaveDC(DC);
    if SavedDC = 0 then Exit;
    try
      IntersectClipRect(DC, PaintBounds.Left, PaintBounds.Top, PaintBounds.Right, PaintBounds.Bottom);
      Size:= Min(Width, Height);
      MarkLeft:= (Width - Size) / 2;
      MarkTop:= (Height - Size) / 2;
      Radius:= Size * 0.075;
      for Y:= Interior.Top to Interior.Bottom - 1 do
        for X:= Interior.Left to Interior.Right - 1 do
        begin
          Coverage:= MarkCoverage(X + 0.5, Y + 0.5);
          Pixel:= RGB(Round(GetRValue(Fill) + (Integer(GetRValue(Ink)) - GetRValue(Fill)) * Coverage),
                      Round(GetGValue(Fill) + (Integer(GetGValue(Ink)) - GetGValue(Fill)) * Coverage),
                      Round(GetBValue(Fill) + (Integer(GetBValue(Ink)) - GetBValue(Fill)) * Coverage));
          SetPixelV(DC, Bounds.Left + X, Bounds.Top + Y, Pixel);
        end;
    finally
      RestoreDC(DC, SavedDC);
    end;
  finally
    Image.Free;
  end;
end;


function DrawNativeButtonIndicator(hTheme: HTHEME; DC: HDC; Part, State: Integer;
  const Bounds: TRect; ClipRect: PRect): Boolean;
var
  ClassName: LPCWSTR;
  DarkTheme: HTHEME;
{$IF LCL_FULLVERSION >= 3000000}
  DPI, MonitorDPI, i: Integer;
{$ENDIF}

  function DrawIndicator(Theme: HTHEME): Boolean;
  begin
    Result:= DrawNativeDarkBackground(Theme, nil, DC, Part, State, Bounds, ClipRect);
    if Result and not UseNativeDrawing and DrawControl.BoldCheckBoxMark and (Part = BP_CHECKBOX) and
       (State in [CBS_CHECKEDNORMAL, CBS_CHECKEDHOT, CBS_CHECKEDPRESSED, CBS_CHECKEDDISABLED]) then
      DrawNativeCheckBoxMark(Theme, DC, State, Bounds, ClipRect);
  end;

begin
  if Assigned(ThemeClass) and ThemeClass.TryGetValue(hTheme, ClassName) and
     SameText(ClassName, VSCLASS_DARK_BUTTON) then
    Exit(DrawIndicator(hTheme));

{$IF LCL_FULLVERSION >= 3000000}
  DPI:= Win32Int.GetDpiForWindow(WindowFromDC(DC));
  if DPI = 0 then
    for i:= 0 to Screen.MonitorCount - 1 do
    begin
      MonitorDPI:= Screen.Monitors[i].PixelsPerInch;
      if hTheme = Win32Theme.ThemeForPPI[teButton, MonitorDPI] then
      begin
        DPI:= MonitorDPI;
        Break;
      end;
    end;
  if DPI <> 0 then
    DarkTheme:= Win32Int.OpenThemeDataForDpi(0, VSCLASS_DARK_BUTTON, DPI)
  else
{$ENDIF}
    DarkTheme:= TrampolineOpenThemeData(0, VSCLASS_DARK_BUTTON);
  if DarkTheme = 0 then Exit(False);
  try
    Result:= DrawIndicator(DarkTheme);
  finally
    CloseThemeData(DarkTheme);
  end;
end;

procedure DrawButton(hTheme: HTHEME; hdc: HDC; iPartId, iStateId: Integer; const pRect: TRect;
  pClipRect: PRECT);
begin
  if UseNativeDrawing and not (iPartId in [BP_CHECKBOX, BP_RADIOBUTTON]) and
     DrawNativeDarkBackground(0, VSCLASS_DARK_BUTTON, hdc, iPartId, iStateId, pRect, pClipRect) then Exit;
  if (iPartId in [BP_CHECKBOX, BP_RADIOBUTTON]) and
     (UseNativeDrawing or not DrawControl.CustomDrawCheckBoxRadioButtons) and
     DrawNativeButtonIndicator(hTheme, hdc, iPartId, iStateId, pRect, pClipRect) then Exit;

  case iPartId of
    BP_PUSHBUTTON: if DrawControl.CustomDrawPushButtons then
                     DrawPushButton(hTheme, hdc, iPartId, iStateId, pRect, pClipRect)
                   else
                     TrampolineDrawThemeBackground(hTheme, hdc, iPartId, iStateId, pRect, pClipRect);
    BP_RADIOBUTTON: DrawRadionButton(hTheme, hdc, iPartId, iStateId, pRect, pClipRect);
    BP_CHECKBOX: DrawCheckBox(hTheme, hdc, iPartId, iStateId, pRect, pClipRect);
    BP_GROUPBOX: DrawGroupBox(hTheme, hdc, iPartId, iStateId, pRect, pClipRect);
  end;
end;

function DrawFrameControlDark(DC: HDC; Bounds: PRect; FrameType, Flags: UINT): BOOL; stdcall;
const
  StateFlags = DFCS_INACTIVE or DFCS_PUSHED or DFCS_CHECKED or DFCS_HOT;
var
  Kind: UINT;
  Part, State, SavedDC: Integer;
begin
  if (FrameType <> DFC_BUTTON) or (Bounds = nil) or PaintingLightDesigner then
    Exit(NativeDrawFrameControl(DC, Bounds, FrameType, Flags));

  Kind:= Flags and not UINT(StateFlags);
  case Kind of
    DFCS_BUTTONRADIO: Part:= BP_RADIOBUTTON;
    DFCS_BUTTONCHECK, DFCS_BUTTON3STATE: Part:= BP_CHECKBOX;
  else
    Exit(NativeDrawFrameControl(DC, Bounds, FrameType, Flags));
  end;
  if IsLightDesignerWindow(WindowFromDC(DC)) then
    Exit(NativeDrawFrameControl(DC, Bounds, FrameType, Flags));

  if Flags and DFCS_INACTIVE <> 0 then
    State:= CBS_UNCHECKEDDISABLED
  else if Flags and DFCS_PUSHED <> 0 then
    State:= CBS_UNCHECKEDPRESSED
  else if Flags and DFCS_HOT <> 0 then
    State:= CBS_UNCHECKEDHOT
  else
    State:= CBS_UNCHECKEDNORMAL;

  if Flags and DFCS_CHECKED <> 0 then
    if Kind = DFCS_BUTTON3STATE then
      Inc(State, CBS_MIXEDNORMAL - CBS_UNCHECKEDNORMAL)
    else
      Inc(State, CBS_CHECKEDNORMAL - CBS_UNCHECKEDNORMAL);

  SavedDC:= SaveDC(DC);
  if SavedDC = 0 then Exit(NativeDrawFrameControl(DC, Bounds, FrameType, Flags));
  try
    DrawButton(0, DC, Part, State, Bounds^, nil);
    Result:= True;
  finally
    RestoreDC(DC, SavedDC);
  end;
end;

procedure DrawComboBoxBackground(DC: HDC; Part, State: Integer; const Bounds: TRect;
  ClipRect: PRect; Border: Boolean);
var
  FillColor, BorderColor, SavedDC: Integer;
begin
  FillColor:= COLOR_BTNFACE;
  BorderColor:= BorderColorIndex((Part = CP_BORDER) and (State = CBB_FOCUSED),
    State <> CBXS_DISABLED);
  if (Part = CP_READONLY) and (State in [CBRO_HOT, CBRO_PRESSED]) then
    FillColor:= COLOR_BTNHIGHLIGHT;
  SavedDC:= SaveDC(DC);
  if SavedDC = 0 then Exit;
  try
    if ClipRect <> nil then
      with ClipRect^ do
        IntersectClipRect(DC, Left, Top, Right, Bottom);
    Windows.FillRect(DC, Bounds, GetSysColorBrushDark(FillColor));
    if Border then
      Windows.FrameRect(DC, Bounds, GetSysColorBrushDark(BorderColor));
  finally
    RestoreDC(DC, SavedDC);
  end;
end;

function DrawComboBoxButton(hTheme: HTHEME; DC: HDC; Part, State: Integer;
  const Bounds: TRect; ClipRect: PRect): HRESULT;
var
  BorderWidth: Integer;
  ButtonClip: TRect;
begin
  if (State in [CBXS_HOT, CBXS_PRESSED]) and
     (GetThemeInt(hTheme, Part, State, TMT_BORDERSIZE, BorderWidth) = S_OK) and
     (BorderWidth > 0) then
  begin
    ButtonClip:= Bounds;
    InflateRect(ButtonClip, -BorderWidth, -BorderWidth);
    if ClipRect <> nil then
      IntersectRect(ButtonClip, ButtonClip, ClipRect^);
    Exit(TrampolineDrawThemeBackground(hTheme, DC, Part, State, Bounds, @ButtonClip));
  end;
  Result:= TrampolineDrawThemeBackground(hTheme, DC, Part, State, Bounds, ClipRect);
end;

procedure DrawComboBox(hTheme: HTHEME; hdc: HDC; iPartId, iStateId: Integer; const pRect: TRect;
  pClipRect: PRECT);
var
  LCanvas: TCanvas;
  AStyle: TTextStyle;
  BtnSym: string;
  r:TRect;
begin
  LCanvas:= TCanvas.Create;
  try
    LCanvas.Handle:= HDC;

    case iPartId of
      CP_BORDER:begin
        LCanvas.Brush.Color:= SysColor[COLOR_BTNFACE];
        LCanvas.FillRect(pRect);

        if iStateId in [CBXS_DISABLED] then begin
          LCanvas.Brush.Color:= SysColor[COLOR_WINDOW]
        end
        else if iStateId in [CBXS_HOT] then begin
          LCanvas.Brush.Color:= Darker(SysColor[COLOR_HIGHLIGHT],150)
        end
        else begin
          LCanvas.Brush.Color:= SysColor[COLOR_WINDOW]
        end;
        LCanvas.FrameRect(pRect);
      end;

      CP_DROPDOWNBUTTON,CP_DROPDOWNBUTTONRIGHT,CP_DROPDOWNBUTTONLEFT:begin

        AStyle:= LCanvas.TextStyle;
        AStyle.Alignment:= taCenter;
        AStyle.Layout:= tlCenter;
        AStyle.ShowPrefix:= True;
        LCanvas.Font.Name:= 'Segoe MDL2 Assets';
        BtnSym:=MDL_COMBOBOX_BTNDOWN;


        if iStateId in [CBXS_DISABLED] then begin
          LCanvas.Font.Color:= SysColor[COLOR_WINDOW];
          LCanvas.Brush.Color:= SysColor[COLOR_WINDOW]
        end
        else if iStateId in [CBXS_HOT] then begin
          LCanvas.Font.Color:= SysColor[COLOR_HIGHLIGHT];
          LCanvas.Brush.Color:= Darker(SysColor[COLOR_HIGHLIGHT],150)
        end
        else begin
          LCanvas.Font.Color:= SysColor[COLOR_GRAYTEXT];
          LCanvas.Brush.Color:= SysColor[COLOR_WINDOW]
        end;
        r:=pRect;
        InflateRect(r,-1,-1);
        LCanvas.FillRect(r);
        LCanvas.TextRect(r, pRect.TopLeft.X, pRect.TopLeft.Y, BtnSym, AStyle);
      end;
      {else begin
        LCanvas.Brush.Color:= SysColor[COLOR_BTNFACE];
        LCanvas.Pen.Color:=LCanvas.Brush.Color;
        LCanvas.FillRect(pRect);
      end;}

    end;


  finally
    LCanvas.Handle:= 0;
    LCanvas.Free;
  end;
end;



function DrawTabBackground(Theme: HTHEME; DC: HDC; Part, State: Integer;
  const Bounds: TRect; ClipRect: PRECT): HRESULT;
var
  ARect: TRect;
  AColor, SelectedColor, PaneColor: TColor;
  ALight: TColor;
  LCanvas: TCanvas;
  SavedDC: Integer;
  BorderStyle: TDarkControlBorderStyle;
  FillTabSurface, DarkerSurface: Boolean;
begin
  Result:= S_OK;
  BorderStyle:= ControlBorderFor(DrawControl, cbkTabs);
  if (UseNativeDrawing or (BorderStyle = cbrsNative)) and
     (lstrcmpiW(VSCLASS_DARK_TAB, VSCLASS_DARK_TAB2) = 0) and
     DrawNativeDarkBackground(Theme, VSCLASS_DARK_TAB, DC, Part, State, Bounds, ClipRect) then Exit;

  FillTabSurface:= not UseNativeDrawing and (BorderStyle <> cbrsNative) and
    (DrawControl.TabSurfaceStyle in [tssLighter, tssDarker]) and TabStripVisible(DC);
  DarkerSurface:= FillTabSurface and (DrawControl.TabSurfaceStyle = tssDarker);
  LCanvas:= TCanvas.Create;
  SavedDC:= SaveDC(DC);
  try
    if SavedDC = 0 then Exit;
    if Assigned(ClipRect) then
      IntersectClipRect(DC, ClipRect^.Left, ClipRect^.Top, ClipRect^.Right, ClipRect^.Bottom);
    LCanvas.Handle:= DC;

    AColor:= SysColor[COLOR_BTNFACE];
    SelectedColor:= Lighter(AColor, 176);
    PaneColor:= AColor;
    if DarkerSurface then
      SelectedColor:= PaneColor
    else if FillTabSurface then
      PaneColor:= SelectedColor;
    if BorderStyle = cbrsPalette then
      ALight:= SysColor[COLOR_ACTIVEBORDER]
    else
      ALight:= Lighter(AColor, 160);

    case Part of
      TABP_TABITEM,
      TABP_TABITEMLEFTEDGE,
      TABP_TABITEMBOTHEDGE,
      TABP_TABITEMRIGHTEDGE,
      TABP_TOPTABITEM,
      TABP_TOPTABITEMLEFTEDGE,
      TABP_TOPTABITEMBOTHEDGE,
      TABP_TOPTABITEMRIGHTEDGE:
      begin
        ARect:= Bounds;
        // Fill tab inside
        if (State <> TIS_SELECTED) then
        begin
          if State = TIS_HOT then
            LCanvas.Brush.Color:= Lighter(AColor, 200)
          else if DarkerSurface then
            LCanvas.Brush.Color:= Darker(AColor, 117)
          else
            LCanvas.Brush.Color:= Lighter(AColor, 117);
        end
        else begin
          Dec(ARect.Bottom);
          InflateRect(ARect, -1, -1);
          LCanvas.Brush.Color:= SelectedColor;
        end;
        LCanvas.FillRect(ARect);
        if BorderStyle = cbrsNone then Exit;
        LCanvas.Pen.Color:= ALight;

        if Part in [TABP_TABITEMLEFTEDGE, TABP_TABITEMBOTHEDGE,
                       TABP_TOPTABITEMLEFTEDGE, TABP_TOPTABITEMBOTHEDGE] then
        begin
          // Draw left border
          LCanvas.Line(Bounds.Left, Bounds.Top, Bounds.Left, Bounds.Bottom);
        end;

        if (State <> TIS_SELECTED) then
        begin
          // Draw right border
          LCanvas.Line(Bounds.Right - 1, Bounds.Top, Bounds.Right - 1, Bounds.Bottom)
        end
        else begin
          // Draw left border
          if Part in [TABP_TABITEM, TABP_TOPTABITEM] then
          begin
            LCanvas.Line(Bounds.Left, Bounds.Top, Bounds.Left, Bounds.Bottom - 1);
          end;
          // Draw right border
          LCanvas.Line(Bounds.Right - 1, Bounds.Top, Bounds.Right - 1, Bounds.Bottom - 1);
        end;
        // Draw top border
        LCanvas.Line(Bounds.Left, Bounds.Top, Bounds.Right, Bounds.Top);
      end;
      TABP_PANE:
      begin
        // Draw tab pane border
        LCanvas.Brush.Color:= PaneColor;
        if BorderStyle <> cbrsNone then
        begin
          LCanvas.Pen.Color:= ALight;
          LCanvas.Rectangle(Bounds);
        end
        else
          LCanvas.FillRect(Bounds);
      end;
      TABP_BODY:
        if (BorderStyle <> cbrsDefault) or FillTabSurface then
        begin
          LCanvas.Brush.Color:= PaneColor;
          LCanvas.FillRect(Bounds);
        end;
    end;
  finally
    LCanvas.Handle:= 0;
    LCanvas.Free;
    if SavedDC <> 0 then RestoreDC(DC, SavedDC);
  end;
end;

procedure DrawProgressBar(hTheme: HTHEME; hdc: HDC; iPartId, iStateId: Integer; const pRect: TRect;
  pClipRect: PRECT);
begin
  if not (iPartId in [PP_TRANSPARENTBAR, PP_TRANSPARENTBARVERT]) then
    TrampolineDrawThemeBackground(hTheme, hdc, iPartId, iStateId, pRect, pClipRect)
  else begin
    SelectObject(hdc, GetStockObject(DC_PEN));
    SetDCPenColor(hdc, SysColor[COLOR_BTNSHADOW]);
    SelectObject(hdc, GetStockObject(DC_BRUSH));
    SetDCBrushColor(hdc, SysColor[COLOR_BTNFACE]);
    with pRect do Rectangle(hdc, Left, Top, Right, Bottom);
  end;
end;

procedure DrawTreeSelection(DC: HDC; State: Integer; const Bounds: TRect; ClipRect: PRECT);
var
  SelectionColor: TColor;
  Brush: HBRUSH;
  SavedDC: Integer;
begin
  if (State = TREIS_SELECTEDNOTFOCUS) and not DrawControl.TreeViewDisableHideSelection then
    SelectionColor:= Darker(SysColor[COLOR_HIGHLIGHT], 155)
  else
    SelectionColor:= Darker(SysColor[COLOR_HIGHLIGHT], 120);
  SavedDC:= SaveDC(DC);
  if SavedDC = 0 then Exit;
  Brush:= CreateSolidBrush(SelectionColor);
  try
    if Assigned(ClipRect) then
      with ClipRect^ do IntersectClipRect(DC, Left, Top, Right, Bottom);
    Windows.FillRect(DC, Bounds, Brush);
  finally
    DeleteObject(Brush);
    RestoreDC(DC, SavedDC);
  end;
end;

procedure DrawListViewHeader(hTheme: HTHEME; hdc: HDC; iPartId, iStateId: Integer; const pRect: TRect;
  pClipRect: PRECT);
begin
  DrawThemeBackgroundDark(Win32Theme.Theme[teListView], hdc, iPartId, iStateId, pRect, pClipRect);
end;
function InterceptOpenNCThemeData(hwnd: hwnd; pszClassList: LPCWSTR): hTheme; stdcall;
begin
  if (hwnd <> 0) and (PaintingLightDesigner or IsLightDesignerWindow(hwnd)) then
    Result:= TrampolineOpenNCThemeData(hwnd, pszClassList)
  else
    Result:= InterceptOpenThemeData(hwnd, pszClassList);
end;

function InterceptOpenThemeData(hwnd: hwnd; pszClassList: LPCWSTR): hTheme; stdcall;
var
  P: LONG_PTR;
begin
  if (hwnd <> 0) then
  begin
    if PaintingLightDesigner or IsLightDesignerWindow(hwnd) then
      Exit(TrampolineOpenThemeData(hwnd, pszClassList));
    P:= GetWindowLongPtr(hwnd, GWL_EXSTYLE);

    // comctl32 creates some children itself (a list view's header, its tooltips),
    // bypassing the CreateWindowExW hook that marks windows; they follow their parent.
    if (P and WS_EX_CONTEXTHELP = 0) and (GetParent(hwnd) <> 0) and
       (GetWindowLongPtr(GetParent(hwnd), GWL_EXSTYLE) and WS_EX_CONTEXTHELP <> 0) then
      P:= P or WS_EX_CONTEXTHELP;

    if (P and WS_EX_CONTEXTHELP = 0) or (lstrcmpiW(pszClassList, VSCLASS_MONTHCAL) = 0) then
    begin
      Result:= TrampolineOpenThemeData(hwnd, pszClassList);
      Exit;
    end;
  end;

  if lstrcmpiW(pszClassList, VSCLASS_TAB) = 0 then
  begin
    AllowDarkStyle(hwnd);
    pszClassList:= PWideChar(VSCLASS_DARK_TAB);
  end
  else if lstrcmpiW(pszClassList, VSCLASS_BUTTON) = 0 then
  begin
    AllowDarkStyle(hwnd);
    pszClassList:= PWideChar(VSCLASS_DARK_BUTTON);
  end
  else if lstrcmpiW(pszClassList, VSCLASS_EDIT) = 0 then
  begin
    AllowDarkStyle(hwnd);
    pszClassList:= PWideChar(VSCLASS_DARK_EDIT);
  end
  else if lstrcmpiW(pszClassList, VSCLASS_COMBOBOX) = 0 then
  begin
    AllowDarkStyle(hwnd);
    pszClassList:= PWideChar(VSCLASS_DARK_COMBOBOX);
  end

  else if lstrcmpiW(pszClassList, 'ListView') = 0 then
  begin
    ListView_SetBkColor(hwnd, SysColor[COLOR_WINDOW]);
    ListView_SetTextBkColor(hwnd, SysColor[COLOR_WINDOW]);
    ListView_SetTextColor(hwnd, SysColor[COLOR_WINDOWTEXT]);
  end

  else if lstrcmpiW(pszClassList, VSCLASS_SCROLLBAR) = 0 then
  begin
    AllowDarkStyle(hwnd);
    pszClassList:= PWideChar(VSCLASS_DARK_SCROLLBAR);
  end;

  Result:= TrampolineOpenThemeData(hwnd, pszClassList);
  if Result <> 0 then
    ThemeClass.Insert(Result, pszClassList);
end;

function InterceptDrawThemeText(hTheme: HTHEME; hdc: HDC; iPartId, iStateId: Integer; pszText: LPCWSTR; iCharCount: Integer;
  dwTextFlags, dwTextFlags2: DWORD; const pRect: TRect): HRESULT; stdcall;
var
  OldColor: COLORREF;
  ClassName: LPCWSTR;
begin
  if PaintingLightDesigner then
    Exit(TrampolineDrawThemeText(hTheme, hdc, iPartId, iStateId, pszText,
      iCharCount, dwTextFlags, dwTextFlags2, pRect));
  if Assigned(ThemeClass) then
    if ThemeClass.TryGetValue(hTheme, ClassName) then
    begin
      if SameText(ClassName, VSCLASS_DARK_COMBOBOX) or SameText(ClassName, VSCLASS_DARK_EDIT) then
      begin
        if not (SameText(ClassName, VSCLASS_DARK_EDIT) and (iPartId = EP_EDITTEXT) and
          (iStateId = ETS_CUEBANNER)) then
          Exit(TrampolineDrawThemeText(hTheme, hdc, iPartId, iStateId, pszText,
            iCharCount, dwTextFlags, dwTextFlags2, pRect));
      end;

      if SameText(ClassName, VSCLASS_TOOLTIP) then
        OldColor:= SysColor[COLOR_INFOTEXT]
      else if SameText(ClassName, VSCLASS_DARK_EDIT) then
        OldColor:= SysColor[COLOR_GRAYTEXT]
      else begin
        OldColor:= SysColor[COLOR_BTNTEXT];
      end;

      if SameText(ClassName, VSCLASS_DARK_BUTTON) then
      begin
        if (iPartId = BP_CHECKBOX) and (iStateId in [CBS_UNCHECKEDDISABLED, CBS_CHECKEDDISABLED, CBS_MIXEDDISABLED]) then
          OldColor:= SysColor[COLOR_GRAYTEXT]
        else if (iPartId = BP_RADIOBUTTON) and (iStateId in [RBS_UNCHECKEDDISABLED, RBS_CHECKEDDISABLED]) then
          OldColor:= SysColor[COLOR_GRAYTEXT]
        else if (iPartId = BP_GROUPBOX) and (iStateId = GBS_DISABLED) then
          OldColor:= SysColor[COLOR_GRAYTEXT]
        else if (iPartId = BP_PUSHBUTTON) then
        begin
          Result:= TrampolineDrawThemeText(hTheme, hdc, iPartId, iStateId, pszText, iCharCount, dwTextFlags, dwTextFlags2, pRect);
          Exit;
        end;
      end;

      OldColor:= SetTextColor(hdc, OldColor);
      SetBkMode(hdc, TRANSPARENT);

      DrawTextExW(hdc, pszText, iCharCount, @pRect, dwTextFlags, nil);

      SetTextColor(hdc, OldColor);

      Exit(S_OK);
  end;
  Result:= TrampolineDrawThemeText(hTheme, hdc, iPartId, iStateId, pszText, iCharCount, dwTextFlags, dwTextFlags2, pRect);
end;

function InterceptDrawThemeBackground(hTheme: hTheme; hdc: hdc; iPartId, iStateId: Integer; const pRect: TRect;
    pClipRect: Pointer): HRESULT; stdcall;
var
  Index: Integer;
  ClassName: LPCWSTR;
  BorderStyle: TDarkControlBorderStyle;
begin
  if PaintingLightDesigner then
    Exit(TrampolineDrawThemeBackground(hTheme, hdc, iPartId, iStateId, pRect, pClipRect));
  if assigned(ThemeClass)then
    if ThemeClass.TryGetValue(hTheme, ClassName) then
    begin
      if SameText(ClassName, VSCLASS_TOOLTIP) then
        Exit(DrawTooltipBackground(hTheme, hdc, iPartId, iStateId, pRect, Windows.PRect(pClipRect)));
      Index:= SaveDC(hdc);
      try
        if (SameText(ClassName, VSCLASS_SCROLLBAR))then
        begin
          if DrawControl.CustomDrawScrollbars and not UseNativeDrawing then
            DrawScrollBar(hTheme, hdc, iPartId, iStateId, pRect, pClipRect)
          else if not DrawNativeDarkBackground(0, VSCLASS_DARK_SCROLLBAR, hdc,
            iPartId, iStateId, pRect, pClipRect) then
            DrawScrollBar(hTheme, hdc, iPartId, iStateId, pRect, pClipRect);
        end
        else if SameText(ClassName, VSCLASS_DARK_SCROLLBAR) and
                (DrawControl.CustomDrawScrollbars or UseNativeDrawing) then
        begin
          if not UseNativeDrawing or
             not DrawNativeDarkBackground(hTheme, nil, hdc, iPartId, iStateId, pRect, pClipRect) then
            DrawScrollBar(hTheme, hdc, iPartId, iStateId, pRect, pClipRect);
        end
        else if SameText(ClassName, VSCLASS_DARK_COMBOBOX) then
        begin
          if UseNativeDrawing and
             DrawNativeDarkBackground(hTheme, nil, hdc, iPartId, iStateId, pRect, pClipRect) then Exit(S_OK);
          BorderStyle:= ControlBorderFor(DrawControl, cbkComboBox);
          if (iPartId in [CP_BORDER, CP_READONLY]) and
             (BorderStyle in [cbrsPalette, cbrsNone]) then
            DrawComboBoxBackground(hdc, iPartId, iStateId, pRect, pClipRect, BorderStyle = cbrsPalette)
          else if DrawControl.CustomDrawComboBoxs and
                  ((BorderStyle <> cbrsNative) or
                   not (iPartId in [CP_BORDER, CP_READONLY])) then
            DrawComboBox(hTheme, hdc, iPartId, iStateId, pRect, pClipRect)
          else if (iPartId in [CP_DROPDOWNBUTTON, CP_DROPDOWNBUTTONRIGHT, CP_DROPDOWNBUTTONLEFT]) and
                  (BorderStyle in [cbrsPalette, cbrsNone]) then
            DrawComboBoxButton(hTheme, hdc, iPartId, iStateId, pRect, pClipRect)
          else
            TrampolineDrawThemeBackground(hTheme, hdc, iPartId, iStateId, pRect, pClipRect);
        end
        else if SameText(ClassName, VSCLASS_DARK_BUTTON) then
        begin
          DrawButton(hTheme, hdc, iPartId, iStateId, pRect, pClipRect);
        end
        else if SameText(ClassName, VSCLASS_DARK_TAB) then
        begin
          Exit(DrawTabBackground(hTheme, hdc, iPartId, iStateId, pRect, pClipRect));
        end
        else if SameText(ClassName, VSCLASS_PROGRESS) or SameText(ClassName, VSCLASS_PROGRESS_INDER) then
        begin
          DrawProgressBar(hTheme, hdc, iPartId, iStateId, pRect, pClipRect);
        end
        else if SameText(ClassName, VSCLASS_DARK_HEADER) then
        begin
          DrawListViewHeader(hTheme, hdc, iPartId, iStateId, pRect, pClipRect);
        end
        else begin
          Exit(TrampolineDrawThemeBackground(hTheme, hdc, iPartId, iStateId, pRect, pClipRect));
        end;
      finally
        RestoreDC(hdc, Index);
      end;
      Exit(S_OK);
    end;
  Result:= TrampolineDrawThemeBackground(hTheme, hdc, iPartId, iStateId, pRect, pClipRect);
end;

function DrawThemeEdgeDark(hTheme: HTHEME; hdc: HDC; iPartId, iStateId: Integer; const pDestRect: TRect; uEdge,
  uFlags: UINT; pContentRect: PRECT): HRESULT; stdcall;
var
  ARect: TRect;
begin
  ARect:= pDestRect;
  _DrawEdge(hdc, ARect, uEdge, uFlags);
  if (uFlags and DFCS_ADJUSTRECT <> 0) and (pContentRect <> nil) then
    pContentRect^ := ARect;
  Result:= S_OK;
end;

function GetThemeSysColorDark(hTheme: HTHEME; iColorId: Integer): COLORREF; stdcall;
begin
  Result:= GetSysColor(iColorId);
end;

function GetThemeSysColorBrushDark(hTheme: HTHEME; iColorId: Integer): HBRUSH; stdcall;
begin
  Result:= GetSysColorBrush(iColorId);
end;

var
  DeleteObjectOld: function(ho: HGDIOBJ): WINBOOL; stdcall;

function __DeleteObject(ho: HGDIOBJ): WINBOOL; stdcall;
var
  Index: Integer;
begin
  for Index:= 0 to High(SysColorBrush) do
  begin
    if SysColorBrush[Index] = ho then Exit(True);
  end;
  Result:= DeleteObjectOld(ho);
end;

procedure InitializeColors(const CS:TDSColors);
begin
  SysColor:=CS.SysColor;
  DrawControl:=CS.DrawControl;
end;

procedure SetColorsScheme(Scheme:TDSColors);
var
  Index: Integer;
begin
  if not IsDarkModeEnabled then Exit;
  if not CompareMem(@SysColor, @Scheme.SysColor, SizeOf(SysColor)) then
  begin
    BrushResourceCache.Lock;
    try
      BrushResourceCache.Clear;
    finally
      BrushResourceCache.Unlock;
    end;
    for Index:= Low(SysColorBrush) to High(SysColorBrush) do
      if (SysColorBrush[Index] <> 0) and (SysColor[Index] <> Scheme.SysColor[Index]) then
      begin
        DeleteObjectOld(SysColorBrush[Index]);
        SysColorBrush[Index]:= 0;
      end;
    InitializeColors(Scheme);
    UpdateDefaultButtonColors;
    if Application.Handle <> 0 then
      SendMessage(HWND(Application.Handle), WM_SYSCOLORCHANGE, 0, 0);
  end
  else
    DrawControl:= Scheme.DrawControl;
end;

function WinRegister(ClassName: PWideChar): Boolean;
var
  WindowClassW: WndClassW;
begin
  ZeroMemory(@WindowClassW, SizeOf(WndClassW));
  with WindowClassW do
  begin
    Style := CS_DBLCLKS;
    LPFnWndProc := @FormWndProc;
    hInstance := System.HInstance;
    hIcon := Windows.LoadIcon(MainInstance, 'MAINICON');
    if hIcon = 0 then
     hIcon := Windows.LoadIcon(0, IDI_APPLICATION);
    hCursor := Windows.LoadCursor(0, IDC_ARROW);
    LPSzClassName := ClassName;
  end;
  Result := Windows.RegisterClassW(@WindowClassW) <> 0;
end;

function FindIATEntry(AddrVA: Pointer): Pointer;
begin
  if AddrVA = nil then Exit(nil);
  Result := Pointer(
    {$IFDEF CPUX64}
    // RIP
    PByte(AddrVA) + 6 +
    {$ENDIF}
    // IAT gate
    PCardinal(PByte(AddrVA) + 2)^);
end;

procedure Initialize(const CS:TDSColors; AlwaysUseNative: Boolean; LightFormDesigner: Boolean);
var
  hModule, hUxTheme: THandle;
  pLibrary, pFunction: PPointer;
  pImpDesc: PIMAGE_DELAYLOAD_DESCRIPTOR;

  procedure HookPaintImport(NativeProc, ImportProc, PaintProc: Pointer);
  var
    Entry: PPointer;
  begin
    Entry:= nil;
    if Assigned(pLibrary) then
      Entry:= FindImportFunction(pLibrary, NativeProc);
    if not Assigned(Entry) then
      Entry:= FindIATEntry(ImportProc);
    if Assigned(Entry) then
      ReplaceImportFunction(Entry, PaintProc);
  end;

begin
  if not IsDarkModeEnabled then
    Exit;

  if g_buildNumber>=26100{24H2} then
    VSCLASS_DARK_TAB:=VSCLASS_DARK_TAB2
  else
    VSCLASS_DARK_TAB:=VSCLASS_DARK_TAB1;

  InitializeColors(CS);
  UseNativeDrawing:= AlwaysUseNative;
  if LightFormDesigner then
    LightDesigner:= TLightDesigner.Create;

  WinRegister(ClassNameW);
  WinRegister(ClassNameTC);

  ThemeClass:= TThemeClassMap.Create;

  hModule:= GetModuleHandle(gdi32);
  Pointer(DeleteObjectOld):= GetProcAddress(hModule, 'DeleteObject');

  hModule:= GetModuleHandle(comctl32);
  Pointer(DefSubclassProc):= GetProcAddress(hModule, 'DefSubclassProc');
  Pointer(SetWindowSubclass):= GetProcAddress(hModule, 'SetWindowSubclass');
  Pointer(RemoveWindowSubclass):= GetProcAddress(hModule, 'RemoveWindowSubclass');

  hUxTheme:= GetModuleHandle(themelib);
  Pointer(TrampolineOpenThemeData):= GetProcAddress(hUxTheme, 'OpenThemeData');
  Pointer(TrampolineOpenNCThemeData):= GetProcAddress(hUxTheme, MAKEINTRESOURCEA(49));
  Pointer(TrampolineDrawThemeText):= GetProcAddress(hUxTheme, 'DrawThemeText');
  Pointer(TrampolineDrawThemeBackground):= GetProcAddress(hUxTheme, 'DrawThemeBackground');
  hModule:= GetModuleHandle(user32);
  Pointer(NativeDrawEdge):= GetProcAddress(hModule, 'DrawEdge');
  Pointer(NativeDrawFrameControl):= GetProcAddress(hModule, 'DrawFrameControl');
  Pointer(NativeGetSysColor):= GetProcAddress(hModule, 'GetSysColor');
  Pointer(NativeGetSysColorBrush):= GetProcAddress(hModule, 'GetSysColorBrush');

  // Override several system functions
  pLibrary:= FindImportLibrary(MainInstance, user32);
  HookPaintImport(Pointer(NativeDrawFrameControl), @Windows.DrawFrameControl, @DrawFrameControlDark);
  if LightFormDesigner then
  begin
    Pointer(NativeFillRect):= GetProcAddress(hModule, 'FillRect');
    Pointer(NativeFrameRect):= GetProcAddress(hModule, 'FrameRect');
    HookPaintImport(Pointer(NativeFillRect), @Windows.FillRect, @FillRectForPaint);
    HookPaintImport(Pointer(NativeFrameRect), @Windows.FrameRect, @FrameRectForPaint);
  end;
  if Assigned(pLibrary) then
  begin
    hModule:= GetModuleHandle(user32);

    pFunction:= FindImportFunction(pLibrary, GetProcAddress(hModule, 'CreateWindowExW'));
    // UPX purpose
    if pFunction=nil then
      pFunction := FindIATEntry(@Windows.CreateWindowExW);
    if Assigned(pFunction) then
    begin
      Pointer(__CreateWindowExW):= ReplaceImportFunction(pFunction, @_CreateWindowExW);
    end;
    pFunction:= FindImportFunction(pLibrary, GetProcAddress(hModule, 'DrawEdge'));
    // UPX purpose
    if pFunction=nil then
      pFunction := FindIATEntry(@Windows.DrawEdge);
    if Assigned(pFunction) then
    begin
      ReplaceImportFunction(pFunction, @_DrawEdge);
    end;
    pFunction:= FindImportFunction(pLibrary, GetProcAddress(hModule, 'GetSysColor'));
    // UPX purpose
    if pFunction=nil then
      pFunction := FindIATEntry(@Windows.GetSysColor);
    if Assigned(pFunction) then
    begin
      ReplaceImportFunction(pFunction, @GetSysColorDark);
    end;
    pFunction:= FindImportFunction(pLibrary, GetProcAddress(hModule, 'GetSysColorBrush'));
    // UPX purpose
    if pFunction=nil then
      pFunction := FindIATEntry(@Windows.GetSysColorBrush);
    if Assigned(pFunction) then
    begin
      ReplaceImportFunction(pFunction, @GetSysColorBrushDark);
    end;
  end
  else
  begin
    // UPX purpose
    pFunction := FindIATEntry(@Windows.CreateWindowExW);
    if Assigned(pFunction) then
      Pointer(__CreateWindowExW):= ReplaceImportFunction(pFunction, @_CreateWindowExW);
    pFunction := FindIATEntry(@Windows.DrawEdge);
    if Assigned(pFunction) then
      ReplaceImportFunction(pFunction, @_DrawEdge);
    pFunction := FindIATEntry(@Windows.GetSysColor);
    if Assigned(pFunction) then
      ReplaceImportFunction(pFunction, @GetSysColorDark);
    pFunction := FindIATEntry(@Windows.GetSysColorBrush);
    if Assigned(pFunction) then
      ReplaceImportFunction(pFunction, @GetSysColorBrushDark);
  end;

  pLibrary:= FindImportLibrary(MainInstance, gdi32);
  if LightFormDesigner then
  begin
    Pointer(NativeSelectObject):= GetProcAddress(GetModuleHandle(gdi32), 'SelectObject');
    HookPaintImport(Pointer(NativeSelectObject), @Windows.SelectObject, @SelectObjectForPaint);
  end;
  if Assigned(pLibrary) then
  begin
    hModule:= GetModuleHandle(gdi32);
    pFunction:= FindImportFunction(pLibrary, Pointer(DeleteObjectOld));
    // UPX purpose
    if pFunction=nil then
      pFunction := FindIATEntry(@Windows.DeleteObject);
    if Assigned(pFunction) then
    begin
      ReplaceImportFunction(pFunction, @__DeleteObject);
    end;
  end
  else
  begin
    // UPX purpose
    pFunction := FindIATEntry(@Windows.DeleteObject);
    if Assigned(pFunction) then
      ReplaceImportFunction(pFunction, @__DeleteObject);
  end;

  hModule:= GetModuleHandle(comctl32);
  pImpDesc:= FindDelayImportLibrary(hModule, themelib);
  if Assigned(pImpDesc) then
  begin
    if Assigned(TrampolineOpenNCThemeData) then
      ReplaceDelayImportFunctionByOrdinal(hModule, pImpDesc, 49, @InterceptOpenNCThemeData);
    ReplaceDelayImportFunction(hModule, pImpDesc, 'OpenThemeData', @InterceptOpenThemeData);
    ReplaceDelayImportFunction(hModule, pImpDesc, 'DrawThemeText', @InterceptDrawThemeText);
    ReplaceDelayImportFunction(hModule, pImpDesc, 'DrawThemeBackground', @InterceptDrawThemeBackground);

    ReplaceDelayImportFunction(hModule, pImpDesc, 'DrawThemeEdge', @DrawThemeEdgeDark);
  end;

  pLibrary:= FindImportLibrary(hModule, gdi32);
  if Assigned(pLibrary) then
  begin
    pFunction:= FindImportFunction(pLibrary, Pointer(DeleteObjectOld));
    if Assigned(pFunction) then
    begin
      ReplaceImportFunction(pFunction, @__DeleteObject);
    end;
  end;

  hModule:= GetModuleHandle(comctl32);
  pLibrary:= FindImportLibrary(hModule, user32);
  if Assigned(pLibrary) then
  begin
    hModule:= GetModuleHandle(user32);

    pFunction:= FindImportFunction(pLibrary, GetProcAddress(hModule, 'DrawEdge'));
    if Assigned(pFunction) then
    begin
      ReplaceImportFunction(pFunction, @_DrawEdge);
    end;
    // comctl32 reads system colours itself (a list view's gridlines), so it takes
    // the dark ones the executable's imports already take.
    pFunction:= FindImportFunction(pLibrary, GetProcAddress(hModule, 'GetSysColor'));
    if Assigned(pFunction) then
      ReplaceImportFunction(pFunction, @GetSysColorDark);
  end;

  // Notify the LCL app window that system colors changed, so cached
  // TBrush GDI handles get invalidated and re-resolved against the
  // current (now hooked) GetSysColorBrush on next paint.
  if Application.Handle <> 0 then
    PostMessage(HWND(Application.Handle), WM_SYSCOLORCHANGE, 0, 0);
end;

initialization
finalization
  if Assigned(LightDesigner) then
  begin
    if Assigned(Application) then Application.RemoveAsyncCalls(LightDesigner);
    FreeAndNil(LightDesigner);
  end;
  if PopupMenuHook <> 0 then
    UnhookWindowsHookEx(PopupMenuHook);
  if Assigned(ThemeClass) then
    FreeAndNil(ThemeClass);
end.

