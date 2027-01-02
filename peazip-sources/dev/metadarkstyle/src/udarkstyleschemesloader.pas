{
@author(Andrey Zubarev <zamtmn@yandex.ru>) 
}

unit uDarkStyleSchemesLoader;
{$mode objfpc}{$H+}

interface

uses
  SysUtils,Classes,contnrs,bufstream,TypInfo,
  LazLoggerBase,LazFileUtils,
  LCLType,LCLIntf,Graphics,LCLVersion,LResources,ComCtrls,
  PScanner,PParser,PasTree,
  uDarkStyleParams,uDarkStyleSchemes;

function ParseColors(modulename,module:string;out DSC:TDSColors):Boolean;overload;
function ParseColors(modulename,module:string;out DSC:TDSColors;out Error:string):Boolean;overload;
function ParseColors(modulename:string;module:TStream;out DSC:TDSColors):Boolean;overload;
function ParseColorsFile(AFile:string;out DSC:TDSColors):Boolean;overload;
function ParseColorsFile(const AFile:string;out DSC:TDSColors;out Error:string):Boolean;overload;

implementation

type
  TIdent=(IdUnknown,
          IdColors,
          IdScheme,
          IdDefaultDark,IdDefaultWhite,
          IdRGBToColor,IdGetSysColor,
          IdTreeViewDisableHideSelection,IdTreeViewExpandSignOverride,IdTreeViewExpandSignValue,
          IdtvestTheme,IdtvestPlusMinus,IdtvestArrow,IdtvestArrowFill,IdtvestAngleBracket,
          IdBorderStyleOverride,
          IdCustomDrawScrollbars,
          IdCustomDrawPushButtons,
          IdCustomDrawComboBoxs,
          IdCustomDrawTreeViews,
          IdCustomDrawCheckBoxRadioButtons,
          IdBoldCheckBoxMark,
          IdPopupMenuBorderStyle,
          IdControlBorderStyle,
          IdControlBorders,
          IdTabSurfaceStyle,
          IdCOLOR_SCROLLBAR,
          IdCOLOR_BACKGROUND,
          IdCOLOR_ACTIVECAPTION,
          IdCOLOR_INACTIVECAPTION,
          IdCOLOR_MENU,
          IdCOLOR_WINDOW,
          IdCOLOR_WINDOWFRAME,
          IdCOLOR_MENUTEXT,
          IdCOLOR_WINDOWTEXT,
          IdCOLOR_CAPTIONTEXT,
          IdCOLOR_ACTIVEBORDER,
          IdCOLOR_INACTIVEBORDER,
          IdCOLOR_APPWORKSPACE,
          IdCOLOR_HIGHLIGHT,
          IdCOLOR_HIGHLIGHTTEXT,
          IdCOLOR_BTNFACE,
          IdCOLOR_BTNSHADOW,
          IdCOLOR_GRAYTEXT,
          IdCOLOR_BTNTEXT,
          IdCOLOR_INACTIVECAPTIONTEXT,
          IdCOLOR_BTNHIGHLIGHT,
          IdCOLOR_3DDKSHADOW,
          IdCOLOR_3DLIGHT,
          IdCOLOR_INFOTEXT,
          IdCOLOR_INFOBK,
          IdCOLOR_25,
          IdCOLOR_HOTLIGHT,
          IdCOLOR_GRADIENTACTIVECAPTION,
          IdCOLOR_GRADIENTINACTIVECAPTION,
          IdCOLOR_MENUHILIGHT,
          IdCOLOR_MENUBAR,
          IdCOLOR_FORM);
const
  TIdents2Name:array[TIdent] of string=(
  '',
  'COLORS',
  'SCHEME',
  'DEFAULTDARK','DEFAULTWHITE',
  'RGBTOCOLOR','GETSYSCOLOR',
  'TREEVIEWDISABLEHIDESELECTION','TREEVIEWEXPANDSIGNOVERRIDE','TREEVIEWEXPANDSIGNVALUE',
  'TVESTTHEME','TVESTPLUSMINUS','TVESTARROW','TVESTARROWFILL','TVESTANGLEBRACKET',
  'BORDERSTYLEOVERRIDE',
  'CUSTOMDRAWSCROLLBARS',
  'CUSTOMDRAWPUSHBUTTONS',
  'CUSTOMDRAWCOMBOBOXS',
  'CUSTOMDRAWTREEVIEWS',
  'CUSTOMDRAWCHECKBOXRADIOBUTTONS',
  'BOLDCHECKBOXMARK',
  'POPUPMENUBORDERSTYLE',
  'CONTROLBORDERSTYLE',
  'CONTROLBORDERS',
  'TABSURFACESTYLE',
  'COLOR_SCROLLBAR',
  'COLOR_BACKGROUND',
  'COLOR_ACTIVECAPTION',
  'COLOR_INACTIVECAPTION',
  'COLOR_MENU',
  'COLOR_WINDOW',
  'COLOR_WINDOWFRAME',
  'COLOR_MENUTEXT',
  'COLOR_WINDOWTEXT',
  'COLOR_CAPTIONTEXT',
  'COLOR_ACTIVEBORDER',
  'COLOR_INACTIVEBORDER',
  'COLOR_APPWORKSPACE',
  'COLOR_HIGHLIGHT',
  'COLOR_HIGHLIGHTTEXT',
  'COLOR_BTNFACE',
  'COLOR_BTNSHADOW',
  'COLOR_GRAYTEXT',
  'COLOR_BTNTEXT',
  'COLOR_INACTIVECAPTIONTEXT',
  'COLOR_BTNHIGHLIGHT',
  'COLOR_3DDKSHADOW',
  'COLOR_3DLIGHT',
  'COLOR_INFOTEXT',
  'COLOR_INFOBK',
  'COLOR_25',
  'COLOR_HOTLIGHT',
  'COLOR_GRADIENTACTIVECAPTION',
  'COLOR_GRADIENTINACTIVECAPTION',
  'COLOR_MENUHILIGHT',
  'COLOR_MENUBAR',
  'COLOR_FORM'
  );

type
  TSimpleEngine = class(TPasTreeContainer)
    private
      uname:string;
      FElements:TObjectList;
    public

    constructor Create;
    destructor Destroy;override;
    Procedure Log(Sender : TObject; Const Msg : String);

    function CreateElement(AClass: TPTreeElement; const AName: String;
      AParent: TPasElement; AVisibility: TPasMemberVisibility;
      const ASourceFilename: String; ASourceLinenumber: Integer): TPasElement;
      override;
    function FindElement(const AName: String): TPasElement; override;
  end;

  TOnMemoryStream = class(TCustomMemoryStream)
    private
      FReadOnly: Boolean;
    protected
      procedure SetSize(NewSize: Longint); override;
    public
      constructor Create(Ptr: Pointer; ASize: Longint; ReadOnlyMode: Boolean = True);
      function Write(const Buffer; Count: Longint): Longint; override;
      property ReadOnly: Boolean read FReadOnly write FReadOnly;
    end;

  constructor TOnMemoryStream.Create(Ptr: Pointer; ASize: Longint; ReadOnlyMode: Boolean = True);
  begin
    inherited Create;
    SetPointer(Ptr, ASize);
    FReadOnly := ReadOnlyMode;
  end;
  {------------------------------------------------------------------------------}
  function TOnMemoryStream.Write(const Buffer; Count: Longint): Longint;
  var
    Pos: Longint;
  begin
    if (Position >= 0) and (Count >= 0) and (not ReadOnly) and (Position + Count <=Size) then
      begin
        Pos := Position + Count;
        System.Move(Buffer, Pointer(NativeUInt(Memory) + NativeUInt(Position))^, Count);
        Position := Pos;
        Result := Count;
      end
    else
      Result := 0;
  end;
  {------------------------------------------------------------------------------}
  procedure TOnMemoryStream.SetSize(NewSize: Longint);
  begin
  //ничего не делаем
  end;

destructor TSimpleEngine.Destroy;
begin
  if assigned(FPackage) then
    FPackage.Destroy;
  if FElements<>nil then
    FElements.Destroy;
  inherited;
end;

function TSimpleEngine.CreateElement(AClass: TPTreeElement; const AName: String;
  AParent: TPasElement; AVisibility: TPasMemberVisibility;
  const ASourceFilename: String; ASourceLinenumber: Integer): TPasElement;
begin
  Result := AClass.Create(AName, AParent);
  Result.Visibility := AVisibility;
  Result.SourceFilename := ASourceFilename;
  Result.SourceLinenumber := ASourceLinenumber;
  if FElements=nil then
    FElements:=TObjectList.Create;
  FElements.Add(result);
end;
constructor TSimpleEngine.Create;
begin
  inherited;
  FPackage:=TPasPackage.Create('',nil);
  FElements:=nil;
end;
procedure TSimpleEngine.Log(Sender : TObject; Const Msg : String);
begin
  DebugLn(format('[MetaDarkStyle] %s',[Msg]));
end;
function TSimpleEngine.FindElement(const AName: String): TPasElement;
begin
  { dummy implementation, see TFPDocEngine.FindElement for a real example }
  Result := nil;
end;

function Identifer2TIdent(id:string):TIdent;
begin
  id:=UpperCase(id);
  for Result:=Succ(Low(TIdent)) to High(TIdent) do
   if TIdents2Name[Result]=id then
     exit;
  Result:=Low(TIdent);
end;

function GetTreeViewExpandSignValue(pn:TPASEXPR):TTreeViewExpandSignType;
var
  lid:TIdent;
begin
  if pn is TPrimitiveExpr then begin
    lid:=Identifer2TIdent(TPrimitiveExpr(pn).Value);
    case lid of
       IdtvestTheme:result:=tvestTheme;
   IdtvestPlusMinus:result:=tvestPlusMinus;
       IdtvestArrow:result:=tvestArrow;
   IdtvestArrowFill:result:=tvestArrowFill;
IdtvestAngleBracket:result:={$If declared(tvestAngleBracket)}
                              tvestAngleBracket;//появилось в 02eed0c903e14a33c95b4abded0c66d193678d70
                            {$Else}
                              tvestArrow;
                            {$EndIf}
    else
      raise Exception.Create(format('Error in line %d (only allowed "tvestTheme", "tvestPlusMinus", "tvestArrow", "tvestArrowFill", "tvestAngleBracket")',[pn.SourceLinenumber]));
    end;
  end else
    raise Exception.CreateFmt('Error in line %d (expected a tree expand sign name)',[pn.SourceLinenumber]);
end;

function GetPaletteByName(pn:TPASEXPR):TDSColors;
var
  lid:TIdent;
begin
  if pn is TPrimitiveExpr then begin
    lid:=Identifer2TIdent(TPrimitiveExpr(pn).Value);
    case lid of
 IdDefaultDark:result:=DefaultDark;
IdDefaultWhite:result:=DefaultWhite;
    else
      raise Exception.Create(format('Error in line %d (only palette names allowed "DefaultDark", "DefaultWhite")',[pn.SourceLinenumber]));
    end;
  end else
    raise Exception.Create(format('Error in line %d (only palette names allowed "DefaultDark", "DefaultWhite")',[pn.SourceLinenumber]));
end;

function GetArrayIndex(indxs:TPasExprArray):integer;
var
  lid:TIdent;
begin
  if Length(indxs)<>1 then
    raise Exception.Create('Exactly one color index is required');
  if indxs[0] is TPrimitiveExpr then begin
    case TPrimitiveExpr(indxs[0]).Kind of
      pekIdent:begin
        lid:=Identifer2TIdent(TPrimitiveExpr(indxs[0]).Value);
        case lid of
          IdCOLOR_SCROLLBAR..IdCOLOR_FORM:Result:=ord(lid)-ord(IdCOLOR_SCROLLBAR);
        else
          raise Exception.Create(format('Error in line %d (unknown index [%s])',[indxs[0].SourceLinenumber,TPrimitiveExpr(indxs[0]).Value]));
        end;
      end;
      pekNumber:begin
        if not TryStrToInt(TPrimitiveExpr(indxs[0]).Value,result) then
          raise Exception.Create(format('Error in line %d (unknown index [%s])',[indxs[0].SourceLinenumber,TPrimitiveExpr(indxs[0]).Value]));
      end;
      else
        raise Exception.Create(format('Error in line %d (unknown index [%s])',[indxs[0].SourceLinenumber,TPrimitiveExpr(indxs[0]).Value]));
    end;
  end else
    raise Exception.Create(format('Error in line %d (unknown index)',[indxs[0].SourceLinenumber]));
  if (Result<Low(TSysColors)) or (Result>High(TSysColors)) then
    raise Exception.CreateFmt('Error in line %d (color index out of range)',[indxs[0].SourceLinenumber]);
end;

function GetRGBColor(indxs:TPasExprArray):TColor;
var
  Channel: array[0..2] of Integer;
  i: Integer;
begin
  if Length(indxs)<>Length(Channel) then
    raise Exception.Create('RGBToColor requires three values');
  for i:=Low(Channel) to High(Channel) do
    if not (indxs[i] is TPrimitiveExpr) or
       (TPrimitiveExpr(indxs[i]).Kind<>pekNumber) or
       not TryStrToInt(TPrimitiveExpr(indxs[i]).Value,Channel[i]) or
       (Channel[i]<0) or (Channel[i]>255) then
      raise Exception.CreateFmt('Error in line %d (color value must be between 0 and 255)',
        [indxs[i].SourceLinenumber]);
  Result:=RGBToColor(Channel[0],Channel[1],Channel[2]);
end;

function GetColor(fn:TPASEXPR):TColor;
var
  lid:TIdent;
begin
  if (fn is TParamsExpr) and (fn.Kind=pekFuncParams) and
     (TParamsExpr(fn).Value is TPrimitiveExpr) then begin
    lid:=Identifer2TIdent(TPrimitiveExpr(TParamsExpr(fn).Value).Value);
    case lid of
      IdRGBToColor:Exit(GetRGBColor(TParamsExpr(fn).Params));
      IdGetSysColor:Exit(GetSysColor(GetArrayIndex(TParamsExpr(fn).Params)));
    end;
  end;
  raise Exception.CreateFmt('Error in line %d (only "RGBToColor()" and "GetSysColor()" are allowed)',[fn.SourceLinenumber]);
end;

procedure SetBoolean(var ABoolean:Boolean;pn:TPASEXPR);
begin
  if pn is TBoolConstExpr then
    ABoolean:=TBoolConstExpr(pn).Value
  else
    raise Exception.Create(format('Error in line %d (only True or False allowed)',[pn.SourceLinenumber]));
end;


function GetControlBorderStyle(Expr: TPasExpr): TDarkControlBorderStyle;
var
  Index: Integer;
begin
  Index:=-1;
  if Expr.Kind=pekIdent then
    Index:=GetEnumValue(TypeInfo(TDarkControlBorderStyle),TPrimitiveExpr(Expr).Value);
  if Index<0 then
    raise Exception.CreateFmt('Error in line %d (invalid control border style)',[Expr.SourceLinenumber]);
  Result:=TDarkControlBorderStyle(Index);
end;

procedure PrepareAssign(Ass:TPasImplAssign;var DSC:TDSColors);
var
  lid:TIdent;
  i:integer;
  Indices:TPasExprArray;
begin
  if Ass.Left.OpCode=eopNone then begin
    if Ass.Left.Kind=pekIdent then begin
      lid:=Identifer2TIdent(TPrimitiveExpr(Ass.Left).Value);
      case lid of
                      IdScheme:begin
                        DSC:=GetPaletteByName(Ass.Right);
                        DSC.SysColor[COLOR_FORM]:=clDefault;
                        DSC.DrawControl.CustomDrawCheckBoxRadioButtons:=True;
                      end;
  IdTreeViewExpandSignOverride:SetBoolean(DSC.DrawControl.TreeViewExpandSignOverride,Ass.Right);
     IdTreeViewExpandSignValue:DSC.DrawControl.TreeViewExpandSignValue:=GetTreeViewExpandSignValue(Ass.Right);
        IdCustomDrawScrollbars:SetBoolean(DSC.DrawControl.CustomDrawScrollbars,Ass.Right);
       IdCustomDrawPushButtons:SetBoolean(DSC.DrawControl.CustomDrawPushButtons,Ass.Right);
         IdBorderStyleOverride:SetBoolean(DSC.DrawControl.BorderStyleOverride,Ass.Right);
         IdCustomDrawComboBoxs:SetBoolean(DSC.DrawControl.CustomDrawComboBoxs,Ass.Right);
         IdCustomDrawTreeViews:SetBoolean(DSC.DrawControl.CustomDrawTreeViews,Ass.Right);
IdCustomDrawCheckBoxRadioButtons:SetBoolean(DSC.DrawControl.CustomDrawCheckBoxRadioButtons,Ass.Right);
       IdBoldCheckBoxMark:SetBoolean(DSC.DrawControl.BoldCheckBoxMark,Ass.Right);
       IdPopupMenuBorderStyle:begin
                         i:=-1;
                         if Ass.Right.Kind=pekIdent then
                           i:=GetEnumValue(TypeInfo(TPopupMenuBorderStyle),TPrimitiveExpr(Ass.Right).Value);
                         if i<0 then
                           raise Exception.CreateFmt('Error in line %d (expected pmbsNative, pmbsPalette or pmbsNone)',
                             [Ass.Right.SourceLinenumber]);
                         DSC.DrawControl.PopupMenuBorderStyle:=TPopupMenuBorderStyle(i);
                       end;
       IdControlBorderStyle:DSC.DrawControl.ControlBorderStyle:=GetControlBorderStyle(Ass.Right);
          IdTabSurfaceStyle:begin
                         i:=-1;
                         if Ass.Right.Kind=pekIdent then
                           i:=GetEnumValue(TypeInfo(TTabSurfaceStyle),TPrimitiveExpr(Ass.Right).Value);
                         if i<0 then
                           raise Exception.CreateFmt('Error in line %d (invalid TabSurfaceStyle)',
                             [Ass.Right.SourceLinenumber]);
                         DSC.DrawControl.TabSurfaceStyle:=TTabSurfaceStyle(i);
                       end;
IdTreeViewDisableHideSelection:SetBoolean(DSC.DrawControl.TreeViewDisableHideSelection,Ass.Right);
      else
        raise Exception.Create(format('Error in line %d (wrong left side)',[Ass.SourceLinenumber]));
      end;
    end else if Ass.Left.Kind=pekArrayParams then begin
      if (not(Ass.Left is TParamsExpr))or(not(TParamsExpr(Ass.Left).Value is TPrimitiveExpr)) then
        raise Exception.Create(format('Error in line %d (wrong left side: wrong array index)',[Ass.SourceLinenumber]));
      lid:=Identifer2TIdent(TPrimitiveExpr(TParamsExpr(Ass.Left).Value).Value);
      Indices:=TParamsExpr(Ass.Left).Params;
      case lid of
        IdColors: DSC.SysColor[GetArrayIndex(Indices)]:=GetColor(Ass.Right);
        IdControlBorders:
          begin
            i:=-1;
            if (Length(Indices)=1) and (Indices[0] is TPrimitiveExpr) and
               (Indices[0].Kind=pekIdent) then
              i:=GetEnumValue(TypeInfo(TControlBorderKind),TPrimitiveExpr(Indices[0]).Value);
            if i<0 then
              raise Exception.CreateFmt('Error in line %d (invalid control border kind)',[Ass.SourceLinenumber]);
            DSC.DrawControl.ControlBorders[TControlBorderKind(i)]:=GetControlBorderStyle(Ass.Right);
          end;
      else
        raise Exception.CreateFmt('Error in line %d (expected Colors[] or ControlBorders[])',[Ass.SourceLinenumber]);
      end;
    end else
      raise Exception.Create(format('Error in line %d (wrong left side: not ident[] or ident)',[Ass.SourceLinenumber]));
  end else
    raise Exception.Create(format('Error in line %d (wrong left side)',[Ass.SourceLinenumber]));
end;

function PrepareModule(m:TPasProgram):TDSColors;
var
  pie:TPasImplElement;
begin
  if not(m is TPasProgram) then
    raise Exception.Create('Program is expected');
  if not assigned((m as TPasProgram).InitializationSection) then
    raise Exception.Create('Program is empty');
  if ((m as TPasProgram).InputFile<>'')or((m as TPasProgram).OutPutFile<>'') then
    raise Exception.Create('No input/output file needed');

  Result:=DefaultDark;
  Result.SysColor[COLOR_FORM]:=clDefault;
  Result.DrawControl.CustomDrawCheckBoxRadioButtons:=True;
  for pointer(pie) in (m as TPasProgram).InitializationSection.Elements do
    if pie is TPasImplAssign then
      PrepareAssign(TPasImplAssign(pie),Result)
    else
      raise Exception.CreateFmt('Error in line %d (only := allowed)',[pie.SourceLinenumber]);
  if Result.SysColor[COLOR_FORM]=clDefault then
    Result.SysColor[COLOR_FORM]:=Result.SysColor[COLOR_BTNFACE];
end;

function ScanModule(modulename:string;module:TStream;out DSC:TDSColors;out Error:string):Boolean;
var
  E:TSimpleEngine;
  Parser: TPasParser;
  Resolver:TStreamResolver;
  Scanner: TPascalScanner;
  m:TPasModule;

begin
   E := TSimpleEngine.Create;
   E.uname:=modulename;

   Resolver:=TStreamResolver.Create;
   Scanner:=TPascalScanner.Create(Resolver);
   Scanner.LogEvents:=[sleFile,sleLineNumber,sleConditionals,sleDirective];
   Scanner.OnLog:=E.Onlog;
   Parser := TPasParser.Create(Scanner, Resolver, E);
   Parser.LogEvents:=[pleInterface,pleImplementation];
   Parser.OnLog:=E.Onlog;
   Result:=False;
   Error:='';

   try
     try
       Resolver.AddStream(modulename,module);
       Scanner.OpenFile(modulename);
       Parser.ParseMain(m);
       DSC:=PrepareModule(TPasProgram(m));
       Result:=True;

     except
       on E: EParserError do
         Error:=Format('Line %d, column %d: %s',[E.Row,E.Column,E.Message]);
       on E: Exception do
         Error:=E.Message;
     end;
   finally
     Parser.Free;
     {$IFDEF FPC_FULLVERSION}{$IF FPC_FULLVERSION > 30204}
     //error in 3.2.x cause memoryleak
     E.Free;
     {$ENDIF}{$ENDIF}
     Resolver.Free;
     Scanner.Free;
   end;
end;

function ParseColors(modulename:string;module:TStream;out DSC:TDSColors):Boolean;overload;
var
  Error:string;
begin
  Result:=ScanModule(modulename,module,DSC,Error);
  if not Result then
    DebugLn(Format('{EM}[MetaDarkStyle] Could not read "%s": %s',[modulename,Error]));
end;

function ParseColors(modulename,module:string;out DSC:TDSColors):Boolean;overload;
var
  Error:string;
begin
  Result:=ParseColors(modulename,module,DSC,Error);
  if not Result then
    DebugLn(Format('{EM}[MetaDarkStyle] Could not read "%s": %s',[modulename,Error]));
end;

function ParseColors(modulename,module:string;out DSC:TDSColors;out Error:string):Boolean;overload;
var
  Stream:TOnMemoryStream;
begin
  Stream:=TOnMemoryStream.Create(Pointer(module),Length(module));
  try
    Result:=ScanModule(modulename,Stream,DSC,Error);
  finally
    Stream.Free;
  end;
end;

function ParseColorsFile(AFile:string;out DSC:TDSColors):Boolean;overload;
var
  bfs:TBufferedFileStream;
begin
  bfs:=TBufferedFileStream.Create(AFile,fmOpenRead or fmShareDenyWrite);
  try
    Result:=ParseColors(AFile,bfs,DSC);
  finally
    bfs.Free;
  end;
end;

function ParseColorsFile(const AFile:string;out DSC:TDSColors;out Error:string):Boolean;overload;
var
  Handle:THandle;
  Stream:THandleStream;
begin
  Handle:=FileOpenUTF8(AFile,fmOpenRead or fmShareDenyWrite);
  if Handle=THandle(-1) then
  begin
    Error:=SysErrorMessage(GetLastOSError);
    Exit(False);
  end;
  try
    Stream:=THandleStream.Create(Handle);
    try
      Result:=ScanModule(AFile,Stream,DSC,Error);
    finally
      Stream.Free;
    end;
  finally
    FileClose(Handle);
  end;
end;

end.
