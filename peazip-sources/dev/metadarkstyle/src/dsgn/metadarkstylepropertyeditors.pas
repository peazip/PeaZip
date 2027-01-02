unit MetaDarkStylePropertyEditors;

{$mode objfpc}{$H+}

interface

procedure Register;

implementation

uses
  SysUtils, Types, Graphics, PropEdits, GraphPropEdits, LazIDEIntf, ProjectIntf,
  LazFileUtils, uDarkStyleParams, uMetaDarkStyleComponent;

type
  TPaletteColorPropertyEditor = class(TColorPropertyEditor)
  public
    procedure PropDrawValue(ACanvas: TCanvas; const ARect: TRect;
      AState: TPropEditDrawState); override;
  end;

var
  CachedPalette: TSysColors;
  CachedPreset: TMetaDarkStyleScheme;
  CachedFile: string;
  CachedFileAge: Int64;
  PaletteCached: Boolean;

function ExecutableDirectory: string;
var
  Project: TLazProject;
  ProjectDirectory, Target: string;
begin
  Result := '';
  if LazarusIDE = nil then Exit;
  Project := LazarusIDE.ActiveProject;
  if Project = nil then Exit;
  ProjectDirectory := ExtractFilePath(Project.ProjectInfoFile);
  Target := Project.LazCompilerOptions.CreateTargetFilename;
  Result := ExtractFilePath(CreateAbsolutePath(Target, ProjectDirectory));
  if Result = '' then Result := ProjectDirectory;
end;

procedure TPaletteColorPropertyEditor.PropDrawValue(ACanvas: TCanvas;
  const ARect: TRect; AState: TPropEditDrawState);
var
  Component: TMetaDarkStyle;
  Directory, Filename, Error: string;
  Age: Int64;
  Base: TDSColors;
  Swatch: TRect;
  OldColor: TColor;
begin
  inherited PropDrawValue(ACanvas, ARect, AState);
  if (PropCount <> 1) or (GetOrdValue <> clDefault) then Exit;
  Component := TMetaDarkStyleColors(GetComponent(0)).Owner;
  if Component = nil then Exit;

  Directory := '';
  Filename := Component.SchemeFile;
  Age := -1;
  if Filename <> '' then
  begin
    Directory := ExecutableDirectory;
    Filename := CreateAbsolutePath(Filename, Directory);
    Age := FileAgeUTF8(Filename);
  end;
  if not PaletteCached or (CachedPreset <> Component.ColorScheme) or
     (CachedFile <> Filename) or (CachedFileAge <> Age) then
  begin
    Base := Component.BaseScheme(Error, Directory);
    CachedPalette := Base.SysColor;
    CachedPreset := Component.ColorScheme;
    CachedFile := Filename;
    CachedFileAge := Age;
    PaletteCached := True;
  end;

  Swatch := Rect(ARect.Left + 2, ARect.Top + 2,
    ARect.Left + (ARect.Bottom - ARect.Top) - 4, ARect.Bottom - 4);
  OldColor := ACanvas.Brush.Color;
  ACanvas.Brush.Color := CachedPalette[GetPropInfo^.Index];
  ACanvas.FillRect(Swatch);
  ACanvas.Brush.Color := OldColor;
end;

procedure Register;
begin
  RegisterPropertyEditor(TypeInfo(TColor), TMetaDarkStyleColors, '',
    TPaletteColorPropertyEditor);
end;

end.
