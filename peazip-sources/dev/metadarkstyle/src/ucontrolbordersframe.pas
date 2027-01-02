unit uControlBordersFrame;

{$mode objfpc}{$H+}

interface

uses
  Classes, Forms, StdCtrls, uDarkStyleParams;

type
  TControlBordersFrame = class(TFrame)
    EditStyle: TComboBox;
    EditLabel: TLabel;
    SpinEditStyle: TComboBox;
    SpinEditLabel: TLabel;
    MemoStyle: TComboBox;
    MemoLabel: TLabel;
    ComboBoxStyle: TComboBox;
    ComboBoxLabel: TLabel;
    ComboListStyle: TComboBox;
    ComboListLabel: TLabel;
    ListBoxStyle: TComboBox;
    ListBoxLabel: TLabel;
    ListViewStyle: TComboBox;
    ListViewLabel: TLabel;
    TreeViewStyle: TComboBox;
    TreeViewLabel: TLabel;
    ScrollBoxStyle: TComboBox;
    ScrollBoxLabel: TLabel;
    GridStyle: TComboBox;
    GridLabel: TLabel;
    GroupBoxStyle: TComboBox;
    GroupBoxLabel: TLabel;
    TabsStyle: TComboBox;
    TabsLabel: TLabel;
    OtherStyle: TComboBox;
    OtherLabel: TLabel;
    procedure StyleChanged(Sender: TObject);
  private
    FSelectors: array[TControlBorderKind] of TComboBox;
    FOnChange: TNotifyEvent;
    FUpdating: Boolean;
    function GetStyles: TControlBorderStyles;
    procedure SetStyles(const Value: TControlBorderStyles);
  public
    constructor Create(AOwner: TComponent); override;
    property Styles: TControlBorderStyles read GetStyles write SetStyles;
  published
    property OnChange: TNotifyEvent read FOnChange write FOnChange;
  end;

implementation

{$R *.lfm}

constructor TControlBordersFrame.Create(AOwner: TComponent);
const
  StyleNames: array[TDarkControlBorderStyle] of string =
    ('Inherit', 'Native', 'Palette', 'None', 'Original');
var
  Kind: TControlBorderKind;
  Style: TDarkControlBorderStyle;
begin
  inherited Create(AOwner);
  FSelectors[cbkEdit] := EditStyle;
  FSelectors[cbkSpinEdit] := SpinEditStyle;
  FSelectors[cbkMemo] := MemoStyle;
  FSelectors[cbkComboBox] := ComboBoxStyle;
  FSelectors[cbkComboList] := ComboListStyle;
  FSelectors[cbkListBox] := ListBoxStyle;
  FSelectors[cbkListView] := ListViewStyle;
  FSelectors[cbkTreeView] := TreeViewStyle;
  FSelectors[cbkScrollBox] := ScrollBoxStyle;
  FSelectors[cbkGrid] := GridStyle;
  FSelectors[cbkGroupBox] := GroupBoxStyle;
  FSelectors[cbkTabs] := TabsStyle;
  FSelectors[cbkOther] := OtherStyle;
  for Kind := Low(Kind) to High(Kind) do
  begin
    for Style := Low(Style) to High(Style) do
      FSelectors[Kind].Items.Add(StyleNames[Style]);
    FSelectors[Kind].ItemIndex := Ord(cbrsDefault);
  end;
end;

function TControlBordersFrame.GetStyles: TControlBorderStyles;
var
  Kind: TControlBorderKind;
begin
  for Kind := Low(Kind) to High(Kind) do
    Result[Kind] := TDarkControlBorderStyle(FSelectors[Kind].ItemIndex);
end;

procedure TControlBordersFrame.SetStyles(const Value: TControlBorderStyles);
var
  Kind: TControlBorderKind;
begin
  FUpdating := True;
  try
    for Kind := Low(Kind) to High(Kind) do
      FSelectors[Kind].ItemIndex := Ord(Value[Kind]);
  finally
    FUpdating := False;
  end;
end;

procedure TControlBordersFrame.StyleChanged(Sender: TObject);
begin
  if not FUpdating and Assigned(FOnChange) then FOnChange(Self);
end;

end.
