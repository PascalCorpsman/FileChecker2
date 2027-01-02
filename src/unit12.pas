(******************************************************************************)
(*                                                                            *)
(* Author      : Uwe Schächterle (Corpsman)                                   *)
(*                                                                            *)
(* This file is part of FileChecker2                                          *)
(*                                                                            *)
(*  See the file license.md, located under:                                   *)
(*  https://github.com/PascalCorpsman/Software_Licenses/blob/main/license.md  *)
(*  for details about the license.                                            *)
(*                                                                            *)
(*               It is not allowed to change or remove this text from any     *)
(*               source file of the project.                                  *)
(*                                                                            *)
(******************************************************************************)
Unit Unit12;

{$MODE ObjFPC}{$H+}

Interface

Uses
  Classes, SysUtils, Forms, Controls, Graphics, Dialogs, StdCtrls, ufilechecker;

Type

  { TForm12 }

  TForm12 = Class(TForm)
    Button1: TButton;
    Button2: TButton;
    Button3: TButton;
    Button4: TButton;
    Button5: TButton;
    Edit1: TEdit;
    GroupBox1: TGroupBox;
    Label1: TLabel;
    Label2: TLabel;
    Label3: TLabel;
    Label4: TLabel;
    Label5: TLabel;
    Label6: TLabel;
    ListBox1: TListBox;
    Procedure Button1Click(Sender: TObject);
    Procedure Button2Click(Sender: TObject);
    Procedure Button4Click(Sender: TObject);
    Procedure Button5Click(Sender: TObject);
    Procedure Edit1KeyDown(Sender: TObject; Var Key: Word; Shift: TShiftState);
    Procedure FormCloseQuery(Sender: TObject; Var CanClose: Boolean);
    Procedure FormCreate(Sender: TObject);
  private
    fIndexes: TIntegers;
    Procedure RefreshLCL;
  public
    Procedure Init(index: integer); overload;
    Procedure Init(Const aIndexes: TIntegers); overload;

  End;

Var
  Form12: TForm12;

Implementation

{$R *.lfm}

Uses LCLType;

{ TForm12 }

Procedure TForm12.FormCreate(Sender: TObject);
Begin
  caption := 'Categories';
  edit1.text := '';
  Constraints.MinHeight := Height;
  Constraints.MinWidth := Width;
End;

Procedure TForm12.Button1Click(Sender: TObject);
Var
  i: Integer;
  s: String;
Begin
  s := trim(edit1.text);
  If s = '' Then exit;
  If (pos(Divider, s) <> 0) Or (pos(Separator, s) <> 0) Then Begin
    showmessage('Tab or ";" are not allowed to be used.'); // Das sind die Trennzeichen in der Datenbank
    exit;
  End;
  If Categories.IndexOf(s) <> -1 Then Begin
    ListBox1.ItemIndex := Categories.IndexOf(s);
    exit;
  End;
  Categories.Add(s);
  Categories.Sort;
  // Neu Sortiert übernehmen
  ListBox1.Items.Clear;
  For i := 0 To Categories.Count - 1 Do Begin
    ListBox1.Items.Add(Categories[i]);
  End;
  ListBox1.ItemIndex := Categories.IndexOf(s);
  edit1.text := '';
End;

(*
 * Löscht aCategory aus dem Datensatz, true wenn sie enthalten war
 *)

Function RemoveCategory(aIndex: Integer; Const aCategory: String): Boolean;
Var
  i, j: Integer;
Begin
  result := false;
  For i := high(DataBase[aIndex].Categories) Downto 0 Do Begin
    If DataBase[aIndex].Categories[i] = aCategory Then Begin
      For j := i To high(DataBase[aIndex].Categories) - 1 Do Begin
        DataBase[aIndex].Categories[j] := DataBase[aIndex].Categories[j + 1];
      End;
      SetLength(DataBase[aIndex].Categories, high(DataBase[aIndex].Categories));
      DBChanged := true;
      result := true;
    End;
  End;
End;

Procedure TForm12.Button2Click(Sender: TObject);
Var
  s: String;
  i, j, cnt: Integer;
Begin
  // Del Category
  If ListBox1.ItemIndex = -1 Then exit;
  s := ListBox1.Items[ListBox1.ItemIndex];
  cnt := 0;
  For i := 0 To high(DataBase) Do Begin
    For j := 0 To high(DataBase[i].Categories) Do Begin
      If DataBase[i].Categories[j] = s Then Begin
        inc(cnt);
        break;
      End;
    End;
  End;
  If cnt <> 0 Then Begin
    If Application.MessageBox(pchar(format('"%s" is used by %d files, delete it anyway ?', [s, cnt])), 'Question', MB_ICONQUESTION Or MB_YESNO) <> ID_YES Then exit;
    For i := 0 To high(DataBase) Do Begin
      RemoveCategory(i, s);
    End;
  End;
  Categories.Delete(ListBox1.ItemIndex);
  RefreshLCL;
End;

(*
 * True, wenn aCategory dem Datensatz schon zugeordnet ist
 *)

Function HasCategory(aIndex: Integer; Const aCategory: String): Boolean;
Var
  i: Integer;
Begin
  result := true;
  For i := 0 To high(DataBase[aIndex].Categories) Do Begin
    If DataBase[aIndex].Categories[i] = aCategory Then exit;
  End;
  result := false;
End;

Procedure TForm12.Button4Click(Sender: TObject);
Var
  i, j: Integer;
  s: String;
Begin
  // Add Category to dataset
  If ListBox1.ItemIndex = -1 Then exit;
  s := ListBox1.Items[ListBox1.ItemIndex];
  For j := 0 To high(fIndexes) Do Begin
    i := fIndexes[j];
    If HasCategory(i, s) Then Continue;
    setlength(DataBase[i].Categories, high(DataBase[i].Categories) + 2);
    DataBase[i].Categories[high(DataBase[i].Categories)] := s;
    DBChanged := true;
  End;
  RefreshLCL;
End;

Procedure TForm12.Button5Click(Sender: TObject);
Var
  i: Integer;
Begin
  // Del Category from
  If ListBox1.ItemIndex = -1 Then exit;
  For i := 0 To high(fIndexes) Do Begin
    RemoveCategory(fIndexes[i], ListBox1.Items[ListBox1.ItemIndex]);
  End;
  RefreshLCL;
End;

Procedure TForm12.Edit1KeyDown(Sender: TObject; Var Key: Word;
  Shift: TShiftState);
Begin
  If key = VK_RETURN Then Begin
    key := 0;
    Button1.Click;
  End;
End;

Procedure TForm12.FormCloseQuery(Sender: TObject; Var CanClose: Boolean);
Var
  i: Integer;
Begin
  Categories.Clear;
  For i := 0 To ListBox1.Items.Count - 1 Do Begin
    Categories.Add(ListBox1.Items[i]);
  End;
  Categories.Sort;
End;

Procedure TForm12.Init(index: integer);
Var
  Indexes: TIntegers;
Begin
  Indexes := Nil;
  setlength(Indexes, 1);
  Indexes[0] := index;
  Init(Indexes);
End;

Procedure TForm12.Init(Const aIndexes: TIntegers);
Begin
  fIndexes := aIndexes;
  RefreshLCL;
End;

Procedure TForm12.RefreshLCL;
Var
  i, j, OldIndex: Integer;
  sl: TStringList;
  s: String;
Begin
  OldIndex := ListBox1.ItemIndex;
  If length(fIndexes) = 1 Then Begin
    label4.caption := DataBase[fIndexes[0]].Filename;
  End
  Else Begin
    label4.caption := format('%d files', [length(fIndexes)]);
  End;
  // Alle Kategorien die mindestens einer der Dateien zugeordnet sind
  sl := TStringList.Create;
  For i := 0 To high(fIndexes) Do Begin
    For j := 0 To high(DataBase[fIndexes[i]].Categories) Do Begin
      If sl.IndexOf(DataBase[fIndexes[i]].Categories[j]) = -1 Then sl.Add(DataBase[fIndexes[i]].Categories[j]);
    End;
  End;
  s := '';
  For i := 0 To sl.Count - 1 Do Begin
    If i <> 0 Then s := s + ', ';
    s := s + sl[i];
  End;
  label6.caption := s;
  sl.free;
  ListBox1.Clear;
  For i := 0 To Categories.Count - 1 Do Begin
    ListBox1.Items.Add(Categories[i]);
  End;
  If OldIndex < ListBox1.Items.Count Then ListBox1.ItemIndex := OldIndex; // Auswahl für die nächste Aktion behalten
End;

End.

