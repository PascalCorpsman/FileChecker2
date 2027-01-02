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
Unit unit5;

{$MODE ObjFPC}{$H+}

Interface

Uses
  Classes, SysUtils, Forms, Controls, Graphics, Dialogs, StdCtrls, EditBtn,
  ufilechecker;

Type

  { TForm5 }

  TForm5 = Class(TForm)
    Button1: TButton;
    Button2: TButton;
    Button3: TButton;
    DateEdit1: TDateEdit;
    Edit1: TEdit;
    Label1: TLabel;
    Label10: TLabel;
    Label11: TLabel;
    Label12: TLabel;
    Label2: TLabel;
    Label3: TLabel;
    Label4: TLabel;
    Label5: TLabel;
    Label6: TLabel;
    Label7: TLabel;
    Label8: TLabel;
    Label9: TLabel;
    Memo1: TMemo;
    Procedure Button3Click(Sender: TObject);
    Procedure FormCreate(Sender: TObject);
  private
    fDataSetIndex: integer;
  public
    Procedure Init(aDataSetIndex: Integer);
    Procedure LCLToDataSet(aDataSetIndex: Integer);
  End;

Var
  Form5: TForm5;

Implementation

{$R *.lfm}

Uses udirsync, Unit12;

{ TForm5 }

Procedure TForm5.FormCreate(Sender: TObject);
Begin
  caption := 'File detail';
  Constraints.MinHeight := Height;
  Constraints.MinWidth := Width;
End;

Procedure TForm5.Button3Click(Sender: TObject);
Begin
  form12.Init(fDataSetIndex);
  form12.ShowModal;
  edit1.text := DataBase[fDataSetIndex].Categories.Join(', ');
End;

Procedure TForm5.Init(aDataSetIndex: Integer);
Begin
  fDataSetIndex := aDataSetIndex;
  label2.caption := DataBase[aDataSetIndex].Filename;
  label2.Hint := DataBase[aDataSetIndex].Root + DataBase[aDataSetIndex].Filename; // Lange Namen passen nicht immer ins Fenster
  label4.caption := RootFolderToRootLabel(DataBase[aDataSetIndex].Root);
  If Not DirectoryExists(DataBase[aDataSetIndex].Root) Then label4.caption := label4.caption + ' (offline)';
  label6.caption := FileSizeToString(DataBase[aDataSetIndex].Size);
  // Tatsächliche Einträge in der Datenbank
  label7.caption := 'Ratings: ' + DataBase[aDataSetIndex].Rating.Join(', '); // ";" Liste von Freitexten
  label7.Visible := assigned(DataBase[aDataSetIndex].Rating); // Bisher kann man sie noch nicht eingeben
  edit1.text := DataBase[aDataSetIndex].Categories.Join(', ');
  memo1.Text := DataBase[aDataSetIndex].Comment; // Freitext, den der User beliebig setzen kann
  // 0 = Deaktiviert, <> Zeitpunkt in der Zukunft, ab dem "Comment" gezeigt wird wenn nach Wiedervorlagen gefragt wird
  If DataBase[aDataSetIndex].Scedule = 0 Then Begin
    DateEdit1.Clear;
  End
  Else Begin
    DateEdit1.Date := DataBase[aDataSetIndex].Scedule;
  End;
  label12.caption := FormatDateTime('HH:MM:SS, DD.MM.YYYY', DataBase[aDataSetIndex].Added);
End;

Procedure TForm5.LCLToDataSet(aDataSetIndex: Integer);
Var
  d: TDateTime;
Begin
  d := DateEdit1.Date;
  If d = NullDate Then d := 0;
  If trunc(DataBase[aDataSetIndex].Scedule) <> trunc(d) Then Begin
    DataBase[aDataSetIndex].Scedule := d;
    DBChanged := true;
  End;
  If DataBase[aDataSetIndex].Comment <> Memo1.Text Then Begin
    DataBase[aDataSetIndex].Comment := Memo1.Text;
    DBChanged := true;
  End;
End;

End.

