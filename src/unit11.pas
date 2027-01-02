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
Unit Unit11;

{$MODE ObjFPC}{$H+}

Interface

Uses
  Classes, SysUtils, Forms, Controls, Graphics, Dialogs, StdCtrls, ComCtrls;

Type

  { TForm11 }

  TForm11 = Class(TForm)
    Button1: TButton;
    GroupBox1: TGroupBox;
    Label1: TLabel;
    Label2: TLabel;
    Label3: TLabel;
    Label4: TLabel;
    ProgressBar1: TProgressBar;
    ScrollBox1: TScrollBox;
    Procedure FormCreate(Sender: TObject);
  private
    roots: Array Of TGroupBox;
    Function CreateLCLRoot(aIndex: integer; aLabel: String; aFree, aSize: Int64; aTop: integer): TGroupBox;
  public
    Procedure Init;
  End;

Var
  Form11: TForm11;

Implementation

{$R *.lfm}

Uses udirsync, ufilechecker;

{ TForm11 }

Procedure TForm11.FormCreate(Sender: TObject);
Begin
  caption := 'Root info';
  Constraints.MinWidth := Width;
  Constraints.MinHeight := Height;
  GroupBox1.free; // Nur für die entwicklung ;)
  roots := Nil;
End;

Function TForm11.CreateLCLRoot(aIndex: integer; aLabel: String; aFree,
  aSize: Int64; aTop: integer): TGroupBox;
Var
  L: TLabel;
  p: TProgressBar;
Begin
  result := TGroupBox.Create(ScrollBox1);
  result.name := 'gb' + inttostr(aIndex); // Nicht das Label, darin sind Zeichen erlaubt die in .name nicht erlaubt sind
  result.Parent := ScrollBox1;
  result.Left := Scale96ToForm(8);
  result.Top := aTop;
  result.Width := ScrollBox1.Width - Scale96ToForm(16);
{$IFDEF Windows}
  result.Height := Scale96ToForm(96);
{$ELSE}
  result.Height := Scale96ToForm(80);
{$ENDIF}
  result.Caption := '';
  result.Anchors := [akTop, akLeft, akRight];
  L := TLabel.Create(result);
  l.name := result.name + 'L1';
  l.Parent := result;
  l.top := Scale96ToForm(8);
  l.left := Scale96ToForm(8);
  l.Caption := aLabel;
  p := TProgressBar.Create(result);
  p.name := result.name + 'P1';
  p.Parent := result;
  p.left := Scale96ToForm(8);
  p.Top := Scale96ToForm(32);
  p.Width := Result.Width - Scale96ToForm(16);
  p.Anchors := [akTop, akLeft, akRight];
  p.Min := 0;
  p.Max := 100;
  If (aSize <> 0) And (aFree <> -1) Then Begin
    p.Position := (100 * (aSize - aFree)) Div (aSize);
  End
  Else
    p.position := 0;
  l := TLabel.Create(Result);
  l.Name := result.Name + 'L2';
  l.Parent := Result;
  l.top := Scale96ToForm(56);
  l.left := Scale96ToForm(8);
  If (aSize <> 0) And (aFree <> -1) Then Begin
    l.caption := 'Used: ' + FileSizeToString(aSize - aFree);
  End
  Else Begin
    l.caption := 'Unknown';
  End;
  l := TLabel.Create(Result);
  l.Name := result.Name + 'L3';
  l.Parent := Result;
  l.top := Scale96ToForm(8);
  l.left := result.Width - Scale96ToForm(150 + 8);
  l.AutoSize := false;
  l.Width := Scale96ToForm(150);
  l.Alignment := taRightJustify;
  l.Anchors := [akRight, akTop];
  If (aSize <> 0) Then Begin
    l.caption := 'Total: ' + FileSizeToString(aSize);
  End
  Else Begin
    l.caption := 'Unknown';
  End;
  l := TLabel.Create(Result);
  l.Name := result.Name + 'L4';
  l.Parent := Result;
  l.top := Scale96ToForm(56);
  l.left := result.Width - Scale96ToForm(150 + 8);
  l.AutoSize := false;
  l.Width := Scale96ToForm(150);
  l.Alignment := taRightJustify;
  l.Anchors := [akRight, akTop];
  If (aFree <> -1) Then Begin
    l.caption := 'Free: ' + FileSizeToString(aFree);
  End
  Else Begin
    l.caption := 'Unknown';
  End;
End;

Procedure TForm11.Init;
Var
  i, t: Integer;
  s: String;
Begin
  For i := 0 To high(roots) Do
    roots[i].free;
  setlength(roots, length(RootFolders));
  t := Scale96ToForm(8);
  For i := 0 To high(roots) Do Begin
    s := RootFolders[i].RootLabel;
    If Not DirectoryExists(RootFolders[i].RootFolder) Then s := s + ' (offline)'; // Es werden die zuletzt bekannten Werte angezeigt
    Roots[i] := CreateLCLRoot(
      i,
      s,
      RootFolders[i].DiskFree,
      RootFolders[i].DiskSize,
      t);
    t := t + Roots[i].Height + Scale96ToForm(8);
  End;
End;

End.

