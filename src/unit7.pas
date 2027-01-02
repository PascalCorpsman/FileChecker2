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
Unit Unit7;

{$MODE ObjFPC}{$H+}

Interface

Uses
  Classes, SysUtils, Forms, Controls, Graphics, Dialogs, StdCtrls, ufilechecker, udirsync;

Type

  { TForm7 }

  TForm7 = Class(TForm)
    Button1: TButton;
    Button2: TButton;
    Edit1: TEdit;
    Edit2: TEdit;
    GroupBox1: TGroupBox;
    Label1: TLabel;
    Label2: TLabel;
    ScrollBox1: TScrollBox;
    Procedure FormCreate(Sender: TObject);
  private
    fJobs: Array Of TGroupBox;
    fJobCancelButtons: Array Of TButton;

    Procedure RefreshCaption;
    Procedure OnCancelButtonClick(Sender: TObject);
    Procedure AddJob(Const aJob: TJob);
  public
    Procedure Init;

  End;

Var
  Form7: TForm7;

Implementation

{$R *.lfm}

{ TForm7 }

Procedure TForm7.FormCreate(Sender: TObject);
Begin
  fJobs := Nil;
  caption := 'Job details';
  // GroupBox1 is only for designtime !
  GroupBox1.Free;
  GroupBox1 := Nil;
End;

Procedure TForm7.RefreshCaption;
Begin
  caption := format('Job details, %d pending jobs', [length(PendingJobs)]);
End;

Procedure TForm7.OnCancelButtonClick(Sender: TObject);
Var
  index, i, t: Integer;
  jb: TJob;
Begin
  index := TButton(sender).Tag;
  jb := PendingJobs[index];
  If Not RevertJob(jb) Then Begin
    showmessage('Error, was not able to revert job, can not delete it.' + LineEnding +
      'Is the root folder "' + jb.SourceRoot + '" available ?');
    exit;
  End;
  // den Pending Job Index Löschen und das Pending Job Array nachführen
  For i := index To high(PendingJobs) - 1 Do Begin
    PendingJobs[i] := PendingJobs[i + 1];
  End;
  setlength(PendingJobs, high(PendingJobs));
  // Die LCL des Jobs Löschen, der Button der uns gerade aufruft gehört dazu -> nicht direkt .free
  fJobs[index].Name := '';
  fJobs[index].Visible := false;
  Application.ReleaseComponent(fJobs[index]);
  // Alle Button Tags und die Groupboxen die danach kommen, nach führen
  t := Scale96ToForm(8);
  For i := 0 To index - 1 Do Begin
    t := t + fJobs[i].Height + Scale96ToForm(8);
  End;
  For i := index To high(fJobs) - 1 Do Begin
    fJobs[i] := fJobs[i + 1];
    fJobs[i].Top := t;
    t := t + fJobs[i].Height + Scale96ToForm(8);

    fJobCancelButtons[i] := fJobCancelButtons[i + 1];
    fJobCancelButtons[i].Tag := i;
  End;
  setlength(fJobCancelButtons, high(fJobCancelButtons));
  setlength(fJobs, high(fJobs));
  RefreshCaption;
End;

Procedure TForm7.AddJob(Const aJob: TJob);

  Function S(aValue: Integer): Integer;
  Begin
    result := Scale96ToForm(aValue);
  End;

Var
  t, index, i: Integer;
  g: TGroupBox;
  l: TLabel;
  e: TEdit;
  b: TButton;
  state: String;
Begin
  t := S(8);
  For i := 0 To high(fJobs) Do Begin
    t := t + fJobs[i].Height + S(8);
  End;

  setlength(fJobCancelButtons, high(fJobCancelButtons) + 2);
  setlength(fJobs, high(fJobs) + 2);
  index := high(fJobs);

  g := TGroupBox.Create(ScrollBox1);
  g.name := 'Job' + inttostr(index);
  g.Parent := ScrollBox1;
  g.left := S(8);
  g.top := t;
  g.Width := ScrollBox1.ClientWidth - S(16);
  g.Anchors := [akTop, akLeft, akRight];
  // Warum kann der Job gerade (nicht) ausgeführt werden ?
  state := 'ready to execute';
  If Not DirectoryExists(aJob.TargetRoot) Then state := 'destination is offline';
  If Not FileExists(aJob.RealSourceFile) Then state := 'source is offline';
  g.Caption := ' ' + JobDetailToString(aJob.Job) + ', ' + FileSizeToString(aJob.FileSize) + ', ' + state + ' ';
  Case aJob.Job Of
    jMove: Begin
        g.Height := S(137);
        l := TLabel.Create(g);
        l.name := 'SourceLabel';
        l.Parent := g;
        l.caption := 'Source:';
        l.Left := S(8);
        l.top := S(8);
        e := TEdit.Create(g);
        e.Name := 'SourceEdit';
        e.Parent := g;
        e.ReadOnly := true;
        e.text := aJob.RealSourceFile;
        e.Top := S(24);
        e.Left := S(8);
        e.Width := g.Width - S(109);
        e.Anchors := [akTop, akLeft, akRight];
        l := TLabel.create(g);
        l.name := 'DestLabel';
        l.parent := g;
        l.Left := S(8);
        l.top := S(64);
        l.Caption := 'Destination:';
        e := TEdit.Create(g);
        e.Name := 'DestEdit';
        e.Parent := g;
        e.ReadOnly := true;
        e.text := aJob.TargetRoot + ajob.TargetFilename;
        e.Top := S(80);
        e.Left := S(8);
        e.Width := g.Width - S(109);
        e.Anchors := [akTop, akLeft, akRight];
        b := TButton.Create(g);
        b.name := 'DelButton';
        b.Parent := g;
        b.left := g.Width - S(95);
        b.Top := S(24);
        b.Width := S(79);
        b.Height := S(79);
        b.Tag := index;
        b.Caption := 'Cancel job';
        b.Hint := 'The file stays at its source, if necessary it will be moved back from the job temp folder.';
        b.ShowHint := true;
        b.OnClick := @OnCancelButtonClick;
        b.Anchors := [akTop, akRight];
        fJobCancelButtons[high(fJobCancelButtons)] := b;
      End;
    //    jDelete: Begin
    //
    //      End;
  Else Begin
      showmessage('Error, preview for ' + JobDetailToString(aJob.Job) + ' not implemented yet.');
    End;
  End;
  fJobs[index] := g;
End;

Procedure TForm7.Init;
Var
  i: Integer;
Begin
  // Clear
  For i := 0 To high(fJobs) Do Begin
    fJobs[i].free;
  End;
  setlength(fJobCancelButtons, 0);
  setlength(fJobs, 0);
  For i := 0 To high(PendingJobs) Do Begin
    AddJob(PendingJobs[i]);
  End;
  RefreshCaption;
End;

End.

