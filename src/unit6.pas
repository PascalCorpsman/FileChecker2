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
Unit Unit6;

{$MODE ObjFPC}{$H+}

Interface

Uses
  Classes, SysUtils, Forms, Controls, Graphics, Dialogs, StdCtrls, ComCtrls,
  Buttons, Grids, lNetComponents, ufilechecker;

Type

  { TForm6 }

  TForm6 = Class(TForm)
    Button1: TButton;
    Button2: TButton;
    Button3: TButton;
    Label1: TLabel;
    Label2: TLabel;
    Label3: TLabel;
    Label4: TLabel;
    Label5: TLabel;
    ProgressBar1: TProgressBar;
    SpeedButton3: TSpeedButton;
    StringGrid1: TStringGrid;
    Procedure Button1Click(Sender: TObject);
    Procedure Button2Click(Sender: TObject);
    Procedure Button3Click(Sender: TObject);
    Procedure FormCloseQuery(Sender: TObject; Var CanClose: Boolean);
    Procedure FormCreate(Sender: TObject);
    Procedure SpeedButton3Click(Sender: TObject);
  private

    fAbort: Boolean;
    Procedure EnableControls(Running: Boolean);
    Procedure RefreshGrid();
    Procedure ExecuteJobs;
  public
    Procedure Init;

  End;

Var
  Form6: TForm6;

Implementation

{$R *.lfm}

Uses
  LCLType
  , ucopycomandercontroller
  , udirsync
  , unit7 // Job Detail Dialog
  ;

Const
  _Out = 0;
  _In = 1;

Var
  InOut: Array Of Array[0..1] Of int64;

(*
 * Wurde das Root Verzeichnis inzwischen aus den Settings gelöscht, dann gibt es auch keine Zeile dafür
 *)

Procedure AddToInOut(Const aRoot: String; aDir: Integer; aSize: Int64);
Var
  index: Integer;
Begin
  index := GetRootIndexOf(aRoot);
  If index <> -1 Then Begin
    InOut[index][aDir] := InOut[index][aDir] + aSize;
  End;
End;

{ TForm6 }

Procedure TForm6.FormCreate(Sender: TObject);
Begin
  caption := 'Jobs';
  Constraints.MinHeight := Height;
  Constraints.MinWidth := Width;
End;

Procedure TForm6.SpeedButton3Click(Sender: TObject);
Begin
  // Show Jobs
  form7.init;
  form7.ShowModal;
  init;
End;

Procedure TForm6.RefreshGrid();
Var
  i: Integer;
Begin
  For i := 0 To high(RootFolders) Do Begin
    StringGrid1.Cells[0, i + 1] := RootFolders[i].RootLabel;
    StringGrid1.Cells[1, i + 1] := FileSizeToString(InOut[i, _Out]);
    StringGrid1.Cells[2, i + 1] := FileSizeToString(InOut[i, _In]);
  End;
End;

Procedure TForm6.Button3Click(Sender: TObject);
Begin
  // Fragt ob es Jobs abbrechen soll und geht ggf raus
  If Button2.Enabled Then Begin
    Case Application.MessageBox('Jobs are running, abort ?', 'Question', MB_ICONQUESTION Or MB_YESNO) Of
      id_yes: Begin
          Button2Click(Nil);
          exit;
        End;
      id_no: Begin
          exit;
        End;
    End;
  End;
  close;
End;

Procedure TForm6.Button2Click(Sender: TObject);
Begin
  // Cancel, bricht Jobs ab und geht raus
  If Button2.Enabled Then Begin
    fAbort := true;
    showmessage('The current job will be finished, then it stops.');
    exit; // Der Dialog muss offen bleiben, so lange ExecuteJobs die PendingJobs bearbeitet
  End;
  Close;
End;

Procedure TForm6.FormCloseQuery(Sender: TObject; Var CanClose: Boolean);
Begin
  If Button2.Enabled Then Begin
    CanClose := false;
    fAbort := true;
  End;
End;

Procedure TForm6.EnableControls(Running: Boolean);
Begin
  button1.Enabled := (Not Running) And (label4.caption <> '0');
  Button2.Enabled := Running;
  SpeedButton3.Enabled := (Not Running) And assigned(PendingJobs); // Während der Ausführung dürfen keine Jobs gelöscht werden
End;

Procedure TForm6.Button1Click(Sender: TObject);
Begin
  EnableControls(true);
  Try
    ExecuteJobs;
  Finally
    EnableControls(false);
  End;
End;

Procedure TForm6.ExecuteJobs;
Var
  cnt, i, j: Integer;
  JobsDone: Array Of Boolean;
  CopyCommanderAvailable: Boolean;
  Errors: TStringList;
  ErrorText, s: String;
Begin
  If PendingJobs = Nil Then exit;
  // Execute Jobs
  fAbort := false;
  ProgressBar1.Max := strtoint(label4.caption);
  ProgressBar1.Position := 0;
  CopyCommanderAvailable := true;
  Errors := TStringList.Create;
  JobsDone := Nil;
  setlength(JobsDone, length(PendingJobs));
  FillChar(JobsDone[0], length(PendingJobs), false);
  For i := 0 To high(PendingJobs) Do Begin
    label5.caption := format('%d/%d: %s', [ProgressBar1.Position, ProgressBar1.Max, ExtractFileName(PendingJobs[i].TargetFilename)]);
    Application.ProcessMessages;
    If ExecuteJob(PendingJobs[i], ErrorText, CopyCommanderAvailable) Then Begin
      JobsDone[i] := true;
      ProgressBar1.Position := ProgressBar1.Position + 1;
      label5.caption := format('%d/%d', [ProgressBar1.Position, ProgressBar1.Max]);
      // !! ACHTUNG !!, die Umkehrfunktion zu dem hier ist implementiert in TForm6.Init
      Case PendingJobs[i].Job Of
        jMove: Begin
            AddToInOut(PendingJobs[i].SourceRoot, _Out, -PendingJobs[i].FileSize);
            AddToInOut(PendingJobs[i].TargetRoot, _In, -PendingJobs[i].FileSize);
          End;
      Else Begin
          Raise exception.create('Error: TForm6.Button1Click, missing handler for ' + JobDetailToString(PendingJobs[i].Job));
        End;
      End;
      RefreshGrid();
      Application.ProcessMessages;
    End
    Else Begin
      If ErrorText <> '' Then Errors.Add(ExtractFileName(PendingJobs[i].TargetFilename) + ': ' + ErrorText);
    End;
    If fAbort Then Begin
      break;
    End;
  End;
  // Löschen der Abgearbeiteten Jobs
  cnt := 0;
  For i := high(JobsDone) Downto 0 Do Begin
    If JobsDone[i] Then Begin
      inc(cnt);
      For j := i To high(PendingJobs) - 1 Do Begin
        PendingJobs[j] := PendingJobs[j + 1];
      End;
      SetLength(PendingJobs, high(PendingJobs));
    End;
  End;
  StopCopyCommander(CopyCommanderIP, CopyCommanderPort);
  If fAbort Then Begin
    s := format('Abort, was able to finish: %d Jobs', [cnt]);
  End
  Else Begin
    s := format('Done, was able to finish: %d Jobs', [cnt]);
  End;
  // Alle Fehler auf ein mal, nicht für jeden Job einen eigenen Dialog
  If Errors.Count <> 0 Then Begin
    s := s + LineEnding + LineEnding + format('%d Jobs failed and stay pending:', [Errors.Count]);
    For i := 0 To Errors.Count - 1 Do Begin
      If i = 10 Then Begin
        s := s + LineEnding + '...';
        break;
      End;
      s := s + LineEnding + Errors[i];
    End;
  End;
  Errors.free;
  showmessage(s);
  Init;
End;

Procedure TForm6.Init;

Var
  i: Integer;

Begin
  label2.caption := inttostr(length(PendingJobs));
  label4.caption := inttostr(PendingJobsDoable());
  label5.caption := '';
  If PendingJobs = Nil Then Begin
    label5.caption := 'There are no pending jobs.';
  End
  Else Begin
    If label4.caption = '0' Then label5.caption := 'No job doable now, root folders are offline.';
  End;
  EnableControls(false);
  ProgressBar1.Position := 0;
  InOut := Nil;
  setlength(InOut, Length(RootFolders));
  For i := 0 To high(InOut) Do Begin
    InOut[i][_Out] := 0;
    InOut[i][_In] := 0;
  End;
  For i := 0 To high(PendingJobs) Do Begin
    // !! ACHTUNG !!, die Umkehrfunktion zu dem hier ist implementiert in TForm6.Button1Click
    Case PendingJobs[i].Job Of
      jMove: Begin
          AddToInOut(PendingJobs[i].SourceRoot, _Out, PendingJobs[i].FileSize);
          AddToInOut(PendingJobs[i].TargetRoot, _In, PendingJobs[i].FileSize);
        End;
    Else Begin
        Raise exception.create('Error: TForm6.Init, missing handler for ' + JobDetailToString(PendingJobs[i].Job));
      End;
    End;
  End;
  StringGrid1.RowCount := length(RootFolders) + 1;
  RefreshGrid();
  StringGrid1.AutoSizeColumns;
End;

End.

