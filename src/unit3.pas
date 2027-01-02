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
Unit Unit3;

{$MODE ObjFPC}{$H+}

Interface

Uses
  Classes, SysUtils, Forms, Controls, Graphics, Dialogs, CheckLst, StdCtrls,
  Buttons, udirsync, ufilechecker;

Type

  { TForm3 }

  TForm3 = Class(TForm)
    Button1: TButton;
    Button2: TButton;
    Button4: TButton;
    Button5: TButton;
    CheckListBox1: TCheckListBox;
    Label1: TLabel;
    SaveDialog1: TSaveDialog;
    SpeedButton1: TSpeedButton;
    Procedure Button1Click(Sender: TObject);
    Procedure Button2Click(Sender: TObject);
    Procedure Button5Click(Sender: TObject);
    Procedure FormCloseQuery(Sender: TObject; Var CanClose: Boolean);
    Procedure FormCreate(Sender: TObject);
    Procedure FormResize(Sender: TObject);
    Procedure SpeedButton1Click(Sender: TObject);
  private
    MergedBuffers: TFileList;
    DataBaseFiles: TFileList;
    CopyList, Dellist: TFileList;
    RenameList: TRenameList;
    info: TReportInfos;
    fScanning, fAbort: Boolean;
    Procedure ClearResults();
    Procedure EnableControls();
    Function ScanRootFolder(Const aRoot: TRootFolder; Const Progress: String): TFileList;
    Procedure GenerateResults();
    Procedure CleanFromRoots(Var alist: TFileList); overload;
    Procedure CleanFromRoots(Var alist: TRenameList); overload;
  public
    Procedure Init;
    Procedure GenerateResultsWith(RemoteDatabaseName: String; Const aDataBaseFiles, aMergedBuffers: TFileList);
  End;

Var
  Form3: TForm3;

Implementation

{$R *.lfm}

Uses LCLType, unit8;

Type

  (*
   * Das Scannen großer (Netzwerk) Laufwerke dauert Minuten, in der Zeit soll der Dialog bedienbar bleiben.
   *)

  { TScanThread }

  TScanThread = Class(TThread)
  private
    fRoot: TRootFolder;
  protected
    Procedure Execute; override;
  public
    Buffer: TFileList;
    Constructor Create(Const aRoot: TRootFolder);
  End;

{ TScanThread }

Constructor TScanThread.Create(Const aRoot: TRootFolder);
Begin
  Buffer := Nil;
  fRoot := aRoot;
  FreeOnTerminate := false;
  Inherited Create(false);
End;

Procedure TScanThread.Execute;
Begin
  ScanDirToBuffer(fRoot.RootFolder, fRoot.Excludes, Buffer);
End;

{ TForm3 }

Procedure TForm3.FormCreate(Sender: TObject);
Begin
  caption := 'Scan root folders';
  label1.caption := '';
  Constraints.MinWidth := Width;
  Constraints.MinHeight := Height;
End;

Procedure TForm3.FormResize(Sender: TObject);
Begin
  If Button1.Visible Then Begin
    label1.top := Button1.Top + Button1.Height + 8;
  End
  Else Begin
    label1.top := CheckListBox1.Top;
  End;
End;

Procedure TForm3.SpeedButton1Click(Sender: TObject);
  Procedure Add(a, b: String);
  Var
    index: integer;
  Begin
    index := form8.StringGrid1.RowCount;
    form8.StringGrid1.RowCount := index + 1;
    form8.StringGrid1.Cells[0, index] := a;
    form8.StringGrid1.Cells[1, index] := b;
  End;
Var
  i: Integer;
Begin
  // Explore List (Achtung sollte gleich sein wie: CreateReportFile2
  form8.StringGrid1.BeginUpdate;
  form8.StringGrid1.RowCount := 0;
  If length(RenameList) <> 0 Then Begin
    add('Renamelist', info.RenameInfo);
    add('From', 'To');
    For i := 0 To high(RenameList) Do Begin
      add(
        RenameList[i].SourceRoot + RenameList[i].SourceFile,
        RenameList[i].DestRoot + RenameList[i].DestFile
        );
    End;
  End;
  If length(CopyList) <> 0 Then Begin
    add('Added', info.CopyInfo);
    For i := 0 To high(CopyList) Do Begin
      add(CopyList[i].Root + CopyList[i].FileName, '');
    End;
  End;
  If length(DelList) <> 0 Then Begin
    add('Deleted', Info.DelInfo);
    For i := 0 To high(DelList) Do Begin
      add(DelList[i].Root + DelList[i].FileName, '');
    End;
  End;
  form8.StringGrid1.AutoSizeColumns;
  form8.StringGrid1.EndUpdate();
  form8.ShowModal;
End;

Procedure TForm3.Button1Click(Sender: TObject);
Var
  Buffer: TFileList;

  // Übernimmt Buffer nach MergedBuffer und initialisiert die Root mit ;)
  Procedure MergeBuffers(Const aRoot: String);
  Var
    aLen, i: Integer;
  Begin
    aLen := length(MergedBuffers);
    setlength(MergedBuffers, aLen + length(buffer));
    For i := 0 To high(buffer) Do Begin
      MergedBuffers[i + aLen] := buffer[i];
      MergedBuffers[i + aLen].FileName := aRoot + buffer[i].FileName;
      MergedBuffers[i + aLen].Root := aRoot;
    End;
  End;


Var
  cnt, index, i: Integer;
  Roots: TStringArray;
Begin
  If fScanning Then Begin
    // Während des Scans ist der Button der "Cancel" Button
    fAbort := true;
    exit;
  End;
  ClearResults();
  MergedBuffers := Nil;
  Roots := Nil;
  // Die Datenbank kennt schon das Ergebnis der offenen Jobs, auf der Platte ist aber noch der alte Stand
  cnt := 0;
  For i := 0 To high(PendingJobs) Do Begin
    For index := 0 To CheckListBox1.Items.count - 1 Do Begin
      If CheckListBox1.Checked[index] And ((PendingJobs[i].TargetRoot = RootFolders[index].RootFolder) Or
        (PendingJobs[i].SourceRoot = RootFolders[index].RootFolder)) Then Begin
        inc(cnt);
        break;
      End;
    End;
  End;
  If cnt <> 0 Then Begin
    If Application.MessageBox(pchar(format('There are %d pending jobs for the selected root folders, their files will be shown as changed.' + LineEnding +
      'It is recommended to execute the jobs first. Scan anyway ?', [cnt])), 'Warning', MB_ICONWARNING Or MB_YESNO) <> ID_YES Then exit;
  End;

  // Scan
  cnt := 0;
  For i := 0 To CheckListBox1.Items.count - 1 Do Begin
    If CheckListBox1.Checked[i] Then inc(cnt);
  End;
  index := 0;
  fAbort := false;
  fScanning := true;
  EnableControls();
  Try
    For i := 0 To CheckListBox1.Items.count - 1 Do Begin
      If CheckListBox1.Checked[i] Then Begin
        inc(index);
        Buffer := ScanRootFolder(RootFolders[i], format('Scan %d of %d: %s, %d files found so far', [index, cnt, RootFolders[i].RootLabel, length(MergedBuffers)]));
        If fAbort Then break;
        // Wurde der Datenträger während des Scans entfernt, fehlt ein Teil der Dateien -> diese würden alle als gelöscht gelten
        If Not DirectoryExists(RootFolders[i].RootFolder) Then Begin
          showmessage(format('Error, "%s" was disconnected during the scan, it will be ignored.', [RootFolders[i].RootLabel]));
          Continue;
        End;
        // Typisch für einen nicht eingehängten Datenträger, dessen Mountpoint es aber gibt
        If (Buffer = Nil) And (DataBaseFilesAsTFileList([RootFolders[i].RootLabel]) <> Nil) Then Begin
          If Application.MessageBox(pchar(format('No files found in "%s", but the database contains %d files of it.' + LineEnding +
            'Is the disk connected ?' + LineEnding + LineEnding +
            'Press yes to handle all these files as deleted, no to ignore this root folder.',
            [RootFolders[i].RootLabel, length(DataBaseFilesAsTFileList([RootFolders[i].RootLabel]))])),
            'Warning', MB_ICONWARNING Or MB_YESNO Or MB_DEFBUTTON2) <> ID_YES Then Continue;
        End;
        setlength(Roots, high(Roots) + 2);
        Roots[high(Roots)] := RootFolders[i].RootLabel;
        MergeBuffers(RootFolders[i].RootFolder);
      End;
    End;
  Finally
    fScanning := false;
    EnableControls();
  End;
  If fAbort Then Begin
    Label1.Caption := 'Scan canceled.';
    exit;
  End;
  If Roots = Nil Then Begin
    Label1.Caption := 'Nothing scanned.';
    exit;
  End;
  Label1.Caption := format('Found %d files..', [length(MergedBuffers)]);
  DataBaseFiles := DataBaseFilesAsTFileList(Roots);
  GenerateResults();
End;

(*
 * Bei fAbort ist das Ergebnis immer Nil, der Thread läuft dann noch bis zu seinem Ende weiter, das stört aber niemanden.
 *)

Function TForm3.ScanRootFolder(Const aRoot: TRootFolder; Const Progress: String): TFileList;
Var
  t: TScanThread;
  Start: QWord;
Begin
  result := Nil;
  Start := GetTickCount64;
  t := TScanThread.Create(aRoot);
  While (Not t.Finished) And (Not fAbort) Do Begin
    Label1.Caption := format('%s ... (%d s)', [Progress, (GetTickCount64 - Start) Div 1000]);
    Application.ProcessMessages;
    sleep(20);
  End;
  If fAbort Then Begin
    If t.Finished Then Begin
      t.free;
    End
    Else Begin
      t.FreeOnTerminate := true;
    End;
    exit;
  End;
  If assigned(t.FatalException) Then Begin
    showmessage('Error, during scan of "' + aRoot.RootLabel + '": ' + Exception(t.FatalException).Message);
    fAbort := true;
  End
  Else Begin
    result := t.Buffer;
  End;
  t.free;
End;

Procedure TForm3.ClearResults;
Begin
  RenameList := Nil;
  CopyList := Nil;
  Dellist := Nil;
  info.RenameInfo := '';
  info.CopyInfo := '';
  info.DelInfo := '';
  EnableControls();
End;

Procedure TForm3.EnableControls;
Var
  b: Boolean;
Begin
  b := (Not fScanning) And (assigned(RenameList) Or assigned(CopyList) Or assigned(Dellist));
  Button2.Enabled := b;
  Button5.Enabled := b;
  SpeedButton1.Enabled := b;
  Button4.Enabled := Not fScanning;
  CheckListBox1.Enabled := Not fScanning;
  If fScanning Then Begin
    Button1.Caption := 'Cancel';
  End
  Else Begin
    Button1.Caption := 'Scan';
  End;
End;

Procedure TForm3.FormCloseQuery(Sender: TObject; Var CanClose: Boolean);
Begin
  If fScanning Then Begin
    fAbort := true;
    CanClose := false;
  End;
End;

Procedure TForm3.Button2Click(Sender: TObject);

  Function ToDataSet(Const aFile: TFileEntry): TDataSet;
  Begin
    // Nur die Statischen Teile
    result.Filename := aFile.FileName;
    result.Size := aFile.FileSize;
    result.Root := afile.Root;
    result.Rating := Nil;
    result.Categories := Nil;
    result.Comment := '';
    result.Scedule := 0;
    result.Added := now;
    // Die dynamischen Teile werden immer via RefreshDynamicContent gesetzt !
    result.Rootlabel := '';
    result.lRootlabel := '';
    result.lFilename := '';
  End;

Var
  alen, i, index, j: Integer;
Begin
  // Die Dateien kommen so wie sie sind in die Datenbank
  // 1. Alle Löschungen
  For i := 0 To high(Dellist) Do Begin
    index := GetIndexOf(Dellist[i].Root, Dellist[i].FileName);
    If index = -1 Then Begin
      Raise exception.create('Error, should delete: "' + Dellist[i].FileName + '" but is not in database.');
    End;
    For j := index To high(DataBase) - 1 Do Begin
      DataBase[j] := DataBase[j + 1];
    End;
    setlength(DataBase, high(DataBase));
  End;
  // 2. Alles was Umbenannt wurde
  For i := 0 To high(RenameList) Do Begin
    index := GetIndexOf(RenameList[i].SourceRoot, RenameList[i].SourceFile);
    If index = -1 Then Begin
      index := GetIndexOf(RenameList[i].DestRoot, RenameList[i].SourceFile);
      If index = -1 Then Begin
        showmessage('Error, could not find: "' + RenameList[i].SourceFile + '" in database.');
      End;
    End;
    If index <> -1 Then Begin
      DataBase[Index].Filename := RenameList[i].DestFile;
      DataBase[Index].Root := RenameList[i].DestRoot;
      // Im Falle dass sich anstatt des Dateinamens die Dateigröße geändert hat, muss dies hier übernommen werden !
      DataBase[Index].Size := RenameList[i].FileSize;
      RefreshDynamicContent(index);
    End;
  End;
  // Alles was dazu gekommen ist..
  alen := length(DataBase);
  setlength(DataBase, alen + length(CopyList));
  For i := 0 To high(CopyList) Do Begin
    DataBase[i + alen] := ToDataSet(CopyList[i]);
    RefreshDynamicContent(i + alen);
  End;
  SortFileList(DataBase);
  DBChanged := true;
  Label1.Caption := format('Done, the database is up to date: %d files renamed, %d added, %d deleted.', [length(RenameList), length(CopyList), length(Dellist)]);
  // Die Listen sind nun abgearbeitet, ein 2. Klick würde sonst alles noch mal eintragen
  ClearResults();
End;

Procedure TForm3.Button5Click(Sender: TObject);
Begin
  // Export Lists
  If SaveDialog1.Execute Then Begin
    CreateReportFile2(SaveDialog1.FileName, RenameList, CopyList, DelList, Info);
  End;
End;

Procedure TForm3.Init;
Var
  i: Integer;
  online: Boolean;
  s: String;
Begin
  MergedBuffers := Nil;
  //  fDataSet := Nil;
  caption := 'Scan root folders';
  CheckListBox1.Visible := true;
  Button1.Visible := true;
  Button1.Default := true;
  FormResize(Nil);
  ClearResults();
  CheckListBox1.Clear;
  For i := 0 To high(RootFolders) Do Begin
    online := DirectoryExists(RootFolders[i].RootFolder);
    s := RootFolders[i].RootLabel + ': ' + RootFolders[i].RootFolder;
    If Not online Then s := s + ' (offline)';
    CheckListBox1.Items.Add(s);
    CheckListBox1.Checked[i] := online;
    CheckListBox1.ItemEnabled[i] := online;
  End;
  Label1.Caption := '';
End;

Procedure TForm3.GenerateResultsWith(RemoteDatabaseName: String;
  Const aDataBaseFiles, aMergedBuffers: TFileList);
Begin
  // Hier gibt es nichts zu scannen
  caption := 'Compare databases';
  CheckListBox1.Visible := false;
  Button1.Visible := false;
  Button1.Default := false;
  FormResize(Nil);
  Label1.Caption := 'Diff ' + RemoteDatabaseName + ' to actual database:';
  DataBaseFiles := aDataBaseFiles;
  MergedBuffers := aMergedBuffers;
  CleanFromRoots(DataBaseFiles);
  CleanFromRoots(MergedBuffers);
  GenerateResults();
End;

Procedure TForm3.GenerateResults;
Var
  Duplicates: String;
Begin
  RenameList := Nil;
  CopyList := Nil;
  Dellist := Nil;
  udirsync.SortFileList(MergedBuffers);
  udirsync.SortFileList(DataBaseFiles);
  Duplicates := GenerateJobLists('', '', MergedBuffers, DataBaseFiles, RenameList, CopyList, Dellist, false, true);
  // Die Roots müssen nun wieder "raus"
  CleanFromRoots(CopyList);
  CleanFromRoots(Dellist);
  CleanFromRoots(RenameList);
  info.CopyInfo := FileSizeToString(FileListToSize(CopyList));
  info.DelInfo := FileSizeToString(FileListToSize(DelList));
  info.RenameInfo := FileSizeToString(RenameFileListToSize(RenameList));
  Label1.Caption := Label1.Caption + format(
    LineEnding +
    '%d files of size %s need to be renamed' + LineEnding +
    '%d files of size %s need to be added' + LineEnding +
    '%d files of size %s need to be deleted' + LineEnding +
    '%d files are already in sync' + LineEnding
    , [
    length(RenameList), FileSizeToString(RenameFileListToSize(RenameList))
      , length(CopyList), FileSizeToString(FileListToSize(CopyList))
      , length(DelList), FileSizeToString(FileListToSize(DelList))
      , (length(MergedBuffers) - (length(CopyList) + length(RenameList)))
      ]);
  If (Duplicates <> '') And assigned(RenameList) Then Begin
    // Umbenannte Dateien werden nur an ihrer Größe erkannt
    Label1.Caption := Label1.Caption + 'Some files have the same size, please check the renamed files via "Explore lists".';
  End;
  EnableControls();
End;

Procedure TForm3.CleanFromRoots(Var alist: TFileList);
Var
  i: Integer;
Begin
  For i := 0 To high(alist) Do Begin
    If (alist[i].Root <> '') And (pos(alist[i].Root, alist[i].FileName) = 1) Then Begin
      delete(alist[i].FileName, 1, length(alist[i].Root));
    End;
  End;
End;

Procedure TForm3.CleanFromRoots(Var alist: TRenameList);
Var
  i: Integer;
Begin
  For i := 0 To high(alist) Do Begin
    If (alist[i].SourceRoot <> '') And (pos(alist[i].SourceRoot, alist[i].SourceFile) = 1) Then Begin
      delete(alist[i].SourceFile, 1, length(alist[i].SourceRoot));
    End;
    If (alist[i].DestRoot <> '') And (pos(alist[i].DestRoot, alist[i].DestFile) = 1) Then Begin
      delete(alist[i].DestFile, 1, length(alist[i].DestRoot));
    End;
  End;
End;

End.

