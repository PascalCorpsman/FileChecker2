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
Unit Unit9;

{$MODE ObjFPC}{$H+}

Interface

Uses
  Classes, SysUtils, Forms, Controls, Graphics, Dialogs, Buttons, StdCtrls;

Type

  { TForm9 }

  TForm9 = Class(TForm)
    Button1: TButton;
    GroupBox1: TGroupBox;
    GroupBox2: TGroupBox;
    Label1: TLabel;
    OpenDialog1: TOpenDialog;
    SaveDialog1: TSaveDialog;
    SpeedButton4: TSpeedButton;
    SpeedButton5: TSpeedButton;
    SpeedButton6: TSpeedButton;
    SpeedButton7: TSpeedButton;
    Procedure FormCreate(Sender: TObject);
    Procedure FormShow(Sender: TObject);
    Procedure SpeedButton4Click(Sender: TObject);
    Procedure SpeedButton5Click(Sender: TObject);
    Procedure SpeedButton6Click(Sender: TObject);
    Procedure SpeedButton7Click(Sender: TObject);
  private
    Function ServerLogin: Boolean;
    Procedure CompareWithDatabase(Const aName: String; Const aDatabase: TStringList);
  public

  End;

Var
  Form9: TForm9;

Implementation

{$R *.lfm}

Uses LCLType, usslconnector, udirsync, ufilechecker, unit3;

{ TForm9 }

Procedure TForm9.FormCreate(Sender: TObject);
Begin
  caption := 'Server sync';
End;

Procedure TForm9.FormShow(Sender: TObject);
Var
  s: String;
Begin
  s := IniFile.ReadString('Server', 'Username', '');
  If s = '' Then Begin
    label1.caption := 'No username defined, please edit the settings first.';
  End
  Else Begin
    label1.caption := s + ' @ ' + IniFile.ReadString('Server', 'URL', 'https://127.0.0.1') + ':' + IniFile.ReadString('Server', 'Port', '8443');
  End;
  SpeedButton4.Enabled := s <> '';
  SpeedButton5.Enabled := s <> '';
End;

Function TForm9.ServerLogin: Boolean;
Begin
  // Ist der Server nicht erreichbar dauert das ein paar Sekunden
  Screen.Cursor := crHourGlass;
  Application.ProcessMessages;
  Try
    result := Login(
      IniFile.ReadString('Server', 'URL', 'https://127.0.0.1'),
      IniFile.ReadString('Server', 'Port', '8443'),
      ClientID,
      IniFile.ReadString('Server', 'Username', ''),
      IniFile.ReadString('Server', 'Password', '')
      );
  Finally
    Screen.Cursor := crDefault;
  End;
  If Not result Then Begin
    showmessage('Error, unable to log in, abort.');
    Logout;
  End;
End;

(*
 * Zeigt die Unterschiede zwischen der eigenen und aDatabase, der User entscheidet dann ob er sie übernimmt.
 *)

Procedure TForm9.CompareWithDatabase(Const aName: String;
  Const aDatabase: TStringList);
Var
  LoadedDataBase: TDataSets;
  LoadedDataBaseFiles: TFileList;
  i, j, cnt: Integer;
Begin
  LoadedDataBase := Nil;
  setlength(LoadedDataBase, aDatabase.Count);
  cnt := 0;
  For i := 0 To aDatabase.Count - 1 Do Begin
    LoadedDataBase[cnt] := StringToDataSet(aDatabase[i]);
    If trim(LoadedDataBase[cnt].Root) = '' Then Continue; // Beschädigter Datensatz
    LoadedDataBase[cnt].Filename := FixPathDelims(LoadedDataBase[cnt].Filename);
    // Root Folder die es hier nicht gibt (z.B. anderer Rechner), landen in der ersten Root
    If GetRootIndexOf(LoadedDataBase[cnt].Root) = -1 Then LoadedDataBase[cnt].Root := RootFolders[0].RootFolder;
    inc(cnt);
  End;
  setlength(LoadedDataBase, cnt);
  If cnt = 0 Then Begin
    showmessage('Error, "' + aName + '" does not contain any files.');
    exit;
  End;
  If Not assigned(DataBase) Then Begin
    // Es gibt noch nichts zu vergleichen -> alles inclusive der Kommentare und Kategorien übernehmen
    If Application.MessageBox(pchar(format('The local database is empty, take over all %d files of "%s" ?', [cnt, aName])), 'Question', MB_ICONQUESTION Or MB_YESNO) <> ID_YES Then exit;
    DataBase := LoadedDataBase;
    SortFileList(DataBase);
    For i := 0 To high(DataBase) Do Begin
      RefreshDynamicContent(i);
      For j := 0 To high(DataBase[i].Categories) Do Begin
        If Categories.IndexOf(DataBase[i].Categories[j]) = -1 Then Categories.Add(DataBase[i].Categories[j]);
      End;
    End;
    Categories.Sort;
    DBChanged := true;
    ModalResult := mrOK;
    exit;
  End;
  LoadedDataBaseFiles := Nil;
  setlength(LoadedDataBaseFiles, cnt);
  For i := 0 To cnt - 1 Do Begin
    LoadedDataBaseFiles[i].FileName := LoadedDataBase[i].Root + LoadedDataBase[i].Filename;
    LoadedDataBaseFiles[i].FileSize := LoadedDataBase[i].Size;
    LoadedDataBaseFiles[i].Root := LoadedDataBase[i].Root;
  End;
  form3.GenerateResultsWith(aName, DataBaseFilesAsTFileList(Nil), LoadedDataBaseFiles);
  form3.ShowModal;
  ModalResult := mrOK;
End;

Procedure TForm9.SpeedButton4Click(Sender: TObject);
Var
  m: TMemoryStream;
  fn: String;
Begin
  // Upload
  StoreDataBase; // Sicherstellen, dass die Datenbank auch gespeichert ist.
  fn := IncludeTrailingPathDelimiter(GetAppConfigDir(false)) + 'database.db';
  If (Not assigned(DataBase)) Or (Not FileExists(fn)) Then Begin
    showmessage('Error, the database is empty, nothing to upload.');
    exit;
  End;
  If Not ServerLogin Then exit;
  m := TMemoryStream.Create;
  m.LoadFromFile(fn);
  m.Position := 0;
  If SendDB(m) Then Begin
    showmessage('Successfully uploaded database.');
  End
  Else Begin
    showmessage('Failed to upload database.');
  End;
  m.free;
  Logout;
End;

Procedure TForm9.SpeedButton5Click(Sender: TObject);
Var
  m: TMemoryStream;
  sl: TStringList;
  SelectedDataBase: String;
Begin
  // Download
  If Not assigned(RootFolders) Then Begin
    showmessage('Error, you have to have at least one root folder defined.');
    exit;
  End;
  If PendingJobs <> Nil Then Begin
    If ID_NO = application.MessageBox('Downloading and syncing will create false positives if there are unfinished jobs, press no if you want to abort.', 'Warning', MB_YESNO Or MB_ICONWARNING) Then Begin
      exit;
    End;
  End;
  StoreDataBase;
  If Not ServerLogin Then exit;
  m := RequestaDBAndDownloadIt(SelectedDataBase);
  Logout;
  If Not assigned(m) Then Begin
    If SelectedDataBase <> '' Then showmessage('Error, unable to download database.');
    exit;
  End;
  sl := TStringList.Create;
  sl.LoadFromStream(m);
  m.free;
  CompareWithDatabase(SelectedDataBase, sl);
  sl.free;
End;

Procedure TForm9.SpeedButton6Click(Sender: TObject);
Begin
  // Export Database as .compressed file
  If SaveDialog1.Execute Then Begin
    If SaveCompressedDatabaseAs(SaveDialog1.FileName) Then Begin
      showmessage('Done.');
    End
    Else Begin
      showmessage('Error, unable to export.');
    End;
  End;
End;

Procedure TForm9.SpeedButton7Click(Sender: TObject);
Var
  sl: TStringList;
Begin
  // Import Compressed Database
  If Not assigned(RootFolders) Then Begin
    showmessage('Error, you have to have at least one root folder defined.');
    exit;
  End;
  If OpenDialog1.Execute Then Begin
    sl := CompressedDatabaseToStringlist(OpenDialog1.FileName);
    If Not assigned(sl) Then Begin
      showmessage('Error, during uncompressing.');
      exit;
    End;
    CompareWithDatabase(ExtractFileName(OpenDialog1.FileName), sl);
    sl.free;
  End;
End;

End.

