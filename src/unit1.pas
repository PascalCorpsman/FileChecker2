(******************************************************************************)
(* FileChecker2                                                    26.12.2026 *)
(*                                                                            *)
(* Version     : 0.03                                                         *)
(*                                                                            *)
(* Author      : Uwe Schächterle (Corpsman)                                   *)
(*                                                                            *)
(* Support     : Filechecker2 is a tool to keep track of / move / work with   *)
(*               files stored at multiple locations (even if they are offline)*)
(*                                                                            *)
(* Description : <Module_description>                                         *)
(*                                                                            *)
(* License     : See the file license.md, located under:                      *)
(*  https://github.com/PascalCorpsman/Software_Licenses/blob/main/license.md  *)
(*  for details about the license.                                            *)
(*                                                                            *)
(*               It is not allowed to change or remove this text from any     *)
(*               source file of the project.                                  *)
(*                                                                            *)
(* Warranty    : There is no warranty, neither in correctness of the          *)
(*               implementation, nor anything other that could happen         *)
(*               or go wrong, use at your own risk.                           *)
(*                                                                            *)
(* Known Issues: - Dateien Pfade umbenennen, welche noch in Pending Jobs sind *)
(*                 werden nicht aktualisiert -> Die Jobs werden ungültig      *)
(*                                                                            *)
(* History     : 0.01 - Initial version                                       *)
(*               0.02 - FIX AV when labels contain spaces                     *)
(*               0.03 - FIX: files got lost / overwritten when moving         *)
(*                      FIX: move dialog moved the wrong files                *)
(*                      FIX: comments, categories, search with umlauts        *)
(*                      FIX: jobs for offline root folders                    *)
(*                      ADD: change existing root folders                     *)
(*                      ADD: scan with progress and cancel                    *)
(*                      ADD: import compressed database                       *)
(*                      ADD: improve usability of all dialogs                 *)
(*                      ADD: guide through the first start                    *)
(*                      ADD: show the search results in columns               *)
(*                                                                            *)
(******************************************************************************)
(*  Silk icon set 1.3 used                                                    *)
(*  ----------------------                                                    *)
(*  Mark James                                                                *)
(*   https://peacocksoftware.com/silk                                         *)
(******************************************************************************)
(*  This work is licensed under a                                             *)
(*  Creative Commons Attribution 2.5 License.                                 *)
(*  [ http://creativecommons.org/licenses/by/2.5/ ]                           *)
(******************************************************************************)
Unit Unit1;

{$MODE objfpc}{$H+}

Interface

Uses
  Classes, SysUtils, Forms, Controls, Graphics, Dialogs, Buttons, StdCtrls,
  ComCtrls, Menus, ExtCtrls, lNetComponents, IniFiles
  , udirsync
  , ufilechecker
  ;

Type

  TResultColumns = Array[0..3] Of String; // Siehe Column*

  { TForm1 }

  TForm1 = Class(TForm)
    Button1: TButton;
    ComboBox1: TComboBox;
    ImageList1: TImageList;
    Label1: TLabel;
    Label2: TLabel;
    ListBox1: TListBox;
    LTCPComponent1: TLTCPComponent;
    MenuItem1: TMenuItem;
    MenuItem2: TMenuItem;
    MenuItem3: TMenuItem;
    MenuItem4: TMenuItem;
    MenuItem5: TMenuItem;
    MenuItem6: TMenuItem;
    Panel1: TPanel;
    PopupMenu1: TPopupMenu;
    Separator1: TMenuItem;
    Separator2: TMenuItem;
    SpeedButton2: TSpeedButton;
    SpeedButton3: TSpeedButton;
    SpeedButton4: TSpeedButton;
    SpeedButton5: TSpeedButton;
    StatusBar1: TStatusBar;
    Timer1: TTimer;
    Procedure ComboBox1Change(Sender: TObject);
    Procedure ComboBox1KeyDown(Sender: TObject; Var Key: Word;
      Shift: TShiftState);
    Procedure FormCloseQuery(Sender: TObject; Var CanClose: Boolean);
    Procedure FormCreate(Sender: TObject);
    Procedure FormKeyDown(Sender: TObject; Var Key: Word; Shift: TShiftState);
    Procedure FormShow(Sender: TObject);
    Procedure ListBox1ContextPopup(Sender: TObject; MousePos: TPoint;
      Var Handled: Boolean);
    Procedure ListBox1DblClick(Sender: TObject);
    Procedure ListBox1DrawItem(Control: TWinControl; Index: Integer;
      ARect: TRect; State: TOwnerDrawState);
    Procedure ListBox1KeyDown(Sender: TObject; Var Key: Word; Shift: TShiftState
      );
    Procedure ListBox1Resize(Sender: TObject);
    Procedure ListBox1ShowHint(Sender: TObject; HintInfo: PHintInfo);
    Procedure MenuItem1Click(Sender: TObject);
    Procedure MenuItem2Click(Sender: TObject);
    Procedure MenuItem3Click(Sender: TObject);
    Procedure MenuItem4Click(Sender: TObject);
    Procedure MenuItem5Click(Sender: TObject);
    Procedure PopupMenu1Popup(Sender: TObject);
    Procedure SpeedButton2Click(Sender: TObject);
    Procedure SpeedButton3Click(Sender: TObject);
    Procedure SpeedButton4Click(Sender: TObject);
    Procedure SpeedButton5Click(Sender: TObject);
    Procedure StatusBar1Click(Sender: TObject);
    Procedure StatusBar1DrawPanel(StatusBar: TStatusBar; Panel: TStatusPanel;
      Const Rect: TRect);
    Procedure StatusBar1Hint(Sender: TObject);
    Procedure Timer1Timer(Sender: TObject);
  private
    fPanelRects: Array[0..5] Of TRect; // Je PanelIndex*, die tatsächlich gezeichneten Bereiche der Panels
    ResultsAsFolders: Boolean;
    FormShowOnce: Boolean;
    ReportPendingJobsDoable: Boolean;
    Procedure LoadQueryHistory;
    Procedure StoreQueryHistory;

    Procedure LoadWindowSize;
    Procedure StoreWindowSize;

    Procedure StoreChanges;
    Function AskUser(aText: String; aFlags: Longint): Boolean;
    Procedure ShowInfo(aText: String);
    Procedure ShowNextStep;
    Function GetResultColumns(aIndex: Integer; Out aColumns: TResultColumns): Boolean;
    Function GetResultColumnRect(aColumn: Integer; Const aRect: TRect): TRect;
    Function ShortenText(aText: String; aWidth: Integer): String;
    Procedure QueryPendingJobs;
    Function CursorToPanelIndex: integer;
  public

    Function SelectionToIndexes(): TIntegers; // Gibt eine Liste der Indexe der Dateien in der Datenbank aus, welche Aktuell angewählt sind

    Procedure UpdateSelectedState;
    Procedure UpdatePendingJobs;
    Procedure UpdateConnectedRoots;
  End;

Var
  Form1: TForm1;

Implementation

{$R *.lfm}

Uses LCLType, math, lclintf, LazUTF8
  , unit2 // Settings
  , unit3 // Scan RootFolder Dialog
  , unit4 // Move Files Dialog
  , unit5 // Detail Info Dialog
  , unit6 // Job Execute Dialog
  // , unit7 // Show pending Jobs Details
  // , unit8 // Detail Scan Rootfolder Dialog
  , unit9 // Sync with server
  , unit11 // Root Info dialog
  , unit12 // category editor
  , ucopycomandercontroller
  ;

Const
  // see TForm1.StatusBar1Hint for more details ;)
  PanelIndexDataSetInfo = 0;
  PanelIndexSumFileSize = 1;
  PanelIndexPendingJobInfo = 2;
  PanelIndexRootsInfo = 3;
  PanelIndexSearchResultInfo = 4;
  PanelIndexOpenTmpFolder = 5;

  // Die Spalten der Suchergebnisse
  ColumnName = 0;
  ColumnFolder = 1;
  ColumnRoot = 2;
  ColumnSize = 3;

  ImageIndexOptions = 0;
  ImageIndexSearch = 1;
  ImageIndexExploreTo = 2;
  ImageIndexSkript = 3;
  ImageIndexConnections = 4;
  ImageIndexServerSync = 5;
  ImageIndexDoSkripts = 6;
  ImageIndexFolderSearch = 7;
  ImageIndexMove = 8;
  ImageIndexRefres = 9;
  ImageIndexFolderAdd = 10;
  ImageIndexFolderSub = 11;
  ImageIndexStop = 12;
  ImageIndexRainbow = 13;
  ImageIndexFiles = 14;
  ImageIndexFolder = 15;
  ImageIndexServerUpload = 16;
  ImageIndexServerDownload = 17;
  ImageIndexFileSum = 18;

  { TForm1 }

Procedure TForm1.FormCreate(Sender: TObject);
Var
  i: Integer;
  aDir: String;
Begin
  aDir := ExtractFileDir(ParamStr(0));
  SetCurrentDir(aDir);
  Caption := 'Filechecker 2 ver. 0.03, by Corpsman, www.Corpsman.de';
  ResultsAsFolders := false;
  Categories := TStringList.Create;
  IniFile := TIniFile.Create(GetAppConfigFile(false, true));
  Inifile.CacheUpdates := true;
  Constraints.MinWidth := Width;
  Constraints.MinHeight := Height;
  ComboBox1.text := '';
  ListBox1.ItemHeight := ListBox1.Canvas.TextHeight('Äg') + Scale96ToForm(3);
  ReportPendingJobsDoable := true;

  // Do this via code, this is more save against changings of the consts ;)
  StatusBar1.Panels[PanelIndexDataSetInfo].Width := 200;
  StatusBar1.Panels[PanelIndexSumFileSize].Width := 100;
  StatusBar1.Panels[PanelIndexPendingJobInfo].Width := 150;
  StatusBar1.Panels[PanelIndexRootsInfo].Width := 150;
  StatusBar1.Panels[PanelIndexSearchResultInfo].Width := 32;
  StatusBar1.Panels[PanelIndexOpenTmpFolder].Width := 32;
  For i := 0 To StatusBar1.Panels.Count - 1 Do
    StatusBar1.Panels[i].Style := psOwnerDraw;

  LoadSettings;
  LoadWindowSize;
  LoadQueryHistory;
  LoadPendingJobs;
  LoadCategories;

  LoadDataBase;
  ComboBox1Change(Nil); // Zeigt an, was als nächstes zu tun ist
  UpdatePendingJobs;
  UpdateConnectedRoots;
  CopyCommanderController_Init(LTCPComponent1);
  FormShowOnce := true;
  //  - Testen: umbenennen einer Datei die Offline ist und dann den Job Durchführen
End;

Procedure TForm1.FormShow(Sender: TObject);
Begin
  If FormShowOnce Then Begin
    FormShowOnce := false;
    ComboBox1.SetFocus;
    If Button1.IsVisible Then Button1.SetFocus; // Es gibt noch nichts zum Suchen
    QueryPendingJobs;
  End;
End;

Procedure TForm1.ListBox1DblClick(Sender: TObject);
Begin
  // Detail Infos zum Datensatz aufrufen
  If ListBox1.ItemIndex = -1 Then exit;
  If ListBox1.items[ListBox1.ItemIndex] = SearchInfo Then exit;
  If Selected[ListBox1.ItemIndex] < 0 Then exit; // Verzeichnisse haben keine Datensätze
  form5.Init(Selected[ListBox1.ItemIndex]);
  If form5.ShowModal = mrOK Then Begin
    form5.LCLToDataSet(Selected[ListBox1.ItemIndex]);
  End;
  StoreChanges;
End;

Procedure TForm1.ListBox1DrawItem(Control: TWinControl; Index: Integer;
  ARect: TRect; State: TOwnerDrawState);
Var
  Columns: TResultColumns;
  i: Integer;
  r: TRect;
  ts: TTextStyle;
Begin
  ListBox1.Canvas.FillRect(ARect);
  If (Index < 0) Or (Index >= ListBox1.Items.Count) Then exit;
  ts := ListBox1.Canvas.TextStyle;
  ts.Layout := tlCenter;
  ts.SingleLine := true;
  If Not GetResultColumns(Index, Columns) Then Begin
    ListBox1.Canvas.TextRect(ARect, ARect.Left + Scale96ToForm(4), ARect.Top, ListBox1.Items[Index], ts);
    exit;
  End;
  For i := 0 To high(Columns) Do Begin
    r := GetResultColumnRect(i, ARect);
    If (i = ColumnName) And (Columns[ColumnFolder] = '') Then Begin
      r.Right := GetResultColumnRect(ColumnFolder, ARect).Right; // Dann ist mehr Platz für den Namen
    End;
    If i = ColumnSize Then ts.Alignment := taRightJustify;
    If (i = ColumnFolder) And (Not (odSelected In State)) Then Begin
      ListBox1.Canvas.Font.Color := clGrayText;
    End;
    ListBox1.Canvas.TextRect(r, r.Left, r.Top, ShortenText(Columns[i], r.Width), ts);
    If (i = ColumnFolder) And (Not (odSelected In State)) Then Begin
      ListBox1.Canvas.Font.Color := clWindowText;
    End;
  End;
End;

Procedure TForm1.ListBox1Resize(Sender: TObject);
Begin
  ListBox1.Invalidate; // Die Spalten verschieben sich
End;

Procedure TForm1.ListBox1ShowHint(Sender: TObject; HintInfo: PHintInfo);
Var
  i: Integer;
Begin
  // Den gesamten Pfad anzeigen, in der Liste kann er abgeschnitten sein
  i := ListBox1.ItemAtPos(HintInfo^.CursorPos, true);
  If i = -1 Then exit;
  HintInfo^.HintStr := ListBox1.Items[i];
  HintInfo^.CursorRect := ListBox1.ItemRect(i);
End;

Procedure TForm1.ListBox1KeyDown(Sender: TObject; Var Key: Word;
  Shift: TShiftState);
Var
  OldSelectedStart, OldSelectedEnd, i, PageRows: integer;
Begin
  //  If key = VK_F6 Then Begin // Debug Löschen
  //    key := 0;
  //    MenuItem1Click(Nil);
  //    exit;
  //  End;
  If ListBox1.Count = 0 Then exit;
  If ListBox1.ItemIndex = -1 Then ListBox1.ItemIndex := 0;
  If ListBox1.items[ListBox1.ItemIndex] = SearchInfo Then exit;
  // Backup eines ggf selected state
  OldSelectedStart := -1;
  OldSelectedEnd := -1;
  If ssShift In Shift Then Begin
    OldSelectedStart := ListBox1.Items.Count;
    OldSelectedEnd := -1;
    For i := 0 To ListBox1.Items.Count - 1 Do Begin
      If ListBox1.Selected[i] Then Begin
        OldSelectedStart := min(i, OldSelectedStart);
        OldSelectedEnd := max(i, OldSelectedEnd);
      End;
    End;
    // Der Index ist außerhalb der Selection
    If (ListBox1.ItemIndex < OldSelectedStart) Or
      (ListBox1.ItemIndex > OldSelectedEnd) Then Begin
      OldSelectedStart := -1;
      OldSelectedEnd := -1;
    End;
  End;
  // F2 = Rename
  If key = VK_F2 Then MenuItem3Click(Nil);

  // F6 = Move
  If key = VK_F6 Then MenuItem1Click(Nil);

  // F8 = Delete
  If (key = VK_F8) Or (key = VK_DELETE) Then MenuItem4Click(Nil);

  // Return = Details
  If key = VK_RETURN Then ListBox1DblClick(Nil);

  // ESC = Zurück zur Suche
  If key = VK_ESCAPE Then Begin
    ComboBox1.SetFocus;
    ComboBox1.SelectAll;
  End;

  If key = VK_DOWN Then Begin
    ListBox1.ItemIndex := min(ListBox1.ItemIndex + 1, ListBox1.Count - 1);
  End;
  If key = VK_UP Then Begin
    ListBox1.ItemIndex := max(0, ListBox1.ItemIndex - 1);
  End;
  If key = VK_HOME Then Begin
    ListBox1.ItemIndex := 0;
  End;
  If key = VK_END Then Begin
    ListBox1.ItemIndex := ListBox1.Items.Count - 1;
  End;
  // Die Zeilen können höher sein als .ItemHeight (GTK2) -> der Abstand der ersten beiden zählt
  PageRows := 1;
  If ListBox1.Count > 1 Then Begin
    PageRows := max(1, ListBox1.Height Div max(1, ListBox1.ItemRect(1).Top - ListBox1.ItemRect(0).Top) - 1);
  End;
  If key = VK_PRIOR Then Begin
    ListBox1.ItemIndex := max(ListBox1.ItemIndex - PageRows, 0);
  End;
  If key = VK_NEXT Then Begin
    ListBox1.ItemIndex := min(ListBox1.ItemIndex + PageRows, ListBox1.Count - 1);
  End;
  // Restore eines ggf Selected State
  If (ssShift In Shift) And (OldSelectedStart <> -1) Then Begin
    OldSelectedStart := min(ListBox1.ItemIndex, OldSelectedStart);
    OldSelectedEnd := max(ListBox1.ItemIndex, OldSelectedEnd);
    For i := OldSelectedStart To OldSelectedEnd Do Begin
      ListBox1.Selected[i] := true;
    End;
  End;
  If (ssCtrl In Shift) And (key = VK_A) Then Begin
    ListBox1.SelectAll;
  End;
  key := 0;
End;

Procedure TForm1.MenuItem1Click(Sender: TObject);
Var
  Selection: TIntegers;
Begin
  // Move Files to
  If ListBox1.ItemIndex = -1 Then exit;
  If ListBox1.items[ListBox1.ItemIndex] = SearchInfo Then exit;
  If Selected[ListBox1.ItemIndex] < 0 Then Begin
    showmessage('Move Folder not implemented yet.');
    exit;
  End;
  Selection := SelectionToIndexes();
  If Not assigned(Selection) Then exit; // Es gibt einen ItemIndex, aber nichts ist markiert
  Form4.Init(Selection);
  form4.ShowModal;
  // Wurde die DB geändert muss sie ggf neu sortiert werden ..
  If DBChanged Then Begin
    SortFileList(DataBase);
  End;
  StoreChanges;
  ComboBox1Change(Nil); // Die Suchergebnisse müssen ggf angepasst werden
  UpdatePendingJobs; // Falls Jobs entstanden sind muss das auch angezeigt werden
  // Wenn aus all den Aktionen Jobs entstanden sind, dann gleich den Job Dialog starten
  If PendingJobsDoable <> 0 Then SpeedButton5.Click;
End;

Procedure TForm1.MenuItem2Click(Sender: TObject);
Var
  fn, s, rootLabel, folder: String;
Begin
  // Explore to
  If ListBox1.ItemIndex = -1 Then exit;
  If ListBox1.items[ListBox1.ItemIndex] = SearchInfo Then exit;
  If Selected[ListBox1.ItemIndex] < 0 Then Begin
    // Explore to a selected folder
    s := ListBox1.items[ListBox1.ItemIndex];
    s := copy(s, 1, LastDelimiter('(', s) - 2); // Die Anzahl " (<n>)" abschneiden
    rootLabel := trim(copy(s, 1, pos(':', s) - 1));
    folder := trim(copy(s, pos(':', s) + 1, length(s)));
    folder := RootLabelToRootFolder(rootLabel) + folder;
  End
  Else Begin
    // Explore to a selected file folder
    fn := DataBase[Selected[ListBox1.ItemIndex]].Root + DataBase[Selected[ListBox1.ItemIndex]].Filename;
    folder := ExtractFileDir(fn);
  End;
  If Not DirectoryExists(folder) Then Begin
    showmessage('Error, "' + folder + '" is not available.');
    exit;
  End;
  OpenDocument(folder);
End;

Procedure TForm1.MenuItem3Click(Sender: TObject);
Var
  Searcher, default, s, NewName: String;
  i: Integer;
Begin
  // File Rename
  If ListBox1.ItemIndex = -1 Then exit;
  If ListBox1.items[ListBox1.ItemIndex] = SearchInfo Then exit;
  If Selected[ListBox1.ItemIndex] < 0 Then Begin
    showmessage('Folder Rename not implemented yet.');
    exit;
  End;
  default := ExtractFileName(DataBase[Selected[ListBox1.ItemIndex]].Filename);
  s := InputBox('Rename', 'New filename:', default);
  // Bei Abbruch wird s zum Default, leerstrings sind nicht erlaubt !
  If (s <> '') And (s <> default) Then Begin
    newname := ExtractFilePath(DataBase[Selected[ListBox1.ItemIndex]].Filename);
    newname := newname + s;
    If Not IsValidFilename(NewName) Then Begin
      showmessage('Error, "' + s + '" is not a valid filename.');
      exit;
    End;
    Searcher := DataBase[Selected[ListBox1.ItemIndex]].RootLabel + ': ' + NewName;
    TryDoMove(Selected[ListBox1.ItemIndex], DataBase[Selected[ListBox1.ItemIndex]].Root, NewName);
    SortFileList(DataBase);
    StoreChanges;
    // Ansicht neu Laden
    ComboBox1Change(Nil);
    // Neuen Datensatz auswählen
    For i := 0 To ListBox1.Items.count - 1 Do Begin
      If ListBox1.Items[i] = Searcher Then Begin
        ListBox1.ItemIndex := i;
        break;
      End;
    End;
    UpdatePendingJobs;
  End;
End;

Procedure TForm1.MenuItem4Click(Sender: TObject);
Var
  i, j: Integer;
  de, e, fn: String;
  DelList: TIntegers;
  fs: Int64;
Begin
  // Delete File
  If ListBox1.ItemIndex = -1 Then exit;
  If ListBox1.items[ListBox1.ItemIndex] = SearchInfo Then exit;
  If Selected[ListBox1.ItemIndex] < 0 Then Begin
    showmessage('Delete Folder not implemented yet.');
    exit;
  End;
  e := '';
  de := '';
  DelList := SelectionToIndexes();
  If Not assigned(DelList) Then exit;
  fs := 0;
  For i := 0 To high(DelList) Do
    fs := fs + DataBase[DelList[i]].Size;
  If length(DelList) = 1 Then Begin
    fn := '"' + DataBase[DelList[0]].Root + DataBase[DelList[0]].Filename + '"';
  End
  Else Begin
    fn := format('%d files', [length(DelList)]);
  End;
  If Not AskUser(format('Delete %s (%s) from disk ?' + LineEnding + LineEnding + 'This can not be undone.', [fn, FileSizeToString(fs)]),
    MB_ICONWARNING Or MB_YESNO Or MB_DEFBUTTON2) Then exit;
  fs := 0;
  // 1. Die Selected Indexe müssen absteigend sein, sonst kommt es beim Löschen zu komischen dingen
  DelList.sort(true);
  For i := 0 To high(DelList) Do Begin
    fn := DataBase[DelList[i]].Root + DataBase[DelList[i]].Filename;
    If FileExists(fn) And (GetPendingJobOf(DelList[i]) = -1) Then Begin
      If DeleteFile(fn) Then Begin
        // Löschen aus der Datenbank
        fs := fs + DataBase[DelList[i]].Size;
        For j := DelList[i] To high(DataBase) - 1 Do Begin
          DataBase[j] := DataBase[j + 1];
        End;
        setlength(DataBase, high(DataBase));
        DBChanged := true;
      End
      Else Begin
        de := de + fn + LineEnding;
      End;
    End
    Else Begin
      e := e + fn + LineEnding;
    End;
  End;
  StoreChanges;
  ComboBox1Change(Nil); // ggf neu Triggern der Suche
  UpdateSelectedState(); // Auf jeden Fall die DB info aktualisieren ;)
  If e <> '' Then Begin
    showmessage('Error, actually only "Online" files can be deleted, could not delete the following files (root folder is offline or a job is pending):' + LineEnding + e);
  End;
  If de <> '' Then Begin
    showmessage('Error, was unable to delete the following files:' + LineEnding + de);
  End;
  If (e = '') And (de = '') Then showmessage('Deleted ' + FileSizeToString(fs));
End;

Procedure TForm1.MenuItem5Click(Sender: TObject);
Begin
  // Categories
  If ListBox1.ItemIndex = -1 Then exit;
  If ListBox1.items[ListBox1.ItemIndex] = SearchInfo Then exit;
  If Selected[ListBox1.ItemIndex] < 0 Then Begin
    showmessage('Categories not available in folder mode');
    exit;
  End;
  If Not assigned(SelectionToIndexes()) Then exit;
  form12.Init(SelectionToIndexes()); // Alle ausgewählten Dateien auf ein mal
  form12.ShowModal;
  StoreChanges;
End;

Procedure TForm1.ListBox1ContextPopup(Sender: TObject; MousePos: TPoint;
  Var Handled: Boolean);
Var
  i: Integer;
Begin
  If MousePos.y < 0 Then exit; // Menü wurde über die Tastatur geöffnet
  // Der Rechtsklick selbst ändert die Auswahl nicht, das Menü soll aber für die Datei gelten auf die geklickt wurde
  i := ListBox1.ItemAtPos(MousePos, true);
  If i = -1 Then exit;
  If ListBox1.Selected[i] Then exit;
  ListBox1.ClearSelection;
  ListBox1.ItemIndex := i;
  ListBox1.Selected[i] := true;
End;

Procedure TForm1.PopupMenu1Popup(Sender: TObject);
Var
  i: Integer;
  b: Boolean;
Begin
  // Nur Anbieten, was auch geht
  i := ListBox1.ItemIndex;
  b := (i <> -1) And (i < SelectedCnt);
  MenuItem2.Enabled := b; // Explore to
  If b Then b := Selected[i] >= 0; // In der Verzeichnisansicht gibt es keine Datensätze
  MenuItem6.Enabled := b;
  MenuItem3.Enabled := b;
  MenuItem1.Enabled := b;
  MenuItem4.Enabled := b;
  MenuItem5.Enabled := b;
End;

Procedure TForm1.ComboBox1Change(Sender: TObject);

Var
  Root: String;
  filename, // Der lowercase Filename
  filename2: String; // der Lowercase filename mit " " -> "_"
  Folders: TStringList; // Alle gefundenen Verzeichnisse, .Objects = Anzahl der Dateien darin

  Procedure AddEntryToList(index: integer);
  Var
    folder, FileFolder: String;
    i: Integer;
  Begin
    If ResultsAsFolders Then Begin
      SelectedFileSize := SelectedFileSize + DataBase[index].Size;
      // Abschneiden des Dateinamens
      FileFolder := ExcludeTrailingPathDelimiter(ExtractFilePath(DataBase[index].Filename));
      // Abschneiden des 1. Verzeichnis Namens (Staffel_**)
      FileFolder := ExcludeTrailingPathDelimiter(ExtractFilePath(FileFolder));
      If trim(FileFolder) = '' Then Begin
        FileFolder := ExcludeTrailingPathDelimiter(ExtractFilePath(DataBase[index].Filename));
      End;
      If trim(FileFolder) = '' Then Begin
        // Dateien die direkt im Root folder liegen ..
        exit;
      End;
      folder := DataBase[index].RootLabel + ': ' + FileFolder;
      (*
       * Die Datensätze sind nur nach Dateinamen sortiert, gibt es ein Verzeichnis in mehreren Roots wechseln
       * diese sich ab. Die Liste ist sortiert, eine pos Prüfung über die Listbox wäre hier rechenzeit technisch
       * tödlich..
       *)
      If Folders.Find(folder, i) Then Begin
        Folders.Objects[i] := TObject(PtrInt(Folders.Objects[i]) + 1);
      End
      Else Begin
        Folders.AddObject(folder, TObject(PtrInt(1)));
      End;
    End
    Else Begin
      Selected[SelectedCnt] := index;
      SelectedFileSize := SelectedFileSize + DataBase[index].Size;
      inc(SelectedCnt);
      ListBox1.Items.Add(DataBase[index].RootLabel + ': ' + DataBase[index].Filename);
    End;
  End;

  Procedure SearchForFiles;
  Var
    i: Integer;
  Begin
    For i := 0 To high(DataBase) Do Begin
      // Falsche Root
      If Root <> '' Then Begin
        If pos(Root, DataBase[i].lRootlabel) = 0 Then Continue;
      End;
      // Filename Matcht nicht
      If (filename <> '*') And (pos(filename2, DataBase[i].lFilename) = 0) And (pos(filename, DataBase[i].lFilename) = 0) Then Continue;

      // TODO: weitere Checks ?
      AddEntryToList(i);
    End;
  End;

  Procedure SearchInComments;
  Var
    i: Integer;
  Begin
    For i := 0 To high(DataBase) Do Begin
      // Kommentar Matcht nicht
      If (filename <> '*') And (pos(filename, UTF8LowerCase(DataBase[i].Comment)) = 0) Then Continue;

      // TODO: weitere Checks ?
      AddEntryToList(i);
    End;
  End;

  Procedure SearchInCategories;
  Var
    i, j: Integer;
    res: Boolean;
  Begin
    For i := 0 To high(DataBase) Do Begin
      // Kommentar Matcht nicht
      If Not assigned(DataBase[i].Categories) Then Continue;
      res := false;
      For j := 0 To high(DataBase[i].Categories) Do Begin
        If (filename = '*') Or (pos(filename, UTF8LowerCase(DataBase[i].Categories[j])) <> 0) Then res := true;
      End;
      If Not res Then Continue;
      // TODO: weitere Checks ?
      AddEntryToList(i);
    End;
  End;

Var
  s: String;
  i: Integer;
Begin
  s := UTF8LowerCase(trim(ComboBox1.Text));
  ListBox1.Items.BeginUpdate;
  ListBox1.Clear;
  SelectedCnt := 0;
  SelectedFileSize := 0;
  If (trim(s) = '') Or (Not assigned(RootFolders)) Or (Not assigned(DataBase)) Then Begin
    UpdateSelectedState;
    ListBox1.Items.EndUpdate;
    ShowNextStep;
    exit;
  End;
  ListBox1.Visible := true;
  Panel1.Visible := false;
  // Wir durchsuchen die Datenbank ;)
  If length(Selected) <> length(DataBase) Then Begin
    setlength(Selected, length(DataBase));
  End;
  (*
   * Der User kann ganz "normal" suchen, oder er stellt eine Anfrage der form
   * EBNF: {<root_label>":"}<file>
   * <file> = * ist die Wildcard für "alles"
   *)
  Root := '';
  filename := s;
  If pos(':', filename) <> 0 Then Begin
    Root := copy(filename, 1, pos(':', filename) - 1);
    delete(filename, 1, length(Root) + 1);
  End;
  filename2 := StringReplace(filename, ' ', '_', [rfReplaceAll]);

  If (filename <> '*') And (length(filename) < SearchCharBorder) Then Begin
    UpdateSelectedState;
    ShowInfo(format('Enter at least %d chars to start search', [SearchCharBorder]));
    ListBox1.Items.EndUpdate;
    exit;
  End;
  Folders := TStringList.Create;
  Folders.CaseSensitive := true;
  Folders.Sorted := true;

  Case Root Of
    // Sonder Such Sachen
    'comment': SearchInComments;
    'cat': SearchInCategories;
  Else Begin
      // das Reguläre suchen über Dateinamen
      // Root = '', oder eben eine spezielle Root
      SearchForFiles;
    End;
  End;
  For i := 0 To Folders.Count - 1 Do Begin
    Selected[SelectedCnt] := -1;
    inc(SelectedCnt);
    ListBox1.Items.Add(Folders[i] + ' (' + inttostr(PtrInt(Folders.Objects[i])) + ')');
  End;
  Folders.free;
  If SelectedCnt = 0 Then ShowInfo('Nothing found for "' + trim(ComboBox1.Text) + '"');

  ListBox1.Items.EndUpdate;
  If IniFile.ReadBool('Search', 'AlwaysJumpToLast', false) Then Begin
    If ListBox1.Count <> 0 Then ListBox1.ItemIndex := ListBox1.Count - 1;
  End;
  UpdateSelectedState;
End;

Procedure TForm1.ComboBox1KeyDown(Sender: TObject; Var Key: Word;
  Shift: TShiftState);
Begin
  If key = VK_RETURN Then Begin
    key := 0;
    If trim(ComboBox1.Text) = '' Then exit;
    If ComboBox1.Items.IndexOf(ComboBox1.Text) <> -1 Then exit; // Schon gespeichert
    If AskUser('Add "' + ComboBox1.Text + '" to query history ?', MB_ICONQUESTION Or MB_YESNO) Then Begin
      ComboBox1.Items.Add(ComboBox1.Text);
      StoreQueryHistory;
    End;
  End;
  If key = VK_ESCAPE Then Begin
    Close;
  End;
  If (key = VK_DOWN) And (ComboBox1.Text <> '') Then Begin
    key := VK_TAB;
  End;
  If key = VK_TAB Then Begin
    If Button1.IsVisible Then Button1.SetFocus;
    If ListBox1.Items.Count <> 0 Then Begin
      ListBox1.SetFocus;
      ListBox1.ItemIndex := 0;
    End;
    key := 0;
  End;
End;

Procedure TForm1.FormCloseQuery(Sender: TObject; Var CanClose: Boolean);
Begin
  Timer1.Enabled := false;
  StoreWindowSize;
  StoreSettings; // Wegen den Disk informationen müssen die Settings nun immer beim Beenden gespeichert werden ..
  StoreDataBase;
  StoreQueryHistory;
  StorePendingJobs;
  StoreCategories;
  CopyCommanderController_Clear();
  Categories.free;
  Categories := Nil;
  IniFile.Free;
  IniFile := Nil;
End;

Procedure TForm1.SpeedButton2Click(Sender: TObject);
Begin
  form2.SettingsToLCL();
  If form2.ShowModal = mrOK Then Begin
    form2.LCLToSettings;
    StoreChanges; // Durch geänderte Root Folder können sich Datenbank und Jobs auch geändert haben
    LoadQueryHistory();
    ComboBox1Change(Nil); // Die Labels können sich geändert haben
    StoreSettings();
  End;
  UpdateConnectedRoots;
End;

Procedure TForm1.FormKeyDown(Sender: TObject; Var Key: Word; Shift: TShiftState);
Begin
  If key = VK_F5 Then Begin
    key := 0;
    SpeedButton3.Click;
  End;
  If key = VK_F7 Then Begin
    key := 0;
    SpeedButton5.Click;
  End;
  If key = VK_F9 Then Begin
    key := 0;
    SpeedButton4.Click;
  End;
  If key = VK_F12 Then Begin
    key := 0;
    SpeedButton2.Click;
  End;
  If (ssCtrl In Shift) And (key = VK_F) Then Begin
    key := 0;
    ComboBox1.SetFocus;
    ComboBox1.SelectAll;
  End;
End;

Procedure TForm1.SpeedButton3Click(Sender: TObject);
Begin
  // Scan Root Folders
  form3.Init;
  form3.ShowModal;
  StoreChanges;
  // ggf. die Suchergebnisse neu aufbauen
  ComboBox1.OnChange(ComboBox1);
  UpdateSelectedState;
End;

Procedure TForm1.SpeedButton4Click(Sender: TObject);
Begin
  // Sync Database mit Server
  // TODO: DB integritätscheck machen -> sind tatsächlich alle Dateien in der DB da wo die DB behauptet ? das geht durch neu einlesen am einfachsten ;)
  form9.ShowModal;
  StoreChanges;
  ComboBox1Change(Nil); // Die Suchergebnisse zeigen sonst auf falsche Datensätze
End;

Procedure TForm1.SpeedButton5Click(Sender: TObject);
Begin
  // Execute Pending Jobs
  If form6.visible Then exit;
  form6.Init;
  form6.ShowModal;
  StoreChanges;
  ComboBox1Change(Nil); // Abgebrochene Jobs ändern die Datenbank
  UpdatePendingJobs; // Danach dann ..
End;

Procedure TForm1.StatusBar1Click(Sender: TObject);
Begin
  Case CursorToPanelIndex() Of
    PanelIndexPendingJobInfo: Begin
        SpeedButton5.Click;
      End;
    PanelIndexSearchResultInfo: Begin
        ResultsAsFolders := Not ResultsAsFolders;
        ComboBox1Change(Nil);
        StatusBar1.Invalidate;
      End;
    PanelIndexOpenTmpFolder: Begin
        If DirectoryExists(JobTempFolder) Then Begin
          OpenDocument(JobTempFolder);
        End
        Else Begin
          showmessage('Error, the job temp folder is not set or not available, see settings.');
        End;
      End;
    PanelIndexRootsInfo: Begin
        form11.Init;
        form11.ShowModal;
      End;
  End;
End;

Procedure TForm1.StatusBar1DrawPanel(StatusBar: TStatusBar;
  Panel: TStatusPanel; Const Rect: TRect);
Var
  index, i: integer;
  s: String;
Begin
  index := -1;
  For i := 0 To StatusBar1.Panels.Count - 1 Do Begin
    If panel = StatusBar1.Panels[i] Then Begin
      If i <= high(fPanelRects) Then fPanelRects[i] := Rect;
      Case i Of
        PanelIndexDataSetInfo: index := ImageIndexExploreTo;
        PanelIndexSumFileSize: index := ImageIndexFileSum;
        PanelIndexPendingJobInfo: index := ImageIndexSkript;
        PanelIndexRootsInfo: index := ImageIndexConnections;
        PanelIndexSearchResultInfo: Begin
            If ResultsAsFolders Then Begin
              index := ImageIndexFolder;
            End
            Else Begin
              index := ImageIndexFiles;
            End;
          End;
        PanelIndexOpenTmpFolder: Begin
            index := ImageIndexRainbow;
          End;
      End;
      break;
    End;
  End;
  ImageList1.Draw(StatusBar1.Canvas, rect.Left + Scale96ToForm(8), rect.Top, index);
  s := StatusBar1.Panels[i].Text;
  StatusBar1.Canvas.Brush.Style := bsClear;
  StatusBar1.Canvas.TextOut(rect.Left + Scale96ToForm(8 + 16 + 8), (rect.Top + rect.Bottom - StatusBar1.Canvas.TextHeight(s)) Div 2, s);
End;

Procedure TForm1.StatusBar1Hint(Sender: TObject);
Begin
  // Setzen des Passenden Hints als pseudo EBNF ;)
  StatusBar1.Hint := '';
  Case CursorToPanelIndex() Of
    PanelIndexDataSetInfo: StatusBar1.Hint := '<files found>/<num of files in the database>';
    PanelIndexSumFileSize: StatusBar1.Hint := 'Filesize of all files found';
    PanelIndexPendingJobInfo: StatusBar1.Hint := '<num of pending jobs>, click to open the job dialog';
    PanelIndexRootsInfo: StatusBar1.Hint := '<num of visible root folders>/<num of total root folders>, click to show details';
    PanelIndexSearchResultInfo: StatusBar1.Hint := 'toggle search results folders / files';
    PanelIndexOpenTmpFolder: StatusBar1.Hint := 'click to open tmp folder';
  End;
End;

Procedure TForm1.Timer1Timer(Sender: TObject);
Begin
  UpdateConnectedRoots;
  If ReportPendingJobsDoable And (PendingJobsDoable <> 0) Then Begin
    QueryPendingJobs();
  End;
End;

Procedure TForm1.LoadQueryHistory;
Var
  cnt, i: integer;
  s: String;
Begin
  ComboBox1.Items.Clear;
  cnt := IniFile.ReadInteger('Queries', 'Count', 0);
  For i := 0 To cnt - 1 Do Begin
    s := IniFile.ReadString('Queries', 'Query' + inttostr(i), '');
    If trim(s) <> '' Then
      ComboBox1.Items.Add(s);
  End;
End;

Procedure TForm1.StoreQueryHistory;
Var
  i: integer;
Begin
  IniFile.WriteInteger('Queries', 'Count', ComboBox1.Items.Count);
  For i := 0 To ComboBox1.Items.Count - 1 Do Begin
    IniFile.WriteString('Queries', 'Query' + inttostr(i), ComboBox1.Items[i]);
  End;
End;

Procedure TForm1.LoadWindowSize;
Begin
  Width := min(max(IniFile.ReadInteger('Window', 'Width', Width), Width), Screen.WorkAreaWidth);
  Height := min(max(IniFile.ReadInteger('Window', 'Height', Height), Height), Screen.WorkAreaHeight);
  If IniFile.ReadBool('Window', 'Maximized', false) Then WindowState := wsMaximized;
End;

Procedure TForm1.StoreWindowSize;
Begin
  IniFile.WriteBool('Window', 'Maximized', WindowState = wsMaximized);
  If WindowState = wsNormal Then Begin
    IniFile.WriteInteger('Window', 'Width', Width);
    IniFile.WriteInteger('Window', 'Height', Height);
  End;
End;

(*
 * Die Dateien sind zu dem Zeitpunkt schon verschoben (z.B. in den JobTempFolder) oder gelöscht. Würde nur
 * beim Beenden gespeichert, wüsste nach einem Absturz niemand mehr wo sie hin sollten.
 *)

Procedure TForm1.StoreChanges;
Begin
  Try
    StoreDataBase;
    StorePendingJobs;
    StoreCategories;
  Except
    // Z.B. Platte voll, es muss trotzdem weiter gehen: der Aufrufer muss die Suchergebnisse noch neu aufbauen,
    // sonst zeigen diese auf die falschen Datensätze
    On av: Exception Do Begin
      showmessage('Error, could not store the changes: ' + av.Message);
    End;
  End;
End;

(*
 * Application.MessageBox erhöht Application.ModalLevel nicht -> der Timer würde seine Frage nach den Jobs darüber legen
 * Werden dabei Jobs abgebrochen, ändert sich die Datenbank und die Indexe des Aufrufers sind nicht mehr gültig.
 *)

Function TForm1.AskUser(aText: String; aFlags: Longint): Boolean;
Begin
  Timer1.Enabled := false;
  result := Application.MessageBox(pchar(aText), 'Question', aFlags) = ID_YES;
  Timer1.Enabled := true;
End;

(*
 * Zeigt anstatt der Suchergebnisse einen Hinweis an (Alle Aktionen auf der Listbox ignorieren die Zeile "SearchInfo")
 *)

Procedure TForm1.ShowInfo(aText: String);
Begin
  SearchInfo := aText;
  ListBox1.Items.Add(SearchInfo);
End;

(*
 * Solange nichts gesucht wird, steht anstatt der Suchergebnisse da, was als nächstes zu tun ist
 *)

Procedure TForm1.ShowNextStep;
Begin
  Button1.Visible := true;
  Label2.Alignment := taCenter;
  If Not assigned(RootFolders) Then Begin
    Label1.Caption := 'Welcome to Filechecker 2';
    Label2.Caption := 'Step 1 of 2: add the folders you want to keep track of, e.g. one for each disk.' + LineEnding +
      'Select a folder, give it a label and press "Add".' + LineEnding +
      'The files can be found even if the disk is not connected.';
    Button1.Caption := 'Open settings (F12)';
    Button1.OnClick := @SpeedButton2Click;
  End
  Else If Not assigned(DataBase) Then Begin
    Label1.Caption := 'The database is empty';
    Label2.Caption := 'Step 2 of 2: scan the root folders and apply the changes to the database.' + LineEnding +
      'The files on the disks will not be changed.';
    Button1.Caption := 'Scan root folders (F5)';
    Button1.OnClick := @SpeedButton3Click;
  End
  Else Begin
    Button1.Visible := false;
    Label1.Caption := 'What are you looking for ?';
    Label2.Alignment := taLeftJustify;
    Label2.Caption :=
      format('Enter at least %d chars of a file or folder name, or one of these:', [SearchCharBorder]) + LineEnding + LineEnding +
      '*  -  all files' + LineEnding +
      RootFolders[0].RootLabel + ':*  -  all files of a root folder' + LineEnding +
      RootFolders[0].RootLabel + ':<filename>  -  search only in this root folder' + LineEnding +
      'cat:<category>  -  files with this category' + LineEnding +
      'comment:<text>  -  files with this text in the comment';
  End;
  // Was nicht mehr sichtbar ist, darf auch nicht den Fokus behalten
  If (ActiveControl = ListBox1) Or ((ActiveControl = Button1) And (Not Button1.Visible)) Then ActiveControl := ComboBox1;
  Panel1.Visible := true;
  ListBox1.Visible := false;
End;

(*
 * Zerlegt eine Zeile der Suchergebnisse in ihre Spalten, false = Hinweiszeile
 *)

Function TForm1.GetResultColumns(aIndex: Integer; Out aColumns: TResultColumns): Boolean;
Var
  s: String;
  i: Integer;
Begin
  s := ListBox1.Items[aIndex];
  result := (aIndex < SelectedCnt) And (s <> SearchInfo);
  If Not result Then exit;
  // "<RootLabel>: <Filename>", Label dürfen kein ":" enthalten
  i := pos(':', s);
  aColumns[ColumnRoot] := copy(s, 1, i - 1);
  delete(s, 1, i + 1);
  If Selected[aIndex] < 0 Then Begin
    // Verzeichnisansicht: "<RootLabel>: <Folder> (<n>)"
    i := LastDelimiter('(', s);
    aColumns[ColumnName] := copy(s, 1, i - 2);
    aColumns[ColumnFolder] := '';
    aColumns[ColumnSize] := copy(s, i + 1, length(s) - i - 1) + ' file(s)';
  End
  Else Begin
    aColumns[ColumnName] := ExtractFileName(s);
    aColumns[ColumnFolder] := ExcludeTrailingPathDelimiter(ExtractFilePath(s));
    aColumns[ColumnSize] := '';
    // Während ein Dialog (z.B. Scan) offen ist, kann sich die Datenbank schon geändert haben
    If (Selected[aIndex] <= high(DataBase)) And (DataBase[Selected[aIndex]].Filename = s) Then Begin
      aColumns[ColumnSize] := FileSizeToString(DataBase[Selected[aIndex]].Size);
    End;
  End;
End;

Function TForm1.GetResultColumnRect(aColumn: Integer; Const aRect: TRect): TRect;
Var
  Space, SizeWidth, RootWidth, NameWidth: Integer;
Begin
  Space := Scale96ToForm(4);
  SizeWidth := Scale96ToForm(80);
  RootWidth := (aRect.Width - SizeWidth) Div 7;
  NameWidth := (aRect.Width - SizeWidth - RootWidth) * 5 Div 9;
  result := aRect;
  Case aColumn Of
    ColumnName: Begin
        result.Right := aRect.Left + NameWidth;
      End;
    ColumnFolder: Begin
        result.Left := aRect.Left + NameWidth;
        result.Right := aRect.Right - SizeWidth - RootWidth;
      End;
    ColumnRoot: Begin
        result.Left := aRect.Right - SizeWidth - RootWidth;
        result.Right := aRect.Right - SizeWidth;
      End;
    ColumnSize: Begin
        result.Left := aRect.Right - SizeWidth;
      End;
  End;
  result.Left := result.Left + Space;
  result.Right := result.Right - Space;
End;

(*
 * Kürzt aText in der Mitte, bis er in aWidth passt (bei Dateinamen ist der Anfang und das Ende wichtig)
 *)

Function TForm1.ShortenText(aText: String; aWidth: Integer): String;
Var
  s: String;
  n, l, r, m: Integer;
Begin
  result := aText;
  If ListBox1.Canvas.TextWidth(aText) <= aWidth Then exit;
  n := UTF8Length(aText);
  l := 0; // So viele Zeichen passen sicher
  r := n; // So viele Zeichen passen sicher nicht
  result := '...';
  While r - l > 1 Do Begin
    m := (l + r) Div 2;
    s := UTF8Copy(aText, 1, m - m Div 2) + '...' + UTF8Copy(aText, n - m Div 2 + 1, m Div 2);
    If ListBox1.Canvas.TextWidth(s) <= aWidth Then Begin
      l := m;
      result := s;
    End
    Else Begin
      r := m;
    End;
  End;
End;

Procedure TForm1.QueryPendingJobs;
Begin
  If Application.ModalLevel > 0 Then exit; // Nicht in einen anderen Dialog (z.B. Scan, Settings) hinein fragen
  If PendingJobsDoable <> 0 Then Begin
    ReportPendingJobsDoable := false;
    If AskUser('At least one pending job could be executed, start jobs now ?', MB_ICONQUESTION Or MB_YESNO) Then Begin
      SpeedButton5.Click;
    End;
  End;
End;

Function TForm1.CursorToPanelIndex: integer;
Var
  p: TPoint;
  xmin, xmax, i: integer;
Begin
  // Je nach System / Theme sind die Panels breiter als angefordert, daher zählt nur was wirklich gezeichnet wurde
  p := StatusBar1.ScreenToClient(Mouse.CursorPos);
  result := -1;
  xmin := 0;
  For i := 0 To high(fPanelRects) Do Begin
{$IFDEF LCLGTK3}
    xmax := xmin + StatusBar1.Panels[i].Width + Scale96ToForm(8); // WTF: why ?
{$ELSE}
    If (i = 0) Or (fPanelRects[i].Left <= fPanelRects[0].Left) Then Begin
      // GTK2: Jedes Panel hat sein eigenes Koordinatensystem
      xmax := xmin + fPanelRects[i].Left + fPanelRects[i].Right;
    End
    Else Begin
      // Windows: Koordinaten der ganzen StatusBar
      xmax := fPanelRects[i].Right;
    End;
{$ENDIF}
    If (p.x >= xmin) And (p.x < xmax) Then Begin
      result := i;
      break;
    End;
    xmin := xmax;
  End;
End;

Function TForm1.SelectionToIndexes: TIntegers;
Var
  i, cnt: Integer;
Begin
  result := Nil;
  If ListBox1.ItemIndex = -1 Then exit;
  If ListBox1.items[ListBox1.ItemIndex] = SearchInfo Then exit;
  cnt := 0;
  setlength(result, ListBox1.items.Count);
  For i := 0 To ListBox1.Items.Count - 1 Do Begin
    If ListBox1.Selected[i] Then Begin
      result[cnt] := Selected[i];
      inc(cnt);
    End;
  End;
  setlength(result, cnt);
End;

Procedure TForm1.UpdateSelectedState;
Begin
  If ResultsAsFolders And (SelectedCnt <> 0) Then Begin
    StatusBar1.Panels[PanelIndexDataSetInfo].Text := format('%d folder(s)', [SelectedCnt]);
  End
  Else Begin
    StatusBar1.Panels[PanelIndexDataSetInfo].Text := format('%d/%d files', [SelectedCnt, length(DataBase)]);
  End;
  StatusBar1.Panels[PanelIndexSumFileSize].Text := FileSizeToString(SelectedFileSize);
End;

Procedure TForm1.UpdatePendingJobs;
Begin
  StatusBar1.Panels[PanelIndexPendingJobInfo].Text := format('%d pending jobs', [length(PendingJobs)]);
End;

Procedure TForm1.UpdateConnectedRoots;
Var
  c, i: Integer;
Begin
  C := 0;
  For i := 0 To high(RootFolders) Do Begin
    If DirectoryExists(RootFolders[i].RootFolder) Then Begin
      inc(c);
      If RootFolders[i].DiskSize = 0 Then Begin
        RootFolders[i].DiskSize := GetDiskSize(RootFolders[i].RootFolder);
      End;
      RootFolders[i].DiskFree := GetDiskFree(RootFolders[i].RootFolder);
    End;
  End;
  StatusBar1.Panels[PanelIndexRootsInfo].Text := format('%d/%d roots online', [c, length(RootFolders)]);
End;

End.

