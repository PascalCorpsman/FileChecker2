Filechecker2 is a tool to keep track of / move / work with files stored at multiple locations (even if they are offline). The tool itself does not do the "file operations", it utilizes [CopyCommander2](https://github.com/PascalCorpsman/CopyCommander2) for that.

>
> !! Attention, this is a work in progress, don't expect any working application !
>

![](preview.png)


## First steps

1. Open the settings (button on the upper right) and add your root folders (e.g. one for each disk). The files of a root folder stay searchable even if the disk is not connected.
2. Press F5 to scan the root folders, then "Apply changes to database".
3. Type in the search field to find your files. As long as it is empty, all search patterns are shown below.

If a disk is not connected, moving or renaming a file creates a pending job. The jobs can be executed as soon as all needed disks are connected.

To copy between different disks Filechecker2 needs CopyCommander2, set its location in the settings.

| Key | Function |
| --- | --- |
| F5 | Scan root folders |
| F7 | Show / process pending jobs |
| F9 | Sync the database with a server or file |
| F12 | Settings |
| Ctrl + F | Jump to the search field |
| Return, double click | Details of the selected file |
| F2 | Rename |
| F6 | Move |
| Del, F8 | Delete from disk |
| Escape | Back to the search field |

## What needs to be done to compile Filechecker2

To be able to compile the code you need the [Lazarus-IDE](https://www.lazarus-ide.org)

Inside Lazarus you need to install the following packages:
- L-Net from [almindor](https://github.com/almindor/lnet) or [PascalCorpsman](https://github.com/PascalCorpsman/lnet) use the online Packagemanager to install (recomended to use the PascalCorpsman version)
- DCPcrypt, use the online Packagemanager to install

### Fileserver

Optional the filechecker supports upload / download / merge databases with a remote server. In order to do so, you also need to compile and setup the [server](src/server)