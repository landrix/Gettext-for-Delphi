This directory contains the old translations of the user interface of dxgettext and its
tools (text domain "dxgettext") into Danish, English (United Kingdom), Spanish, French,
Italian, Polish, Portuguese (Brazil), Romanian, Serbian and Swedish.

They are no longer maintained and no longer shipped with the installer:

- They were made for the template of 2005 and have not been updated since. The tools have
  changed a lot in the meantime, Gorm was added, and most of their texts today are not in
  these files, so the tools would show a mix of these languages and English.
- There are no translators for them.
- The users of the tools are Delphi programmers, and the manual is in English only, so
  the English user interface is no real obstacle.

Only the German translation (translations/de/dxgettext.po) is still maintained.

The translations of Delphi's and other libraries' resource strings (delphi*.po, indy*.po,
etc.) in translations/<language>/ are not affected: they are for the programs built with
dxgettext, whose users need not read English.

The files were moved here with "svn move", so their history is kept.
