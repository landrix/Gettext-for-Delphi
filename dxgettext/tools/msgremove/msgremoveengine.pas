unit msgremoveengine;

interface

uses
  Classes, poparser, xgettexttools;

type
  Tmsgmkignoreengine=
    class
    public
      inputfilename:string;
      removelistfilename:string;
      outputfilename:string;
      MaxWidth: integer;
      constructor Create;
      destructor Destroy; override;
      procedure Execute;
    private
      removelist:TPoEntryList;
      procedure AddToRemoveList (po:TPoEntry);
      procedure HandleEntry (outfile:TStream;po:TPoEntry);
    end;
    
implementation

uses
  SysUtils,
  gnugettext;

{ Tmsgmkignoreengine }

procedure Tmsgmkignoreengine.AddToRemoveList(po: TPoEntry);
begin
  removelist.Add(po);
end;

constructor Tmsgmkignoreengine.Create;
begin
  inherited Create;
  MaxWidth := 70;
  removelist:=TPoEntryList.Create;
end;

destructor Tmsgmkignoreengine.Destroy;
begin
  FreeAndNil (removelist);
  inherited;
end;

procedure Tmsgmkignoreengine.Execute;
var
  i:integer;
  infile:TextFile;
  pop:TPoParser;
  po:TPoEntry;
  outfile:TFileStream;
begin
  if inputfilename='' then
    raise Exception.Create (_('No input filename specified.'));
  if removelistfilename='' then
    raise Exception.Create (_('No filename specified for list of msgids to remove.'));
  if outputfilename='' then
    raise Exception.Create (_('No output filename specified.'));

  // Read list of po things to remove
  AssignFile (infile,removelistfilename);
  Reset (infile);
  pop:=TPoParser.Create;
  try
    while true do begin
      po:=pop.ReadNextEntry(infile);
      if po=nil then
        break;
      AddToRemoveList (po);
    end;
  finally
    FreeAndNil (pop);
    CloseFile (infile);
  end;

  // Convert the file
  AssignFile (infile,inputfilename);
  Reset (infile);
  outfile:=TFileStream.Create (outputfilename,fmCreate);
  pop:=TPoParser.Create;
  try
    while true do begin
      po:=pop.ReadNextEntry(infile);
      if po=nil then
        break;
      HandleEntry (outfile,po);
    end;
    // the obsolete entries unchanged at the end, as GNU gettext writes them
    for i:=0 to pop.ObsoleteEntries.Count-1 do begin
      StreamWriteln (outfile,pop.ObsoleteEntries[i]);
      StreamWriteln (outfile);
    end;

    FormatOutputWithMsgCat( outfile);
  finally
    FreeAndNil (pop);
    CloseFile (infile);
    FreeAndNil (outfile);
  end;
end;

procedure Tmsgmkignoreengine.HandleEntry(outfile: TStream; po: TPoEntry);
begin
  if po.MsgId='' then
    po.WriteToStream(outfile, 70)
  else if removelist.Find(po.MsgId)=nil then
    po.WriteToStream(outfile, MaxWidth);
end;

end.
