unit panda.Utils.fpc.IOUtils;

{$mode DelphiUnicode}{$H+}

interface

uses
  Classes, SysUtils;

type
  /// <summary>Writes UTF-8 text without a byte order mark. Owns the created file stream.</summary>
  TStreamWriter = class
  private
    fStream: TFileStream;
  public
    constructor Create(const aFileName: String);
    destructor Destroy; override;
    procedure Write(const aMsg: String);
    procedure WriteLine(const aMsg: String = '');
  end;

  TPath = record
    class function GetDirectoryName(const aPath: String): String; static;
    /// <summary>Joins two path components; an absolute second component replaces the first.</summary>
    class function Combine(const aPath1, aPath2: String): String; static;
  end;

implementation

constructor TStreamWriter.Create(const aFileName: String);
begin
  inherited Create;
  fStream := TFileStream.Create(aFileName, fmCreate);
end;

destructor TStreamWriter.Destroy;
begin
  fStream.Free;
  inherited;
end;

procedure TStreamWriter.Write(const aMsg: String);
var bytes: UTF8String;
begin
  bytes := UTF8Encode(aMsg);
  if Length(bytes) > 0 then
    fStream.WriteBuffer(bytes[1], Length(bytes));
end;

procedure TStreamWriter.WriteLine(const aMsg: String);
begin
  Write(aMsg + LineEnding);
end;

class function TPath.GetDirectoryName(const aPath: String): String;
begin
  Result := ExtractFileDir(aPath);
end;

class function TPath.Combine(const aPath1, aPath2: String): String;
begin
  if (ExtractFileDrive(aPath2) <> '') or
    ((aPath2 <> '') and (aPath2[1] in ['\', '/'])) then
    Result := aPath2
  else if aPath1 = '' then
    Result := aPath2
  else if aPath2 = '' then
    Result := aPath1
  else
    Result := IncludeTrailingPathDelimiter(aPath1) + aPath2;
end;

end.
