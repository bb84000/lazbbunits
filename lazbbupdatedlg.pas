{******************************************************************************
 lazbbupdatedlg - Auto update dialog for author applications on GitHub
 Download zip install archive and launch installer
 bb - sdtp - april 2025
 Uses Lazarus exctrls package for progress bar : https://wiki.freepascal.org/ExCtrls
 - Remove UpdateDlg creation in application level, creation is done
   in the unit initialization section.
 - 5 april 2025 : Added check update routine. Use instead AboutBox one
 - 14 april 2025 : added ErrMsg parameterre in check update routine
 - 06/10/2025 : Changed to Indy and TaurusTLS
*******************************************************************************}
unit lazbbupdatedlg;

{$mode ObjFPC}{$H+}

interface

uses
  Classes, SysUtils, Forms, Controls, Graphics, Dialogs, StdCtrls, ExtCtrls,
  Buttons, TaurusTLS, IdHTTP, zipper,  lazbbinifiles,
  {$IFDEF WINDOWS}
  ShellAPI,
  {$ENDIF}
  ExProgressbar, {fphttpclient, openssl, opensslsockets,} fpjson, IdComponent;

const
  SW_SHOWNORMAL = 1;

type
  { TUpdateDlg }

  TUpdateDlg = class(TForm )
    BtnDownload: TButton;
    BtnUpdate: TButton;
    BtnAbort: TButton;
    IdHTTP1: TIdHTTP;
    Label1: TLabel;
    Panel1: TPanel;
    ProgressbarEx1: TProgressbarEx;
    SUpdate: TStaticText;
    TaurusTLSIOHandlerSocket1: TTaurusTLSIOHandlerSocket;
    procedure BtnDownloadClick(Sender: TObject);
    procedure BtnUpdateClick(Sender: TObject);
    procedure FormShow(Sender: TObject);
    procedure IdHTTP1Work(ASender: TObject; AWorkMode: TWorkMode;
      AWorkCount: Int64);
    procedure IdHTTP1WorkBegin(ASender: TObject; AWorkMode: TWorkMode;
      AWorkCountMax: Int64);
    procedure IdHTTP1WorkEnd(ASender: TObject; AWorkMode: TWorkMode);
  private
    tmpdir: String;
    tmpzip: String;
    sUpdtAvailable: String;
    sNoUpdtAvailable: String;
    sUpdtInstall: String;
    DlError: String;
    ZipError: String;
    DefaultCaption: String;
    BytesToTransfer: Int64;
  public
    ProgName: String;             // Nom du programme
    ChkVerUrl: String;            // Last version url (Github)
    UrlInstall: String;           // URL du zip s'installation
    ExeInstall: String;           // Exécutablke installation
    sNewVer: String;              // New version string
    LastVersion: String;          // New version string;
    Version: String;              // Current version
    NewVersion: Boolean;          // New version indicator
    ErrorMessage: String;         // Errormessage passed to main app
    procedure Translate(LngFile: TBbIniFile);
   // procedure DataReceived(Sender: TObject; Const ContentLength, CurrentPos : Int64);
    function ChkNewVersion (url: string; var ErrMsg: string): string;
  end;

var
  UpdateDlg: TUpdateDlg;

implementation

{$R *.lfm}

{ TUpdateDlg }

procedure TUpdateDlg.FormShow(Sender: TObject);
begin
  tmpdir:= GetTempDir;
  tmpzip:= tmpdir+ProgName+'.zip';
  if FileExists(tmpzip) then DeleteFile (tmpzip) ;
  if FileExists(tmpdir+ExeInstall) then DeleteFile (tmpdir+ExeInstall);

  if Newversion then
  begin
    SUpdate.Caption:= Format(sUpdtAvailable, [sNewVer]);  ;
    BtnUpdate.Enabled:= false;
    BtnDownload.Enabled:= true;
  end else
  begin
    SUpdate.Caption:= Format(sNoUpdtAvailable, [DefaultCaption]);
    BtnUpdate.Enabled:= false;
    BtnDownload.Enabled:= False;
  end;
end;

function TUpdateDlg.ChkNewVersion (url: string; var ErrMsg: string): string;
var
  //MyHTTPCli: TFPHTTPClient;
  A: TStringArray;
  sl: TStringList;
  s: string;
  i, p: integer;
  jRelease: TJSONData;
begin
  result:= '';
  ErrorMessage:= '';
  if length(url)=0 then url:= ChkVerUrl;
  { SSL initialization has to be done by hand here }
  {if not InitSSLInterface then
   begin
     ErrMsg:= 'NoSSLInstalled';
     ErrorMessage:=ErrMsg;
     exit;   // avoid trouble if openssl not present
   end;
   sl:= TStringList.create();
   MyHTTPCli:= TFPHTTPClient.Create(nil);
   try
     MyHTTPCli.IOTimeout:= 20000;
     MyHTTPCli.AllowRedirect:= true;
     MyHTTPCli.AddHeader('User-Agent','Mozilla 5.0 (bb84000 '+ProgName+')');
     sl.text:= MyHTTPCli.Get(url);               // Get last release   }
  // FPhttpClient above replaced with indy component to use Taurus SSL
  sl:= TStringList.create();
  try
    IdHTTP1.IOHandler:= TaurusTLSIOHandlerSocket1;
    IdHTTP1.OnWork:= nil;
    IdHTTP1.OnWorkBegin:= nil;
    IdHTTP1.OnWorkEnd:= nil;
    IdHTTP1.ReadTimeout:= 20000;
    IdHTTP1.Request.UserAgent:= 'Mozilla 5.0 (bb84000 '+ProgName+')';
    // Parse last release page to get  : <title>Release Version 0.9.1.7 - 08/04/2021 ...
    // or last release json file using api.github
    sl.Text:= IdHTTP1.Get(url);
    Application.ProcessMessages;                //let loading complete
    if Pos('//api.', url)>0 then                // Check if we use github api
    begin
      jRelease:= GetJSON(sl.text);
      s:= jRelease.FindPath('name').AsString;   // Get last version name
    end else
    begin
      if sl.Count > 0 then
      begin
        for i:= 0 to sl.Count-1 do
        begin
          p:= pos('<title>', sl.Strings[i]) ;
          if p > 0 then
          begin
            p:= pos('Version', sl.Strings[i]) ;
            if p > 0 then s:=Copy(sl.Strings[i], p, 40);
            break;
          end;
        end;
      end;
    end;
    A:= s.Split(' ');
    if length(A)>=1 then
      result:= A[1] else result:= '';
   except
    on e:Exception do
    begin
      ErrMsg:= e.message;

      //ErrorMessage:= ErrMsg;
      Result:= '';
    end;
  end;
  // if Assigned(MyHTTPCli) then MyHTTPCli.Free;
  if Assigned(sl) then sl.free;
end;

procedure TUpdateDlg.BtnDownloadClick(Sender: TObject);
var
  //HttpCli: TFPHTTPClient;
  data: TFileStream;
begin
  ErrorMessage:= '';
  try

    data:= TFileStream.Create(tmpzip, fmCreate);
    { SSL initialization has to be checked here }
    {if not InitSSLInterface then
     begin
       ErrorMessage:='NoSSLInstalled';
       exit;   // avoid trouble if openssl not present
     end;
     HttpCli:= TFPHTTPClient.Create(nil);
     HttpCli.AddHeader('User-Agent','Mozilla 5.0 (bb84000 '+ProgName+')');
     HttpCli.AllowRedirect:= True;
     HttpCli.OnDataReceived:= @DataReceived;
     HttpCli.Get (UrlInstall, data);  }
     // Above replaced with idHttp and Taurus
    IdHTTP1.OnWork:= @IdHTTP1Work;
    IdHTTP1.OnWorkBegin:= @IdHTTP1WorkBegin;
    IdHTTP1.OnWorkEnd:= @IdHTTP1WorkEnd;
    IdHTTP1.Request.UserAgent:= 'Mozilla 5.0 (bb84000 '+ProgName+')';

    IdHTTP1.Get (UrlInstall, data);
    if  data.size = 0 then
    begin
      SUpdate.Caption:= DlError;
      ErrorMessage:= DlError;
      BtnUpdate.Enabled:= False;
    end;
  except
    SUpdate.Caption:= DlError;
    ErrorMessage:= DlError;
    BtnUpdate.Enabled:= False;
  end;
  if assigned(data) then data.free;
  //if assigned(HttpCli) then HttpCli.free;
  if FileExists(tmpzip) then
  begin
    SUpdate.Caption:= sUpdtInstall;
    BtnUpdate.Enabled:= true;
    BtnDownload.Enabled:= False;
  end;
end;

procedure TUpdateDlg.IdHTTP1Work(ASender: TObject; AWorkMode: TWorkMode;
  AWorkCount: Int64);
begin
  if BytesToTransfer = 0 then // No Update File
  Exit;
  ProgressbarEx1.Position := Round((AWorkCount / BytesToTransfer) * 100);
  Application.ProcessMessages;
end;

procedure TUpdateDlg.IdHTTP1WorkBegin(ASender: TObject; AWorkMode: TWorkMode;
  AWorkCountMax: Int64);
begin
  BytesToTransfer := AWorkCountMax;
end;

procedure TUpdateDlg.IdHTTP1WorkEnd(ASender: TObject; AWorkMode: TWorkMode);
begin
  BytesToTransfer := 0;
  ProgressbarEx1.Position := 100;
end;

procedure TUpdateDlg.BtnUpdateClick(Sender: TObject);
var
   UZip: TUnZipper;
   sei: TShellExecuteInfoA;
begin
  if not FileExists(tmpzip) then
  begin
    BtnUpdate.Enabled:= False;
    close;
  end;
  UZip:= TUnZipper.Create;
  try
    UZip.FileName:= tmpzip;
    UZip.OutputPath:= tmpdir;
    uZip.UnZipFile(tmpzip, ExeInstall);
  finally
    UZip.free;
  end;
  DeleteFile(tmpzip);
  if not FileExists(tmpdir+ExeInstall) then
  begin
    SUpdate.Caption:= ZipError;
    exit;
  end;
  {$IFDEF WINDOWS}
  FillChar(sei, SizeOf(sei), 0);
  sei.cbSize := SizeOf(sei);
  sei.Wnd := Handle;
  sei.fMask := SEE_MASK_FLAG_DDEWAIT or SEE_MASK_FLAG_NO_UI;
  sei.lpVerb := 'runas';
  sei.lpFile := PAnsiChar(tmpdir+ExeInstall);
  sei.lpParameters := '';
  sei.nShow := SW_SHOWNORMAL;
  ShellExecuteExA(@sei);
  {$ENDIF}
end;

{procedure TUpDateDlg.DataReceived(Sender: TObject; const ContentLength,  CurrentPos: Int64);
var
   Barpos: Integer;
begin
  if (ContentLength > 0) then
  begin
    BarPos:= ProgressBarEx1.Min + (CurrentPos * (ProgressBarEx1.Max - ProgressBarEx1.Min)) div ContentLength;
    // Move bar only if percent has changed
    if BarpOS > ProgressBarEx1.Position then
    begin
      ProgressBarEx1.Position:= Barpos;
      ProgressBarEx1.update;
      //Label1.Caption:= FormatFloat('#,##0.0 Mo', ContentLength / 1048576)+' / '+FormatFloat('#,##0.0 Mo', CurrentPos / 1048576);
    end;
  end;

end; }


// Self localization procedure. LangFile parameter is language related ini file

procedure TUpdateDlg.Translate(LngFile: TBbInifile);

begin
  if assigned (Lngfile) then
  with LngFile do
  begin
    DefaultCaption:= ReadString('Common', 'DefaultCaption', '...');
    Caption:= Format(ReadString('UpdateDlg','Caption','Mise à jour de %s'), [DefaultCaption]);
    BtnDownload.Caption:= ReadString('UpdateDlg', 'BtnDownload.Caption', BtnDownload.Caption);
    BtnUpdate.Caption:= ReadString('UpdateDlg', 'BtnUpdate.Caption', BtnUpdate.Caption);
    BtnAbort.Caption:= ReadString('UpdateDlg', 'BtnAbort.Caption', BtnAbort.Caption);
    sUpdtAvailable:= ReadString('UpdateDlg', 'sUpdtAvailable', 'Nouvelle version %s disponible.');
    sNoUpdtAvailable:= ReadString('UpdateDlg', 'sNoUpdtAvailable', '%s est à jour');
    sUpdtInstall:= ReadString('UpdateDlg', 'sUpdtInstall',
                'Cliquer sur le bouton "Mettre à jour" pour installer la mise à jour');
    DlError:= ReadString('UpdateDlg', 'DlError', 'Erreur de téléchargement');
    ZipError:=  ReadString('UpdateDlg', 'ZipError', 'Erreur archive');
  end;
end;

Initialization

UpdateDlg:= TUpdateDlg.create(nil);

finalization

if Assigned(UpdateDlg) then UpdateDlg.Destroy;


end.

