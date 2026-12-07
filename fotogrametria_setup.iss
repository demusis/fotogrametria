; Script Inno Setup Gerado Automaticamente
[Setup]
AppName=Fotogrametria
AppVersion=1.5.4
AppPublisher=POLITEC-MT
DefaultDirName={autopf}\Fotogrametria
DefaultGroupName=Fotogrametria
OutputDir=G:\Meu Drive\Perícia\POLITEC\fotogrametria\instalador
OutputBaseFilename=Fotogrametria_Setup_1.5.4
SetupIconFile=G:\Meu Drive\Perícia\POLITEC\fotogrametria\assets\icon.ico
Compression=lzma2/ultra64
SolidCompression=yes
WizardStyle=modern
ArchitecturesAllowed=x64
ArchitecturesInstallIn64BitMode=x64

[Files]
Source: "G:\Meu Drive\Perícia\POLITEC\fotogrametria\dist\Fotogrametria.exe"; DestDir: "{app}"; Flags: ignoreversion

[Icons]
Name: "{group}\Fotogrametria"; Filename: "{app}\Fotogrametria.exe"; WorkingDir: "{app}"
Name: "{commondesktop}\Fotogrametria"; Filename: "{app}\Fotogrametria.exe"; WorkingDir: "{app}"

[Run]
Filename: "{app}\Fotogrametria.exe"; Description: "Executar Fotogrametria"; Flags: nowait postinstall skipifsilent

[Code]
procedure CurStepChanged(CurStep: TSetupStep);
begin
  if CurStep = ssPostInstall then
  begin
    MsgBox('ATENÇÃO: INSTALAÇÃO CONCLUÍDA!' + #13#10 + #13#10 + 'Para que a geração de laudos em PDF funcione perfeitamente, é necessário ter o formatador de texto acadêmico (MiKTeX) instalado neste computador.' + #13#10 + #13#10 + 'Se você ainda não possui o MiKTeX, baixe e instale gratuitamente acessando: https://miktex.org/download' + #13#10 + #13#10 + 'Lembre-se de instalar mantendo as configurações padrão.', mbInformation, MB_OK);
  end;
end;
