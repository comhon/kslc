program KSLC;

// Delphi project of KSLC (Delphi 6 and newer). The Lazarus project is KSLC.lpi / KSLC.lpr, the body
// of the program is shared, see KSLCMain.inc. Build notes: BUILD-DELPHI.md

{$I ksdefs.inc}

{%File 'Todo.txt'}

uses
	Windows,
	Forms,
	Dialogs,
	Controls,
	SysUtils,
	Classes,
	ShellAPI,
	uKSShell,
	ufrmMain in 'ufrmMain.pas' {frmMain},
	uKSRepresentations in 'uKSRepresentations.pas',
	ufrmViewPowerups in 'ufrmViewPowerups.pas' {frmViewPowerups},
	uPowerupList in 'uPowerupList.pas',
	uSettings in 'uSettings.pas',
	uWallSwimChecker in 'uWallSwimChecker.pas',
	uKSObjects in 'uKSObjects.pas',
	ufrmWallSwimList in 'ufrmWallSwimList.pas' {frmWallSwimList},
	uKSLog in 'uKSLog.pas',
	udlgAbout in 'udlgAbout.pas' {dlgAbout},
	udlgSettings in 'udlgSettings.pas' {dlgSettings},
	uKSObjPass in 'uKSObjPass.pas',
	uVectors in 'uVectors.pas',
	uRoomDuplicator in 'uRoomDuplicator.pas',
	udlgDuplicateRooms in 'udlgDuplicateRooms.pas' {dlgDuplicateRooms},
	uPassFilterCalc in 'uPassFilterCalc.pas',
	uKSMapView in 'uKSMapView.pas',
	udlgMultiRoomParam in 'udlgMultiRoomParam.pas' {dlgMultiRoomParam},
	uReachCalc in 'uReachCalc.pas',
	ufrmShiftList in 'ufrmShiftList.pas' {frmShiftList},
	uWebVersionCheckThread in 'uWebVersionCheckThread.pas',
	udlgInstalledLevelList in 'udlgInstalledLevelList.pas' {dlgInstalledLevel},
	ufrmShiftsToHere in 'ufrmShiftsToHere.pas' {frmShiftsToHere},
	uMultiEvent in 'uMultiEvent.pas',
	uKSRoomView in 'uKSRoomView.pas',
	{$IFDEF KS_JCL}
	JclDebug,
	JclHookExcept,
	{$ENDIF}
	uKSPixMap in 'uKSPixMap.pas',
	uKSImageIO in 'uKSImageIO.pas';

{$R *.res}

{$I KSLCMain.inc}
