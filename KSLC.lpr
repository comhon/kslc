program KSLC;

{$I ksdefs.inc}

{$IFDEF KS_UNIX}
	{$DEFINE UseCThreads}
{$ENDIF}

{%File 'Todo.txt'}

uses
	{$IFDEF UseCThreads} cthreads,{$ENDIF}
	Interfaces,
	Forms,
	Dialogs,
	Controls,
	SysUtils,
	Classes,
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
	uKSPixMap in 'uKSPixMap.pas',
	uKSImageIO in 'uKSImageIO.pas';

{$R *.res}

{$I KSLCMain.inc}
