program KSLCMerge;

// Delphi project of the level merger (Delphi 6 and newer). The Lazarus project is KSLCMerge.lpi.
// Like the Lazarus version it does all its work (asking for the two levels, merging, saving)
// while the main form is being created and then ends without running the message loop.

{$I ksdefs.inc}

uses
	Forms,
	ufrmLevelMerger in 'ufrmlevelmerger.pas' {Form1},
	uKSRepresentations in 'uKSRepresentations.pas',
	udlgDuplicateRooms in 'udlgDuplicateRooms.pas' {dlgDuplicateRooms},
	udlgRoomView in 'udlgroomview.pas' {dlgRoomView};

{$R *.res}

begin
	Application.Initialize;
	Application.CreateForm(TForm1, Form1);
	Application.CreateForm(TdlgRoomView, dlgRoomView);
	//Application.Run;
end.
