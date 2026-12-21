unit udlgAssetPlan;

{$I ksdefs.inc}

{
  The question "these asset numbers are going to change, is that OK?" of the level merger.

  The rooms that are copied from one level into another refer to their tilesets, gradient, music and
  ambiance by number, and a number can mean a different file in the target level (see uKSAssetImport).
  The importer then gives the copied rooms a new number, the lowest one that is free in both levels.
  This dialog lists those changes before anything is copied. It is built in code, so that there is no
  .dfm / .lfm pair to keep in step.
}

interface

uses
	uKSAssetImport;





{ Shows iImporter.Changes (after iImporter.Plan()) and how many files will be copied into the target level.
  Returns true when the user confirms, false when the user goes back. }
function KSConfirmAssetPlan(iImporter: TKSAssetImporter): boolean;





implementation

uses
	SysUtils,
	Classes,
	Controls,
	Forms,
	StdCtrls;





function KSConfirmAssetPlan(iImporter: TKSAssetImporter): boolean;
var
	frm: TForm;
	lblInfo, lblFiles: TLabel;
	mChanges: TMemo;
	btnOK, btnBack: TButton;
begin
	frm := TForm.CreateNew(Application);
	try
		frm.Name := 'dlgAssetPlan';
		frm.Caption := 'Renumber assets?';
		frm.BorderStyle := bsDialog;
		frm.Position := poScreenCenter;
		frm.ClientWidth := 580;
		frm.ClientHeight := 340;

		lblInfo := TLabel.Create(frm);
		lblInfo.Name := 'lblInfo';
		lblInfo.Parent := frm;
		lblInfo.SetBounds(10, 10, 560, 76);
		lblInfo.AutoSize := false;
		lblInfo.WordWrap := true;
		lblInfo.Caption := 'The copied rooms refer to tilesets, gradients, music and ambiance by number, and these numbers ' +
			'already mean something else in the target level. They get the new numbers below (each one is the lowest ' +
			'number that is free in both levels). Nothing has been changed yet.';

		mChanges := TMemo.Create(frm);
		mChanges.Name := 'mChanges';
		mChanges.Parent := frm;
		mChanges.SetBounds(10, 92, 560, 196);
		mChanges.ReadOnly := true;
		mChanges.ScrollBars := ssVertical;
		mChanges.WordWrap := true;
		mChanges.Lines.Assign(iImporter.Changes);

		lblFiles := TLabel.Create(frm);
		lblFiles.Name := 'lblFiles';
		lblFiles.Parent := frm;
		lblFiles.SetBounds(10, 296, 310, 32);
		lblFiles.AutoSize := false;
		lblFiles.WordWrap := true;
		lblFiles.Caption := IntToStr(iImporter.PendingCount) + ' file(s) will be copied into the target level when it is saved.';

		btnOK := TButton.Create(frm);
		btnOK.Name := 'btnOK';
		btnOK.Parent := frm;
		btnOK.SetBounds(330, 304, 160, 26);
		btnOK.Caption := 'Renumber and copy';
		btnOK.Default := true;
		btnOK.ModalResult := mrOk;

		btnBack := TButton.Create(frm);
		btnBack.Name := 'btnBack';
		btnBack.Parent := frm;
		btnBack.SetBounds(500, 304, 70, 26);
		btnBack.Caption := 'Back';
		btnBack.Cancel := true;
		btnBack.ModalResult := mrCancel;

		Result := (frm.ShowModal() = mrOk);
	finally
		frm.Free();
	end;
end;





end.
