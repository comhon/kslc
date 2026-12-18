
unit uMultiEvent;

{$I ksdefs.inc}

interface

uses
	Classes;





type
	TMultiEventListener = procedure(Sender: TObject) of object;

	TMultiEvent = class
	protected
		fNumListeners: integer;
		fCapListeners: integer;
		fListener: array of TMultiEventListener;
	public
		constructor Create();
		destructor  Destroy(); override;
		procedure   Clear();

		procedure Add(iListener: TMultiEventListener);
		procedure Del(iListener: TMultiEventListener);

		procedure Trigger(iSender: TObject);

		property NumListeners: integer read fNumListeners;
	end;

















implementation





constructor TMultiEvent.Create();
begin
	inherited Create();
	fNumListeners := 0;
	fCapListeners := 0;
end;





destructor  TMultiEvent.Destroy();
begin
	Clear();
	inherited Destroy();
end;





procedure TMultiEvent.Clear();
begin
	SetLength(fListener, 0);
	fNumListeners := 0;
	fCapListeners := 0;
end;





procedure TMultiEvent.Add(iListener: TMultiEventListener);
var
	cap: integer;
begin
	if (fNumListeners >= fCapListeners) then
	begin
		cap := fNumListeners + fNumListeners div 2 + 8;		// 0, 8, 20, 38, 65, ...
		SetLength(fListener, cap);
		fCapListeners := cap;
	end;
	fListener[fNumListeners] := iListener;;
	fNumListeners := fNumListeners + 1;
end;





procedure TMultiEvent.Del(iListener: TMultiEventListener);
var
	i, j: integer;
begin
	// A listener is a method pointer (code + object): both halves have to match. The previous version
	// compared the addresses of the array slot and of the parameter, which never match, so nothing was
	// ever removed (and later it was short-circuited by an Exit) - destroyed views stayed registered and
	// the next Changed() called into freed objects.
	for i := 0 to fNumListeners - 1 do
	begin
		if (
			(TMethod(fListener[i]).Code = TMethod(iListener).Code) and
			(TMethod(fListener[i]).Data = TMethod(iListener).Data)
		) then
		begin
			// keep the order, so that a removal during Trigger() doesn't reshuffle the list
			for j := i to fNumListeners - 2 do
			begin
				fListener[j] := fListener[j + 1];
			end;
			fNumListeners := fNumListeners - 1;
			Exit;
		end;
	end;		// for i - Listener[]
end;





procedure TMultiEvent.Trigger(iSender: TObject);
var
	i: integer;
	cur: TMultiEventListener;
begin
	i := 0;
	while (i < fNumListeners) do
	begin
		cur := fListener[i];
		cur(iSender);
		// a listener may unregister itself (or another one) while being called
		if (
			(i < fNumListeners) and
			(TMethod(fListener[i]).Code = TMethod(cur).Code) and
			(TMethod(fListener[i]).Data = TMethod(cur).Data)
		) then
		begin
			i := i + 1;
		end;
	end;
end;





end.
