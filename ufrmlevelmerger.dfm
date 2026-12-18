object Form1: TForm1
  Left = 207
  Height = 786
  Top = 33
  Width = 1101
  Caption = 'Form1'
  ClientHeight = 786
  ClientWidth = 1101
  OnCreate = FormCreate
  OnDestroy = FormDestroy
  OnShow = FormShow
  object edLevel1Path: TEdit
    Left = 91
    Height = 23
    Top = 48
    Width = 480
    OnChange = edLevel1PathChange
    TabOrder = 0
  end
  object btnSelLevel1Path: TButton
    Left = 8
    Height = 25
    Top = 46
    Width = 75
    Caption = 'Select Level1'
    OnClick = btnSelLevel1PathClick
    TabOrder = 1
  end
  object edLevel2Path: TEdit
    Left = 91
    Height = 23
    Top = 80
    Width = 480
    TabOrder = 2
  end
  object btnSelLevel2Path: TButton
    Left = 8
    Height = 25
    Top = 78
    Width = 75
    Caption = 'Select Level2'
    OnClick = btnSelLevel2PathClick
    TabOrder = 3
  end
  object edKSPath: TEdit
    Left = 91
    Height = 23
    Top = 10
    Width = 480
    OnChange = edKSPathChange
    TabOrder = 4
    Text = 'C:\Games\Knytt Stories\'
  end
  object btnSelKSDir: TButton
    Left = 8
    Height = 25
    Top = 10
    Width = 75
    Caption = 'Select KSDir'
    OnClick = btnSelKSDirClick
    TabOrder = 5
  end
  object rv1: TKSRoomView
    Left = 8
    Height = 290
    Top = 112
    Width = 650
    ShowNeighbors = True
    BackgroundVisible = True
  end
  object rv2: TKSRoomView
    Left = 8
    Height = 290
    Top = 408
    Width = 650
    ShowNeighbors = True
    BackgroundVisible = True
  end
  object btnOpenLevel1: TButton
    Left = 576
    Height = 25
    Top = 46
    Width = 75
    Caption = 'Open'
    OnClick = btnOpenLevel1Click
    TabOrder = 6
  end
  object btnOpenLevel2: TButton
    Left = 576
    Height = 25
    Top = 78
    Width = 75
    Caption = 'Open'
    OnClick = btnOpenLevel2Click
    TabOrder = 7
  end
  object mLog: TMemo
    Left = 8
    Height = 77
    Top = 704
    Width = 1087
    Font.Charset = EASTEUROPE_CHARSET
    Font.Color = clBlack
    Font.Height = -11
    Font.Name = 'Segoe UI'
    Font.Pitch = fpVariable
    ParentFont = False
    ScrollBars = ssAutoVertical
    TabOrder = 8
  end
  object mvLevel1: TKSMapView
    Left = 664
    Height = 240
    Top = 112
    Width = 144
    MapStyle = msOriginal
    HighlightCenter = True
    AllowMultiSelect = True
    OnGoToRoom = mvLevel1GoToRoom
    OnMouseUp = mvLevel1MouseUp
  end
  object btnDupl: TButton
    Left = 664
    Height = 25
    Top = 368
    Width = 75
    Caption = 'Join 1->2'
    OnClick = btnDuplClick
    TabOrder = 9
  end
  object mvLevel2: TKSMapView
    Left = 672
    Height = 240
    Top = 416
    Width = 144
    MapStyle = msOriginal
    HighlightCenter = True
    AllowMultiSelect = True
    OnGoToRoom = mvLevel2GoToRoom
    OnRoomSelectionChanged = mvLevel2RoomSelectionChanged
    OnMouseUp = mvLevel2MouseUp
  end
  object pProgress: TPanel
    Left = 664
    Height = 55
    Top = 48
    Width = 424
    Anchors = [akTop, akLeft, akRight]
    BevelInner = bvLowered
    ClientHeight = 55
    ClientWidth = 424
    TabOrder = 10
    Visible = False
    object lProgress: TLabel
      Left = 4
      Height = 33
      Top = 2
      Width = 416
      Anchors = [akTop, akLeft, akRight]
      AutoSize = False
      ParentColor = False
      WordWrap = True
    end
    object pbMain: TProgressBar
      Left = 2
      Height = 15
      Top = 37
      Width = 420
      TabOrder = 0
    end
  end
  object btnText: TButton
    Left = 808
    Height = 25
    Top = 112
    Width = 75
    OnClick = btnTextClick
    TabOrder = 11
  end
  object btnSave: TButton
    Left = 741
    Height = 25
    Top = 368
    Width = 75
    Caption = 'Save'
    OnClick = btnSaveClick
    TabOrder = 12
  end
end
