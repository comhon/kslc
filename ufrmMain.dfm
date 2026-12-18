object frmMain: TfrmMain
  Left = 128
  Height = 600
  Top = 128
  Width = 967
  BorderIcons = [biSystemMenu, biMinimize]
  Caption = 'Knytt Stories Level Composer'
  ClientHeight = 576
  ClientWidth = 967
  Color = clBtnFace
  Constraints.MinHeight = 600
  Constraints.MinWidth = 900
  Font.Color = clWindowText
  Font.Height = -11
  Font.Name = 'MS Sans Serif'
  KeyPreview = True
  Menu = mMain
  OnClose = FormClose
  OnCreate = FormCreate
  OnKeyDown = FormKeyDown
  OnMouseWheel = FormMouseWheel
  OnShow = FormShow
  Position = poDefaultPosOnly
  Scaled = False
  object sbMain: TStatusBar
    Left = 0
    Height = 18
    Top = 558
    Width = 967
    Panels = <    
      item
        Width = 80
      end    
      item
        Width = 250
      end    
      item
        Width = 80
      end    
      item
        Width = 70
      end    
      item
        Width = 50
      end>
    SimplePanel = False
    SizeGrip = False
  end
  object pcMain: TPageControl
    Left = 0
    Height = 558
    Top = 0
    Width = 967
    TabStop = False
    ActivePage = tsTiles
    Align = alClient
    TabIndex = 0
    TabOrder = 2
    OnChange = pcMainChange
    object tsTiles: TTabSheet
      Caption = 'T&iles'
      ClientHeight = 530
      ClientWidth = 957
      object rvMain: TKSRoomView
        Left = 0
        Height = 290
        Top = 0
        Width = 650
        ShowNeighbors = True
        BackgroundVisible = True
        OnMouseDown = rvMainMouseDown
        OnMouseUp = rvMainMouseUp
        OnMouseMove = rvMainMouseMove
      end
      object imgTileBg: TImage
        Left = 376
        Height = 24
        Top = 286
        Width = 192
        Anchors = [akLeft, akBottom]
      end
      object tvMainA: TKSTilesetView
        Left = 0
        Height = 192
        Top = 310
        Width = 384
        BgColor1 = 1721939
        BgColor2 = 1526361
        Anchors = [akLeft, akBottom]
        OnMouseDown = tvMainMouseDown
        OnMouseUp = tvMainMouseUp
        OnMouseMove = tvMainMouseMove
      end
      object imgLayers: TImage
        Left = 132
        Height = 24
        Top = 290
        Width = 240
        OnMouseDown = imgLayersMouseDown
      end
      object tvMainB: TKSTilesetView
        Tag = 1
        Left = 386
        Height = 192
        Top = 310
        Width = 384
        BgColor1 = 1721939
        BgColor2 = 1526361
        Anchors = [akLeft, akBottom]
        OnMouseDown = tvMainMouseDown
        OnMouseUp = tvMainMouseUp
        OnMouseMove = tvMainMouseMove
      end
      object lTilesetA: TLabel
        Left = 0
        Height = 22
        Top = 286
        Width = 126
        Anchors = [akLeft, akBottom]
        AutoSize = False
        Caption = 'TilesetA: 255'
        Font.Color = clWindowText
        Font.Height = -20
        Font.Name = 'Arial'
        ParentFont = False
        OnMouseDown = lTilesetMouseDown
      end
      object lTilesetB: TLabel
        Tag = 1
        Left = 644
        Height = 22
        Top = 286
        Width = 126
        Anchors = [akLeft, akBottom]
        AutoSize = False
        Caption = 'TilesetB: 255'
        Font.Color = clWindowText
        Font.Height = -20
        Font.Name = 'Arial'
        ParentFont = False
        OnMouseDown = lTilesetMouseDown
      end
      object mvMainSmall: TKSMapView
        Left = 751
        Height = 285
        Top = 0
        Width = 198
        MapStyle = msOriginal
        HighlightCenter = True
        AllowMultiSelect = True
        OnGoToRoom = MapGotoRoom
        OnRoomSelectionChanged = mvMainSmallRoomSelectionChanged
        Anchors = [akTop, akLeft, akRight, akBottom]
        PopupMenu = pmMap
      end
      object ocMain: TKSObjectChooser
        Left = 650
        Height = 290
        Top = 0
        Width = 100
        Bank = 2
        Obj = 2
      end
      object imgPowerups: TImage
        Left = 4
        Height = 24
        Top = 360
        Width = 288
        OnMouseDown = imgPowerupsMouseDown
      end
      object lPowerupSelect: TLabel
        Left = 4
        Height = 14
        Top = 344
        Width = 239
        Caption = 'Select powerups that should be accessible:'
        Visible = False
      end
      object mKnyttScriptSmall: TMemo
        Left = 772
        Height = 215
        Top = 287
        Width = 177
        Anchors = [akLeft, akRight, akBottom]
        OnChange = mKnyttScriptSmallChange
        ScrollBars = ssBoth
        TabOrder = 0
        WordWrap = False
      end
    end
    object tsLargeMap: TTabSheet
      Caption = 'Large&Map'
      ClientHeight = 530
      ClientWidth = 957
      ImageIndex = 2
      object mvMainLarge: TKSMapView
        Left = 0
        Height = 530
        Top = 0
        Width = 957
        MapStyle = msOriginal
        HighlightCenter = True
        AllowMultiSelect = True
        OnGoToRoom = mvMainLargeGoToRoom
        OnRoomSelectionChanged = mvMainLargeRoomSelectionChanged
        Align = alClient
        PopupMenu = pmMap
      end
    end
    object tsKnyttScript: TTabSheet
      Caption = 'Knytt&Script'
      ClientHeight = 530
      ClientWidth = 957
      ImageIndex = 1
      object mKnyttScript: TMemo
        Left = 0
        Height = 530
        Top = 0
        Width = 333
        Align = alClient
        OnChange = mKnyttScriptChange
        TabOrder = 0
      end
      object sbKnyttScript: TScrollBox
        Left = 333
        Height = 530
        Top = 0
        Width = 624
        HorzScrollBar.Page = 362
        VertScrollBar.Page = 238
        Align = alRight
        ClientHeight = 526
        ClientWidth = 620
        TabOrder = 1
        object lTODO1: TLabel
          Left = 224
          Height = 14
          Top = 224
          Width = 138
          Caption = 'TODO: KSManager-like UI'
        end
      end
    end
    object tsLog: TTabSheet
      Caption = 'Log'
      ClientHeight = 530
      ClientWidth = 957
      ImageIndex = 3
      object mLog: TMemo
        Left = 0
        Height = 530
        Top = 0
        Width = 957
        Align = alClient
        ReadOnly = True
        ScrollBars = ssBoth
        TabOrder = 0
      end
    end
  end
  object pProgress: TPanel
    Left = 12
    Height = 55
    Top = 120
    Width = 937
    Anchors = [akTop, akLeft, akRight]
    BevelInner = bvLowered
    ClientHeight = 55
    ClientWidth = 937
    TabOrder = 1
    Visible = False
    object lProgress: TLabel
      Left = 2
      Height = 29
      Top = 2
      Width = 929
      Anchors = [akTop, akLeft, akRight]
      AutoSize = False
      WordWrap = True
    end
    object pbMain: TProgressBar
      Left = 2
      Height = 16
      Top = 33
      Width = 929
      Anchors = [akLeft, akRight, akBottom]
      TabOrder = 0
    end
  end
  object alMain: TActionList
    Left = 24
    Top = 72
    object actViewLog: TAction
      Category = 'View'
      Caption = 'Log'
    end
    object actFileNew: TAction
      Category = 'File'
      Caption = '&New'
      ShortCut = 16462
    end
    object actFileOpen: TAction
      Category = 'File'
      Caption = '&Open...'
      OnExecute = actFileOpenExecute
      ShortCut = 24655
    end
    object actFileSave: TAction
      Category = 'File'
      Caption = '&Save'
      OnExecute = actFileSaveExecute
      ShortCut = 16467
    end
    object actFileSaveAs: TAction
      Category = 'File'
      Caption = 'Sa&ve as...'
      OnExecute = actFileSaveAsExecute
    end
    object actFileExit: TAction
      Category = 'File'
      Caption = 'E&xit'
      OnExecute = actFileExitExecute
      ShortCut = 32856
    end
    object actCheckWallSwim: TAction
      Category = 'Checks'
      Caption = 'Possible Wall-swimming'
      OnExecute = actCheckWallSwimExecute
    end
    object actCheckL3Grass: TAction
      Category = 'Checks'
      Caption = 'L3 Grass'
      OnExecute = actCheckL3GrassExecute
    end
    object actViewPowerups: TAction
      Category = 'View'
      Caption = 'All powerups'
      OnExecute = actViewPowerupsExecute
    end
    object actCheckUnassignedEvents: TAction
      Category = 'Checks'
      Caption = 'Unassigned Events'
      OnExecute = actCheckUnassignedEventsExecute
    end
    object actHelpHelp: TAction
      Category = 'Help'
      Caption = 'Show help...'
    end
    object actHelpAbout: TAction
      Category = 'Help'
      Caption = 'About...'
      OnExecute = actHelpAboutExecute
    end
    object actToolsDuplicateAllRooms: TAction
      Category = 'Tools'
      Caption = 'Duplicate all rooms...'
      OnExecute = actToolsDuplicateAllRoomsExecute
    end
    object actToolsMultiRoomParam: TAction
      Category = 'Tools'
      Caption = 'Multi-room change param...'
      OnExecute = actToolsMultiRoomParamExecute
    end
    object actViewShifts: TAction
      Category = 'View'
      Caption = 'All shifts'
      OnExecute = actViewShiftsExecute
    end
    object actFileOpenInstalled: TAction
      Category = 'File'
      Caption = 'Open installed level...'
      OnExecute = actFileOpenInstalledExecute
      ShortCut = 16463
    end
    object actFollowShiftA: TAction
      Category = 'GoTo'
      Caption = 'Follow Shift A'
      OnExecute = actFollowShiftExecute
    end
    object actFollowShiftB: TAction
      Tag = 1
      Category = 'GoTo'
      Caption = 'Follow Shift B'
      OnExecute = actFollowShiftExecute
    end
    object actFollowShiftC: TAction
      Tag = 2
      Category = 'GoTo'
      Caption = 'Follow Shift C'
      OnExecute = actFollowShiftExecute
    end
    object actViewShiftsLeadingHere: TAction
      Category = 'View'
      Caption = 'Shifts Leading Here'
      OnExecute = actViewShiftsLeadingHereExecute
    end
    object actViewLayBkg: TAction
      Tag = -1
      Category = 'Layer'
      Caption = 'Gradient image'
      Checked = True
      OnExecute = actViewLayExecute
    end
    object actViewLay0: TAction
      Category = 'Layer'
      Caption = 'Layer 0 - background tile'
      Checked = True
      OnExecute = actViewLayExecute
    end
    object actViewLay1: TAction
      Tag = 1
      Category = 'Layer'
      Caption = 'Layer 1 - background tile'
      Checked = True
      OnExecute = actViewLayExecute
    end
    object actViewLay2: TAction
      Tag = 2
      Category = 'Layer'
      Caption = 'Layer 2 - background tile'
      Checked = True
      OnExecute = actViewLayExecute
    end
    object actViewLay3: TAction
      Tag = 3
      Category = 'Layer'
      Caption = 'Layer 3 - collision tile'
      Checked = True
      OnExecute = actViewLayExecute
    end
    object actViewLay4: TAction
      Tag = 4
      Category = 'Layer'
      Caption = 'Layer 4 - background sprite'
      Checked = True
      OnExecute = actViewLayExecute
    end
    object actViewLay5: TAction
      Tag = 5
      Category = 'Layer'
      Caption = 'Layer 5 - background sprite'
      Checked = True
      OnExecute = actViewLayExecute
    end
    object actViewLay6: TAction
      Tag = 6
      Category = 'Layer'
      Caption = 'Layer 6 - foreground sprite'
      Checked = True
      OnExecute = actViewLayExecute
    end
    object actViewLay7: TAction
      Tag = 7
      Category = 'Layer'
      Caption = 'Layer 7 - foreground sprite'
      Checked = True
      OnExecute = actViewLayExecute
    end
    object actViewLayPass: TAction
      Tag = 8
      Category = 'Layer'
      Caption = 'Passability mask'
      OnExecute = actViewLayExecute
    end
    object actViewSettings: TAction
      Category = 'View'
      Caption = 'Settings...'
      OnExecute = actViewSettingsExecute
    end
    object actGotoX1000Y1000: TAction
      Category = 'GoTo'
      Caption = 'x1000 y1000'
      OnExecute = actGotoX1000Y1000Execute
    end
    object actGotoLevelStart: TAction
      Category = 'GoTo'
      Caption = 'Level start'
      OnExecute = actGotoLevelStartExecute
    end
    object actToolsTestLevel: TAction
      Category = 'Tools'
      Caption = 'Test-play level'
      OnExecute = actToolsTestLevelExecute
    end
    object actToolsSetStartPos: TAction
      Category = 'Tools'
      Caption = 'Set start position'
      OnExecute = actToolsSetStartPosExecute
    end
  end
  object mMain: TMainMenu
    Left = 108
    Top = 72
    object miFile: TMenuItem
      Caption = '&File'
      object miFileNew: TMenuItem
        Action = actFileNew
      end
      object miFileOpen: TMenuItem
        Action = actFileOpen
      end
      object miFileOpenInstalled: TMenuItem
        Action = actFileOpenInstalled
      end
      object miFileSave: TMenuItem
        Action = actFileSave
      end
      object miFileSaveAs: TMenuItem
        Action = actFileSaveAs
      end
      object N5: TMenuItem
        Caption = '-'
      end
      object miFileMRU1: TMenuItem
        Tag = 1
        Visible = False
        OnClick = miMRUClick
      end
      object miFileMRU2: TMenuItem
        Tag = 2
        Visible = False
        OnClick = miMRUClick
      end
      object miFileMRU3: TMenuItem
        Tag = 3
        Visible = False
        OnClick = miMRUClick
      end
      object miFileMRU4: TMenuItem
        Tag = 4
        Visible = False
        OnClick = miMRUClick
      end
      object miFileMRU5: TMenuItem
        Tag = 5
        Visible = False
        OnClick = miMRUClick
      end
      object N2: TMenuItem
        Caption = '-'
      end
      object miFileExit: TMenuItem
        Action = actFileExit
      end
    end
    object miLayer: TMenuItem
      Caption = '&Layer'
      object Gradientimage1: TMenuItem
        Action = actViewLayBkg
      end
      object Layer0background1: TMenuItem
        Action = actViewLay0
      end
      object actViewLay11: TMenuItem
        Action = actViewLay1
      end
      object actViewLay21: TMenuItem
        Action = actViewLay2
      end
      object actViewLay31: TMenuItem
        Action = actViewLay3
      end
      object actViewLay41: TMenuItem
        Action = actViewLay4
      end
      object actViewLay51: TMenuItem
        Action = actViewLay5
      end
      object actViewLay61: TMenuItem
        Action = actViewLay6
      end
      object actViewLay71: TMenuItem
        Action = actViewLay7
      end
      object actViewLayPass1: TMenuItem
        Action = actViewLayPass
      end
      object N7: TMenuItem
        Caption = '-'
      end
      object miLayerPassColorScheme: TMenuItem
        Caption = 'Passability color scheme'
        Enabled = False
        object miLayerPassRed: TMenuItem
          Caption = 'Red / Orange / Green'
        end
      end
    end
    object miGoTo: TMenuItem
      Caption = 'GoTo'
      object Levelstart1: TMenuItem
        Action = actGotoLevelStart
      end
      object x1000y10001: TMenuItem
        Action = actGotoX1000Y1000
      end
      object N8: TMenuItem
        Caption = '-'
      end
      object FollowShiftA1: TMenuItem
        Action = actFollowShiftA
      end
      object FollowShiftB1: TMenuItem
        Action = actFollowShiftB
      end
      object FollowShiftC1: TMenuItem
        Action = actFollowShiftC
      end
    end
    object miView: TMenuItem
      Caption = '&View'
      object Log1: TMenuItem
        Action = actViewLog
      end
      object N1: TMenuItem
        Caption = '-'
      end
      object ShiftsLeadingHere1: TMenuItem
        Action = actViewShiftsLeadingHere
      end
      object N6: TMenuItem
        Caption = '-'
      end
      object miViewPowerups: TMenuItem
        Action = actViewPowerups
      end
      object Shifts1: TMenuItem
        Action = actViewShifts
      end
      object N4: TMenuItem
        Caption = '-'
      end
      object miViewSettings: TMenuItem
        Action = actViewSettings
      end
    end
    object miCheck: TMenuItem
      Caption = '&Check'
      ShortCut = 32856
      object miCheckWallSwim: TMenuItem
        Action = actCheckWallSwim
      end
      object miCheckL3Grass: TMenuItem
        Action = actCheckL3Grass
      end
      object miCheckUnassignedEvents: TMenuItem
        Action = actCheckUnassignedEvents
      end
    end
    object miTools: TMenuItem
      Caption = '&Tools'
      object miToolsDuplicateAllRooms: TMenuItem
        Action = actToolsDuplicateAllRooms
      end
      object miToolsMultiRoomParam: TMenuItem
        Action = actToolsMultiRoomParam
      end
      object N9: TMenuItem
        Caption = '-'
      end
      object Setstartposition1: TMenuItem
        Action = actToolsSetStartPos
      end
      object N10: TMenuItem
        Caption = '-'
      end
      object estlevelinKS1: TMenuItem
        Action = actToolsTestLevel
      end
    end
    object miHelp: TMenuItem
      Caption = '&Help'
      object miHelpShowHelp: TMenuItem
        Action = actHelpHelp
      end
      object N3: TMenuItem
        Caption = '-'
      end
      object miHelpAbout: TMenuItem
        Action = actHelpAbout
      end
    end
  end
  object pmMap: TPopupMenu
    Left = 232
    Top = 80
    object Selectedrooms1: TMenuItem
      Caption = 'Selected rooms:'
      Enabled = False
    end
    object pmiDuplicate: TMenuItem
      Caption = '    Duplicate...'
      OnClick = pmiDuplicateClick
    end
    object pmiChangeParams: TMenuItem
      Caption = '    Change parameters...'
      OnClick = pmiChangeParamsClick
    end
  end
end
