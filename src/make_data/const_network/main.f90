program main
  use lib_const
  use lib_base
  use lib_log
  use lib_io
  use c3_joint_const, only: &
    DGT_CATMID_MAX
  use mod_calc_watsys_corresp, only: &
    calcWatsysAreas           , &
    makeWsCodeRemappingTables , &
    mergeWsCodeRemappingTables, &
    calcWatsysCorresp
  use mod_make_handy_data, only: &
    makeWsCodeMasks       , &
    divideStrrankIntoTiles
  use mod_eval_wscode, only: &
    evalWsCodeConsistency
  use mod_connect_channels, only: &
    connectChannels    , &
    postConnectChannels
  use mod_separate_networks, only: &
    separateNetworks        , &
    makeSeparatedNetworkData
  use mod_eval_basin, only: &
    calcNetworkBasinIntersections, &
    evalNetworkBasinConsistencies
  implicit none
  character(CLEN_KEY) :: task

  character(DGT_CATMID_MAX) :: id
  character(CLEN_KEY) :: region

  call logbgn('const_network', 'program')
  !-------------------------------------------------------------
  ! Read arguments
  !-------------------------------------------------------------
  call addarg('task', 's', '')

  call parsearg(iend=1)

  task = arg_char('task')
  !-------------------------------------------------------------
  ! 
  !-------------------------------------------------------------
  selectcase( task )

  ! Main Step 1. Reconstruct networks
  !-------------------------------------------------------------
  case( 'connectChannels' )
    call connectChannels()

  case( 'postConnectChannels' )
    call postConnectChannels()

  case( 'separateNetworks' )
    call addarg('-tmpid', '', '', .false., 'Temporal network id')
    call parsearg()

    id = arg_char('-tmpid')

    call separateNetworks(id)

  case( 'makeSeparatedNetworkData' )
    call addarg('-id', '', '', .false., 'Network id')
    call parsearg()

    id = arg_char('-id')

    call makeSeparatedNetworkData(id)

  ! Sub Step 1. Finding correspondent NLNI water systems for 
  !   each J-FlwDir basin
  !-------------------------------------------------------------
  case( 'calcWatsysAreas' )
    call calcWatsysAreas()

  case( 'makeWsCodeRemappingTables' )
    call makeWsCodeRemappingTables()

  case( 'mergeWsCodeRemappingTables' )
    call mergeWsCodeRemappingTables()

  case( 'calcWatsysCorresp' )
    call calcWatsysCorresp()

  ! Sub Step 2. Evaluate consistency between StrRank wsCode
  !   and wsCode mesh of NLNI
  !-------------------------------------------------------------
  case( 'makeWsCodeMasks' )
    call makeWsCodeMasks()

  case( 'divideStrrankIntoTiles' )
    call divideStrrankIntoTiles()

  case( 'evalWsCodeConsistency' )
    call addarg('region', 's', 'Region name ["Hokkaido", "Honshu", "Shikoku", "Kyushu", "Okinawa"]')
    call parsearg()

    region = arg_char('region')

    call evalWsCodeConsistency(region)

  ! Sub Step 3. Calc. relations of Strrank channels and 
  !   FlwDir basins
  !-------------------------------------------------------------
  case( 'calcNetworkBasinIntersections' )
    call calcNetworkBasinIntersections()

  case( 'evalNetworkBasinConsistencies' )
    call evalNetworkBasinConsistencies()

  ! ERROR
  !-------------------------------------------------------------
  case default
    call errend(ERROR_CODE__VALUE, 'task == '//str(task))
  endselect
  !-------------------------------------------------------------
  call logret()
end program main
