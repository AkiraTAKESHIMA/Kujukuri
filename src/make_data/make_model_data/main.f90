program main
  use lib_const
  use lib_base
  use lib_log
  use lib_io
  use c1_const
  use c3_joint_const, only: &
    DGT_CATMID_MAX, &
    MESHTYPE__JFLW
  use mod_model_data, only: &
    makeModelNetworkData, &
    makeRiverSurface, &
    makeModelCrossSectionData
  implicit none
  character(CLEN_KEY) :: task

  character(DGT_CATMID_MAX) :: id
  character(CLEN_KEY) :: meshType
  character(CLEN_KEY) :: resl
  real(8) :: leng
  character(CLEN_PATH) :: modelNetworkName
  character(CLEN_PATH) :: crossSectionName

  call logbgn('make_model_data', 'program')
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

  ! Main Step 1. Make model network data
  !-------------------------------------------------------------
  case( 'makeModelNetworkData' )
    call addarg('productName', 's', 'Name of the product of this process')
    call addarg('leng', 0.d0, 'Standard length of divided sections [m]')
    call addarg('-id', '', '', .false., 'Network id')
    call parsearg()

    modelNetworkName = arg_char('productName')
    leng = arg_dble('leng')
    id = arg_char('-id')

    call makeModelNetworkData(modelNetworkName, leng, id)

  ! Main Step 2. Make cross section data of model network
  !-------------------------------------------------------------
  case( 'makeModelCrossSectionData' )
    call addarg('modelNetworkName', 's', 'Model network name')
    call addarg('crossSectionName', 's', 'Name of the river cross section')
    call addarg('-id', '', '', .false., 'Network id')
    call parsearg()

    modelNetworkName = arg_char('modelNetworkName')
    crossSectionName = arg_char('crossSectionName')
    id = arg_char('-id')

    call makeModelCrossSectionData(&
      modelNetworkName, crossSectionName, id &
    )

  ! Main Step 2. Make river surface data
  !-------------------------------------------------------------
  case( 'makeRiverSurface' )
    !call addarg('meshType', 's', 'Mesh type [J-FlwDir]')
    !call addarg('resl', 's', 'Mesh resolution')
    call addarg('modelNetworkName', 's', 'Model network name')
    call addarg('crossSectionName', 's', 'Name of the river cross section')
    call addarg('-id', '', '', .false., 'Network id')
    call parsearg()

    !meshType = arg_char('meshType')
    !resl = arg_char('resl')
    meshType = MESHTYPE__JFLW
    resl = RESOLUTION__1SEC
    modelNetworkName = arg_char('modelNetworkName')
    crossSectionName = arg_char('crossSectionName')
    id = arg_char('-id')

    call makeRiverSurface(&
      meshType, resl, modelNetworkName, crossSectionName, id &
    )

  ! 
  !-------------------------------------------------------------
  case default
    call errend(ERROR_CODE__VALUE, 'task == '//str(task))
  endselect
  !-------------------------------------------------------------
  call logret()
end program main
