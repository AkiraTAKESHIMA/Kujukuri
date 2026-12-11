program main
  use lib_const
  use lib_base
  use lib_log
  use lib_io
  use c3_joint_const, only: &
    DGT_CATMID_MAX, &
    MESHTYPE__JFLW
  use mod_make_model_data, only: &
    makeModelNetworkData, &
    calcMeshIntersections, &
    makeModelCrossSectionData
  implicit none
  character(CLEN_KEY) :: task

  character(DGT_CATMID_MAX) :: id
  character(CLEN_KEY) :: resl
  character(CLEN_KEY) :: meshType
  real(8) :: leng
  character(CLEN_PATH) :: name_network
  character(CLEN_PATH) :: name_crssct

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

    name_network = arg_char('productName')
    leng = arg_dble('leng')
    id = arg_char('-id')

    call makeModelNetworkData(name_network, leng, id)

  ! Main Step 2. Calc intersections of model network and mesh
  !-------------------------------------------------------------
  case( 'calcMeshIntersections' )
    call addarg('modelNetworkName', 's', 'Model network name')
    !call addarg('meshType', 's', 'Mesh type {'//str(MESHTYPE__JFLW)//'}')
    call addarg('resl', 's', 'Mesh resolution')
    call addarg('-id', '', '', .false., 'Network id')
    call parsearg()

    name_network = arg_char('modelNetworkName')
    !meshType = arg_char('meshType')
    meshType = MESHTYPE__JFLW
    resl = arg_char('resl')
    id = arg_char('-id')

    call calcMeshIntersections(name_network, meshType, resl, id)
  !
  !-------------------------------------------------------------
  case( 'makeModelCrossSectionData' )
    call addarg('name_network', 's', 'Product name of the model network data')
    call addarg('name_crosssection', 's', 'Product name of the cross section data')
    call addarg('-id', '', '', .false., 'Network id')
    call parsearg()

    name_network = arg_char('name_network')
    name_crssct = arg_char('name_crosssection')
    id = arg_char('-id')

    call makeModelCrossSectionData(name_network, name_crssct, id)

  ! 
  !-------------------------------------------------------------
  case default
    call errend(ERROR_CODE__VALUE, 'task == '//str(task))
  endselect
  !-------------------------------------------------------------
  call logret()
end program main
