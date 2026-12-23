module c3_joint_data
  use lib_const
  use lib_base
  use lib_log
  use lib_array
  use lib_math
  use c3_joint_const
  implicit none
  private
  !-------------------------------------------------------------
  ! Public procedures
  !-------------------------------------------------------------
  public :: get_varopt

  public :: get_miss

  public :: conv_fdr_jflw2rri
  public :: conv_fdr_rri2jflw
  !-------------------------------------------------------------
  ! Private module variables
  !-------------------------------------------------------------
  character(CLEN_PROC), parameter :: MODNAM = 'c3_joint_data'
  !-------------------------------------------------------------
  ! Inerfaces
  !-------------------------------------------------------------
  interface get_miss
    module procedure get_miss__i1
    module procedure get_miss__i4
    module procedure get_miss__r4
  end interface

  interface conv_fdr_jflw2rri
    module procedure conv_fdr_jflw2rri__2d
    module procedure conv_fdr_jflw2rri__1d
  end interface
  !-------------------------------------------------------------
contains
!===============================================================
!
!===============================================================
subroutine get_varopt(&
  domainType, mode, task, &
  dir1_elv_in, dir2_elv_in, dir1_fdr_in, dir2_fdr_in, &
  dir1_elv_out, dir2_elv_out, dir1_fdr_out, dir2_fdr_out &
)
  implicit none
  character(CLEN_PROC), parameter :: PRCNAM = 'get_varopt'
  character(*), intent(in) :: domainType
  integer, intent(in) :: mode
  character(*), intent(in) :: task
  character(*), intent(out) :: dir1_elv_in, dir2_elv_in, &
                               dir1_fdr_in, dir2_fdr_in, &
                               dir1_elv_out, dir2_elv_out, &
                               dir1_fdr_out, dir2_fdr_out

  integer :: mode_

  call logbgn(PRCNAM, MODNAM, '-p -x2')
  !-------------------------------------------------------------
  ! -1: Auto
  !  0: No modification
  !  1: J-FlwDir | tile
  ! 10: J-FlwDir | fildep
  ! 11: J-FlwDir | rmtoporiv -> fildep
  ! 20: StrRank  | fitdir -> fildep
  ! 21: StrRank  | fitdir -> rmobsriv -> fildep
  ! 22: StrRank  | rmtoporiv -> fitdir -> fildep
  ! 23: StrRank  | rmtoporiv -> fitdir -> rmobsriv -> fildep
  !-------------------------------------------------------------
  if( mode == MODE_TOPOMODIFICATION__AUTO )then
    selectcase( domainType )
    case( DOMAINTYPE__TILE )
      mode_ = 1
    case( DOMAINTYPE__BASIN )
      mode_ = 11
    case( DOMAINTYPE__NETWORK, &
          DOMAINTYPE__NETWORKSET )
      mode_ = 23
    case default
      call errend(ERROR_CODE__VALUE, 'domainType == '//str(domainType))
    endselect
  else
    mode_ = mode
  endif
  !-------------------------------------------------------------
  !
  !-------------------------------------------------------------
  selectcase( mode_ )
  !-------------------------------------------------------------
  ! Case: No modification
  case( 0 )
    selectcase( task )

    case( 'removeRiverChannelEffect', &
          'fillDepressions'  )
      call errend(ERROR_CODE__CONDITION, &
        'Inconsistency: no modification mode was selected in the task `'//str(task)//'`')

    ! IN: dir
    ! OUT: upa, upg
    case( 'calcUpperArea' )
      dir1_elv_in = ELVTILEOPT__UNUSED  ! ''
      dir2_elv_in = VAROPT__UNUSED
      dir1_fdr_in = ''
      dir2_fdr_in = ''

      dir1_elv_out = ELVTILEOPT__UNUSED  ! ''
      dir2_elv_out = VAROPT__UNUSED
      dir1_fdr_out = ELVTILEOPT__UNUSED  ! ''
      dir2_fdr_out = VAROPT__UNUSED

    ! IN: elv, dir
    ! OUT: elv, dir
    case( 'scaleUp' )
      dir1_elv_in = ''
      dir2_elv_in = ''
      dir1_fdr_in = ''
      dir2_fdr_in = ''

      dir1_elv_out = ''
      dir2_elv_out = ''
      dir1_fdr_out = ''
      dir2_fdr_out = ''

    case default
      call errend(ERROR_CODE__VALUE, 'task == '//str(task))
    endselect
  !-------------------------------------------------------------
  ! Case: J-FlwDir tile
  case( 1 )
    if( domainType /= DOMAINTYPE__TILE )then
      call errend(ERROR_CODE__CONDITION, 'Modification mode '//&
        str(mode_)//' cannot be selected when domainType == '//str(domainType))
    endif

    selectcase( task )

    ! IN: elv
    ! OUT: elv_RMTOPORIV
    case( 'removeRiverChannelEffect' )
      dir1_elv_in = ''
      dir2_elv_in = ''
      dir1_fdr_in = ELVTILEOPT__UNUSED
      dir2_fdr_in = VAROPT__UNUSED

      dir1_elv_out = ''
      dir2_elv_out = VAROPT__RMTOPORIV
      dir1_fdr_out = ELVTILEOPT__UNUSED
      dir2_fdr_out = VAROPT__UNUSED

    case default
      call errend(ERROR_CODE__VALUE, 'task == '//str(task))
    endselect
  !-------------------------------------------------------------
  ! Case: J-FlwDir catchment
  ! - fildep
  case( 10 )
    if( domainType /= DOMAINTYPE__BASIN )then
      call errend(ERROR_CODE__CONDITION, 'Modification mode '//&
        str(mode_)//' cannot be selected when domainType == '//str(domainType))
    endif

    selectcase( task )

    ! IN: (tile) dir / elv / landuse
    ! OUT: dir / elv / landuse
    case( 'trimCatm' )
      ! 1sec tile
      dir1_elv_in = ELVTILEOPT__ORG
      dir2_elv_in = ''
      dir1_fdr_in = ''
      dir2_fdr_in = ''

      ! basin
      dir1_elv_out = ELVTILEOPT__ORG
      dir2_elv_out = ''
      dir1_fdr_out = ''
      dir2_fdr_out = ''

    ! IN: dir
    ! OUT: upa, upg
    case( 'calcUpperArea' )
      dir1_elv_in = ELVTILEOPT__UNUSED  ! org
      dir2_elv_in = VAROPT__UNUSED
      dir1_fdr_in = ''
      dir2_fdr_in = ''

      dir1_elv_out = ELVTILEOPT__UNUSED  ! org
      dir2_elv_out = VAROPT__UNUSED
      dir1_fdr_out = ''
      dir2_fdr_out = ''

    ! ERROR
    case( 'removeRiverChannelEffect' )
      call errend(ERROR_CODE__VALUE, &
        'The process "'//str(task)//'" is not done in the modification mode '//&
        str(mode_)//' for the domain type "'//str(domainType)//'".')

    ! IN: elv_RMTOPORIV, dir
    ! OUT: elv_FILDEP
    case( 'fillDepressions' )
      dir1_elv_in = ELVTILEOPT__ORG
      dir2_elv_in = ''
      dir1_fdr_in = ''
      dir2_fdr_in = ''

      dir1_elv_out = ELVTILEOPT__ORG
      dir2_elv_out = VAROPT__FILDEP
      dir1_fdr_out = ELVTILEOPT__UNUSED  ! ''
      dir2_fdr_out = VAROPT__UNUSED

    ! IN: elv_FILDEP, dir
    ! OUT: elv, dir
    ! - Output has not tag since they are used in calcUpperArea
    case( 'scaleUp' )
      dir1_elv_in = ELVTILEOPT__ORG
      dir2_elv_in = ''
      dir1_fdr_in = ''
      dir2_fdr_in = ''

      dir1_elv_out = ELVTILEOPT__ORG
      dir2_elv_out = ''
      dir1_fdr_out = ''
      dir2_fdr_out = ''

    case default
      call errend(ERROR_CODE__VALUE, 'task == '//str(task))
    endselect
  !-------------------------------------------------------------
  ! Case: J-FlwDir catchment
  ! - rmtoporiv -> fildep
  case( 11 )
    if( domainType /= DOMAINTYPE__BASIN )then
      call errend(ERROR_CODE__CONDITION, 'Modification mode '//&
        str(mode_)//' cannot be selected when domainType == '//str(domainType))
    endif

    selectcase( task )

    ! IN: (tile) dir / elv / landuse
    ! OUT: dir / elv / landuse
    case( 'trimCatm' )
      ! 1sec tile
      dir1_elv_in = ELVTILEOPT__RMTOPORIV
      dir2_elv_in = ''
      dir1_fdr_in = ''
      dir2_fdr_in = ''

      ! basin
      dir1_elv_out = ELVTILEOPT__RMTOPORIV
      dir2_elv_out = ''
      dir1_fdr_out = ''
      dir2_fdr_out = ''

    ! IN: dir
    ! OUT: upa, upg
    case( 'calcUpperArea' )
      dir1_elv_in = ELVTILEOPT__UNUSED  ! rmtoporiv
      dir2_elv_in = ''
      dir1_fdr_in = ''
      dir2_fdr_in = ''

      dir1_elv_out = ELVTILEOPT__UNUSED  ! rmtoporiv
      dir2_elv_out = ''
      dir1_fdr_out = ''
      dir2_fdr_out = ''

    ! ERROR
    ! -- This is applied to tiled data in advance
    case( 'removeRiverChannelEffect' )
      call errend(ERROR_CODE__VALUE, &
        'The process "'//str(task)//'" is not done in the modification mode '//&
        str(mode_)//' for the domain type "'//str(domainType)//'".')

    ! IN: elv_RMTOPORIV, dir
    ! OUT: elv_FILDEP
    case( 'fillDepressions' )
      dir1_elv_in = ELVTILEOPT__RMTOPORIV
      dir2_elv_in = ''
      dir1_fdr_in = ''
      dir2_fdr_in = ''

      dir1_elv_out = ELVTILEOPT__RMTOPORIV
      dir2_elv_out = VAROPT__FILDEP
      dir1_fdr_out = ELVTILEOPT__UNUSED  ! ''
      dir2_fdr_out = VAROPT__UNUSED

    ! IN: elv_FILDEP, dir
    ! OUT: elv, dir
    ! - Output has not tag since they are used in calcUpperArea
    case( 'scaleUp' )
      dir1_elv_in = ELVTILEOPT__RMTOPORIV
      dir2_elv_in = ''
      dir1_fdr_in = ''
      dir2_fdr_in = ''

      dir1_elv_out = ELVTILEOPT__RMTOPORIV
      dir2_elv_out = ''
      dir1_fdr_out = ''
      dir2_fdr_out = ''

    case default
      call errend(ERROR_CODE__VALUE, 'task == '//str(task))
    endselect
  !-------------------------------------------------------------
  ! Case 3: StrRank catchment
  ! - fitdir -> fildep
  case( 20 )
    if( domainType /= DOMAINTYPE__NETWORK .and. &
        domainType /= DOMAINTYPE__NETWORKSET )then
      call errend(ERROR_CODE__CONDITION, 'Modification mode '//&
        str(mode_)//' cannot be selected when domainType == '//str(domainType))
    endif

    selectcase( task )

    ! IN: (tile) elv / dir / landuse
    ! OUT: elv / dir / landuse
    case( 'trimCatm' )
      dir1_elv_in = ELVTILEOPT__ORG
      dir2_elv_in = ''
      dir1_fdr_in = ''
      dir2_fdr_in = ''

      dir1_elv_out = ELVTILEOPT__ORG
      dir2_elv_out = ''
      dir1_fdr_out = ''
      dir2_fdr_out = ''

    ! IN: elv_RMTOPORIV, dir, rel
    ! OUT: elv_FITDIR, dir_FITDIR
    ! -- Modification of dir is independent of elv, so
    !    dir is output to the default directory
    case( 'fitFlwDirToRiverNetwork' )
      dir1_elv_in = ELVTILEOPT__ORG
      dir2_elv_in = ''
      dir1_fdr_in = ''
      dir2_fdr_in = ''

      dir1_elv_out = ELVTILEOPT__ORG
      dir2_elv_out = VAROPT__FITDIR
      dir1_fdr_out = ''
      dir2_fdr_out = VAROPT__FITDIR

    ! IN: dir_FITDIR
    ! OUT: upa_FITDIR, upg_FITDIR
    case( 'calcUpperArea' )
      dir1_elv_in = ELVTILEOPT__UNUSED ! not used
      dir2_elv_in = VAROPT__UNUSED
      dir1_fdr_in = ''
      dir2_fdr_in = VAROPT__FITDIR

      dir1_elv_out = ELVTILEOPT__UNUSED  ! not used
      dir2_elv_out = VAROPT__UNUSED
      dir1_fdr_out = ''
      dir2_fdr_out = VAROPT__FITDIR

    ! ERROR
    case( 'removeRiverChannelEffect' )
      call errend(ERROR_CODE__VALUE, &
        'The process "'//str(task)//'" is not done in the modification mode '//&
        str(mode_)//' for the domain type "'//str(domainType)//'".')

    ! IN: elv_RMOBSRIV, dir_FITDIR
    ! OUT: elv_FILDEP
    case( 'fillDepressions' )
      dir1_elv_in = ELVTILEOPT__ORG
      dir2_elv_in = VAROPT__FITDIR
      dir1_fdr_in = ''
      dir2_fdr_in = VAROPT__FITDIR

      dir1_elv_out = ELVTILEOPT__ORG
      dir2_elv_out = VAROPT__FILDEP
      dir1_fdr_out = ELVTILEOPT__UNUSED  ! unused
      dir2_fdr_out = VAROPT__UNUSED

    ! IN: elv_FILDEP, dir_FITDIR
    ! OUT: elv_FITDIR, dir_FITDIR
    ! - Output has FITDIR tag since they are used in calcUpperArea
    case( 'scaleUp' )
      dir1_elv_in = ELVTILEOPT__ORG
      dir2_elv_in = VAROPT__FILDEP
      dir1_fdr_in = ''
      dir2_fdr_in = VAROPT__FITDIR

      dir1_elv_out = ELVTILEOPT__ORG
      dir2_elv_out = ''
      dir1_fdr_out = ''
      dir2_fdr_out = ''

    case default
      call errend(ERROR_CODE__VALUE, 'task == '//str(task))
    endselect
  !-------------------------------------------------------------
  ! Case 3: StrRank catchment
  ! - fitdir -> rmobsriv -> fildep
  case( 21 )
    if( domainType /= DOMAINTYPE__NETWORK .and. &
        domainType /= DOMAINTYPE__NETWORKSET )then
      call errend(ERROR_CODE__CONDITION, 'Modification mode '//&
        str(mode_)//' cannot be selected when domainType == '//str(domainType))
    endif

    selectcase( task )

    ! IN: (tile) elv / dir / landuse
    ! OUT: elv / dir / landuse
    case( 'trimCatm' )
      dir1_elv_in = ELVTILEOPT__ORG !ELVTILEOPT__RMOBSRIV
      dir2_elv_in = ''
      dir1_fdr_in = ''
      dir2_fdr_in = ''

      dir1_elv_out = ELVTILEOPT__ORG !ELVTILEOPT__RMOBSRIV
      dir2_elv_out = ''
      dir1_fdr_out = ''
      dir2_fdr_out = ''

    ! IN: elv_RMTOPORIV, dir, rel
    ! OUT: elv_FITDIR, dir_FITDIR
    ! -- Modification of dir is independent of elv, so
    !    dir is output to the default directory
    case( 'fitFlwDirToRiverNetwork' )
      dir1_elv_in = ELVTILEOPT__ORG !ELVTILEOPT__RMOBSRIV
      dir2_elv_in = ''
      dir1_fdr_in = ''
      dir2_fdr_in = ''

      dir1_elv_out = ELVTILEOPT__ORG !ELVTILEOPT__RMOBSRIV
      dir2_elv_out = VAROPT__FITDIR
      dir1_fdr_out = ''
      dir2_fdr_out = VAROPT__FITDIR

    ! IN: dir_FITDIR
    ! OUT: upa_FITDIR, upg_FITDIR
    case( 'calcUpperArea' )
      dir1_elv_in = ELVTILEOPT__UNUSED  ! unused
      dir2_elv_in = VAROPT__UNUSED
      dir1_fdr_in = ''
      dir2_fdr_in = VAROPT__FITDIR

      dir1_elv_out = ELVTILEOPT__UNUSED  ! unused
      dir2_elv_out = VAROPT__UNUSED
      dir1_fdr_out = ''
      dir2_fdr_out = VAROPT__FITDIR

    ! IN: elv_FITDIR, dir_FITDIR, upa_FITDIR
    ! OUT: elv_RMOBSRIV
    ! - varopt for upa is unnecessary since upa is always conrrespondent to dir
    case( 'removeRiverChannelEffect' )
      dir1_elv_in = ELVTILEOPT__ORG !ELVTILEOPT__RMTOPORIV
      dir2_elv_in = VAROPT__FITDIR
      dir1_fdr_in = ''
      dir2_fdr_in = VAROPT__FITDIR

      dir1_elv_out = ELVTILEOPT__RMOBSRIV
      dir2_elv_out = VAROPT__RMOBSRIV
      dir1_fdr_out = ELVTILEOPT__UNUSED  ! unused
      dir2_fdr_out = VAROPT__UNUSED

    ! IN: elv_RMOBSRIV, dir_FITDIR
    ! OUT: elv_FILDEP
    case( 'fillDepressions' )
      dir1_elv_in = ELVTILEOPT__RMOBSRIV
      dir2_elv_in = VAROPT__RMOBSRIV
      dir1_fdr_in = ''
      dir2_fdr_in = VAROPT__FITDIR

      dir1_elv_out = ELVTILEOPT__RMOBSRIV
      dir2_elv_out = VAROPT__FILDEP
      dir1_fdr_out = ELVTILEOPT__UNUSED  ! unused
      dir2_fdr_out = VAROPT__UNUSED

    ! IN: elv_FILDEP, dir_FITDIR
    ! OUT: elv_FITDIR, dir_FITDIR
    ! - Output has FITDIR tag since they are used in calcUpperArea
    case( 'scaleUp' )
      dir1_elv_in = ELVTILEOPT__RMOBSRIV
      dir2_elv_in = VAROPT__FILDEP
      dir1_fdr_in = ''
      dir2_fdr_in = VAROPT__FITDIR

      dir1_elv_out = ELVTILEOPT__ORG !ELVTILEOPT__RMOBSRIV
      dir2_elv_out = ''
      dir1_fdr_out = ''
      dir2_fdr_out = ''

    case default
      call errend(ERROR_CODE__VALUE, 'task == '//str(task))
    endselect
  !-------------------------------------------------------------
  ! Case: StrRank catchment
  ! - rmtoporiv -> fitdir -> fildep
  case( 22 )
    if( domainType /= DOMAINTYPE__NETWORK .and. &
        domainType /= DOMAINTYPE__NETWORKSET )then
      call errend(ERROR_CODE__CONDITION, 'Modification mode '//&
        str(mode_)//' cannot be selected when domainType == '//str(domainType))
    endif

    selectcase( task )

    ! IN: (tile) elv / dir / landuse
    ! OUT: elv / dir / landuse
    case( 'trimCatm' )
      dir1_elv_in = ELVTILEOPT__RMTOPORIV
      dir2_elv_in = ''
      dir1_fdr_in = ''
      dir2_fdr_in = ''

      dir1_elv_out = ELVTILEOPT__RMTOPORIV
      dir2_elv_out = ''
      dir1_fdr_out = ''
      dir2_fdr_out = ''

    ! IN: elv_RMTOPORIV, dir, rel
    ! OUT: elv_FITDIR, dir_FITDIR
    ! -- Modification of dir is independent of elv, so
    !    dir is output to the default directory
    case( 'fitFlwDirToRiverNetwork' )
      dir1_elv_in = ELVTILEOPT__RMTOPORIV
      dir2_elv_in = ''
      dir1_fdr_in = ''
      dir2_fdr_in = ''

      dir1_elv_out = ELVTILEOPT__RMTOPORIV
      dir2_elv_out = VAROPT__FITDIR
      dir1_fdr_out = ''
      dir2_fdr_out = VAROPT__FITDIR

    ! IN: dir_FITDIR
    ! OUT: upa_FITDIR, upg_FITDIR
    case( 'calcUpperArea' )
      dir1_elv_in = ELVTILEOPT__UNUSED  ! unused
      dir2_elv_in = VAROPT__UNUSED
      dir1_fdr_in = ''
      dir2_fdr_in = VAROPT__FITDIR

      dir1_elv_out = ELVTILEOPT__UNUSED  ! unused
      dir2_elv_out = VAROPT__UNUSED
      dir1_fdr_out = ''
      dir2_fdr_out = VAROPT__FITDIR

    ! ERROR
    case( 'removeRiverChannelEffect' )
      call errend(ERROR_CODE__VALUE, &
        'The process "'//str(task)//'" is not done in the modification mode '//&
        str(mode_)//' for the domain type "'//str(domainType)//'".')

    ! IN: elv_RMOBSRIV, dir_FITDIR
    ! OUT: elv_FILDEP
    case( 'fillDepressions' )
      dir1_elv_in = ELVTILEOPT__RMTOPORIV
      dir2_elv_in = VAROPT__RMOBSRIV
      dir1_fdr_in = ''
      dir2_fdr_in = VAROPT__FITDIR

      dir1_elv_out = ELVTILEOPT__RMTOPORIV
      dir2_elv_out = VAROPT__FILDEP
      dir1_fdr_out = ELVTILEOPT__UNUSED  ! unused
      dir2_fdr_out = VAROPT__UNUSED

    ! IN: elv_FILDEP, dir_FITDIR
    ! OUT: elv_FITDIR, dir_FITDIR
    ! - Output has FITDIR tag since they are used in calcUpperArea
    case( 'scaleUp' )
      dir1_elv_in = ELVTILEOPT__RMTOPORIV
      dir2_elv_in = VAROPT__FILDEP
      dir1_fdr_in = ''
      dir2_fdr_in = VAROPT__FITDIR

      dir1_elv_out = ELVTILEOPT__RMTOPORIV
      dir2_elv_out = ''
      dir1_fdr_out = ''
      dir2_fdr_out = ''

    case default
      call errend(ERROR_CODE__VALUE, 'task == '//str(task))
    endselect
  !-------------------------------------------------------------
  ! Case: StrRank catchment
  ! - rmtoporiv -> fitdir -> rmobsriv -> fildep
  case( 23 )
    if( domainType /= DOMAINTYPE__NETWORK .and. &
        domainType /= DOMAINTYPE__NETWORKSET )then
      call errend(ERROR_CODE__CONDITION, 'Modification mode '//&
        str(mode_)//' cannot be selected when domainType == '//str(domainType))
    endif

    selectcase( task )

    ! IN: (tile) elv / dir / landuse
    ! OUT: elv / dir / landuse
    case( 'trimCatm' )
      dir1_elv_in = ELVTILEOPT__RMTOPORIV
      dir2_elv_in = ''
      dir1_fdr_in = ''
      dir2_fdr_in = ''

      dir1_elv_out = ELVTILEOPT__RMTOPORIV
      dir2_elv_out = ''
      dir1_fdr_out = ''
      dir2_fdr_out = ''

    ! IN: elv_RMTOPORIV, dir, rel
    ! OUT: elv_FITDIR, dir_FITDIR
    ! -- Modification of dir is independent of elv, so
    !    dir is output to the default directory (dir1_fdr_out)
    case( 'fitFlwDirToRiverNetwork' )
      !if( resl == RESOLUTION__1SEC )then
        dir1_elv_in = ELVTILEOPT__RMTOPORIV
        dir2_elv_in = ''
        dir1_fdr_in = ''
        dir2_fdr_in = ''

        dir1_elv_out = ELVTILEOPT__RMTOPORIV
        dir2_elv_out = VAROPT__FITDIR
        dir1_fdr_out = ''
        dir2_fdr_out = VAROPT__FITDIR
      !else

      !endif

    ! IN: dir_FITDIR
    ! OUT: upa_FITDIR, upg_FITDIR
    case( 'calcUpperArea' )
      dir1_elv_in = ELVTILEOPT__UNUSED  ! unused
      dir2_elv_in = VAROPT__UNUSED
      dir1_fdr_in = ''
      dir2_fdr_in = VAROPT__FITDIR

      dir1_elv_out = ELVTILEOPT__UNUSED  ! unused
      dir2_elv_out = VAROPT__UNUSED
      dir1_fdr_out = ''
      dir2_fdr_out = VAROPT__FITDIR

    ! IN: elv_FITDIR, dir_FITDIR, upa_FITDIR
    ! OUT: elv_RMOBSRIV
    ! - varopt for upa is unnecessary since upa is always conrrespondent to dir
    case( 'removeRiverChannelEffect' )
      dir1_elv_in = ELVTILEOPT__RMTOPORIV
      dir2_elv_in = VAROPT__FITDIR
      dir1_fdr_in = ''
      dir2_fdr_in = VAROPT__FITDIR

      dir1_elv_out = ELVTILEOPT__RMTOPORIV_RMOBSRIV
      dir2_elv_out = VAROPT__RMOBSRIV
      dir1_fdr_out = ELVTILEOPT__UNUSED  ! unused
      dir2_fdr_out = VAROPT__UNUSED

    ! IN: elv_RMOBSRIV, dir_FITDIR
    ! OUT: elv_FILDEP
    case( 'fillDepressions' )
      dir1_elv_in = ELVTILEOPT__RMTOPORIV_RMOBSRIV
      dir2_elv_in = VAROPT__RMOBSRIV
      dir1_fdr_in = ''
      dir2_fdr_in = VAROPT__FITDIR

      dir1_elv_out = ELVTILEOPT__RMTOPORIV_RMOBSRIV
      dir2_elv_out = VAROPT__FILDEP
      dir1_fdr_out = ELVTILEOPT__UNUSED  ! unused
      dir2_fdr_out = VAROPT__UNUSED

    ! IN: elv_FILDEP, dir_FITDIR
    ! OUT: elv_FITDIR, dir_FITDIR
    ! - Output has FITDIR tag since they are used in calcUpperArea
    case( 'scaleUp' )
      dir1_elv_in = ELVTILEOPT__RMTOPORIV_RMOBSRIV
      dir2_elv_in = VAROPT__FILDEP
      dir1_fdr_in = ''
      dir2_fdr_in = VAROPT__FITDIR

      dir1_elv_out = ELVTILEOPT__RMTOPORIV
      dir2_elv_out = ''
      dir1_fdr_out = ''
      dir2_fdr_out = ''

    case default
      call errend(ERROR_CODE__VALUE, 'task == '//str(task))
    endselect
  !-------------------------------------------------------------
  ! Case: ERROR
  case default
    call errend(ERROR_CODE__VALUE, 'mode == '//str(mode_))
  endselect
  !-------------------------------------------------------------
  !
  !-------------------------------------------------------------
  call logmsg('modification: '//str(mode_)//'\n'//&
    '  elv_in : '//str(dir1_elv_in,CL_ELVTILEOPT)//' / '//str(dir2_elv_in,CL_VAROPT)//'\n'//&
    '  dir_in : '//str(dir1_fdr_in,CL_ELVTILEOPT)//' / '//str(dir2_fdr_in,CL_VAROPT)//'\n'//&
    '  elv_out: '//str(dir1_elv_out,CL_ELVTILEOPT)//' / '//str(dir2_elv_out,CL_VAROPT)//'\n'//&
    '  dir_out: '//str(dir1_fdr_out,CL_ELVTILEOPT)//' / '//str(dir2_fdr_out,CL_VAROPT))
  !-------------------------------------------------------------
  call logret(PRCNAM, MODNAM)
end subroutine get_varopt
!===============================================================
!
!===============================================================
!
!
!
!
!
!===============================================================
!
!===============================================================
subroutine get_miss__i1(dataName, varName, miss)
  use c3_jflw_const
  use c3_rri_const
  implicit none
  character(CLEN_PROC), parameter :: PRCNAM = 'get_miss__i1'
  character(*), intent(in) :: dataName
  character(*), intent(in) :: varName
  integer(1), intent(out) :: miss

  call logbgn(PRCNAM, MODNAM, '-p')
  !-------------------------------------------------------------
  !
  !-------------------------------------------------------------
  selectcase( dataName )
  case( DATANAME__JFLW )
    selectcase( varName )
    case( VARNAME__FDR )
      miss = JFLW_FDR__MISS
    case( VARNAME__LANDUSE )
      miss = JFLW_LANDUSE_MISS
    case default
      call errend(ERROR_CODE__VALUE, 'varName == '//str(varName))
    endselect
  case( DATANAME__RRI )
    selectcase( varName )
    case( VARNAME__FDR )
      miss = RRI_FDR__MISS
    case( VARNAME__LANDUSE )
      miss = RRI_LANDUSE_MISS
    case default
      call errend(ERROR_CODE__VALUE, 'varName == '//str(varName))
    endselect
  case default
    call errend(ERROR_CODE__VALUE, 'dataName == '//str(dataName))
  endselect
  !-------------------------------------------------------------
  call logret(PRCNAM, MODNAM)
end subroutine get_miss__i1
!===============================================================
!
!===============================================================
subroutine get_miss__i4(dataName, varName, miss)
  use c3_jflw_const
  use c3_rri_const
  implicit none
  character(CLEN_PROC), parameter :: PRCNAM = 'get_miss__i4'
  character(*), intent(in) :: dataName
  character(*), intent(in) :: varName
  integer(4), intent(out) :: miss

  call logbgn(PRCNAM, MODNAM, '-p')
  !-------------------------------------------------------------
  !
  !-------------------------------------------------------------
  selectcase( dataName )
  case( DATANAME__JFLW )
    selectcase( varName )
    case( VARNAME__UPG )
      miss = JFLW_UPG_MISS
    case default
      call errend(ERROR_CODE__VALUE, 'varName == '//str(varName))
    endselect
  case( DATANAME__RRI )
    selectcase( varName )
    case( VARNAME__UPG )
      miss = RRI_ACC_MISS
    case default
      call errend(ERROR_CODE__VALUE, 'varName == '//str(varName))
    endselect
  case default
    call errend(ERROR_CODE__VALUE, 'dataName == '//str(dataName))
  endselect
  !-------------------------------------------------------------
  call logret(PRCNAM, MODNAM)
end subroutine get_miss__i4
!===============================================================
!
!===============================================================
subroutine get_miss__r4(dataName, varName, miss)
  use c3_jflw_const
  use c3_rri_const
  implicit none
  character(CLEN_PROC), parameter :: PRCNAM = 'get_miss__r4'
  character(*), intent(in) :: dataName
  character(*), intent(in) :: varName
  real(4), intent(out) :: miss

  call logbgn(PRCNAM, MODNAM, '-p')
  !-------------------------------------------------------------
  !
  !-------------------------------------------------------------
  selectcase( dataName )
  case( DATANAME__JFLW )
    selectcase( varName )
    case( VARNAME__ELV )
      miss = JFLW_ELV_MISS
    case( VARNAME__UPA )
      miss = JFLW_UPA_MISS
    case( VARNAME__WTH )
      miss = JFLW_WTH_MISS
    case default
      call errend(ERROR_CODE__VALUE, 'varName == '//str(varName))
    endselect
  case( DATANAME__RRI )
    selectcase( varName )
    case( VARNAME__ELV )
      miss = RRI_ELV_MISS
    case( VARNAME__UPA )
      miss = RRI_UPA_MISS
    case( VARNAME__WTH )
      miss = real(RRI_WIDTH_MISS,4)
    case default
      call errend(ERROR_CODE__VALUE, 'varName == '//str(varName))
    endselect
  case default
    call errend(ERROR_CODE__VALUE, 'dataName == '//str(dataName))
  endselect
  !-------------------------------------------------------------
  call logret(PRCNAM, MODNAM)
end subroutine get_miss__r4
!===============================================================
!
!===============================================================
!
!
!
!
!
!===============================================================
! Calc. intersections of a segment and meshes
!===============================================================
subroutine conv_fdr_jflw2rri__2d(fdr, fdr_rri)
  implicit none
  character(CLEN_PROC), parameter :: PRCNAM = 'conv_fdr_jflw2rri__2d'
  integer(1), intent(in) :: fdr(:,:)
  integer(4), intent(out) :: fdr_rri(:,:)

  integer :: i

  call logbgn(PRCNAM, MODNAM, '-p -x2')
  !-------------------------------------------------------------
  !
  !-------------------------------------------------------------
  do i = 1, size(fdr,2)
    call conv_fdr_jflw2rri__1d(fdr(:,i), fdr_rri(:,i))
  enddo
  !-------------------------------------------------------------
  call logret(PRCNAM, MODNAM)
end subroutine conv_fdr_jflw2rri__2d
!===============================================================
!
!===============================================================
subroutine conv_fdr_jflw2rri__1d(fdr, fdr_rri)
  use c3_rri_const, only: &
    RRI_FDR__WEST      , &
    RRI_FDR__SOUTHWEST , &
    RRI_FDR__SOUTH     , &
    RRI_FDR__SOUTHEAST , &
    RRI_FDR__EAST      , &
    RRI_FDR__NORTHEAST , &
    RRI_FDR__NORTH     , &
    RRI_FDR__NORTHWEST , &
    RRI_FDR__RIVERMOUTH, &
    RRI_FDR__MISS      
  use c2_jflw_const, only: &
    FDR__WEST      , &
    FDR__SOUTHWEST , &
    FDR__SOUTH     , &
    FDR__SOUTHEAST , &
    FDR__EAST      , &
    FDR__NORTHEAST , &
    FDR__NORTH     , &
    FDR__NORTHWEST , &
    FDR__RIVERMOUTH, &
    FDR__INLAND    , &
    FDR__MISS
  implicit none
  character(CLEN_PROC), parameter :: PRCNAM = 'conv_fdr_jflw2rri__1d'
  integer(1), intent(in) :: fdr(:)
  integer(4), intent(out) :: fdr_rri(:)

  integer :: i

  do i = 1, size(fdr)
    selectcase( fdr(i) )
    case( FDR__WEST )
      fdr_rri(i) = RRI_FDR__WEST
    case( FDR__SOUTHWEST )
      fdr_rri(i) = RRI_FDR__SOUTHWEST
    case( FDR__SOUTH )
      fdr_rri(i) = RRI_FDR__SOUTH
    case( FDR__SOUTHEAST )
      fdr_rri(i) = RRI_FDR__SOUTHEAST
    case( FDR__EAST )
      fdr_rri(i) = RRI_FDR__EAST
    case( FDR__NORTHEAST )
      fdr_rri(i) = RRI_FDR__NORTHEAST
    case( FDR__NORTH )
      fdr_rri(i) = RRI_FDR__NORTH
    case( FDR__NORTHWEST )
      fdr_rri(i) = RRI_FDR__NORTHWEST
    case( FDR__RIVERMOUTH, &
          FDR__INLAND )
      fdr_rri(i) = RRI_FDR__RIVERMOUTH
    case( FDR__MISS )
      fdr_rri(i) = RRI_FDR__MISS
    case default
      call errend(ERROR_CODE__VALUE, 'fdr == '//str(fdr(i)), &
                  MODNAM, PRCNAM)
    endselect
  enddo
end subroutine conv_fdr_jflw2rri__1d
!===============================================================
!
!===============================================================
subroutine conv_fdr_rri2jflw(fdr_rri, fdr)
  use c3_rri_const, only: &
    RRI_FDR__WEST      , &
    RRI_FDR__SOUTHWEST , &
    RRI_FDR__SOUTH     , &
    RRI_FDR__SOUTHEAST , &
    RRI_FDR__EAST      , &
    RRI_FDR__NORTHEAST , &
    RRI_FDR__NORTH     , &
    RRI_FDR__NORTHWEST , &
    RRI_FDR__RIVERMOUTH, &
    RRI_FDR__MISS      
  use c2_jflw_const, only: &
    FDR__WEST      , &
    FDR__SOUTHWEST , &
    FDR__SOUTH     , &
    FDR__SOUTHEAST , &
    FDR__EAST      , &
    FDR__NORTHEAST , &
    FDR__NORTH     , &
    FDR__NORTHWEST , &
    FDR__RIVERMOUTH, &
    FDR__MISS
  implicit none
  character(CLEN_PROC), parameter :: PRCNAM = 'conv_fdr_rri2jflw'
  integer(4), intent(in)  :: fdr_rri(:,:)
  integer(1), intent(out) :: fdr(:,:)

  integer :: igx, igy

  call logbgn(PRCNAM, MODNAM, '-p')
  !-------------------------------------------------------------
  !
  !-------------------------------------------------------------
  do igy = 1, size(fdr_rri,2)
  do igx = 1, size(fdr_rri,1)
    selectcase( fdr_rri(igx,igy) )
    case( RRI_FDR__EAST )
      fdr(igx,igy) = FDR__EAST
    case( RRI_FDR__SOUTHEAST )
      fdr(igx,igy) = FDR__SOUTHEAST
    case( RRI_FDR__SOUTH )
      fdr(igx,igy) = FDR__SOUTH
    case( RRI_FDR__SOUTHWEST )
      fdr(igx,igy) = FDR__SOUTHWEST
    case( RRI_FDR__WEST )
      fdr(igx,igy) = FDR__WEST
    case( RRI_FDR__NORTHWEST )
      fdr(igx,igy) = FDR__NORTHWEST
    case( RRI_FDR__NORTH )
      fdr(igx,igy) = FDR__NORTH
    case( RRI_FDR__NORTHEAST )
      fdr(igx,igy) = FDR__NORTHEAST
    case( RRI_FDR__RIVERMOUTH )
      fdr(igx,igy) = FDR__RIVERMOUTH
    case( RRI_FDR__MISS )
      fdr(igx,igy) = FDR__MISS
    case default
      call errend(ERROR_CODE__VALUE, 'fdr_rri == '//str(fdr_rri(igx,igy)))
    endselect
  enddo
  enddo
  !-------------------------------------------------------------
  call logret(PRCNAM, MODNAM)
end subroutine conv_fdr_rri2jflw
!===============================================================
!
!===============================================================
end module c3_joint_data
