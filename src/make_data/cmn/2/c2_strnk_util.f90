module c2_strnk_util
  use lib_const
  use lib_base
  use lib_time
  use lib_log
  use lib_array
  use lib_io
  use c2_strnk_const
  use c2_strnk_type
  implicit none
  private
  !-------------------------------------------------------------
  ! Public procedures
  !-------------------------------------------------------------
  public :: str_nodetype_new

  public :: clear_cmn_network
  !-------------------------------------------------------------
  ! Private module variables
  !-------------------------------------------------------------
  character(CLEN_PROC), parameter :: MODNAM = 'c2_strnk_util'
  !-------------------------------------------------------------
contains
!===============================================================
!
!===============================================================
character(9) function str_nodetype_new(i) result(s)
  implicit none
  character(CLEN_PROC), parameter :: PRCNAM = 'str_nodetype_new'
  integer, intent(in) :: i

  selectcase( i )
  case( NODETYPE_NEW__INTER )
    s = 'inter'
  case( NODETYPE_NEW__SRC )
    s = 'src'
  case( NODETYPE_NEW__OUT )
    s = 'out'
  case( NODETYPE_NEW__SRC_INTER )
    s = 'src_inter'
  case( NODETYPE_NEW__OUT_INTER )
    s = 'out_inter'
  case( NODETYPE_NEW__ALLMIXED )
    s = 'allmixed'
  case( NODETYPE_NEW__UNKNOWN )
    s = 'unknown'
  case( NODETYPE_NEW__NEWNODE )
    s = 'newnode'
  case( NODETYPE_NEW__UNDEF )
    s = 'undef'
  case default
    call errend(ERROR_CODE__VALUE, 'i == '//str(i), &
      MODNAM, PRCNAM)
  endselect
end function str_nodetype_new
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
subroutine clear_cmn_network(nwk)
  implicit none
  type(cmn_network_), intent(inout) :: nwk

  if( allocated(nwk%id) )then
    nwk%id = ''
    deallocate(nwk%id)
  endif

  nwk%nCh = 0
  nwk%nWsys = 0
  nwk%nNode = 0
  if( associated(nwk%wsys_) ) deallocate(nwk%wsys_)
  if( associated(nwk%channel_) ) deallocate(nwk%channel_)
  if( associated(nwk%node_) ) deallocate(nwk%node_)
end subroutine clear_cmn_network
!===============================================================
!
!===============================================================
end module c2_strnk_util
