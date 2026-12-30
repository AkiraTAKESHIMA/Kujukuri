module c1_obs_params
  use lib_const
  use lib_log
  use lib_io
  use c1_const
  implicit none
  private
  !-------------------------------------------------------------
  ! Public procedures
  !-------------------------------------------------------------
  public :: read_rivwth_params
  !-------------------------------------------------------------
  ! Private module variables
  !-------------------------------------------------------------
  character(CLEN_PROC), parameter :: MODNAM = 'c1_obs_params'
  !-------------------------------------------------------------
contains
!===============================================================
!
!===============================================================
subroutine read_rivwth_params(&
  method, &
  width_s, width_c, depth_s, depth_c, hight_s, hight_c &
)
  implicit none
  character(CLEN_PROC), parameter :: PRCNAM = 'read_rivwth_params'
  character(*), intent(in) :: method
  real(8), intent(out) :: width_s, width_c, depth_s, depth_c, &
                          hight_s, hight_c

  character(CLEN_PATH) :: f
  integer :: un
  character :: c_

  call logbgn(PRCNAM, MODNAM, '-p -x2')
  !-------------------------------------------------------------
  selectcase( method )
  case( CRSSCT_METHOD__TAKESHIMA2025 )
    f = joinpath(DIR_DATA, 'params/river_width', method, 'params.txt')
    open(newunit=un, file=f, status='old')
    read(un,*) c_, width_s
    read(un,*) c_, width_c
    read(un,*) c_, depth_s
    read(un,*) c_, depth_c
    read(un,*) c_, hight_s
    read(un,*) c_, hight_c
    close(un)
  case default
    call errend(ERROR_CODE__VALUE, 'method == '//str(method))
  endselect
  !-------------------------------------------------------------
  call logret(PRCNAM, MODNAM)
end subroutine read_rivwth_params
!===============================================================
!
!===============================================================
end module c1_obs_params
