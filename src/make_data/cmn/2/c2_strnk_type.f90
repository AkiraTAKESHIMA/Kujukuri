module c2_strnk_type
  implicit none
  public

  type cmn_node_
    real(8) :: lon, lat
    integer :: typ
    real(8) :: elv
    real(8) :: downleng
    integer :: iNode  ! index in network
    integer :: iNode_down
    integer :: jCh_down
  end type

  type cmn_meshisct_
    integer :: n
    integer, pointer :: gx(:), gy(:)
    real(8), pointer :: leng(:)
    integer :: gxs, gxe, gys, gye
  end type

  type cmn_channel_
    character(:), allocatable :: wsCode
    character(:), allocatable :: rvCode
    character(:), allocatable :: rvName
    integer :: n
    real(8), pointer :: lon(:), lat(:)
    type(cmn_node_), pointer :: node_(:)
    real(8) :: leng
    type(cmn_meshisct_) :: meshisct_
  end type

  type cmn_watsys_
    character(:), allocatable :: wsCode
    real(8) :: leng
  end type

  type cmn_nwknode_
    real(8) :: lon, lat
    integer :: typ
    real(8) :: elv
    real(8) :: downleng
    integer :: iNode_down
    integer :: jCh_down
    integer :: nCh
    integer, pointer :: jNode(:)  ! Index of itself on the edge
    integer, pointer :: iNode(:)  ! Index of nwknode on the opposite side of channels
    integer, pointer :: jCh(:)  ! Index of the edge
  end type

  type cmn_network_
    character(:), allocatable :: id
    integer :: nWsys
    type(cmn_watsys_), pointer :: wsys_(:)
    integer :: nCh
    type(cmn_channel_), pointer :: channel_(:)
    integer :: nNode
    type(cmn_nwknode_), pointer :: node_(:)
  end type
end module c2_strnk_type
