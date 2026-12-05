module c3_joint_const
  use lib_const
  use c1_const
  implicit none

  character(CLEN_PATH), parameter :: DIR_JOINT = trim(DIR_DAT)//'/joint'

  real(8), parameter :: JACCARD_MISS = -1d20
  real(8), parameter :: JACCARD_NO_BASIN = -9999.d0
  real(8), parameter :: JACCARD_NO_MATCH = -999.d0

  character(CLEN_VAR), parameter :: MESHTYPE__JFLW = 'J-FlwDir'

  character(CLEN_VAR), parameter :: DATANAME__JFLW = 'j-flwdir'
  character(CLEN_VAR), parameter :: DATANAME__STRNK = 'strrank'
  character(CLEN_VAR), parameter :: DATANAME__RRI = 'rri'

  character(CLEN_VAR), parameter :: MESHTYPE__TILE = 'tile'

  character(CLEN_VAR), parameter :: CATMTYPE__BASIN = 'basin'
  character(CLEN_VAR), parameter :: CATMTYPE__NETWORK = 'network'
  character(CLEN_VAR), parameter :: CATMTYPE__NETWORKSET = 'networkset'

  character(CLEN_VAR), parameter :: NETWORKTYPE__NETWORK = 'network'
  character(CLEN_VAR), parameter :: NETWORKTYPE__NETWORKSET = 'networkset'

  character(CLEN_VAR), parameter :: ELVTILEOPT__ORG                = 'elvtile_org'
  character(CLEN_VAR), parameter :: ELVTILEOPT__RMTOPORIV          = 'elvtile_rmtoporiv'
  character(CLEN_VAR), parameter :: ELVTILEOPT__RMOBSRIV           = 'elvtile_rmobsriv'
  character(CLEN_VAR), parameter :: ELVTILEOPT__RMTOPORIV_RMOBSRIV = 'elvtile_rmtoporiv_rmobsriv'
  character(CLEN_VAR), parameter :: ELVTILEOPT__UNUSED             = 'UNUSED'
  integer, parameter :: CL_ELVTILEOPT = len_trim(ELVTILEOPT__RMTOPORIV_RMOBSRIV)

  character(CLEN_VAR), parameter :: VAROPT__RMTOPORIV = '_rmtoporiv'
  character(CLEN_VAR), parameter :: VAROPT__FITDIR    = '_fitdir'
  character(CLEN_VAR), parameter :: VAROPT__RMOBSRIV  = '_rmobsriv'
  character(CLEN_VAR), parameter :: VAROPT__FILDEP    = '_fildep'
  character(CLEN_VAR), parameter :: VAROPT__UNUSED    = 'UNUSED'
  integer, parameter :: CL_VAROPT = len_trim(VAROPT__RMTOPORIV)
end module c3_joint_const
