!====================!
!   rd : rdcry_mod
!====================!
! Root disease PROBIN and CRNSTO arrays.
module RDCRY_MOD
  implicit none
  private

  include 'RDPARM.f90'

  public :: CRNSTO, PROBIN

  ! Variables
  real    :: CRNSTO(ITOTRR,2,5),PROBIN(ITOTRR,2,5)

  !     PROBIN  --
  !     CRNSTO  --
end module RDCRY_MOD
