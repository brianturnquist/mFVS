!=============================!
!   canada/newmist : dmrann   !
!=============================!
! CANADA-NEWMIST $Id$
! External compatibility wrappers for DMRANN_MOD's DMRANN and DMRNSD (SP08 +
! MOD14). They keep the legacy external symbol and argument types for any
! caller not using the module.
subroutine DMRANN(SEL)
  use DMRANN_MOD, only: DMRANN_CHECKED => DMRANN
  implicit none
  real :: SEL
  call DMRANN_CHECKED(SEL)
  return
end subroutine DMRANN

subroutine DMRNSD(LSET,SEED)
  use DMRANN_MOD, only: DMRNSD_CHECKED => DMRNSD
  implicit none
  logical :: LSET
  real :: SEED
  call DMRNSD_CHECKED(LSET,SEED)
  return
end subroutine DMRNSD
