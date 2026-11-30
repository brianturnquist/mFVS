!===================!
!   estb : esrann   !
!===================!
! ESTB $Id$
! External compatibility wrappers for ESRANN_MOD's ESRANN group (MOD08a). They
! keep the legacy external symbols ESRANN and ESRNSD and their argument types
! for API clients and any caller not yet using the module. Each forwards to the
! module procedure, which owns the ESRNCM stream.
subroutine ESRANN(SEL)
  use ESRANN_MOD, only: ESRANN_CHECKED => ESRANN
  implicit none
  real    :: SEL
  call ESRANN_CHECKED(SEL)
  return
end subroutine ESRANN

subroutine ESRNSD(LSET,SEED)
  use ESRANN_MOD, only: ESRNSD_CHECKED => ESRNSD
  implicit none
  logical :: LSET
  real    :: SEED
  call ESRNSD_CHECKED(LSET,SEED)
  return
end subroutine ESRNSD
