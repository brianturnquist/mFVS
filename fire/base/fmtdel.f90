!========================!
!   fire/base : fmtdel   !
!========================!
! FIRE-BASE $Id$
! External compatibility wrapper for FMTDEL_MOD's FMTDEL (SP11 + MOD14). It
! keeps the legacy external symbol and argument types for any caller not using
! the module.
subroutine FMTDEL(IVAC,IREC)
  use FMTDEL_MOD, only: FMTDEL_CHECKED => FMTDEL
  implicit none
  integer :: IVAC
  integer :: IREC
  call FMTDEL_CHECKED(IVAC,IREC)
  return
end subroutine FMTDEL
