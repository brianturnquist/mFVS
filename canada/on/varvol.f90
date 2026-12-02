!========================!
!   canada/on : varvol   !
!========================!
! CANADA-ON $Id$
! External compatibility wrapper for VARVOL_ON_MOD's VARVOL (SP12). It keeps
! the legacy external symbol for any caller not using the module. VARVOL's
! ENTRY points are dispatched (NATCRS_MOD).
subroutine VARVOL()
  use VARVOL_ON_MOD, only: VARVOL_CHECKED => VARVOL
  implicit none
  call VARVOL_CHECKED()
  return
end subroutine VARVOL
