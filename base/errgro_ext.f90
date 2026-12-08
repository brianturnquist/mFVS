!==============================!
!   Process simulator errors   !
!==============================!
! BASE $Id$
! External compatibility wrapper for ERRGRO_MOD's fvsGetICCode (MOD13a). It keeps
! the legacy external symbol and argument type for API clients.


subroutine FVSGETICCODE(I)
  use ERRGRO_MOD, only: FVSGETICCODE_CHECKED => FVSGETICCODE
  implicit none
!DEC$ ATTRIBUTES DLLEXPORT,C,DECORATE :: FVSGETICCODE
!DEC$ ATTRIBUTES ALIAS : 'FVSGETICCODE' :: FVSGETICCODE
!DEC$ ATTRIBUTES REFERENCE :: I
  integer :: I
  call FVSGETICCODE_CHECKED(I)
  return
end subroutine FVSGETICCODE
