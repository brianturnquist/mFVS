!==============================!
!   Process simulator errors   !
!==============================!
! BASE $Id$
! External compatibility wrappers for ERRGRO_MOD's ERRGRO, GRSTOP and
! fvsGetICCode (MOD13a). They keep the legacy external symbols and argument
! types for API clients and any caller not yet using the module.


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
