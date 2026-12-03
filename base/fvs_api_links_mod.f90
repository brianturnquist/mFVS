!===============================================!
!   External procedures used by the FVS API     !
!===============================================!
! BASE $Id$
module FVS_API_LINKS_MOD
  implicit none
  private

  public :: FILOPN, FILCLOSE, GENRPT, GETSTD, PUTSTD

  !     The external contracts of the routines CMDLINE_MOD calls. Since
  !     MOD13 they are module procedures, but their modules import
  !     CMDLINE_MOD, so importing them back would make a module cycle;
  !     CMDLINE_MOD calls their legacy external wrappers through these
  !     interfaces instead. Every other API caller imports its callee's
  !     module.
  interface
    subroutine FILOPN
    end subroutine FILOPN

    subroutine FILCLOSE
    end subroutine FILCLOSE

    subroutine GENRPT
    end subroutine GENRPT

    subroutine GETSTD
    end subroutine GETSTD

    subroutine PUTSTD
    end subroutine PUTSTD
  end interface
end module FVS_API_LINKS_MOD
