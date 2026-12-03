!====================================================!
!   Initialize the default in this executable/library  !
!====================================================!
!     THE EXISTING C CONSTRUCTOR CALLS THIS ENTRY POINT. ALL VARIANT
!     INITIALIZERS ARE LINKED, BUT ONLY THE NATIVE ONE RUNS (SP14).
subroutine BLKINIT() bind(C, name='fvsBlockDataInit')
  implicit none
  include 'PRGPRM.f90'

  interface
    subroutine BLKINIT_AK()
    end subroutine BLKINIT_AK
    subroutine BLKINIT_BC()
    end subroutine BLKINIT_BC
    subroutine BLKINIT_BM()
    end subroutine BLKINIT_BM
    subroutine BLKINIT_CA()
    end subroutine BLKINIT_CA
    subroutine BLKINIT_CI()
    end subroutine BLKINIT_CI
    subroutine BLKINIT_CR()
    end subroutine BLKINIT_CR
    subroutine BLKINIT_CS()
    end subroutine BLKINIT_CS
    subroutine BLKINIT_EC()
    end subroutine BLKINIT_EC
    subroutine BLKINIT_EM()
    end subroutine BLKINIT_EM
    subroutine BLKINIT_IE()
    end subroutine BLKINIT_IE
    subroutine BLKINIT_KT()
    end subroutine BLKINIT_KT
    subroutine BLKINIT_LS()
    end subroutine BLKINIT_LS
    subroutine BLKINIT_NC()
    end subroutine BLKINIT_NC
    subroutine BLKINIT_NE()
    end subroutine BLKINIT_NE
    subroutine BLKINIT_OC()
    end subroutine BLKINIT_OC
    subroutine BLKINIT_ON()
    end subroutine BLKINIT_ON
    subroutine BLKINIT_OP()
    end subroutine BLKINIT_OP
    subroutine BLKINIT_PN()
    end subroutine BLKINIT_PN
    subroutine BLKINIT_SN()
    end subroutine BLKINIT_SN
    subroutine BLKINIT_SO()
    end subroutine BLKINIT_SO
    subroutine BLKINIT_TT()
    end subroutine BLKINIT_TT
    subroutine BLKINIT_UT()
    end subroutine BLKINIT_UT
    subroutine BLKINIT_WC()
    end subroutine BLKINIT_WC
    subroutine BLKINIT_WS()
    end subroutine BLKINIT_WS
  end interface

  select case (VARIANTCD)
  case ('AK')
    call BLKINIT_AK()
  case ('BC')
    call BLKINIT_BC()
  case ('BM')
    call BLKINIT_BM()
  case ('CA')
    call BLKINIT_CA()
  case ('CI')
    call BLKINIT_CI()
  case ('CR')
    call BLKINIT_CR()
  case ('CS')
    call BLKINIT_CS()
  case ('EC')
    call BLKINIT_EC()
  case ('EM')
    call BLKINIT_EM()
  case ('IE')
    call BLKINIT_IE()
  case ('KT')
    call BLKINIT_KT()
  case ('LS')
    call BLKINIT_LS()
  case ('NC')
    call BLKINIT_NC()
  case ('NE')
    call BLKINIT_NE()
  case ('OC')
    call BLKINIT_OC()
  case ('ON')
    call BLKINIT_ON()
  case ('OP')
    call BLKINIT_OP()
  case ('PN')
    call BLKINIT_PN()
  case ('SN')
    call BLKINIT_SN()
  case ('SO')
    call BLKINIT_SO()
  case ('TT')
    call BLKINIT_TT()
  case ('UT')
    call BLKINIT_UT()
  case ('WC')
    call BLKINIT_WC()
  case ('WS')
    call BLKINIT_WS()
  end select
end subroutine BLKINIT
