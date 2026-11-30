!===============================================!
!   External procedures used by the FVS API     !
!===============================================!
! BASE $Id$
module FVS_API_LINKS_MOD
  implicit none
  private

  public :: FVS, fvsGetICCode, FILOPN, FILCLOSE, GENRPT, GETSTD, PUTSTD
  public :: UPCASE, CWCALC, MISPUTZ, SPESRT, RDPSRT, OPADD, OPINCR, DBSCLOSE

  !     These routines still belong to the simulator families that define
  !     them. Declare their existing external contracts here for the API
  !     callers. Replace each interface with a USE when its family moves.
  !     Keep the Intel calling convention on the two exported entries.
  interface
    subroutine FVS(IRTNCD)
!DEC$ ATTRIBUTES C, DECORATE, ALIAS : "FVS" :: FVS
!DEC$ ATTRIBUTES REFERENCE :: IRTNCD
      integer :: IRTNCD
    end subroutine FVS

    subroutine fvsGetICCode(I)
!DEC$ ATTRIBUTES C, DECORATE, ALIAS : 'FVSGETICCODE' :: FVSGETICCODE
!DEC$ ATTRIBUTES REFERENCE :: I
      integer :: I
    end subroutine fvsGetICCode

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

    subroutine UPCASE(C)
      character(len=1) :: C
    end subroutine UPCASE

    subroutine CWCALC(ISPC,P,D,H,CR,IICR,CW,IWHO,JOSTND)
      integer :: ISPC,IICR,IWHO,JOSTND
      real    :: P,D,H,CR,CW
    end subroutine CWCALC

    subroutine MISPUTZ(ITREE,IDMR)
      integer :: ITREE,IDMR
    end subroutine MISPUTZ

    subroutine SPESRT
    end subroutine SPESRT

    subroutine RDPSRT(N,A,INDEX,LSEQ)
      integer :: N,INDEX(N)
      real    :: A(*)
      logical :: LSEQ
    end subroutine RDPSRT

    subroutine OPADD(IDT,IACTK,ISTUS,NPRMS,PRMS,KODE)
      integer :: IDT,IACTK,ISTUS,NPRMS,KODE
      real    :: PRMS(NPRMS)
    end subroutine OPADD

    subroutine OPINCR(IY,ICYC,NCYC)
      integer :: IY(1),ICYC,NCYC
    end subroutine OPINCR

    subroutine DBSCLOSE(LCOUT,LCIN)
      logical :: LCOUT,LCIN
    end subroutine DBSCLOSE
  end interface
end module FVS_API_LINKS_MOD
