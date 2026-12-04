!================!
!   pg : cvput   !
!================!
! PG $Id$
! AK, BM, CA, CI, CR, EC, EM, IE, KT, NC, OC, OP, PN, SO, TT, UT, WC, WS
! implementation of CVPUT (SP08 + MOD14), renamed CVPUT_PG. Each of these
! variants' BINDIMPL routine binds it to the dispatcher in
! dispatch/excov_mod.f90 when the program is loaded; callers use the
! dispatcher. The bodies are unchanged.
module CVPUT_PG_MOD
  implicit none
  private
  public :: CVPUT_PG

contains

  subroutine CVPUT_PG (WK3, IPNT, ILIMIT, ICYC, ITRN)
    use PUTGETSUBS_MOD, only: IFWRIT, LFWRIT, BFWRIT
    use CVCOM_MOD, only: LBROW, LCAL1, LCAL2, LCALIB, LCNOP, LCOV, LCOVER, LCVNOH, LCVSUM, &
         &LSAGE, LSHOW, LSHRUB, LTHIND, COVOPT, ICEHAB, ICVBGN, IDIST, IGFHAB, IHTYPE, INF, &
         &IOV, IPHYS, ITUN, IUN, JCVNOH, JOSHRB, NKLASS, NSHOW, ICVAGE, ILAYR, INDSP, ISHAPE, &
         &ISHOW, ISSP, ISTAGE, CRAREA, HTMAX, HTMIN, SAGE, SUMCVR, TALLSH, TCOV, ASHT, AVGBHT, &
         &AVGBPC, BHTCF, BPCCF, CCON, CFBXHT, CIND, CLOW, CMED, CRXHT, CTALL, CVAVG, CVFRAC, &
         &HCON, HIND, HTAVG, HTFRAC, PB, PBCV, PCON, PCXHT, PGT0, PIND, PROXHT, SBMASS, SCOV, &
         &SCV, SD2XHT, SDIAM, SH, SHRBHT, SHRBPC, SHT, SPB, STDHT, TCON, TCVOL, TIMESD, TOTBMS, &
         &TOTLCV, TPCTCV, TPROAR, TRECW, TRETOT, TRFBMS, TRSH, TWIGS, TXHT, VOLXHT, XCV, XPB, &
         &XSH
    implicit none

    !     STORE THE COVER DATA FOR A GIVEN STAND.

    !     PART OF THE PARALLEL PROCESSING EXTENSION TO PROGNOSIS.

    ! Common blocks
    include 'PRGPRM.f90'

    ! Variables
    integer :: MXL,MXI,MXR
    parameter (MXL = 12,MXI = 17,MXR = 7)

    integer :: ITRN,ICYC,ILIMIT,IPNT,IP1,ISUB,JSUB
    logical :: LOGICS(MXL)
    real    :: WK3 (MAXTRE)
    integer :: INTS (MXI)
    real    :: REALS (MXR)

    !     SET THE VALUE OF IP1, WHICH WILL CONTROL HOW MANY WORDS
    !     GET WRITTEN DEPENDING ON WHAT CYCLE WE ARE IN.

    IP1 = ICYC+1

    !     PUT THE INTEGER SCALARS.

    INTS ( 1) = COVOPT
    INTS ( 2) = ICVBGN
    INTS ( 3) = IDIST
    INTS ( 4) = IHTYPE
    INTS ( 5) = INF
    INTS ( 6) = IOV
    INTS ( 7) = IP1
    INTS ( 8) = IPHYS
    INTS ( 9) = ITRN
    INTS (10) = ITUN
    INTS (11) = IUN
    INTS (12) = JOSHRB
    INTS (13) = NKLASS
    INTS (14) = NSHOW
    INTS (15) = JCVNOH
    INTS (16) = ICEHAB
    INTS (17) = IGFHAB
    call IFWRIT (WK3, IPNT, ILIMIT, INTS, MXI, 2)

    !     PUT THE LOGICAL SCALARS.

    LOGICS ( 1) = LBROW
    LOGICS ( 2) = LCALIB
    LOGICS ( 3) = LCAL1
    LOGICS ( 4) = LCAL2
    LOGICS ( 5) = LCNOP
    LOGICS ( 6) = LCOV
    LOGICS ( 7) = LCOVER
    LOGICS ( 8) = LCVSUM
    LOGICS ( 9) = LSHOW
    LOGICS (10) = LSHRUB
    LOGICS (11) = LCVNOH
    LOGICS (12) = LSAGE
    call LFWRIT (WK3, IPNT, ILIMIT, LOGICS, MXL, 2)

    !     PUT THE REAL SCALARS.

    REALS (1) = CRAREA
    REALS (2) = HTMAX
    REALS (3) = HTMIN
    REALS (4) = SAGE
    REALS (5) = SUMCVR
    REALS (6) = TALLSH
    REALS (7) = TCOV
    call BFWRIT (WK3, IPNT, ILIMIT, REALS, MXR, 2)

    !     PUT THE ONE DIMENSIONAL ARRAYS.

    call IFWRIT (WK3,IPNT,ILIMIT, ISHOW, 6, 2)
    call IFWRIT (WK3,IPNT,ILIMIT, ILAYR, 31, 2)
    call IFWRIT (WK3,IPNT,ILIMIT, ICVAGE, IP1, 2)
    call IFWRIT (WK3,IPNT,ILIMIT, ISHAPE, ITRN, 2)

    call LFWRIT (WK3,IPNT,ILIMIT, LTHIND, IP1, 2)

    call BFWRIT (WK3, IPNT, ILIMIT, AVGBHT, 3, 2)
    call BFWRIT (WK3, IPNT, ILIMIT, AVGBPC, 3, 2)
    call BFWRIT (WK3, IPNT, ILIMIT, CVAVG, 3, 2)
    call BFWRIT (WK3, IPNT, ILIMIT, CVFRAC, 3, 2)
    call BFWRIT (WK3, IPNT, ILIMIT, HTAVG, 3, 2)
    call BFWRIT (WK3, IPNT, ILIMIT, HTFRAC, 3, 2)
    call BFWRIT (WK3, IPNT, ILIMIT, CRXHT, 16, 2)
    call BFWRIT (WK3, IPNT, ILIMIT, SD2XHT, 16, 2)
    call BFWRIT (WK3, IPNT, ILIMIT, BHTCF, 31, 2)
    call BFWRIT (WK3, IPNT, ILIMIT, BPCCF, 31, 2)
    call BFWRIT (WK3, IPNT, ILIMIT, PB, 31, 2)
    call BFWRIT (WK3, IPNT, ILIMIT, PBCV, 31, 2)
    call BFWRIT (WK3, IPNT, ILIMIT, PCON, 31, 2)
    call BFWRIT (WK3, IPNT, ILIMIT, SH, 31, 2)
    call BFWRIT (WK3, IPNT, ILIMIT, SHRBHT, 31, 2)
    call BFWRIT (WK3, IPNT, ILIMIT, SHRBPC, 31, 2)
    call BFWRIT (WK3, IPNT, ILIMIT, XCV, 31, 2)
    call BFWRIT (WK3, IPNT, ILIMIT, XPB, 31, 2)
    call BFWRIT (WK3, IPNT, ILIMIT, XSH, 31, 2)
    call BFWRIT (WK3, IPNT, ILIMIT, TRECW, ITRN, 2)
    call BFWRIT (WK3, IPNT, ILIMIT, TRFBMS, ITRN, 2)
    call BFWRIT (WK3, IPNT, ILIMIT, TCON, 2,  2)
    call BFWRIT (WK3, IPNT, ILIMIT, CCON, 31, 2)
    call BFWRIT (WK3, IPNT, ILIMIT, HCON, 31, 2)

    !     PUT THE MAXCY1*2 ARRAYS.

    do ISUB = 1,2
       call IFWRIT (WK3,IPNT,ILIMIT, ISTAGE (1,ISUB), IP1, 2)
       call BFWRIT (WK3, IPNT, ILIMIT, ASHT (1,ISUB), IP1, 2)
       call BFWRIT (WK3, IPNT, ILIMIT, CLOW (1,ISUB), IP1, 2)
       call BFWRIT (WK3, IPNT, ILIMIT, CMED (1,ISUB), IP1, 2)
       call BFWRIT (WK3, IPNT, ILIMIT, CTALL (1,ISUB), IP1, 2)
       call BFWRIT (WK3, IPNT, ILIMIT, PGT0 (1,ISUB), IP1, 2)
       call BFWRIT (WK3, IPNT, ILIMIT, SBMASS (1,ISUB), IP1, 2)
       call BFWRIT (WK3, IPNT, ILIMIT, SDIAM (1,ISUB), IP1, 2)
       call BFWRIT (WK3, IPNT, ILIMIT, STDHT (1,ISUB), IP1, 2)
       call BFWRIT (WK3, IPNT, ILIMIT, TCVOL (1,ISUB), IP1, 2)
       call BFWRIT (WK3, IPNT, ILIMIT, TIMESD (1,ISUB), IP1, 2)
       call BFWRIT (WK3, IPNT, ILIMIT, TOTBMS (1,ISUB), IP1, 2)
       call BFWRIT (WK3, IPNT, ILIMIT, TOTLCV (1,ISUB), IP1, 2)
       call BFWRIT (WK3, IPNT, ILIMIT, TPCTCV (1,ISUB), IP1, 2)
       call BFWRIT (WK3, IPNT, ILIMIT, TPROAR (1,ISUB), IP1, 2)
       call BFWRIT (WK3, IPNT, ILIMIT, TRETOT (1,ISUB), IP1, 2)
       call BFWRIT (WK3, IPNT, ILIMIT, TWIGS (1,ISUB), IP1, 2)

       !     PUT THE MAXCY1*2*6 ARRAYS.

       do JSUB = 1,6
          call IFWRIT (WK3,IPNT,ILIMIT, INDSP (1,ISUB,JSUB), IP1, 2)
          call BFWRIT (WK3, IPNT, ILIMIT, CIND (1,ISUB,JSUB), IP1, 2)
          call BFWRIT (WK3, IPNT, ILIMIT, PIND (1,ISUB,JSUB), IP1, 2)
          call BFWRIT (WK3, IPNT, ILIMIT, HIND (1,ISUB,JSUB), IP1, 2)
          300 continue
       end do

       !     PUT THE MAXCY1*2*11 ARRAYS.

       do JSUB = 1,11
          call BFWRIT (WK3, IPNT, ILIMIT, SCOV (1,ISUB,JSUB), IP1, 2)
          call BFWRIT (WK3, IPNT, ILIMIT, TRSH (1,ISUB,JSUB), IP1, 2)
          400 continue
       end do

       !     PUT THE MAXCY1*2*12 ARRAYS.

       do JSUB = 1,12
          call IFWRIT (WK3,IPNT,ILIMIT, ISSP (1,ISUB,JSUB), IP1, 2)
          call BFWRIT (WK3, IPNT, ILIMIT, SCV (1,ISUB,JSUB), IP1, 2)
          call BFWRIT (WK3, IPNT, ILIMIT, SHT (1,ISUB,JSUB), IP1, 2)
          call BFWRIT (WK3, IPNT, ILIMIT, SPB (1,ISUB,JSUB), IP1, 2)
          500 continue
       end do

       !     PUT THE MAXCY1*2*16 ARRAYS.

       do JSUB = 1,16
          call BFWRIT (WK3, IPNT, ILIMIT, CFBXHT (1,ISUB,JSUB), IP1, 2)
          call BFWRIT (WK3, IPNT, ILIMIT, PCXHT (1,ISUB,JSUB), IP1, 2)
          call BFWRIT (WK3, IPNT, ILIMIT, PROXHT (1,ISUB,JSUB), IP1, 2)
          call BFWRIT (WK3, IPNT, ILIMIT, TXHT (1,ISUB,JSUB), IP1, 2)
          call BFWRIT (WK3, IPNT, ILIMIT, VOLXHT (1,ISUB,JSUB), IP1, 2)
          600 continue
       end do
       1000 continue
    end do
    return
  end subroutine CVPUT_PG

end module CVPUT_PG_MOD
