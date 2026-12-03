!=======================================!
!   Estimate tree age and site height   !
!=======================================!
! WC $Id$
! OP, PN, WC implementation of FINDAG (MOD12 + SP10), renamed FINDAG_WC. Each
! of these variants' BINDIMPL routine binds it to the dispatcher in
! dispatch/findag_mod.f90 when the program is loaded; callers use the
! dispatcher. The bodies are unchanged.
module FINDAG_WC_MOD
  use NATIVE_EXTENTS_MOD, only: MAXSP_TABLE => MAXSP_WC
  implicit none
  private
  public :: FINDAG_WC

contains

  subroutine FINDAG_WC(I,ISPC,D,D2,H,SITAGE,SITHT,AGMAX1,HTMAX,HTMAX2,&
       &DEBUG)
    use HTCALC_MOD, only: HTCALC
    implicit none

    !  THIS ROUTINE FINDS EFFECTIVE TREE AGE BASED ON INPUT VARIABLE(S)
    !  CALLED FROM **COMCUP
    !  CALLED FROM **CRATET
    !  CALLED FROM **HTGF

    ! Common blocks
    include 'PRGPRM.f90'
    include 'CONTRL.f90'
    include 'ARRAYS.f90'
    include 'PLOT.f90'

    !  LOCAL VARIABLE DEFINITIONS:

    !  INCRNG = HAS A VALUE OF 1 WHEN THE SITE CURVE HAS BEEN MONOTONICALLY
    !           INCREASING IN PREVIOUS ITERATIONS.
    !   OLDHG = HEIGHT GUESS FROM PREVIOUS ITERATION.

    !  DECLARATIONS

    ! Variables
    logical :: DEBUG
    integer :: I,ISPC,MAPPHD,MAPHD(MAXSP),INCRNG
    real    :: AGMAX(MAXSP),AG,DIFF,H,HGUESS,SINDX,TOLER
    real    :: HDRAT1(8),HDRAT2(8)
    real    :: SITAGE,SITHT,AGMAX1,HTMAX,HTMAX2,D,D2,OLDHG

    !  DATA STATEMENTS

    data AGMAX  / MAXSP*200. /
    data MAPHD(1:MAXSP_TABLE)  /3*1,2*2,6,2,2*3,2,4,4*5,2*6,3,2*7,8*8,5*3,4*8,2*6/
    data HDRAT1 /4.3396271,4.3149844,3.2412923,2.3475244,&
         &5.5324838,6.3657425,4.0156013,3.9033821/
    data HDRAT2 /43.9957174,39.6317079,62.7139427,65.7622908,&
         &18.6043842,16.2223589,51.9732476,59.3370816/

    !  INITIALIZATIONS

    TOLER = 2.0
    SINDX = SITEAR(ISPC)
    AGMAX1 = AGMAX(ISPC)
    AG = 2.0
    MAPPHD = MAPHD(ISPC)
    HTMAX = HDRAT1(MAPPHD)*D+HDRAT2(MAPPHD)
    HTMAX2 = HDRAT1(MAPPHD)*D2+HDRAT2(MAPPHD)

    !  CRATET CALLS FINDAG AT THE BEGINING OF THE SIMULATION TO
    !  CALCULATE THE AGE OF INCOMMING TREES.  AT THIS POINT ABIRTH(I)=0.
    !  THE AGE OF INCOMMING TREES HAVING H>=HMAX IS CALCULATED BY
    !  ASSUMEING A GROWTH RATE OF 0.10FT/YEAR FOR THE INTERVAL H-HMAX.
    !  TREES REACHING HMAX DURING THE SIMULATION ARE IDENTIFIED IN HTGF.

    if (H .ge. HTMAX) then
       SITAGE = AGMAX1 + (H - HTMAX)/0.10
       SITHT = H
       if (DEBUG)write(JOSTND,*)' H,HTMAX,AGMAX1,SITAGE,SITHT= ',&
            &H,HTMAX,AGMAX1,SITAGE,SITHT
       go to 30
    end if

    HGUESS = 0.
    75 continue
    OLDHG = HGUESS

    !  CALL HTCALC TO CALCULATE POTENTIAL HT GROWTH

    INCRNG = 0
    HGUESS = 0.0
    call HTCALC(SINDX,ISPC,AG,HGUESS,JOSTND,DEBUG)

    if (DEBUG)write(JOSTND,91200)AG,HGUESS,H
    91200 format(' IN GUESS AN AGE--AGE,HGUESS,H ',3F10.2)

    !  AVOID NEGATIVE PREDICTED HEIGHTS AT SMALL AGES FROM SOME SI CURVES
    !  GED 4/20/18

    if (HGUESS .lt.1.)go to 175

    DIFF = ABS(HGUESS-H)
    if (DIFF .le. TOLER .or. H .lt. HGUESS) then
       SITAGE = AG
       SITHT = HGUESS
       if (DEBUG) then
          write(JOSTND, *)' DIFF,TOLER,H,HGUESS,AG,SITAGE,SITHT= ',&
               &DIFF,TOLER,H,HGUESS,AG,SITAGE,SITHT
       end if
       go to 30
    end if

    !  SOME SITE CURVES DECREASE AT THE START BEFORE INCREASING. IF DECREASING,
    !  KEEP GOING; IF SITE CURVE WAS INCREASING, BUT NOW HAS FLATTENED OFF, STOP
    !  THE ITERATION GED 04/19/18

    DIFF = (HGUESS-OLDHG)
    if (OLDHG.ne.0.0.and. DIFF.ge.0.05) INCRNG = 1
    if (DEBUG)write(JOSTND,*)' IN FINDAG OLDHG,DIFF,INCRNG= ',&
         &OLDHG,DIFF,INCRNG
    if (INCRNG.eq.1.and. DIFF .lt.0.05) then
       SITAGE = AG
       SITHT = HGUESS
       if (DEBUG) then
          write(JOSTND, *)' SITE CURVE FLAT OLDHG,AG,HGUESS,SITAGE,',&
               &'SITHT= ',OLDHG,AG,HGUESS,SITAGE,SITHT
       end if
       go to 30
    end if

    175 continue
    AG = AG + 2.

    if (AG .gt. AGMAX1) then

       !  H IS TOO GREAT AND MAX AGE IS EXCEEDED

       SITAGE = AGMAX1
       SITHT = H
       go to 30
    else
       go to 75
    end if

    30 continue
    if (DEBUG)write(JOSTND,50)I,SITAGE,SITHT
    50 format(' LEAVING SUBROUTINE FINDAG  I,SITAGE,SITHT =',&
         &I5,2F10.3)

    return
  end subroutine FINDAG_WC
    !**END OF CODE SEGMENT

end module FINDAG_WC_MOD
