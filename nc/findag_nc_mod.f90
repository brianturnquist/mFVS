!=======================================!
!   Estimate tree age and site height   !
!=======================================!
! NC $Id$
! NC implementation of FINDAG (MOD12 + SP10), renamed FINDAG_NC. The NC
! BINDIMPL routine binds it to the dispatcher in dispatch/findag_mod.f90 when
! the program is loaded; callers use the dispatcher. The bodies are unchanged.
module FINDAG_NC_MOD
  implicit none
  private
  public :: FINDAG_NC

contains

  subroutine FINDAG_NC(I,ISPC,D1,D2,H,SITAGE,SITHT,AGMAX1,HTMAX1,&
       &HTMAX2,DEBUG)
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
    integer :: I,ISPC,INCRNG
    real    :: AGMAX(MAXSP),AG,DIFF,HGUESS,SINDX,TOLER
    real    :: D1,D2,H,SITAGE,SITHT,AGMAX1,HTMAX1,HTMAX2
    real    :: RDANUW,OLDHG

    !  DATA STATEMENTS

    data AGMAX/MAXSP*200.0/

    !  DUMMY ARGUMENT NOT USED WARNING SUPPRESSION SECTION

    RDANUW = D1
    RDANUW = D2
    RDANUW = HTMAX2

    !  INITIALIZATIONS

    AG = 2.0
    TOLER = 2.0
    AGMAX1 = AGMAX(ISPC)
    HTMAX1 = 300.
    SINDX = SITEAR(ISPC)

    !  CRATET CALLS FINDAG AT THE BEGINING OF THE SIMULATION TO
    !  CALCULATE THE AGE OF INCOMMING TREES.  AT THIS POINT ABIRTH(I)=0.
    !  THE AGE OF INCOMMING TREES HAVING H>=HMAX IS CALCULATED BY
    !  ASSUMEING A GROWTH RATE OF 0.10FT/YEAR FOR THE INTERVAL H-HMAX.
    !  TREES REACHING HMAX DURING THE SIMULATION ARE IDENTIFIED IN HTGF.

    if (H .ge. HTMAX1) then
       SITAGE = AGMAX1 + (H - HTMAX1)/0.10
       SITHT = H
       go to 30
    end if

    INCRNG = 0
    HGUESS = 0.
    75 continue
    OLDHG = HGUESS

    !  CALL HTCALC TO CALCULATE POTENTIAL HT GROWTH

    call HTCALC(SINDX,ISPC,AG,HGUESS,JOSTND,DEBUG)

    if (DEBUG)write(JOSTND,91200)I,AG,HGUESS,H
    91200 format(' IN GUESS AN AGE--I,AG,HGUESS,H ',I5,3F10.2)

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
    if (DEBUG)write(JOSTND,50)I,SITAGE,SITHT,AGMAX1,HTMAX1
    50 format(' LEAVING SUBROUTINE FINDAG I,SITAGE,SITHT,AGMAX1,HTMAX1=',&
         &I5,4F10.3)

    return
  end subroutine FINDAG_NC
    !**END OF CODE SEGMENT

end module FINDAG_NC_MOD
