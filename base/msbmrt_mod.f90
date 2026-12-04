!============================================!
!   Compute mature stand breakup mortality   !
!============================================!
! BASE $Id$
! Checked home of MSBMRT (MOD13e). Internal callers import it from this module,
! so the compiler checks its arguments; base/msbmrt.f90 keeps the legacy
! external procedure.
module MSBMRT_MOD
  implicit none
  private
  public :: MSBMRT

contains

  subroutine MSBMRT(EFFMRT,T2KILL,DLO,DHI,MFLAG,DEBUG)
    use BRATIO_MOD, only: BRATIO
    use ARRAYS_MOD, only: DBH, DG, HT, IND, ISP, PROB, WK2
    use PLOT_MOD, only: FINT
    use CONTRL_MOD, only: ICYC, ITRN, JOSTND
    implicit none

    !  THIS SUBROUTINE IS USED TO SIMULATE BREAKUP OF OVERMATURE STANDS
    !  OF TREES BY INFLICTING ADDITIONAL MORTALITY IN THE SPECIFIED
    !  DIAMETER RANGE.  MOVING ACROSS ALL TREE RECORDS IN THE DBH RANGE,
    !  EITHER FROM ABOVE, BELOW, OR THROUGHOUT THE RANGE, IT KILLS A PROPORTION
    !  OF THE TREES PER ACRE REPRESENTED BY A TREE RECORD UNTIL THE TARGET
    !  NUMBER OF TREES IS REACHED. THE TARGET NUMBER OF TREES IS COMPUTED
    !  FROM THE ALTERNATE MORTALITY EQUATION PROVIDED BY THE USER.
    !  CALLED FROM **MORTS** IF THE ALTERNATE MORTALITY LOGIC IS BEING
    !  INVOKED.
    !  NOTE: IF THE MORTALITY EFFICIENCY IS SET TO LOW TO ACHIEVE THE TARGET
    !        MORTALITY, IT GETS RECOMPUTED IN **MORTS** FOR THIS CYCLE AND
    !        PROCESSING CONTINUES.
    !  NOTE: TO BE ABSOLUTELY CORRECT, THIS ROUTINE SHOULD ITERATIVELY
    !        SOLVE THE NUMBER OF TREES TO KILL WITH THE QMD AND THE MORTALITY
    !        EFFICIENCY. HOWEVER, SINCE INVOKING THIS LOGIC REQUIRES A RESET
    !        OF THE MORTALITY TRAJECTORY NEXT CYCLE ANYWAY, IT SEEMS
    !        SUFFICIENT TO JUST TAKE THIS 1 PASS APPROXIMATATION AND GO ON.
    !        GED 6/10/09

    ! Common blocks
    include 'PRGPRM.f90'

    ! Variables
    logical :: DEBUG
    real    :: T2KILL,XKILL,TEMKIL,SUMKIL,TEMP,EFFMRT,DLO,DHI,DBHEND,BARK
    integer :: K,IJ,JJ,MFLAG

    ! PRINT STARTING DEBUG IF CALLED FOR

    if (DEBUG) write(JOSTND,10)ICYC,T2KILL,EFFMRT
    10 FORMAT(' ENTERING SUBROUTINE MSBMRT  CYCLE =',I5,'  TREES TO KILL &
         &= ',F9.4,'  MORTALITY EFFICIENCY =',F9.4)
    if (DEBUG) write(JOSTND,11)DLO,DHI,MFLAG
    11 FORMAT(' ENTERING SUBROUTINE MSBMRT  LOWER DBH =',F7.3,'  UPPER DB&
         &H =',F7.3,'  MORTALITY FLAG = ',I4)
    if (DEBUG)write(JOSTND,15)ITRN,(WK2(JJ),JJ = 1,ITRN)
    15 format(' ENTERING MSBMRT ITRN,WK2= ',I10,/, &
         & 97(1H ,14F9.4,/))
    if (DEBUG)write(JOSTND,20)ITRN,(IND(JJ),JJ = 1,ITRN)
    20 format(' IN MSBMRT ITRN,IND =',I6,/,86(1H ,32I4,/))

    !  ENTER THE LOOP FOR SPECIES DEPENDENT VARIABLES
    !  NOTE, IND() CONTAINS THE DIAMETER SORTED INDICIES; IND(1)=INDEX OF
    !  THE LARGEST DIAMETER TREE; IND(ITRN)=INDEX OF SMALLEST DIAMETER TREE

    TEMP = 0.
    TEMKIL = 0.
    SUMKIL = 0.
    if (MFLAG.eq.1 .or. MFLAG.eq.3) then
       do K = 1,ITRN
          IJ = IND(K)
          BARK = BRATIO(ISP(IJ),DBH(IJ),HT(IJ))
          DBHEND = DBH(IJ)+(DG(IJ)/BARK)*(FINT/10.0)
          if (DBHEND.ge.DLO .and. DBHEND.lt.DHI) then
             XKILL = (PROB(IJ)-WK2(IJ))*EFFMRT
             TEMP = PROB(IJ)-WK2(IJ)-XKILL
             if (TEMP .lt. 0.00001)XKILL = PROB(IJ)-WK2(IJ)
             if (XKILL .lt. 0.)XKILL = 0.
             TEMKIL = SUMKIL+XKILL
             if (TEMKIL .gt. T2KILL)XKILL = T2KILL-SUMKIL
             SUMKIL = SUMKIL+XKILL
             WK2(IJ) = WK2(IJ)+XKILL
             if (DEBUG)write(JOSTND,30)IJ,DBHEND,PROB(IJ),WK2(IJ),XKILL, &
                  & SUMKIL,T2KILL,EFFMRT
             30 format(' IN MSBMRT13 IJ,DBH,PROB,WK2,XKILL,SUMKIL,T2KILL,', &
                  & 'EFFMRT= ',/,1H ,I5,7F12.5)
             if (SUMKIL .ge. T2KILL)go to 50
          end if
       end do
    else
       do K = ITRN,1,-1
          IJ = IND(K)
          BARK = BRATIO(ISP(IJ),DBH(IJ),HT(IJ))
          DBHEND = DBH(IJ)+(DG(IJ)/BARK)*(FINT/10.0)
          if (DBHEND.ge.DLO .and. DBHEND.lt.DHI) then
             XKILL = (PROB(IJ)-WK2(IJ))*EFFMRT
             TEMP = PROB(IJ)-WK2(IJ)-XKILL
             if (TEMP .lt. 0.00001)XKILL = PROB(IJ)-WK2(IJ)
             if (XKILL .lt. 0.)XKILL = 0.
             TEMKIL = SUMKIL+XKILL
             if (TEMKIL .gt. T2KILL)XKILL = T2KILL-SUMKIL
             SUMKIL = SUMKIL+XKILL
             WK2(IJ) = WK2(IJ)+XKILL
             if (DEBUG)write(JOSTND,40)IJ,DBHEND,PROB(IJ),WK2(IJ),XKILL, &
                  & SUMKIL,T2KILL,EFFMRT
             40 format(' IN MSBMRT2 IJ,DBH,PROB,WK2,XKILL,SUMKIL,T2KILL,', &
                  & 'EFFMRT= ',/,1H ,I5,7F12.5)
             if (SUMKIL .ge. T2KILL)go to 50
          end if
       end do
    end if

    50 continue
    if (DEBUG)write(JOSTND,9010)ITRN,(WK2(JJ),JJ = 1,ITRN)
    9010 format(' LEAVING MSBMRT 9010 FORMAT ITRN,WK2= ',I10,/, &
         & 97(1H ,14F9.4,/))
    if (DEBUG)write(JOSTND,90)ICYC
    90 format(' LEAVING SUBROUTINE MSBMRT  CYCLE =',I5)

    return
  end subroutine MSBMRT

end module MSBMRT_MOD
