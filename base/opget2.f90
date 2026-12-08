!===================================!
!   Retrieve scheduled activities   !
!===================================!
! BASE $Id$
! Checked home of OPGET2 (MOD13b). Internal callers import it from this module,
! so the compiler checks its arguments; base/opget2.f90 keeps the legacy
! external procedure.
module OPGET2_MOD
  implicit none
  private
  public :: OPGET2

contains

  subroutine OPGET2 (IACTK,IDT,IYR1,IYR2,ISQNUM,MXPM,NPRMS, &
       & PRMS,KODE)
    use OPEVAL_MOD, only: OPEVAL
    use OPCOM_MOD, only: IMGL, IACT, IDATE, IOPSRT, PARMS
    implicit none

    !     OPTION PROCESSING ROUTINE - NL CROOKSTON - JUNE 1981 - MOSCOW

    !     OPGET2 IS USED MUCH LIKE OPGET TO RETREIVE AN ACTIVITY WHICH
    !     IS SCHEDULED TO BE ACCOMPLISHED AND TO MOVE THE PARAMETERS
    !     STORED IN THE ARRAY PARMS TO ARRAYS OWNED BY THE CALLING
    !     ROUTINE.  OPGET2 IS VERY USEFUL WHEN THE RANGE OF DATES OF
    !     INTEREST DIFFERS FROM THE CYCLE DATES.  THE ARGUMENTS:

    !     IACTK = THE ACTIVITY CODE
    !     IDT   = THE DATE THE ACTIVITY IS ACTUALLY SCHEDULED.
    !     IYR1  = THE EARLYEST DATE IN THE SEARCH.
    !     IYR2  = THE LATEST DATE IN THE SEARCH. IYR1 AND IYR2 DEMARK THE
    !             RANGE OF DATES OF INTEREST.
    !     ISQNUM= THE OCCURANCE NUMBER OF INTEREST.  IF ISQNUM IS PASSED
    !             AS A ZERO, THE LAST OCCURANCE OF THE ACTIVITY WHICH IS
    !             SCHEDULED BETWEEN IYR1 AND IYR2 IS PROCESSED, OTHERWISE
    !             THE ISQNUM TH OCCURANCE OF THE ACTIVITY IS PROCESSED.
    !     MXPM  = THE MAXIMUM NUMBER OF PARAMETERS THE CALLING ROUTINE
    !             CAN ACCEPT; DIMENSION OF PRMS.
    !     NPRMS = THE NUMBER OF PARAMETERS RETURNED, OR -NPRMS IF THE
    !             NUMBER OF PARAMETERS PRESENT FOR THE ACTIVITY IS
    !             GREATER THAN THE VALUE OF MXPM.
    !     PRMS  = THE PARAMETER ARRAY.
    !     KODE  = RETURN CODE, WHERE:
    !             0 IMPLIES NO ERRORS.
    !             1 IMPLIES THE ACTIVITY REFERENCED COULD NOT BE FOUND.

    ! Common blocks
    include 'PRGPRM.f90'

    ! Variables
    integer :: KODE,NPRMS,ISQNUM,IYR2,IYR1,IDT,IACTK,MXPM,IFIND
    integer :: NTIMES,I2,II,I,ID,J1,IRC,J2,J
    real    :: PRMS(MXPM)

    !     PREFORM THE SEARCH FOR THE ACTIVITY IN ASSENDING DATE ORDER.

    10 continue
    KODE = 0
    IFIND = 0
    NTIMES = 0
    I2 = IMGL-1
    do II = 1,I2
       I = IOPSRT(II)
       ID = IDATE(I)
       if (ID.lt.IYR1 .or. ID.gt.IYR2 .or. IACTK.ne.IACT(I,1)) goto 40
       if (IACT(I,4).ne.0) goto 40
       NTIMES = NTIMES+1
       if (ISQNUM.gt.0) goto 30
       IFIND = I
       goto 40
       30 continue
       if (ISQNUM.ne.NTIMES) goto 40
       IFIND = I
       goto 50
       40 continue
    end do
    50 continue
    if (IFIND.gt.0) goto 60
    KODE = 1
    return

    !     THE SEARCH IS COMPLETE - PROCEED WITH THE OPERATION.

    60 continue
    J1 = IACT(IFIND,2)

    !     IF J1 IS LESS THAN ZERO, THE OPTION WAS SPECIFIED WITH THE PARMS
    !     OPTION.  CALL OPEVAL TO EVALUATE THE PARAMETERS.  IF THE RETURN
    !     CODE FROM OPEVAL IS GT THAN ZERO, ONE OR MORE PARAMETER IS
    !     UNDEFINED AND THE ACTIVITY IS 'DELETED'; SO GO LOOK FOR ANOTHER.

    if (J1.lt.0) then
       call OPEVAL (IFIND,IRC)
       if (IRC.gt.0) goto 10
       J1 = IACT(IFIND,2)
    end if
    IDT = IDATE(IFIND)
    NPRMS = 0
    if (J1.eq.0) return
    J2 = IACT(IFIND,3)
    NPRMS = J2-J1+1
    if (NPRMS.le.MXPM) goto 90
    J2 = J2-(NPRMS-MXPM)
    NPRMS = -NPRMS
    90 continue
    do J = J1,J2
       PRMS(J-J1+1) = PARMS(J)
       100 continue
    end do
    return
  end subroutine OPGET2

end module OPGET2_MOD
