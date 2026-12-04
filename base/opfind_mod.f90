!===============================!
!   Find scheduled activities   !
!===============================!
! BASE $Id$
! Checked home of OPFIND, OPGET, OPGETC, OPCHPR, OPDONE, OPDEL1, OPDEL2 and
! OPDEL3 (MOD13b). Internal callers import them from this module, so the
! compiler checks their arguments; base/opfind.f90 keeps the legacy external
! procedures.
module OPFIND_MOD
  use VARCFG_MOD, only: CFG_LMETRICVAR
  implicit none
  private
  public :: OPFIND, OPGET, OPGETC, OPCHPR, OPDONE, OPDEL1, OPDEL2, OPDEL3

contains

  subroutine OPFIND (NMYA,MYACTS,NTODO)
    use OPMERG_MOD, only: OPMERG
    use OPEVAL_MOD, only: OPEVAL
    use MCNVRT_MOD, only: MCNVRT
    use METRIC_MOD, only: N_METRIC_PRMS
    implicit none

    !     OPTION PROCESSING ROUTINE - NL CROOKSTON - JAN 1981 - MOSCOW

    !     OPFIND FINDS THE NUMBER OF (NTODO) ACTIVITIES THAT THE CALLING
    !     ROUTINE IS CAPABLE OF DOING IN THE LIST OF ACTIVITIES THAT ARE
    !     TO BE DONE DURING THE CURRENT CYCLE.

    !     NMYA  = THE NUMBER OF ACTIVITIES THE CALLING ROUTINE IS CAPABLE
    !             OF ACCOMPLISHING (DIMENSION OF MYACTS).
    !     MYACTS= THE LIST OF ACTIVITIES IN ASCENDING ORDER.
    !     NTODO = THE NUMBER OF ACTIVITIES WHICH ARE TO BE DONE THIS
    !             CYCLE.

    ! Common blocks
    include 'PRGPRM.f90'
    include 'OPCOM.f90'

    ! Variables
    real    :: PRMS(*)
    integer :: MYACTS(*)
    integer :: NTODO,NMYA,NPRMS,IACTK,IDT,MXPM,ITODO1,IREFN,IRC,J1,J2,J
    integer :: ITODO5,ILEN,I,NPRMS1,ITODO2,IDT4,ITODO3,ITODO4,ISQNUM
    integer :: IYR2,IYR1,I2,II,I3,IDT3
    character(len=*) :: STR

    integer :: IX

    !     ARRAY OF CONVERSION FACTORS TO GIVE PRMS ARRAY IN THE
    !     USER'S CHOICE OF UNITS: VECTOR OF 1'S BY DEFAULT

    real    :: XMLT(N_METRIC_PRMS)

    !     FIND THE ACTIVITIES.  STORE A LIST OF POINTERS TO THE
    !     ACTIVITIES IN THE ARRAY IPTODO.

    call OPMERG (NMYA,MYACTS,NTODO)
    KTODO = NTODO
    return

    entry OPGET (ITODO1,MXPM,IDT,IACTK,NPRMS,PRMS)

    !     OPGET GETS THE "ITH" ACTIVITY OF THE NUMBER OF ACTIVITIES
    !     TO DO (NTODO) WHICH ARE FOUND BY CALLING OPFIND.

    !     ITODO1= WHICH OF THE NUMBER TO DO THE USER WANTS RETURNED.
    !             FOR EXAMPLE: IF NTODO=6 AND THE ROUTINE CALLING OPGET
    !             WANTS THE 5TH OF THE 6 ACTIVITIES, THEN I IS SET EQUAL
    !             TO 5.
    !     MXPM  = THE DIMENSION OF PRMS; THE MAXIMUM NUMBER OF PARMS
    !             WHICH CAN BE RETURNED TO THE CALLING ROUTINE.
    !     IDT   = THE DATE THE OPTION IS SCHEDULED TO OCCUR.
    !     IACTK = RETURN THE ACTUAL ACTIVITY KODE; OR:
    !             -1 IF I IS GREATER THAN THE NUMBER TO DO, OR
    !             -ACTUAL ACTIVITY CODE IF THE ACTIVITIY WAS FLAGED AS
    !             DELETED OR ACCOMPLISHED BETWEEN THIS CALL TO OPGET AND THE
    !             LAST CALL TO OPFIND.  ACTIVITIES DELETED AT OTHER TIMES
    !             WILL NOT BE "FOUND" BY OPFIND.
    !     NPRMS = THE ACTUAL NUMBER OF PARAMETERS RETURNED; OR:
    !             -NPRMS IF THE NUMBER OF PARAMETERS PRESENT FOR THE
    !             OPTION IS GREATER THAN THE VALUE OF 'MXPM''.
    !             IABS(NPRMS) IS EQUAL TO THE NUMBER OF PARMS PRESENT.
    !     PRMS  = THE PARAMETERS ARRAY.

    !     SET THE DEFAULT VALUE FOR THE IMPERIAL->METRIC CONVERSIONS

    if (CFG_LMETRICVAR) then
       do I = 1,N_METRIC_PRMS
          XMLT(I) = 1.
       end do
    end if

    !     OPGET GETS THE "ITH" ACTIVITY OF THE NUMBER OF ACTIVITIES
    !     TO DO (NTODO) WHICH ARE FOUND BY CALLING OPFIND.

    !     ITODO1= WHICH OF THE NUMBER TO DO THE USER WANTS RETURNED.
    !             FOR EXAMPLE: IF NTODO=6 AND THE ROUTINE CALLING OPGET
    !             WANTS THE 5TH OF THE 6 ACTIVITIES, THEN I IS SET EQUAL
    !             TO 5.
    !     MXPM  = THE DIMENSION OF PRMS; THE MAXIMUM NUMBER OF PARMS
    !             WHICH CAN BE RETURNED TO THE CALLING ROUTINE.
    !     IDT   = THE DATE THE OPTION IS SCHEDULED TO OCCUR.
    !     IACTK = RETURN THE ACTUAL ACTIVITY KODE; OR:
    !             -1 IF I IS GREATER THAN THE NUMBER TO DO, OR
    !             -ACTUAL ACTIVITY CODE IF THE ACTIVITIY WAS FLAGED AS
    !             DELETED OR ACCOMPLISHED BETWEEN THIS CALL TO OPGET AND THE
    !             LAST CALL TO OPFIND.  ACTIVITIES DELETED AT OTHER TIMES
    !             WILL NOT BE "FOUND" BY OPFIND.
    !     NPRMS = THE ACTUAL NUMBER OF PARAMETERS RETURNED; OR:
    !             -NPRMS IF THE NUMBER OF PARAMETERS PRESENT FOR THE
    !             OPTION IS GREATER THAN THE VALUE OF 'MXPM''.
    !             IABS(NPRMS) IS EQUAL TO THE NUMBER OF PARMS PRESENT.
    !     PRMS  = THE PARAMETERS ARRAY.

    !     SET THE ACTIVITY CODE

    if (ITODO1 .le. KTODO) goto 10
    IACTK = -1
    return
    10 continue
    IREFN = IPTODO(ITODO1)
    NPRMS = 0
    IACTK = -1

    !     IF THE PARAMETER POINTER IS LESS THAN ZERO, THE PARMS ARE AN
    !     EXPRESSION.  CALL OPEVAL TO EVALUATE THE EXPRESSION AND LOAD
    !     THE PARAMETER ARRAYS.

    if (IACT(IREFN,2).lt.0) then
       call OPEVAL (IREFN,IRC)
       if (IRC.ne.0) return
       if (CFG_LMETRICVAR) then
          call MCNVRT (IACT(IREFN,1),1,PRMS,XMLT)
       end if
    end if
    if (IACT(IREFN,4).eq.0) IACTK = 1
    IACTK = IACT(IREFN,1)*IACTK
    IDT = IDATE(IREFN)

    !     SET NUMBER OF PARAMETERS

    J1 = IACT(IREFN,2)
    if (J1.eq.0) return
    J2 = IACT(IREFN,3)
    NPRMS = J2-J1+1
    if (NPRMS .le. MXPM) goto 20
    J2 = J2-(NPRMS-MXPM)
    NPRMS = -NPRMS
    20 continue

    !     MOVE THE PARAMETERS.

    do J = J1,J2
       if (CFG_LMETRICVAR) then
          IX = J-J1+1
          if (IX .gt.0.and. IX .le. N_METRIC_PRMS)&
               &PARMS(J) = PARMS(J)*XMLT(IX)
          PRMS(IX) = PARMS(J)
       else
          PRMS(J-J1+1) = PARMS(J)
       end if
       30 continue
    end do
    return

    entry OPGETC (ITODO5,STR)

    !     OPGETC GETS CHARACTER STRING ASSOCIATED WITH THE "ITODO5" ACTIVITY

    !     ITODO5= WHICH OF THE NUMBER TO DO THE USER WANTS RETURNED.
    !     STR   = THE CHARACTER STRING, BLANK IF NONE...OR BLANK IF
    !             THE COMMAND IS TOO LONG FOR STR.

    STR = ' '
    ILEN = LEN(STR)
    if (ITODO5 .gt. KTODO) return
    IREFN = IPTODO(ITODO5)
    if (IACT(IREFN,5).eq.0) return
    J = 1
    do I = IACT(IREFN,5),MXCACT
       if (J.gt.ILEN) then
          STR = ' '
          return
       end if
       if (CACT(I).eq.CHAR(0)) return
       STR(J:J) = CACT(I)
       J = J+1
    end do
    return

    entry OPCHPR (ITODO2,NPRMS1,PRMS)

    !     OPCHPR IS USED TO CHANGE THE VALUE OF A STORED PARAMETER OF
    !     FOR AN ACTIVITY.  YOU CAN NOT CHANGE THE PARAMETER VALUES OF
    !     ACTIVITIES WHICH HAVE COMPUTABLE PARAMETERS THAT HAVE NOT BEEN
    !     COMPUTED.

    !     ITODO2 = THE "ITH" ACTIVITY OF THE "NTODO".
    !     NPRMS1 = THE NUMBER OF PARAMETERS IN PRMS.
    !     PRMS   = THE NEW PARAMETERS.

    if (ITODO2.le.KTODO) then
       IREFN = IPTODO(ITODO2)

       !        IF THERE IS ENOUGH ROOM IN PARMS, AND IF THE ACTIVITY GROUP
       !        DOES NOT HAVE UNCOMPUTED, COMPUTABLE PARAMETERS, THEN
       !        STORE THE NEW PARAMETERS. DON'T WRITE OVER THE OLD PARAMETERS.

       if (IMPL+NPRMS1-1.le.ITOPRM .and. IACT(IREFN,2).ge.0) then
          IACT(IREFN,2) = IMPL
          do J = 1,NPRMS1
             PARMS(IMPL) = PRMS(J)
             IMPL = IMPL+1
             35 continue
          end do
          IACT(IREFN,3) = IMPL-1
       end if
    end if
    return

    entry OPDONE (ITODO3,IDT4)

    !     OPDONE IS USED TO SET THE DATE AN OPTION IS ACTUALLY
    !     ACCOMPLISHED; THEREFORE MAINTAINING AN ACCURATE HISTORY OF
    !     ACTIVITIES.  IT CAN ALSO BE USED TO SET THE STATUS OF THE
    !     ACTIVITY TO ANY VALUE PASSED AS 'IDT4', EXCEPT 0.

    !     ITODO3= THE "ITH" ACTIVITY OF THE "NTODO".
    !     IDT4  = THE YEAR THE ACTIVITY IS ACTUALLY IMPLEMENTED.

    if (ITODO3 .gt. KTODO) return
    IREFN = IPTODO(ITODO3)
    ISEQDN = ISEQDN+1
    ISEQ(IREFN) = ISEQDN
    IACT(IREFN,4) = IDT4
    if (IDT4.eq.0) IACT(IREFN,4) = 1
    return

    entry OPDEL1 (ITODO4)

    !     OPDEL1 IS USED TO DELETE THE ITH ACTIVITY OF THE NTODO.

    if (ITODO4 .gt. KTODO) return
    IREFN = IPTODO(ITODO4)
    IACT(IREFN,4) = -1
    return

    entry OPDEL2 (IYR1,IYR2,IACTK,ISQNUM)

    !     OPDEL2 IS USED TO DELETE ALL OF THE OCCURACES OF ACTIVITY
    !     IACTK FROM THE ACTIVITY SCHEDULE IF IT MEETS THE FOLLOWING
    !     SEARCH RESTRICTIONS:

    !             A.  NOT YET ACCOMPLISHED
    !             B.  IS SCHEDULED TO OCCUR ON OR AFTER IYR1 AND
    !                 ON OR BEFORE IYR2,
    !             C.  MEETS 'ISQNUM' RESTRICTIONS:
    !                 ISQNUM=0, DELETE ALL OCCURANCES
    !                 ISQNUM>0, DELETE OCCURANCE ISQNUM
    !                 ISQNUM<0, DELETE ALL EXCEPT IABS(ISQNUM) TIMES
    !                           THE ACTIVITY IS SCHEDULED.

    !     J1=COUNTER, STORES THE NUMBER OF OCCURANCES FOUND.

    J1 = 0
    I2 = IMGL-1
    do II = 1,I2
       I3 = IOPSRT(II)
       IDT3 = IDATE(I3)
       if (.not.(IDT3.ge.IYR1.and.IDT3.le.IYR2.and.IACT(I3,4).eq.0 &
            & .and.IACT(I3,1).eq.IACTK)) goto 50
       if (ISQNUM.eq.0) goto 40
       J1 = J1+1
       if (J1.ne.ISQNUM) goto 50
       40 continue
       IACT(I3,4) = -1
       if (ISQNUM .gt. 0) return
       50 continue
    end do
    if (ISQNUM .ge. 0) return
    if (-ISQNUM .ge. J1) return

    !     NOTE: ISQNUM < 0, AND THERE ARE MORE OCCURANCES THAN -ISQNUM;
    !     THEREFORE, WE MUST DELETE ALL EXCEPT -ISQNUM TIMES THE ACTIVITY
    !     OCCURES BETWEEN IYR1 AND IYR2.

    !     J2 IS USED TO COUNT THE NUMBER OF DELETIONS, AND
    !     J1 IS HOLDS THE NUMBER OF DELETIONS WHICH MUST BE ACCOMPLISHED.

    J2 = 0
    J1 = J1+ISQNUM
    do II = 1,I2
       I3 = IOPSRT(II)
       IDT3 = IDATE(I3)
       if (.not.(IDT3.ge.IYR1.and.IDT3.le.IYR2.and.IACT(I3,4).eq.0 &
            & .and.IACT(I3,1).eq.IACTK)) goto 60
       IACT (I3,4) = -1
       J2 = J2+1
       if (J2 .ge. J1) return
       60 continue
    end do
    return

    entry OPDEL3 (IACTK)

    !     OPDEL3 IS USED TO DELETE AN ACTIVITY IF IT OCCURS AS ONE
    !     OF THE ACTIVITIES TO BE SCHEDULED WHEN ANY EVENT OCCURS.

    I2 = IEPT+1
    if (I2.gt.MAXACT) return
    do I = I2,MAXACT
       if (IACT(I,1).eq.IACTK) IACT(I,4) = -1
       80 continue
    end do
    return
  end subroutine OPFIND

end module OPFIND_MOD
