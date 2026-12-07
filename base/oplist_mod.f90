!==============================!
!   Write activity summaries   !
!==============================!
! BASE $Id$
! Checked home of OPLIST and OPKEY (MOD13b). Internal callers import them from
! this module, so the compiler checks their arguments; base/oplist.f90 keeps
! the legacy external procedures.
module OPLIST_MOD
  use VARCFG_MOD, only: CFG_LMETRICVAR
  implicit none
  private
  public :: OPLIST

contains

  recursive subroutine OPLIST (LFIRST,NPLT,MGMID,ITITLE)
    use EXBM_MOD, only: BMKEY
    use DBSCMPU_MOD, only: DBSCMPU
    use DBSIN_MOD, only: DBSKEY
    use OPBISR_MOD, only: OPBISR
    use OPKEY_MOD, only: NTRSLT, ITRSL1, ITRSL2, METRIC_ACTIVITIES
    use OPSORT_MOD, only: OPSORT
    use FMIN_MOD, only: FMKEY
    use EXCLIM_MOD, only: CLKEY
    use EXCOV_MOD, only: CVKEY
    use EXECON_MOD, only: ECKEY
    use EXRD_MOD, only: RDKEY
    use EXMIST_MOD, only: MISKEY
    use ESIN_MOD, only: ESKEY
    use EXDFTM_MOD, only: TMKEY
    use EXMPB_MOD, only: MPKEY
    use EXBRUS_MOD, only: BRKEY
    use EXBUDL_MOD, only: BWEKEY
    use EXDFB_MOD, only: DFBKEY
    use OPCYCL_MOD, only: OPCYCL
    use MCNVRT_MOD, only: MCNVRT
    use ECOPLS_MOD, only: ECOPLS
    use METRIC_MOD, only: N_METRIC_PRMS
    use KEYCOM_MOD, only: TABLE
    use OPCOM_MOD, only: MAXACT, CTSTV5, IMGL, IACT, IDATE, IMGPTS, IOPCYC, IOPSRT, ISEQ, PARMS
    use CONTRL_MOD, only: JOSTND, NCYC, IY
    implicit none

    !     OPTION PROCESSING ROUTINE - NL CROOKSTON - JAN 1981 - MOSCOW

    !     OPLIST WRITES A SUMMARY OF THE ACTIVITIES.
    !     IF LFIRST IS TRUE, THE INITIAL ACTIVITY SCHEDULE IS WRITTEN;
    !     AND IF LFIRST IS FALSE, THE FINAL SCHEDULE, INCLUDING THE
    !     DISPOSITION OF ACTIVITIES, IS WRITTEN.

    !     THE METRIC VARIANTS (LMETRICVAR: BC AND ON) PRINT ACTIVITY
    !     PARAMETERS IN METRIC UNITS, USING THE MULTIPLIERS FROM **MCNVRT**.
    !     MCNVRT USES THE SAME OPKEY TRANSLATION TABLES. THESE VARIANTS
    !     ALSO KEEP THE LEADING BLANK OF THEIR HEADINGS AND LIST ACTIVITIES 100,
    !     205 AND 490 (THE ESTABLISHMENT KEYWORD NATURAL); THE OTHER VARIANTS
    !     TREAT THESE AS UNKNOWN.

    ! Common blocks
    include 'PRGPRM.f90'

    ! Variables
    integer :: I1,I,ICY,I2,II,IACTK,IDT,KEY,LOC,J1,J2,J,ID,K
    integer :: IARY
    character(len=26) :: NPLT
    character(len=4) :: MGMID
    character(len=72) :: ITITLE
    character(len=20) :: IDISPO(2)
    logical :: LINE,LFIRST
    character(len=8) :: KEYWRD
    character(len=8) :: UNKNOW
    character(len=8) :: TITL
    character(len=8) :: SCHED
    character(len=8) :: SUMMR
    character(len=4) :: TAB2(17)
    integer :: IOPCYHLD(MAXACT) ! Used for temp hold of IOPCYC array
    real    :: PRMMLT(N_METRIC_PRMS)
    data TAB2/'CMPU','BASE','ESTB','DFTM','MPB', 'COVR', &
         & 'DBS ','CLIM','    ','RUST','MIST','WSBE','DFB', &
         & 'WPBM','RDIS','FIRE','ECON'/
    data UNKNOW/'*UNKNOWN'/,SCHED/'SCHEDULE'/,SUMMR/'SUMMARY '/
    data IDISPO/'DELETED OR CANCELED ', &
         & 'NOT DONE            '/

    !     IF THERE ARE NO ACTIVITIES, AND THIS IS THE SECOND CALL,
    !     DO NOT PRINT THE ACTIVITY SCHEDULE.

    if (.not.LFIRST  .and. IMGL.eq.1) return

    !     WRITE HEADING

    if (.not.LFIRST) write (JOSTND,15)
    if (.not.LFIRST) write (JOSTND,15)
    TITL = SUMMR
    if (LFIRST) TITL = SCHED
    if (CFG_LMETRICVAR) then
       write (JOSTND,9010) TITL,NPLT,MGMID,ITITLE
       if (LFIRST) write (JOSTND,9011)
       if (.not.LFIRST) write (JOSTND,9012)
    else
       write (JOSTND,10) TITL,NPLT,MGMID,ITITLE
       if (LFIRST) write (JOSTND,11)
       if (.not.LFIRST) write (JOSTND,12)
    end if
    10 format (//T54,'ACTIVITY ',A8//'STAND ID= ',A26, &
         & '    MGMT ID= ',A4,4X,A72//130('-'))
    11 format(/'CYCLE  DATE  EXTENSION  KEYWORD   DATE  PARAMETERS:'/ &
         & '-----  ----  ---------  --------  ----  ',90('-'))
    12 format(/'CYCLE  DATE  EXTENSION  KEYWORD   DATE  ', &
         & 'ACTIVITY DISPOSITION  PARAMETERS:'/ &
         & '-----  ----  ---------  --------  ----  ',20('-'), &
         & 2X,68('-'))
    9010 format (//T54,'ACTIVITY ',A8//' STAND ID= ',A26, &
         & '    MGMT ID= ',A4,4X,A72//130('-'))
    9011 format(/' CYCLE  DATE  EXTENSION  KEYWORD   DATE  PARAMETERS:'/ &
         & ' -----  ----  ---------  --------  ----  ',90('-'))
    9012 format(/' CYCLE  DATE  EXTENSION  KEYWORD   DATE  ', &
         & 'ACTIVITY DISPOSITION  PARAMETERS:'/ &
         & ' -----  ----  ---------  --------  ----  ',20('-'), &
         & 2X,68('-'))

    !     IF THIS THE SECOND CALL (LFIRST=FALSE) MAKE SURE THAT THE DATE
    !     AN ACTIVITY WAS ACCOMPLISHED IS USED TO ASSIGN THE ACTIVITY
    !     TO THE CYCLE RATHER THAN THE DATE THE ACTIVITY WAS SCHEDULED.

    !     (1) SAVE THE DATE ARRAY (IDATE) IN IOPCYC AND LOAD IDATE WITH
    !         THE DATE THE ACTIVITY WAS ACCOMPLISHED.

    if (LFIRST) goto 16
    I1 = IMGL-1
    do I = 1,I1
       IOPCYHLD(I) = IOPCYC(I)
       IOPCYC(I) = IDATE(I)

       if (IACT(I,4).gt.0) IDATE(I) = IACT(I,4)
       13 continue
    end do

    !     (2) REESTABLISH THE ASSIGNMENT OF ACTIVITIES TO CYCLES.

    call OPSORT(I1,IDATE,ISEQ,IOPSRT,.true.)
    call OPCYCL(NCYC,IY)

    !     CREATE AND POPULATE COMPUTE DATABASE TABLE IF REQUIRED

    call DBSCMPU

    !     (3) RETURN THE VALUES OF IDATE

    do I = 1,I1
       IDATE(I) = IOPCYC(I)
       IOPCYC(I) = IOPCYHLD(I)
       14 continue
    end do
    16 continue

    !     DO FOR ALL CYCLES

    LINE = .true.
    do ICY = 1,NCYC
       I1 = IMGPTS(ICY,1)
       if (I1.gt.0) goto 30
       if (LINE) write (JOSTND,15)
       15 format ()
       LINE = .false.
       write (JOSTND,20) ICY,IY(ICY)
       20 format (I4,I7)
       goto 160
       30 continue
       LINE = .true.
       write (JOSTND,35) ICY,IY(ICY)
       35 format (/I4,I7)

       !     IF THERE ARE NO ACTIVITIES DURING THE CYCLE;
       !     THEN: BRANCH TO END CYCLE.

       I2 = IMGPTS(ICY,2)

       !     DO FOR ALL ACTIVITIES WITHIN THE CYCLE.

       do II = I1,I2
          I = IOPSRT(II)
          IACTK = IACT(I,1)
          IDT = IDATE(I)

          !     INITIALIZE THE PARAMETER MULTIPLIERS FOR METRIC CONVERSION.

          if (CFG_LMETRICVAR) then
             do IARY = 1,N_METRIC_PRMS
                PRMMLT(IARY) = 1.0
             end do
          end if

          !     FIND THE ACTIVITY KODE (IACTK) IN THE TRANSLATION TABLE.

          call OPBISR (NTRSLT,ITRSL1,IACTK,KEY)
          if (.not.CFG_LMETRICVAR .and. any(METRIC_ACTIVITIES.eq.IACTK)) KEY = 0

          !     IF THE ACTIVITY KODE IS NOT IN THE TRANSLATION TABLE;
          !     THEN: LOAD THE KEYWRD WITH '*UNKNOWN' AND BRANCH TO WRITE.

          if (KEY.le.0) goto 36
          if (CFG_LMETRICVAR) call MCNVRT(IACTK,2,PARMS,PRMMLT)
          KEY = ITRSL2(KEY)
          goto 40
          36 continue
          KEYWRD = UNKNOW
          LOC = 2
          goto 61
          40 continue

          !     ELSE: LOAD KEYWRD WITH THE ACTUAL KEYWORD AND LOC WITH LOCATION
          !     POINTER.

          LOC = (KEY/100)+1
          if (KEY .lt. 200) then
             KEY = MOD(KEY,200)
          else
             KEY = MOD(KEY,100)
          end if
          goto (42,42,43,44,45,46,47,48,49,52,53,54,55,56,57,58,59),LOC
          42 continue

          !     IF THE ACTIVITY CODE IS FOR A COMPUTE, THEN SET THE KEYWORD UP
          !     TO BE THE VARIABLE NAME.

          if (IACTK.eq.33) then
             LOC = IFIX(PARMS(IACT(I,2)+1))
             if (LOC.gt.500) LOC = LOC-500
             KEYWRD = CTSTV5(LOC)
             LOC = 1
          else
             KEYWRD = TABLE(KEY)
             LOC = 2
          end if
          goto 61
          43 continue
          call ESKEY(KEY,KEYWRD)
          goto 61
          44 continue
          call TMKEY(KEY,KEYWRD)
          goto 61
          45 continue
          call MPKEY(KEY,KEYWRD)
          goto 61
          46 continue
          call CVKEY(KEY,KEYWRD)
          goto 61
          47 continue
          call DBSKEY(KEY,KEYWRD)
          goto 61
          48 continue
          call CLKEY(KEY,KEYWRD)
          go to 61
          49 continue
          !  ** free spot **
          go to 61
          52 continue
          call BRKEY (KEY,KEYWRD)
          go to 61
          53 continue
          call MISKEY (KEY,KEYWRD)
          go to 61
          54 continue
          call BWEKEY (KEY,KEYWRD)
          go to 61
          55 continue
          call DFBKEY (KEY,KEYWRD)
          go to 61
          56 continue
          call BMKEY (KEY,KEYWRD)
          go to 61
          57 continue
          call RDKEY (KEY,KEYWRD)
          go to 61
          58 continue
          call FMKEY (KEY,KEYWRD)
          goto 61
          59 continue
          call ECKEY (KEY,KEYWRD)
          61 continue
          J1 = IACT(I,2)

          !     IF THIS IS THE SECOND CALL (LFIRST=FALSE), BRANCH ALTERNATIVE
          !     LOGIC TO WRITE ACTIVITY DISPOSITION.

          if (.not.LFIRST) goto 100

          !     J1 AND J2 POINT TO THE PARAMETERS FOR THE ACTIVITY.
          !     IF THERE ARE PARAMETERS;
          !     THEN: WRITE THE PARAMETERS ALONG WITH THE KEYWORD.

          if (J1.le.0) goto 90
          J2 = IACT(I,3)

          !     IF WRITTING THE COMPUTE'S, THEN ONLY WRITE 1 PARM.

          if (LOC.eq.1) J2 = J1
          if (CFG_LMETRICVAR) then
             write (JOSTND,60) TAB2(LOC),KEYWRD,IDT, &
                  & (PARMS(J)*PRMMLT(J-J1+1),J = J1,J2)
          else
             write (JOSTND,60) TAB2(LOC),KEYWRD,IDT,(PARMS(J),J = J1,J2)
          end if
          60 format (T16,A4,T25,A8,I6,((T41,8F11.4)))
          goto 150
          90 continue

          !     ELSE: WRITE WITHOUT THE PARAMETERS.

          write (JOSTND,60) TAB2(LOC),KEYWRD,IDT
          goto 150
          100 continue

          !     WRITE DISPOSITION ALONG WITH ACTIVITY.

          ID = IACT(I,4)
          K = 0
          if (ID.le.0) K = ID+2
          if (J1.le.0) goto 95
          J2 = IACT(I,3)
          if (LOC.eq.1) J2 = J1
          if (CFG_LMETRICVAR) then
             if (K.eq.0) write(JOSTND,91) TAB2(LOC),KEYWRD,IDT,ID, &
                  & (PARMS(J)*PRMMLT(J-J1+1),J = J1,J2)
             if (K.gt.0) write(JOSTND,92) TAB2(LOC),KEYWRD,IDT, &
                  & IDISPO(K),(PARMS(J)*PRMMLT(J-J1+1),J = J1,J2)
          else
             if (K.eq.0) write(JOSTND,91) TAB2(LOC),KEYWRD,IDT,ID, &
                  & (PARMS(J),J = J1,J2)
             if (K.gt.0) write(JOSTND,92) TAB2(LOC),KEYWRD,IDT, &
                  & IDISPO(K),(PARMS(J),J = J1,J2)
          end if
          91 format (T16,A4,T25,A8,I6,'  DONE IN',I5,((T63,6F11.4)))
          92 format (T16,A4,T25,A8,I6,2X,A20,((T63,6F11.4)))
          goto 140
          95 continue
          if (K.eq.0) write(JOSTND,91) TAB2(LOC),KEYWRD,IDT,ID
          if (K.gt.0) write(JOSTND,92) TAB2(LOC),KEYWRD,IDT, &
               & IDISPO(K)
          140 continue

          !     WRITE OUTPUT FOR CHEAPO

          call ECOPLS (KEYWRD,IACT(I,4),PARMS,J1,J2)
          150 continue
       end do
       160 continue
    end do

    !     WRITE END-OF-TABLE

    write (JOSTND,180)
    180 format (130('-'))
    return

  end subroutine OPLIST

end module OPLIST_MOD
