!=================================!
!   vdbsqlite : dbscarbbiosumry   !
!=================================!
! Checked home of DBSCARBBIOSUMRY (MOD11f). Internal callers import it from
! this module, so the compiler checks their arguments;
! vdbsqlite/dbscarbbiosumry.f90 keeps the legacy external procedure.
module DBSCARBBIOSUMRY_MOD
  use DB_TEXT_MOD, only: SQL_TEXT
  implicit none
  private
  public :: DBSCARBBIOSUMRY

contains

  subroutine DBSCARBBIOSUMRY
    use ERRGRO_MOD, only: ERRGRO
    use OUTCOM_MOD, only: OCVCUR, OCVREM, OMCCUR, OMCREM, OSCCUR, OSCREM, OAGBIOCUR, OAGBIOREM, &
         &OMERBIOCUR, OMERBIOREM, OCSAWBIOCUR, OCSAWBIOREM, OFOLIBIO, OFOLICARB, OFOLIBIOREM, &
         &OFOLICARBREM, OAGCARBCUR, OAGCARBREM, OMERCARBCUR, OMERCARBREM, OCSAWCARBCUR, &
         &OCSAWCARBREM
    use DB_STATE_MOD, only: IOUTDBREF, IVBCSUM, CASEID
    use OPCOM_MOD, only: TSTV1
    use PLOT_MOD, only: NPLT, GROSPC
    use CONTRL_MOD, only: LFIANVB, ICYC, NCYC, IY
    implicit none

    ! Common blocks
    include 'PRGPRM.f90'

    ! Variables
    integer :: iRet,ColNumber,IHRVC,IYEAR,I
    double precision :: DPTCUFT,DPMCUFT,DPSCUFT,DPRTCUFT,DPRMCUFT,DPRSCUFT,DPAGBIO,DPMRBIO,DPCSBIO,&
         &DPFLBIO,DPABCRB,DPMRCRB,DPCSCRB,DPFOLCRB,DPRAGBIO,DPRMRBIO,DPRCSBIO,DPRFOLBIO,DPRAGCRB,DPRMRCRB,&
         &DPRCSCRB,DPRFOLCRB
    character(len=2000) :: SQLStmtStr
    character(len=20) :: TABLENAME

    integer :: fsql3_tableexists,fsql3_exec,fsql3_bind_int,fsql3_step,fsql3_prepare,fsql3_bind_double,&
         &fsql3_finalize

    if (IVBCSUM.eq.0) return
    if (.not.LFIANVB) then
       call ERRGRO(.true.,52)
       return
    end if

    TABLENAME = 'FVS_FIAVBC_Summary'

    IYEAR = IY(ICYC)
    IHRVC = 0
    if (ICYC.gt.NCYC) then
       DPTCUFT = OCVCUR(7)/GROSPC
       DPMCUFT = OMCCUR(7)/GROSPC
       DPSCUFT = OSCCUR(7)/GROSPC
       DPAGBIO = OAGBIOCUR(7)/GROSPC/2000
       DPMRBIO = OMERBIOCUR(7)/GROSPC/2000
       DPCSBIO = OCSAWBIOCUR(7)/GROSPC/2000
       DPFLBIO = OFOLIBIO(7)/GROSPC/2000
       DPABCRB = OAGCARBCUR(7)/GROSPC/2000
       DPMRCRB = OMERCARBCUR(7)/GROSPC/2000
       DPCSCRB = OCSAWCARBCUR(7)/GROSPC/2000
       DPFOLCRB = OFOLICARB(7)/GROSPC/2000

    else
       DPTCUFT = TSTV1(4)
       DPMCUFT = TSTV1(5)
       DPSCUFT = TSTV1(20)
       DPAGBIO = TSTV1(51)
       DPMRBIO = TSTV1(52)
       DPCSBIO = TSTV1(53)
       DPFLBIO = TSTV1(54)
       DPABCRB = TSTV1(55)
       DPMRCRB = TSTV1(56)
       DPCSCRB = TSTV1(57)
       DPFOLCRB = TSTV1(58)

    end if

    DPRTCUFT = 0.
    DPRMCUFT = 0.
    DPRSCUFT = 0.
    DPRAGBIO = 0.
    DPRMRBIO = 0.
    DPRCSBIO = 0.
    DPRAGCRB = 0.
    DPRMRCRB = 0.
    DPRCSCRB = 0.
    DPRFOLBIO = 0.
    DPRFOLCRB = 0.

    if (ICYC.le.NCYC) then
       DPRTCUFT = OCVREM(7)/GROSPC
       DPRMCUFT = OMCREM(7)/GROSPC
       DPRSCUFT = OSCREM(7)/GROSPC
       DPRAGBIO = OAGBIOREM(7)/GROSPC/2000
       DPRMRBIO = OMERBIOREM(7)/GROSPC/2000
       DPRCSBIO = OCSAWBIOREM(7)/GROSPC/2000
       DPRFOLBIO = OFOLIBIOREM(7)/GROSPC/2000
       DPRAGCRB = OAGCARBREM(7)/GROSPC/2000
       DPRMRCRB = OMERCARBREM(7)/GROSPC/2000
       DPRCSCRB = OCSAWCARBREM(7)/GROSPC/2000
       DPRFOLCRB = OFOLICARBREM(7)/GROSPC/2000
       if (DPRTCUFT.gt.0.) IHRVC = 1
    end if

    iRet = fsql3_tableexists(IoutDBref,TRIM(TABLENAME)//CHAR(0))
    if (iRet.eq.0) then

       SQLStmtStr = 'CREATE TABLE '//TRIM(TABLENAME)//&
            &' (CaseID text not null, '//&
            &'StandID text not null, '//&
            &'Year int, '//&
            &'RmvCode int, '//&
            &'TCuFt real, '//&
            &'MCuFt real, '//&
            &'SCuFt real, '//&
            &'AbvGrdBio real, '//&
            &'MerchBio real, '//&
            &'SawBio real, '//&
            &'FoliBio real,'//&
            &'AbvGrdCarb real, '//&
            &'MerchCarb real, '//&
            &'SawCarb real, '//&
            &'FoliCarb real, '//&
            &'RTCuFt real, '//&
            &'RMCuFt real, '//&
            &'RSCuFt real, '//&
            &'RAbvGrdBio real, '//&
            &'RMerchBio real, '//&
            &'RSawBio real, '//&
            &'RFoliBio real,'//&
            &'RAbvGrdCarb real, '//&
            &'RMerchCarb real, '//&
            &'RSawCarb real,'//&
            &'RFoliCarb real);'//CHAR(0)

       iRet = fsql3_exec(IoutDBref, SQLStmtStr)
       if (iRet .ne.0) return
    end if
    do I = 1,2
       SQLStmtStr = 'INSERT INTO '//TRIM(TABLENAME)//&
            &' (CaseID,StandID,Year,RmvCode,'//&
            &'TCuFt,MCuFt,SCuFt,'//&
            &'AbvGrdBio,MerchBio,SawBio,FoliBio,'//&
            &'AbvGrdCarb,MerchCarb,SawCarb,FoliCarb,'//&
            &'RTCuFt,RMCuFt,RSCuFt,'//&
            &'RAbvGrdBio,RMerchBio,RSawBio,RFoliBio,'//&
            &'RAbvGrdCarb,RMerchCarb,RSawCarb,RFoliCarb)'//&
            &" VALUES('"//CASEID//"','"//SQL_TEXT(NPLT)//"',?,?,"//&
            &'?,?,?,'//&
            &'?,?,?,?,'//&
            &'?,?,?,?,'//&
            &'?,?,?,'//&
            &'?,?,?,?,'//&
            &'?,?,?,?);'//CHAR(0)

       iRet = fsql3_prepare(IoutDBref,SQLStmtStr)
       if (iRet .ne.0) return

       ColNumber = 1
       iRet = fsql3_bind_int(IoutDBref,ColNumber,IYEAR)

       ColNumber = ColNumber + 1
       iRet = fsql3_bind_int(IoutDBref,ColNumber,IHRVC)

       ColNumber = ColNumber + 1
       iRet = fsql3_bind_double(IoutDBref,ColNumber,DPTCUFT)

       ColNumber = ColNumber + 1
       iRet = fsql3_bind_double(IoutDBref,ColNumber,DPMCUFT)

       ColNumber = ColNumber + 1
       iRet = fsql3_bind_double(IoutDBref,ColNumber,DPSCUFT)

       ColNumber = ColNumber + 1
       iRet = fsql3_bind_double(IoutDBref,ColNumber,DPAGBIO)

       ColNumber = ColNumber + 1
       iRet = fsql3_bind_double(IoutDBref,ColNumber,DPMRBIO)

       ColNumber = ColNumber + 1
       iRet = fsql3_bind_double(IoutDBref,ColNumber,DPCSBIO)

       ColNumber = ColNumber + 1
       iRet = fsql3_bind_double(IoutDBref,ColNumber,DPFLBIO)

       ColNumber = ColNumber + 1
       iRet = fsql3_bind_double(IoutDBref,ColNumber,DPABCRB)

       ColNumber = ColNumber + 1
       iRet = fsql3_bind_double(IoutDBref,ColNumber,DPMRCRB)

       ColNumber = ColNumber + 1
       iRet = fsql3_bind_double(IoutDBref,ColNumber,DPCSCRB)

       ColNumber = ColNumber + 1
       iRet = fsql3_bind_double(IoutDBref,ColNumber,DPFOLCRB)

       ColNumber = ColNumber + 1
       iRet = fsql3_bind_double(IoutDBref,ColNumber,DPRTCUFT)

       ColNumber = ColNumber + 1
       iRet = fsql3_bind_double(IoutDBref,ColNumber,DPRMCUFT)

       ColNumber = ColNumber + 1
       iRet = fsql3_bind_double(IoutDBref,ColNumber,DPRSCUFT)

       ColNumber = ColNumber + 1
       iRet = fsql3_bind_double(IoutDBref,ColNumber,DPRAGBIO)

       ColNumber = ColNumber + 1
       iRet = fsql3_bind_double(IoutDBref,ColNumber,DPRMRBIO)

       ColNumber = ColNumber + 1
       iRet = fsql3_bind_double(IoutDBref,ColNumber,DPRCSBIO)

       ColNumber = ColNumber + 1
       iRet = fsql3_bind_double(IoutDBref,ColNumber,DPRFOLBIO)

       ColNumber = ColNumber + 1
       iRet = fsql3_bind_double(IoutDBref,ColNumber,DPRAGCRB)

       ColNumber = ColNumber + 1
       iRet = fsql3_bind_double(IoutDBref,ColNumber,DPRMRCRB)

       ColNumber = ColNumber + 1
       iRet = fsql3_bind_double(IoutDBref,ColNumber,DPRCSCRB)

       ColNumber = ColNumber + 1
       iRet = fsql3_bind_double(IoutDBref,ColNumber,DPRFOLCRB)

       iRet = fsql3_step(IoutDBref)
       iRet = fsql3_finalize(IoutDBref)
       if (IHRVC.eq.0) exit
       IHRVC = 2
       DPTCUFT = MAX(0.,DPTCUFT - DPRTCUFT)
       DPMCUFT = MAX(0.,DPMCUFT - DPRMCUFT)
       DPSCUFT = MAX(0.,DPSCUFT - DPRSCUFT)
       DPAGBIO = MAX(0.,DPAGBIO - DPRAGBIO)
       DPMRBIO = MAX(0.,DPMRBIO - DPRMRBIO)
       DPCSBIO = MAX(0.,DPCSBIO - DPRCSBIO)
       DPABCRB = MAX(0.,DPABCRB - DPRAGCRB)
       DPMRCRB = MAX(0.,DPMRCRB - DPRMRCRB)
       DPCSCRB = MAX(0.,DPCSCRB - DPRCSCRB)
       DPFLBIO = MAX(0.,DPFLBIO - DPRFOLBIO)
       DPFOLCRB = MAX(0.,DPFOLCRB - DPRFOLCRB)
       DPRTCUFT = 0
       DPRMCUFT = 0
       DPRSCUFT = 0
       DPRAGBIO = 0
       DPRMRBIO = 0
       DPRCSBIO = 0
       DPRAGCRB = 0
       DPRMRCRB = 0
       DPRCSCRB = 0
       DPRFOLBIO = 0
       DPRFOLCRB = 0
    end do

    if (iRet.ne.0) return
  end subroutine DBSCARBBIOSUMRY

end module DBSCARBBIOSUMRY_MOD
