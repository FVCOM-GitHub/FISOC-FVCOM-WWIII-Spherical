
MODULE  FISOC_parent_MOD
  

CONTAINS

  SUBROUTINE FISOC_parent_register(FISOC_parent, rc)
    
    rc = ESMF_FAILURE

    CALL ESMF_GridCompSetEntryPoint(FISOC_parent, ESMF_METHOD_INITIALIZE, &
         userRoutine=FISOC_init, rc=rc)
    CALL ESMF_GridCompSetEntryPoint(FISOC_parent, ESMF_METHOD_RUN, &
         userRoutine=FISOC_run, rc=rc)
    CALL ESMF_GridCompSetEntryPoint(FISOC_parent, ESMF_METHOD_FINALIZE, &
         userRoutine=FISOC_finalize, rc=rc)
    
    rc = ESMF_SUCCESS
 
  END SUBROUTINE FISOC_parent_register
  
    
  !------------------------------------------------------------------------------
  SUBROUTINE FISOC_init(FISOC_parent, importState, exportState, FISOC_clock, rc)

    rc = ESMF_FAILURE

    CALL ESMF_GridCompGet(FISOC_parent, config=config, localPet=localPet, rc=rc)
    CALL ESMF_ConfigGetAttribute(config, verbose_coupling, label='verbose_coupling:', rc=rc)
    CALL ESMF_ConfigGetAttribute(config, parallel_mode, label='parallel_mode:', rc=rc)

    msg = "Starting FISOC parent initialisation"

    CALL ESMF_GridCompGet(FISOC_parent, config=config, petCount=petCount, vm=vm, rc=rc)
    CALL ESMF_ConfigGetAttribute(config, WM_partitions, label='WM_partitions:', rc=rc)
    CALL ESMF_ConfigGetAttribute(config, OM_partitions, label='OM_partitions:', rc=rc)

      CALL FISOC_MakePetList(VM, WM_partitions, WM_PetList, WM_ContextFlag)
      CALL FISOC_MakePetList(VM, OM_partitions, OM_PetList, OM_ContextFlag, WM_partitions)

    FISOC_WM = ESMF_GridCompCreate(name="Wave Model", config=config, &
         petList = WM_PetList, contextflag=WM_ContextFlag,rc=rc)
    CALL ESMF_GridCompSetVM(FISOC_WM, userRoutine=FISOC_WM_setvm,          &
           userRc=urc, rc=rc)   
       
    FISOC_OM = ESMF_GridCompCreate(name="Ocean Model", config=config, &
         petList = OM_PetList, contextflag=OM_ContextFlag,rc=rc)
    CALL ESMF_GridCompSetVM(FISOC_OM, userRoutine=FISOC_OM_setvm,          &
           userRc=urc, rc=rc)       

    FISOC_coupler = ESMF_CplCompCreate(name="FISOC coupler", config=config, &
         contextflag=ESMF_CONTEXT_PARENT_VM,rc=rc)
    
    CALL ESMF_GridCompSetServices(FISOC_WM, FISOC_WM_register, &
         userRc=urc, rc=rc)
    CALL ESMF_GridCompSetServices(FISOC_OM, FISOC_OM_register, &
         userRc=urc, rc=rc)
    CALL ESMF_CplCompSetServices(FISOC_coupler, FISOC_coupler_register, &
         userRc=urc, rc=rc)

    msg = "FISOC child routines created and registered"

    ! Check whether regridding is needed... not needed if components are on the same grid.
    CALL FISOC_ConfigDerivedAttribute(config, WM_UseOMGrid, 'WM_UseOMGrid',rc)
    CALL FISOC_ConfigDerivedAttribute(config, OM_UseWMGrid, 'OM_UseWMGrid',rc)

    WM_ExpSt = ESMF_StateCreate(name='WM export state', stateintent=ESMF_STATEINTENT_EXPORT, rc=rc) 
    OM_ExpSt = ESMF_StateCreate(name='OM export state', stateintent=ESMF_STATEINTENT_EXPORT, rc=rc) 

    msg = "Empty import and export states created"
    msg = "FISOC parent calling OM init phase 1"

       CALL ESMF_GridCompInitialize(FISOC_OM, &
            importState=WM_ExpSt, exportState=OM_ExpSt, &
            clock=FISOC_clock, phase=1, rc=rc, userRc=urc)
    
    msg = "FISOC parent calling WM init phase 1"

       CALL ESMF_GridCompInitialize(FISOC_WM, &
            importState=OM_ExpSt, exportState=WM_ExpSt, &
            clock=FISOC_clock, phase=1, rc=rc, userRc=urc)
       
    CALL ESMF_VMBarrier(vm, rc=rc)
    
    msg = "FISOC parent calling OM init phase 2"

      CALL ESMF_GridCompInitialize(FISOC_OM, &
           importState=WM_ExpSt, exportState=OM_ExpSt, &
           clock=FISOC_clock, phase=2, rc=rc, userRc=urc)

    CALL ESMF_VMBarrier(vm, rc=rc)

    msg = "FISOC parent calling WM init phase 2"

      CALL ESMF_GridCompInitialize(FISOC_WM, &
           importState=OM_ExpSt, exportState=WM_ExpSt, &
           clock=FISOC_clock, phase=2, rc=rc, userRc=urc)

    msg = "FISOC initialise completed"

      CALL ESMF_StateAdd(importstate, (/OM_ExpSt, WM_ExpSt/), rc=rc)
    
    rc = ESMF_SUCCESS

    
  END SUBROUTINE FISOC_init
  
  !------------------------------------------------------------------------------
  SUBROUTINE FISOC_run(FISOC_parent, importState, exportState, FISOC_clock, rc)

    rc = ESMF_FAILURE

    CALL ESMF_GridCompGet(FISOC_parent, config=config, vm=vm, rc=rc)
    CALL ESMF_VMGet(vm, localPet=localPet, rc=rc)
    CALL ESMF_VMBarrier(vm, rc=rc)
    CALL FISOC_ConfigDerivedAttribute(config, profiling, 'profiling', rc=rc)
    CALL ESMF_ConfigGetAttribute(config, verbose_coupling, label='verbose_coupling:', rc=rc)

    CALL ESMF_StateGet(importstate, "WM export state", WM_ExpSt, rc=rc)
    CALL ESMF_StateGet(importstate, "OM export state", OM_ExpSt, rc=rc)
    CALL ESMF_ClockGetAlarm(FISOC_clock, "alarm_WM", alarm_WM, rc=rc)
    CALL ESMF_ClockGetAlarm(FISOC_clock, "alarm_OM", alarm_OM, rc=rc)
    msg = "FISOC parent run: got alarms and child states, now start timestepping"

    CALL ESMF_VMBarrier(vm, rc=rc)

    mainTimeStepping: DO WHILE (.NOT. ESMF_ClockIsStopTime(FISOC_clock, rc=rc))

       msg = "FISOC parent starting Ocean Component"

       IF (profiling) CALL cpu_time(preCallTime)
       CALL ESMF_GridCompRun(FISOC_OM, importState=OM_ImpSt, exportState=OM_ExpSt, &
            clock=FISOC_clock, phase=1, rc=rc, userRc=urc)
       IF (profiling) THEN
          CALL cpu_time(postCallTime)
          OM_time = OM_time + (postCallTime - preCallTime)
       END IF

       msg = "FISOC parent starting Wave Component"

       IF (profiling) CALL cpu_time(preCallTime)
       CALL ESMF_GridCompRun(FISOC_WM, importState=WM_ImpSt, exportState=WM_ExpSt, &
            clock=FISOC_clock, phase=1, rc=rc, userRc=urc)
       IF (profiling) THEN
          CALL cpu_time(postCallTime)
          WM_time = WM_time + (postCallTime - preCallTime)
       END IF

       msg = "FISOC parent starting cplCompRun "

       CALL ESMF_cplCompRun(FISOC_coupler, &
            importState=OM_ExpSt, exportState=WM_ImpSt, &
            clock=FISOC_clock, phase=1, rc=rc, userRc=urc)
       CALL ESMF_cplCompRun(FISOC_coupler, &
            importState=WM_ExpSt, exportState=OM_ImpSt, &
            clock=FISOC_clock, phase=2, rc=rc, userRc=urc)

       CALL ESMF_ClockAdvance(FISOC_clock, rc=rc)   
       CALL ESMF_ClockGet(FISOC_clock, currTime=FISOC_time, rc=rc)
       CALL ESMF_VMBarrier(vm, rc=rc)

       IF (profiling) THEN
          WRITE(OM_time_str, *) OM_time
          WRITE(WM_time_str, *) WM_time
          msg = "OM elapsed CPU time is "//OM_time_str
          CALL ESMF_LogWrite(msg, logmsgFlag=ESMF_LOGMSG_INFO, &
               line=__LINE__, file=__FILE__, rc=rc)
          msg = "WM elapsed CPU time is "//WM_time_str
          CALL ESMF_LogWrite(msg, logmsgFlag=ESMF_LOGMSG_INFO, &
               line=__LINE__, file=__FILE__, rc=rc)
       END IF

       CALL ESMF_LogFlush(rc=rc)

    END DO mainTimeStepping

    msg = "FISOC parent run: complete"

  END SUBROUTINE FISOC_run


  SUBROUTINE FISOC_finalize(FISOC_parent, importState, exportState, FISOC_clock, rc)

    rc = ESMF_FAILURE

    CALL ESMF_GridCompGet(FISOC_WM, config=config, vm=vm, rc=rc)
    CALL ESMF_VMGet(vm, localPet=localPet, rc=rc)
    CALL ESMF_ConfigGetAttribute(config, verbose_coupling, label='verbose_coupling:', rc=rc)

    msg = "FISOC parent finalise: getting child states"

    CALL ESMF_StateGet(importstate, "WM export state", WM_ExpSt, rc=rc)
    CALL ESMF_StateGet(importstate, "OM export state", OM_ExpSt, rc=rc)

    msg = "FISOC parent finalise: calling child finalise routines"

      CALL ESMF_GridCompFinalize(FISOC_OM, &
           importState=WM_ExpSt, exportState=OM_ExpSt, &
           clock=FISOC_clock, phase=1, rc=rc, userRc=urc)

      CALL ESMF_GridCompFinalize(FISOC_WM, &
           importState=OM_ExpSt, exportState=WM_ExpSt, &
           clock=FISOC_clock, phase=1, rc=rc, userRc=urc)
    
    msg = "FISOC parent finalise: destroying states"

    CALL ESMF_StateDestroy(WM_ExpSt, rc=rc)
    CALL ESMF_StateDestroy(OM_ExpSt, rc=rc)
    CALL ESMF_StateDestroy(exportstate, rc=rc)
    CALL ESMF_StateDestroy(importstate, rc=rc)
    
    msg = "FISOC parent finalise: complete"

    rc = ESMF_SUCCESS
    
  END SUBROUTINE FISOC_finalize

END MODULE FISOC_parent_MOD
