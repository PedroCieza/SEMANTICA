def sample(job=None):
    global low_since
    now = time.monotonic()
    estat = Perf()
    estat.cb = c.sizeof(estat)
    low = w.BOOL()
    if not get_perf(c.byref(estat), estat.cb) or not note or not query_notice(note, c.byref(low)):
        raise OSError("Windows physical RAM, commit, or low-memory telemetry unavailable.")
    if low.value:
        if low_since is None:
            low_since = now
    else:
        low_since = None
    values = {
        "time_lima": dt.datetime.now(dt.timezone(dt.timedelta(hours=-5))).isoformat(),
        "sample_elapsed_seconds": round(now - started, 3),
        "available_physical_bytes": estat.available * estat.page_size,
        "commit_bytes": estat.commit * estat.page_size,
        "commit_limit_bytes": estat.limit * estat.page_size,
        "commit_headroom_bytes": (estat.limit - estat.commit) * estat.page_size,
        "windows_low_memory_signal": bool(low.value),
        "low_memory_signal_seconds": round(now - low_since, 3) if low_since is not None else 0.0,
    }
    if query and pdh_collect(query) == 0:
        for key, counter in paging.items():
            datum = CounterValue()
            if pdh_format(counter, 0x200, None, c.byref(datum)) == 0 and datum.status in (0, 1):
                values[key] = datum.value
    if job is not None:
        active = original.info(job, 1, original.Accounting()).active
        pids, diagnostic_error = original.job_process_ids(job, active) if active else ([], None)
        processes = []
        for pid in pids:
            handle = original.open_process(0x1000, False, pid)
            if not handle:
                continue
            try:
                memory = ProcessMemory()
                memory.cb = c.sizeof(memory)
                member = w.BOOL()
                if (original.is_process_in_job(handle, job, c.byref(member)) and member.value
                        and get_process(handle, c.byref(memory), memory.cb)):
                    processes.append({"pid": pid, "working_set_bytes": memory.ws,
                                      "private_commit_bytes": memory.private_commit})
            finally:
                original.close_handle(handle)
        values.update(job_processes=processes, job_active_count=active,
                      job_process_query_error=diagnostic_error,
                      peak_job_commit_bytes=original.info(job, 9, original.ExtendedLimits()).peak_job_memory)
    return values

def gate(row):
    if row["commit_headroom_bytes"] < approval["emergency_commit_headroom_bytes"]:
        return "SYSTEM_COMMIT_GUARD_BELOW_512_MIB"
    if row["low_memory_signal_seconds"] >= approval["continuous_windows_low_memory_seconds"]:
        return "WINDOWS_LOW_MEMORY_SIGNAL_SUSTAINED_10_SECONDS"
    return None
