project(
  'pythonSCHED',
  ['c', 'fortran'],
  version: '1.29.1',
  meson_version: '>=1.0.0',
  license: 'GPL-3.0-or-later',
)

py = import('python').find_installation()

# NumPy and f2py include directories
numpy_include = run_command(
  py,
  '-c', 'import numpy; print(numpy.get_include())',
  check: true,
).stdout().strip()
f2py_include = run_command(
  py,
  '-c', 'import numpy.f2py; print(numpy.f2py.get_include())',
  check: true,
).stdout().strip()
fortranobject_c = f2py_include / 'fortranobject.c'

# operating system for machine dependent fortran routines
schedarch = get_option('schedarch')
if schedarch == 'auto'
  schedarch = 'linux'
  if host_machine.system() not in ['linux', 'darwin']
    warning('unknown architecture "' + host_machine.system() +
            '", falling back to "linux"')
  endif
endif

# source files to compile
sched_sources = files(
    'src/Cit/geoid.f', 'src/Cit/geoxyz.f', 'src/Cit/julda.f', 'src/Cit/len1.f',
    'src/Cit/pangle.f', 'src/Cit/tdatecw.f', 'src/Cit/tform.f', 'src/Cit/upcase.f',
    'src/Jpl/const.f', 'src/Jpl/findt.f', 'src/Jpl/fsizer2.f', 'src/Jpl/interp.f',
    'src/Jpl/jplep2.f', 'src/Jpl/jplpo2.f', 'src/Jpl/jplver.f', 'src/Jpl/pleph.f',
    'src/Jpl/pvobs.f', 'src/Jpl/split.f', 'src/Jpl/state.f', 'src/Jpl/transp.f',
    'src/Plot/plbeam.f', 'src/Plot/plfft.f', 'src/Plot/pltran.f', 'src/Plot/plver.f',
    'src/Plot/plweig.f', 'src/Plotstub/pgqinf.f', 'src/Satstub/satep.f', 'src/Satstub/sattle.f',
    'src/Sched/accsrc.f', 'src/Sched/addgeo.f', 'src/Sched/addpeak.f', 'src/Sched/antpos.f',
    'src/Sched/autodown.f', 'src/Sched/azelxyew.f', 'src/Sched/azelxyns.f', 'src/Sched/badlo.f',
    'src/Sched/bbcalt.f', 'src/Sched/bbccdas.f', 'src/Sched/bbcdbbc.f', 'src/Sched/bbcgeo.f',
    'src/Sched/bbckvsr.f', 'src/Sched/bbclba.f', 'src/Sched/bbcm4.f', 'src/Sched/bbcrdbe.f',
    'src/Sched/bbcvnda.f', 'src/Sched/bbcvlba.f', 'src/Sched/bbcvs2.f', 'src/Sched/bbcwidar.f',
    'src/Sched/chars.f', 'src/Sched/chkcdas.f', 'src/Sched/chkcode.f', 'src/Sched/chkcor.f',
    'src/Sched/chkdbbc.f', 'src/Sched/chkdbfq.f', 'src/Sched/chkdisk.f', 'src/Sched/chkfirm.f',
    'src/Sched/chkgdar.f', 'src/Sched/chkif.f', 'src/Sched/chkrdbe.f', 'src/Sched/chkrdfq.f',
    'src/Sched/chksc1.f', 'src/Sched/chkscn.f', 'src/Sched/chkset.f', 'src/Sched/chksfil.f',
    'src/Sched/chkspd.f', 'src/Sched/chkvdar.f', 'src/Sched/chkvdifx.f', 'src/Sched/chkvla.f',
    'src/Sched/chkvlba.f', 'src/Sched/chkwidar.f', 'src/Sched/cordef.f', 'src/Sched/corlst.f',
    'src/Sched/corsoc.f', 'src/Sched/crdwrt.f', 'src/Sched/defaults.f', 'src/Sched/defset.f',
    'src/Sched/delscr.f', 'src/Sched/dequal.f', 'src/Sched/diskpos.f', 'src/Sched/dopcrd.f',
    'src/Sched/dopfq.f', 'src/Sched/dwcase.f', 'src/Sched/errlog.f', 'src/Sched/errset.f',
    'src/Sched/fcompare.f', 'src/Sched/fileopen.f', 'src/Sched/flags.f', 'src/Sched/flagwrt.f',
    'src/Sched/flush.f', 'src/Sched/fmatch.f', 'src/Sched/fmtmkiii.f', 'src/Sched/fmtmkiv.f',
    'src/Sched/fmtpick.f', 'src/Sched/fmts2.f', 'src/Sched/fmtvlba.f', 'src/Sched/frchar.f',
    'src/Sched/fsfreq.f', 'src/Sched/fsmatch.f', 'src/Sched/fspread.f', 'src/Sched/fsvlba.f',
    'src/Sched/geochk.f', 'src/Sched/geomake.f', 'src/Sched/geoqual.f', 'src/Sched/getcrdn.f',
    'src/Sched/getfset.f', 'src/Sched/getpairs.f', 'src/Sched/getsun.f', 'src/Sched/glstday.f',
    'src/Sched/gmkscn.f', 'src/Sched/gnset.f', 'src/Sched/haavai.f', 'src/Sched/halim.f',
    'src/Sched/harmwarn.f', 'src/Sched/headpos.f', 'src/Sched/horchk.f', 'src/Sched/ifdbbc.f',
    'src/Sched/inarray.f', 'src/Sched/jplgot.f', 'src/Sched/listfreq.f', 'src/Sched/lsqfit.f',
    'src/Sched/lst2ut.f', 'src/Sched/lstfreq.f', 'src/Sched/makeptg.f', 'src/Sched/makescn.f',
    'src/Sched/makeseg.f', 'src/Sched/maxbas.f', 'src/Sched/mtaltaz.f', 'src/Sched/mtequat.f',
    'src/Sched/mtxyew.f', 'src/Sched/mtxyns.f', 'src/Sched/omscor.f', 'src/Sched/omsfreq.f',
    'src/Sched/omsout.f', 'src/Sched/omsset.f', 'src/Sched/omssrc.f', 'src/Sched/omssta.f',
    'src/Sched/optcells.f', 'src/Sched/optcsar.f', 'src/Sched/optcspt.f', 'src/Sched/optcsub.f',
    'src/Sched/opthas.f', 'src/Sched/opthiel.f', 'src/Sched/optnone.f', 'src/Sched/optsch.f',
    'src/Sched/optskd.f', 'src/Sched/opttim.f', 'src/Sched/optupt.f', 'src/Sched/pcalfq.f',
    'src/Sched/phint.f', 'src/Sched/pkfinish.f', 'src/Sched/pn3db.f', 'src/Sched/protect.f',
    'src/Sched/prtfreq.f', 'src/Sched/prtsch.f', 'src/Sched/prtscn.f', 'src/Sched/prtset.f',
    'src/Sched/ptpat.f', 'src/Sched/ptvlba.f', 'src/Sched/ran5.f', 'src/Sched/rdbelevt.f',
    'src/Sched/rdbemtch.f', 'src/Sched/recctl.f', 'src/Sched/reconfig.f', 'src/Sched/resync.f',
    'src/Sched/rotvlba.f', 'src/Sched/sameset.f', 'src/Sched/satgot.f', 'src/Sched/sattim.f',
    'src/Sched/sbhours.f', 'src/Sched/sbpair.f', 'src/Sched/scanid.f', 'src/Sched/sch24.f',
    'src/Sched/schday.f', 'src/Sched/schgeo.f', 'src/Sched/schopt.f', 'src/Sched/schpre.f',
    'src/Sched/schsum.f', 'src/Sched/schtim.f', 'src/Sched/scndup.f', 'src/Sched/scngeo.f',
    'src/Sched/scnrange.f', 'src/Sched/scramble.f', 'src/Sched/sdopincr.f', 'src/Sched/setband.f',
    'src/Sched/setbbc.f', 'src/Sched/setchan.f', 'src/Sched/setcop.f', 'src/Sched/setdefs.f',
    'src/Sched/setexpnd.f', 'src/Sched/setfcat.f', 'src/Sched/setfirm.f', 'src/Sched/setfmt.f',
    'src/Sched/setform.f', 'src/Sched/setfreq.f', 'src/Sched/sethw1.f', 'src/Sched/setnorec.f',
    'src/Sched/setrec.f', 'src/Sched/setstdef.f', 'src/Sched/settps.f', 'src/Sched/settrk.f',
    'src/Sched/setusyn.f', 'src/Sched/sfinfo.f', 'src/Sched/shortn.f', 'src/Sched/sidtim.f',
    'src/Sched/slew.f', 'src/Sched/socdef.f', 'src/Sched/srcflg.f', 'src/Sched/srcloc.f',
    'src/Sched/srclst.f', 'src/Sched/srcwrt.f', 'src/Sched/srfinish.f', 'src/Sched/srinsert.f',
    'src/Sched/srlist.f', 'src/Sched/srlpre.f', 'src/Sched/stafiles.f', 'src/Sched/stafrd.f',
    'src/Sched/stageo.f', 'src/Sched/stalst.f', 'src/Sched/stano.f', 'src/Sched/stauv.f',
    'src/Sched/stmsg.f', 'src/Sched/stsum.f', 'src/Sched/sumdat.f', 'src/Sched/sumdesc.f',
    'src/Sched/sumope.f', 'src/Sched/sumscn.f', 'src/Sched/sunpos.f', 'src/Sched/sunwarn.f',
    'src/Sched/suvopt.f', 'src/Sched/tavlba.f', 'src/Sched/timej.f', 'src/Sched/tpmfix.f',
    'src/Sched/tpsum.f', 'src/Sched/tptpns.f', 'src/Sched/twohdset.f', 'src/Sched/uvopt.f',
    'src/Sched/uvqual.f', 'src/Sched/v2dout.f', 'src/Sched/versched.f', 'src/Sched/vexout.f',
    'src/Sched/vlascns.f', 'src/Sched/vlba.f', 'src/Sched/vlbabws.f', 'src/Sched/vlbachar.f',
    'src/Sched/vlbadk.f', 'src/Sched/vlbaend.f', 'src/Sched/vlbaini.f', 'src/Sched/vlbaint.f',
    'src/Sched/vlbareal.f', 'src/Sched/vlbast.f', 'src/Sched/vlbastop.f', 'src/Sched/vlbasu.f',
    'src/Sched/vsopwrt.f', 'src/Sched/wlog.f', 'src/Sched/wrap.f', 'src/Sched/wrapzone.f',
    'src/Sched/wrapzone2.f', 'src/Sched/wrtcov.f', 'src/Sched/wrtfreq.f', 'src/Sched/wrtmsg.f',
    'src/Sched/Freq/VLBA/cbandfreq.f', 'src/Sched/Freq/VLBA/get_rfx.f', 'src/Sched/Freq/VLBA/kbandfreq.f', 'src/Sched/Freq/VLBA/kubandfreq.f',
    'src/Sched/Freq/VLBA/lbandfreq.f', 'src/Sched/Freq/VLBA/makefreq.f', 'src/Sched/Freq/VLBA/qbandfreq.f', 'src/Sched/Freq/VLBA/sbandfreq.f',
    'src/Sched/Freq/VLBA/sortrfx.f', 'src/Sched/Freq/VLBA/wbandfreq.f', 'src/Sched/Freq/VLBA/xbandfreq.f', 'src/Sla/amp.f',
    'src/Sla/ampqk.f', 'src/Sla/calyd.f', 'src/Sla/cldj.f', 'src/Sla/clyd.f',
    'src/Sla/cs2c.f', 'src/Sla/dat.f', 'src/Sla/dcc2s.f', 'src/Sla/dcs2c.f',
    'src/Sla/deuler.f', 'src/Sla/dimxv.f', 'src/Sla/djcl.f', 'src/Sla/dmxm.f',
    'src/Sla/dmxv.f', 'src/Sla/dranrm.f', 'src/Sla/dsep.f', 'src/Sla/dsepv.f',
    'src/Sla/dt.f', 'src/Sla/dvdv.f', 'src/Sla/dvn.f', 'src/Sla/dvxv.f',
    'src/Sla/earth.f', 'src/Sla/ecor.f', 'src/Sla/epb2d.f', 'src/Sla/epj.f',
    'src/Sla/eqeqx.f', 'src/Sla/evp.f', 'src/Sla/fk45z.f', 'src/Sla/fk524.f',
    'src/Sla/fk54z.f', 'src/Sla/gmst.f', 'src/Sla/map.f', 'src/Sla/mappa.f',
    'src/Sla/mapqk.f', 'src/Sla/mapqkz.f', 'src/Sla/nut.f', 'src/Sla/nutc.f',
    'src/Sla/pm.f', 'src/Sla/prebn.f', 'src/Sla/prec.f', 'src/Sla/preces.f',
    'src/Sla/precl.f', 'src/Sla/prenut.f', 'src/Sla/rvlsrk.f', 'src/Sla/vdv.f',
    'src/Vex/chk4dar.f', 'src/Vex/chkjive.f', 'src/Vex/chkv4dar.f', 'src/Vex/vxcfan.f',
    'src/Vex/vxcfbb.f', 'src/Vex/vxcfda.f', 'src/Vex/vxcffq.f', 'src/Vex/vxcfhp.f',
    'src/Vex/vxcfif.f', 'src/Vex/vxcfph.f', 'src/Vex/vxcfpo.f', 'src/Vex/vxcfrl.f',
    'src/Vex/vxcfsi.f', 'src/Vex/vxcftr.f', 'src/Vex/vxcovr.f', 'src/Vex/vxdefs.f',
    'src/Vex/vxfqvx.f', 'src/Vex/vxgtst.f', 'src/Vex/vxmode.f', 'src/Vex/vxnhds.f',
    'src/Vex/vxnman.f', 'src/Vex/vxnmbb.f', 'src/Vex/vxnmda.f', 'src/Vex/vxnmfq.f',
    'src/Vex/vxnmhp.f', 'src/Vex/vxnmif.f', 'src/Vex/vxnmph.f', 'src/Vex/vxnmpo.f',
    'src/Vex/vxnmpr.f', 'src/Vex/vxnmrl.f', 'src/Vex/vxnmsi.f', 'src/Vex/vxnmtr.f',
    'src/Vex/vxnmxx.f', 'src/Vex/vxrl16.f', 'src/Vex/vxrl8.f', 'src/Vex/vxs2df.f',
    'src/Vex/vxs2md.f', 'src/Vex/vxs2vl.f', 'src/Vex/vxsch.f', 'src/Vex/vxschk.f',
    'src/Vex/vxscns.f', 'src/Vex/vxsort.f', 'src/Vex/vxstky.f', 'src/Vex/vxstli.f',
    'src/Vex/vxstnm.f', 'src/Vex/vxsudt.f', 'src/Vex/vxtels.f', 'src/Vex/vxton2.f',
    'src/Vex/vxtone.f', 'src/Vex/vxtrafq.f', 'src/Vex/vxtraif.f', 'src/Vex/vxtramd.f',
    'src/Vex/vxtran.f', 'src/Vex/vxtraph.f', 'src/Vex/vxunql.f', 'src/Vex/vxvbrx.f',
    'src/Vex/vxvers.f', 'src/Vex/vxwran.f', 'src/Vex/vxwrbb.f', 'src/Vex/vxwrda.f',
    'src/Vex/vxwrex.f', 'src/Vex/vxwrfq.f', 'src/Vex/vxwrgl.f', 'src/Vex/vxwrhp.f',
    'src/Vex/vxwrif.f', 'src/Vex/vxwrmd.f', 'src/Vex/vxwrph.f', 'src/Vex/vxwrpo.f',
    'src/Vex/vxwrpr.f', 'src/Vex/vxwrrl.f', 'src/Vex/vxwrsi.f', 'src/Vex/vxwrst.f',
    'src/Vex/vxwrsu.f', 'src/Vex/vxwrt.f', 'src/Vex/vxwrtr.f', 'src/Vex2/vxcfds.f',
    'src/Vex2/vxdefs2.f', 'src/Vex2/vxnmds.f', 'src/Vex2/vxsch2.f', 'src/Vex2/vxstli2.f',
    'src/Vex2/vxsudt2.f', 'src/Vex2/vxvbext.f', 'src/Vex2/vxvbrx2.f', 'src/Vex2/vxwran2.f',
    'src/Vex2/vxwrbb2.f', 'src/Vex2/vxwrbs.f', 'src/Vex2/vxwrda2.f', 'src/Vex2/vxwrds.f',
    'src/Vex2/vxwrext.f', 'src/Vex2/vxwrfq2.f', 'src/Vex2/vxwrif2.f', 'src/Vex2/vxwrmd2.f',
    'src/Vex2/vxwrph2.f', 'src/Vex2/vxwrsu2.f', 'src/Vex2/vxwrt2.f', 'src/pysched/chkifwrp.f',
    'src/pysched/closewrp.f', 'src/pysched/fsfreqwr.f', 'src/pysched/openwrap.f', 'src/pysched/tformwrp.f',
    'src/pysched/ran5wrap.f', 'src/pysched/sbhwrap.f', 'src/pysched/verwrap.f',
)

if schedarch in ['hp', 'linux', 'sun', 'unix']
  sched_sources += files(
    'src/Cit/sys_unix/envir.f',
    'src/Cit/sys_unix/krdlin.f',
    'src/Cit/sys_unix/prognm.f',
    'src/Cit/sys_unix/putout.f',
    'src/Cit/sys_unix/schdefs.f',
    'src/Cit/sys_unix/symsub.f',
    'src/Cit/sys_unix/tsttty.f',
    'src/Cit/sys_unix/vmshlp.f',
  )
endif

if schedarch == 'linux'
  sched_sources += files(
    'src/Cit/sys_linux/error.f',
    'src/Cit/sys_linux/gerror.c',
    'src/Cit/sys_linux/idate.c',
    'src/Cit/sys_linux/isatty.c',
    'src/Cit/sys_linux/vlbope.f',
  )
elif schedarch in ['sun', 'hp']
  sched_sources += files(
    'src/Cit/sys_sun/error.f',
    'src/Cit/sys_sun/vlbope.f',
  )
endif

# Fortran include files, resolved through the directories listed below.
# Note that same-named .inc files in different directories are identical,
# so the search order is not significant.
sched_includes = files(
    'src/Cit/rdcat.inc', 'src/Plot/beam.inc', 'src/Plot/plot.inc', 'src/Plot/proj.inc',
    'src/Plot/sched.inc', 'src/Plot/schset.inc', 'src/Plot/srlist.inc', 'src/Sat/sched.inc',
    'src/Sched/plot.inc', 'src/Sched/rdcat.inc', 'src/Sched/sched.inc', 'src/Sched/schfreq.inc',
    'src/Sched/schpeak.inc', 'src/Sched/schset.inc', 'src/Sched/srlist.inc', 'src/Sched/vxlink.inc',
    'src/Sched/Freq/VLBA/sched.inc', 'src/Sched/Freq/VLBA/schfreq.inc', 'src/Vex/sched.inc', 'src/Vex/schset.inc',
    'src/Vex/vxlink.inc', 'src/Vex2/sched.inc', 'src/Vex2/schset.inc', 'src/Vex2/vxlink2.inc',
)

fortran_includes = include_directories(
    'src/Cit', 'src/Plot', 'src/Sat', 'src/Sched',
    'src/Sched/Freq/VLBA', 'src/Vex', 'src/Vex2',
)

# fortran routines to create a python interface for
f2py_functions = [
    'accsrc', 'autodown', 'bbccdas', 'bbcgeo',
    'bbckvsr', 'bbclba', 'bbcm4', 'bbcrdbe',
    'bbcvlba', 'bbcvnda', 'bbcwidar', 'chk4dar',
    'chkcdas', 'chkcode', 'chkcor', 'chkdbfq',
    'chkdisk', 'chkfirm', 'chkifwrp', 'chkjive',
    'chkrdbe', 'chkv4dar', 'chkvdar', 'chkvgdar',
    'chkvla', 'chkvlba', 'chkwidar', 'chksc1',
    'chkscn', 'chksfil', 'chkspd', 'chkvdifx',
    'closewrp', 'cordef', 'crdwrt', 'delscr',
    'diskpos', 'dopfq', 'errlog', 'error',
    'errset', 'fileopen', 'flags', 'fluxh',
    'fsfreqwr', 'geoqual', 'geoxyz', 'getpairs',
    'getsun', 'gnset', 'haavai', 'halim',
    'jplver', 'listfreq', 'lst2ut', 'makefreq',
    'makeptg', 'omsout', 'openwrap', 'optsch',
    'opttim', 'plbeam', 'plver', 'pkfinish',
    'prtscn', 'putout', 'ran5wrap', 'recctl',
    'sameset', 'sattim', 'sbpair', 'sbhwrap',
    'sch24', 'schgeo', 'schpre', 'schsum',
    'schtim', 'scngeo', 'scnrange', 'setchan',
    'setfcat', 'setfirm', 'setfreq', 'sethw1',
    'setrec', 'setstdef', 'settps', 'settrk',
    'setusyn', 'sdopincr', 'sfinfo', 'sidtim',
    'sla_calyd', 'sla_cldj', 'sla_dat', 'socdef',
    'srcflg', 'srfinish', 'srinsert', 'srlist',
    'stafiles', 'stageo', 'stano', 'stauv',
    'stmsg', 'sumdat', 'sumdesc', 'sunpos',
    'tdatecw', 'tformwrp', 'timej', 'tptpns',
    'v2dout', 'verwrap', 'vexout', 'vlascns',
    'vsopwrt', 'vxs2md', 'vxton2', 'wlog',
    'wrtmsg',
]

# generate schedlibmodule.c and the fortran wrapper sources. The .inc
# files are not part of the f2py input: common blocks are picked up from
# INCLUDE statements in the fortran sources.
schedlib_wrap = custom_target(
  'schedlib-f2py',
  output: [
    'schedlibmodule.c',
    'schedlib-f2pywrappers.f',
    'schedlib-f2pywrappers2.f90',
  ],
  input: sched_sources,
  depend_files: sched_includes,
  command: [
    py,
    files('tools/f2py_schedlib.py'),
    '@OUTDIR@',
    '@INPUT@',
    'only:',
    f2py_functions,
    ':',
  ],
)

py.extension_module(
  'schedlib',
  sched_sources,
  schedlib_wrap,
  fortranobject_c,
  include_directories: [
    fortran_includes,
    include_directories(numpy_include, f2py_include, is_system: true),
  ],
  dependencies: py.dependency(),
  install: true,
)

# the .f files in src/pysched are fortran sources of the extension, not
# package data
install_subdir(
  'src/pysched',
  install_dir: py.get_install_dir(),
  exclude_directories: ['__pycache__'],
  exclude_files: [
    'chkifwrp.f', 'closewrp.f', 'fsfreqwr.f', 'openwrap.f',
    'ran5wrap.f', 'sbhwrap.f', 'tformwrp.f', 'verwrap.f',
  ],
)

# the catalogs and setups directories are looked up next to the pysched
# package at runtime
install_subdir('catalogs', install_dir: py.get_install_dir())
install_subdir('setups', install_dir: py.get_install_dir())

install_data(
  'src/sched.py',
  install_dir: get_option('bindir'),
  install_mode: 'rwxr-xr-x',
)
