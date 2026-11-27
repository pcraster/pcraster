file(GENERATE OUTPUT ${CMAKE_CURRENT_BINARY_DIR}/python.inc CONTENT
">>> import pcraster as pcr
>>>
>>> pcr.__version__
'${${PROJECT_NAME}_VERSION}'
>>>
>>> pcr.setclone(6, 4, 1, 0, 0)
>>> pcr.aguila(pcr.uniform(1))
>>>
"
)

file(GENERATE OUTPUT ${CMAKE_CURRENT_BINARY_DIR}/pcrcalc.inc CONTENT
"(pcraster) $ pcrcalc
pcrcalc ${${PROJECT_NAME}_VERSION} (linux/x86_64)
 USAGE: pcrcalc [options] \"expression\"
 or     pcrcalc [options] -f scriptFile
  ( or #!: pcrcalc -F [options]+)
 other flags:
  s #  : set seed (integer > 0) for random generator
         default is based on current time
  b f  : overrule script bindings
  1    : update timeseries files at end of each timestep
  r f  : set run directory
  d f  : debug mode, check MV creation on assignment
          comparing against clone or areamap boolean mask
  c    : strict Case significant filename check (Unix portability)
  p    : print profile information
  m    : optimize with areamap MV compression
  l    : use less memory but more temporary disk storage
  t    : test argument substitution
"
)

set(SPHINX_SOURCES
    applications.rst
    build.rst
    changes.rst
    # develop.rst
    # index.rst
    easybuild.rst
    install.rst
    macports.rst
    multicore.rst
    sources.rst
    pcraster_python_aguila_conda.png
    pcraster_index.rst
    pcraster_lue.rst
    pcraster_qgis.rst
    questions.rst
    QGIS_PCRaster_plugin.png
)

prepare_pcraster_project_docs("${SPHINX_SOURCES}" "pcraster_project" "PROJECT_SPHINX_SOURCES")
