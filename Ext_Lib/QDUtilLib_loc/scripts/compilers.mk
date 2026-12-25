#=================================================================================
# gfortran (osx and linux)
#=================================================================================
ifeq ($(FC),$(filter $(FC),gfortran gfortran-11 gfortran-12 gfortran-13 gfortran-14 gfortran-15))
  $(info IN compilers.mk gfortran block)

  # optimization management (default without optimization)
  ifeq ($(OPT),1)
    FFLAGS = -O3 -g -fbacktrace -funroll-loops -ftree-vectorize -falign-loops=16
    CFLAGS = -O3 -g             -funroll-loops -ftree-vectorize -falign-loops=16
  else
    FFLAGS = -Og -g -fbacktrace -fcheck=all -fwhole-file -fcheck=pointer -Wuninitialized -finit-real=nan -finit-integer=nan
    CFLAGS = -O0 -g                         -fwhole-file -Wuninitialized
  endif

  # integer kind management
  ifeq ($(INT),8)
    FFLAGS += -fdefault-integer-8
  endif

  # where to store .mod files
  FFLAGS +=-J$(MOD_DIR)

  # where to look .mod files (add -I$(MOD_DIR) for nagfor)
  FFLAGS += -I$(MOD_DIR) $(EXTMod)

  # omp management (default with openmp)
  ifeq ($(OMP),1)
    FFLAGS += -fopenmp
    CFLAGS += -fopenmp
  endif

  # cpreprocessing management
  FFLAGS += -cpp $(CPPSHELL)


  # lapack management
  ifeq ($(LAPACK),1)
    ifeq ($(OS),Darwin)    # OSX
      # OSX libs (included lapack+blas)
      FLIB = -framework Accelerate
    else                   # Linux
      # linux libs
      FLIB = -llapack -lblas
    endif
  endif

   FC_VER = $(shell $(FC) --version | head -1 )

endif
#=================================================================================
# nvfortran (linux)
#=================================================================================
ifeq ($(FC),nvfortran)
  $(info IN compilers.mk nvfortran block)

  # optimization management (default without optimization)
  ifeq ($(OPT),1)
    FFLAGS = -fast
    CFLAGS = -fast
  else
    FFLAGS = -O0 -g -C
    CFLAGS = -O0 -g
  endif

  # integer kind management
  ifeq ($(INT),8)
    FFLAGS += -i8
  endif

  # where to store .mod files
  FFLAGS +=-module $(MOD_DIR)

  # where to look .mod files (add -I$(MOD_DIR) for nagfor)
  FFLAGS += -I$(MOD_DIR) $(EXTMod)

  # omp management (default with openmp)
  ifeq ($(OMP),1)
    FFLAGS += -mp
    CFLAGS += -mp
  endif

  # cpreprocessing management
  FFLAGS += -cpp $(CPPSHELL)

  # lapack management
  ifeq ($(LAPACK),1)
    ifeq ($(OS),Darwin)    # OSX
      # OSX libs (included lapack+blas)
      FLIB = -framework Accelerate
    else                   # Linux
      # linux libs
      FLIB = -LAPACK -lblas
    endif
  endif

   FC_VER = $(shell $(FC) --version | grep nvfortran )

endif
#=================================================================================
# flang (aocc, amd) (linux)
# (it does not work)
#=================================================================================
ifeq ($(FC),flang)
  $(info IN compilers.mk flang (aocc, amd) block)

  # optimization management (default without optimization)
  ifeq ($(OPT),1)
    FFLAGS = -Ofast -Mallocatable=03
  else
    FFLAGS = -O0 -Mallocatable=03
  endif

  # integer kind management
  ifeq ($(INT),8)
    FFLAGS += -fdefault-integer-8
  endif

  # where to store .mod files
  FFLAGS += -J$(MOD_DIR)

  # where to look .mod files (add -I$(MOD_DIR) for nagfor)
  FFLAGS += -I$(MOD_DIR) $(EXTMod)

  # omp management (default with openmp)
  ifeq ($(OMP),1)
    FFLAGS += -mp
  else
    FFLAGS += -nomp
  endif

  # cpreprocessing management
  FFLAGS += -Mpreprocess $(CPPSHELL)

  # lapack management
  ifeq ($(LAPACK),1)
    ifeq ($(OS),Darwin)    # OSX
      # OSX libs (included lapack+blas)
      FLIB = -framework Accelerate
    else                   # Linux
      # linux libs
      FLIB = -LAPACK -lblas
    endif
  endif

   FC_VER = $(shell $(FC) --version | grep "AMD clang" )

endif
#=================================================================================
# lfortran (it does not work)
#=================================================================================
ifeq ($(FC),lfortran)
  $(info IN compilers.mk lfortran block)

  # optimization management (default without optimization)
  ifeq ($(OPT),1)
    FFLAGS = --fast --realloc-lhs-arrays
  else
    FFLAGS = --realloc-lhs-arrays
  endif

  # integer kind management
  ifeq ($(INT),8)
    FFLAGS += -fdefault-integer-8
  endif

  # where to store .mod files
  FFLAGS += -J$(MOD_DIR)

  # where to look .mod files (add -I$(MOD_DIR) for nagfor)
  FFLAGS += -I$(MOD_DIR) $(EXTMod)

  # omp management (default with openmp)
  ifeq ($(OMP),1)
    FFLAGS += --openmp
  endif

  # cpreprocessing management
  FFLAGS += --cpp $(CPPSHELL)

  # lapack management
  ifeq ($(LAPACK),1)
    ifeq ($(OS),Darwin)    # OSX
      # OSX libs (included lapack+blas)
      FLIB = -framework Accelerate
    else                   # Linux
      # linux libs
      FLIB = -LAPACK -lblas
    endif
  endif

   FC_VER = $(shell $(FC) --version | head -1 )

endif
#=================================================================================
# ifort and ifx compillation v17 v18 with/without mkl
#=================================================================================
ifeq ($(FC),$(filter $(FC),ifort ifx))
  $(info IN compilers.mk ifort or ifx block)
  # opt management + add/remove some flag to ifort/ifx (mainly to avoid bugs with ifx)
  ifeq ($(OPT),1)
    FFLAGS = -O  -g -traceback 
    CFLAGS = -O  -g -traceback
    ifeq ($(FC),ifort)
      FFLAGS += -heap-arrays
    endif
  else
    FFLAGS = -O0  -g -traceback
    CFLAGS = -O0  -g -traceback
    ifeq ($(FC),ifort)
      FFLAGS += -heap-arrays -check all
    else
      FFLAGS += -check all,nouninit
    endif
  endif
  
  # integer kind management
  ifeq ($(INT),8)
    FFLAGS += -i8
  endif

  # where to store the modules
  FFLAGS +=-module $(MOD_DIR)

  # where to look .mod files (add -I$(MOD_DIR) for nagfor)
  FFLAGS += -I$(MOD_DIR) $(EXTMod)

  # omp management
  ifeq ($(OMP),1)
    ifeq ($(FC),ifort)
      FFLAGS += -qopenmp -parallel
      CFLAGS += -qopenmp -parallel
    else # ifx
      FFLAGS += -qopenmp
      CFLAGS += -qopenmp
    endif
  endif

  # cpreprocessing management
  FFLAGS += -cpp $(CPPSHELL)

  ifeq ($(LAPACK),1)
    ifeq ($(FC),ifort)
      FLIB += -mkl -lpthread
    else # ifx
    FLIB += -qmkl -lpthread
    endif
  else
    FLIB += -lpthread
  endif

  FC_VER = $(shell $(FC) --version | head -1 )

endif
#===============================================================================
# nag compillation (nagfor)
#===============================================================================
ifeq ($(FC),nagfor)
  $(info IN compilers.mk nagfor block)

  # opt management
  ifeq ($(OPT),1)
      FFLAGS = -O4 -o -compatible -kind=byte -Ounroll=4 -s
  else
    ifeq ($(OMP),0)
      ifeq ($(LAPACK),0)
          FFLAGS = -O0 -g -gline -kind=byte -C -C=alias -C=intovf -C=undefined
      else
          FFLAGS = -O0 -g -gline -kind=byte -C -C=alias -C=intovf
      endif
    else
          FFLAGS = -O0 -g        -kind=byte -C -C=alias -C=intovf
    endif
  endif

  # integer kind management
  ifeq ($(INT),8)
    FFLAGS += -i8
  endif

  # where to store the .mod files
  FFLAGS +=-mdir $(MOD_DIR)

  # where to look .mod files (add -I$(MOD_DIR) for nagfor)
  FFLAGS += -I$(MOD_DIR) $(EXTMod)

  # omp management
  ifeq ($(OMP),1)
    FFLAGS += -openmp
  endif

  # cpreprocessing management
  FFLAGS += -fpp $(CPPSHELL)

  # lapact management (default with openmp), with cpreprocessing
  ifeq ($(LAPACK),1)
    ifeq ($(OS),Darwin)    # OSX
      # OSX libs (included lapack+blas)
      FLIB = -framework Accelerate
    else                   # Linux
      # linux libs
      FLIB = -LAPACK -lblas
    endif
  endif

  FC_VER = $(shell $(FC) -V 3>&1 1>&2 2>&3 | head -1 )

endif
