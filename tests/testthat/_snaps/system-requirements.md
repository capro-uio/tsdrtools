# inform_system_requirements() / lists each package and its requirements

    Code
      inform_system_requirements(c(fakexml = "libxml2", fakessl = "OpenSSL"))
    Message
      ! 2 packages need system software:
      * fakexml: libxml2
      * fakessl: OpenSSL
      i Before installing, make it available on the offline machine by:
      * asking its administrators to install it, or
      * loading it as an environment module (`module load`) on HPC.

