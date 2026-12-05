# tsdrtools_install() / prints every succeeded and failed package

    Code
      print(j)
    Output
      # Offline installation status
      # Installation succeeded for 2 packages: clipr, Matrix
      # Installation *failed* for 1 package: lme4

# install_error() / constructs and subsets the class

    Code
      print(kk)
    Output
      some
      error
      another
      error

# error_logs() / prints all logs by default

    Code
      logs <- error_logs(status)
    Message
      
      -- lme4 --
      
      some
      error

# error_logs() / prints only the selected logs

    Code
      logs <- error_logs(two, "clipr")
    Message
      
      -- clipr --
      
      clipr failed

