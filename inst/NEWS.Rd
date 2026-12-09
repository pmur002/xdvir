\name{NEWS}
\title{NEWS file for the xdvir package}
\encoding{UTF-8}

\section{Changes in version 0.3-0}{
  \itemize{
    \item Add support for vertical typesetting. Additional modifications
    to allow extension by other packages, in particular 
    the \code{{upxdvir}} package.
  }
}

\section{Changes in version 0.2-0}{
  \itemize{
    \item Add support for variable fonts via \code{"luahbtex"} engine.
    Requires R version >= 4.6.0.  Only works with up-to-date LuaTeX
    (e.g., 1.17.0).
  }
}

\section{Changes in version 0.1-3}{
  \itemize{
    \item Package startup message on TeX installation and engine versions
    is now only available via new \code{TeXstatus()} function.

    \item New \code{?xdvir} overall package help file.

    \item New \code{"xdvir-trouble"} vignette for trouble-shooting.
  }
}
