(peazip)/res/bin directory contains architecture specific third party binaries (and, on Windows only, PeaZip configuration wizard).
Binaries are collected in subfolders, here provided empty for reference, see an existing packages for more details.
Extra binaries are provided as plugins (see official website, Plugins page) to be separately installed / uninstalled, to reduce base package footprint, dependencies, attack surface, and and likelihood of false positives.
It is recommended to move backends to separate plugins if the upstream development ceased or was superseded.