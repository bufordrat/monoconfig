#!/bin/sh
ping -c 10 mzero.local && rsync -aizvP --delete /home/teichman/Stuff/Music/cdCollection/ mzero.local:/mnt/music

