#!/usr/bin/env bash

# When I work on wsl, I need to copy the files to another folder before I paste
# them to Gemini.

lisp_folder=/home/jacek/Programming/Lisp

morphenators_dir=morphenators

# windoc=/mnt/c/Users/Jacek_Podkanski/Documents
windoc=/tmp

dest=$windoc/$morphenators_dir

echo "Clear destination at: $dest"
cd $windoc
rm -vrf $dest
mkdir -vp $dest

echo "cd to $lisp_folder"
cd $lisp_folder
echo `pwd`

mkdir -vp $dest/basic-morphenator
echo "copying basic morphenator"
cp -rv $lisp_folder/basic-morphenator/*.asd $dest/basic-morphenator
cp -rv $lisp_folder/basic-morphenator/src $dest/basic-morphenator
cp -rv $lisp_folder/basic-morphenator/tests $dest/basic-morphenator
echo copied

mkdir -vp $dest/demo-morphenator
echo "copying demo morphenator"
cp -rv $lisp_folder/demo-morphenator/*.asd $dest/demo-morphenator
cp -rv $lisp_folder/demo-morphenator/src $dest/demo-morphenator
cp -rv $lisp_folder/demo-morphenator/tests $dest/demo-morphenator
echo copied
