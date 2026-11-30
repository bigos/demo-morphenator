#!/usr/bin/env bash

lisp_folder=/home/jacek/Programming/Lisp

windoc=/mnt/c/Users/Jacek_Podkanski/Documents
morphenators_dir=morphenators
dest=$windoc/$morphenators_dir

echo "Clear destination at: $dest"
cd $windoc
rm -vrf ./$morphenators_dir
mkdir -vp ./$morphenators_dir/basic-morphenator
mkdir -vp ./$morphenators_dir/demo-morphenator

echo "cd to $lisp_folder"
cd $lisp_folder
echo `pwd`

echo "copying basic morphenator"
cp -rv $lisp_folder/basic-morphenator/*.asd $dest/basic-morphenator
cp -rv $lisp_folder/basic-morphenator/src $dest/basic-morphenator
cp -rv $lisp_folder/basic-morphenator/tests $dest/basic-morphenator
echo copied

echo "copying demo morphenator"
cp -rv $lisp_folder/demo-morphenator/*.asd $dest/demo-morphenator
cp -rv $lisp_folder/demo-morphenator/src $dest/demo-morphenator
cp -rv $lisp_folder/demo-morphenator/tests $dest/demo-morphenator
echo copied
