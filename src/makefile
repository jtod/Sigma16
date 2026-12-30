# Sigma16: makefile Copyright (c) 2026 John T. O'Donnell.  All
# rights reserved.  License: GNU GPL Version 3.  See
# Sigma16/src/README, LICENSE, and https://github.com/jtod/Sigma16

# This file is part of Sigma16.  Sigma16 is free software:
# you can redistribute it and/or modify it under the terms of
# Version 3 of the GNU General Public License as published by
# the Free Software Foundation.  Sigma16 is distributed in
# the hope that it will be useful, but WITHOUT ANY WARRANTY;
# without even the implied warranty of MERCHANTABILITY or
# FITNESS FOR A PARTICULAR PURPOSE.  See the GNU General
# Public License for more details.  You should have received
# a copy of the GNU General Public License along with
# Sigma16.  If not, see <https://www.gnu.org/licenses/>.

# See the user guide, section *Installation and Maintenance*
# Sigma16/src/Sigma16/dev/docs/UserGuide/Sigma16UserGuide.org

# makefile is intended for building Sigma16/src/dev.  It should
# not change anything in Sigma16/src/release, which should remain
# immutable.

# Check src/package.json, update version if necessary
# make SetVersion  (this reads version from package.json)
# Visit User Guide, update/export as shown in leading comments
# visit docs/welcome/welcome.org, generate html
# visit docs/help, generate html files from org sources

# To change version
#   1. visit Sigma16/src/package.json and edit the "version" line
#   2. make SetVersion (reads version from json and updates)
#   3. visit Sigma16/docs/welcome.org and rebuild html (C-c C-e h h)
#   4. visit Sigma16/docs/UserGuide/Sigma16UserGuide.org and rebuild
#      both html (C-c C-e h h) and pdf (C-c C-e l p)

# To install:
# cd Sigma/src/Sigma16/build/dev/Sigma16
#   make ExIdx         traverse Examples and generate indices
#     (Install version goes into Sigma/src/SigServer/data/Sigma16/build)
#   make CopyInstall   copy essential files into SigServer Dev
#   git add .
#   git commit -m 'what this commit is for'
#   git push           update on github source repository
# cd Sigma/src/SigServer
#   git add .
#   git commit -m 'version, purpose'
#   git push           upload to Render, deploy, and restart





# Additional tools
#   make showConfig     display the env and devinitions


#-----------------------------------------------------------------
# How to build, install, and run
#-----------------------------------------------------------------

# Show dev tools in browser: ctl-shift-j

# *** Install new version of homepage

# - HomePage doesn't need to be updated for a release; only
#   when the homepage text is changed.  The HomePage uses the
#   environment variables on Heroku to find the release
#   version and the dev version.

# 1. On development machine
#    - edit Sigma/src/jtod.github.io/home/Sigma16/index.org
#    - export index.html
#    - make installHomepage
# 3. On heroku (remotely)
#    - git add .
#    - git commit -m 'v3.7.0'
#    - git push heroku main


#-----------------------------------------------------------------
# Usage
#-----------------------------------------------------------------

# make SetVersion   update VERSION.txt, COPYRIGHT.txt,
#                          src/base/version.mjs
# emacs org C-c C-e h h  build html from org source,
#                          after make SetVersion
# make showconfig        display the configuration parameters
# make assemble          assemble wat code
# make ExIdx             build index html files for examples
# make release           copy dev to release
# make installHomepage   copy homepage files to
#                          homepage repository

# The install* actions copy the build from
# Sigma/src/Sigma16/build/dev/Sigma16 to
# Sigma/src/jtod.github.io/home/Sigma16.  To make the build live
# on the Internet, log in to heroku and use git add, git commit,
# git push, and then update the heroku environment variables.  See
# above.

#-----------------------------------------------------------------
# Configuration and environment variables
#-----------------------------------------------------------------

# S16_LOCAL_BUILD_DIR is the path to a directory that contains the
# source, which is xxx/build/dev/Sigma16.  The Sigma16 source is
# contained within xxx/build/dev so the server can assume that any
# version being executed, either locally or on the server, has a
# path of the form xxx/build/VERSIONNUMBER/Sigma16.  The source
# git directory is ${S16_LOCAL_BUILD_DIR}/dev/Sigma16, so it can
# be accessed using a "version" of "dev".

# S16_SERVER_SRC_BUILD_DIR is the target build directory where
# "make install-build" will put the files.  This is within the
# SigServer/Sigma16 directory, and will be uploaded to the server.
# A particular version will have a path
# ${S16_SERVER_SRC_BUILD_DIR}/sigma16/build/VERSION/Sigma16

# Environment variables defined on Heroko
#  PAPERTRAIL_API_TOKEN

# Environment variables
#   S16_LATEST_RELEASE    version number of latest official release
#   S16_RELEASE_VERSION   version number to use on request for 'release'
#   S16_DEV_VERSION       version number to use on request for 'dev'
#   SIGMASYSTEM           contains Sigma16, Hydra, SigServer, and more
#   SIGMA16               git repository: working directory for development
#   COMPSYS               git repository: book on computer systems
#   SIGSERVER             git repository: Web server
#   S16_RUN_ENV           Local, Render, or Heroku
#   S16_LOCAL_PORT        server port if running Local
#   S16_LOCAL_BUILD_DIR   build directory in repository
#   S16_LOCAL_DEV         dev source directory in repository

# Calculated constants

# VERSION, the current version number, is extracted from the
# package.json file, on the line consisting of "version: :
# "1.2.3".  VERSION is used for building the top level index and
# the user guide.

VERSION:=$(shell cat package.json | grep version | head -1 | awk -F= "{ print $2 }" | sed 's/[version:,\",]//g' | tr -d '[[:space:]]')

# Define the date in several formats for inclusion in the app and
# user guide

YEAR=$(shell date +"%Y")
MONTHYEAR=$(shell date +"%B %Y")
YEARMONTHDAY=$(shell date +"%F")
YEARMONTHDAYTIME=$(shell date +"%F-at-%H-%M")

# Source directory, contains development version
S16_DEV_SRC_DIR=$(S16_LOCAL_BUILD_DIR)/Sigma16

# Server repository, makefile copies a build to this location
# SIGSERVER_REPOSITORY=$(SIGMASYSTEM)/server

# Homepage repository
S16_HOMEPAGE_REPOSITORY=$(SIGMASYSTEM)/jtod.github.io/home/Sigma16

#-----------------------------------------------------------------
# make ShowConfig -- display configuration and environment variables
#-----------------------------------------------------------------

.PHONY: ShowConfig
ShowConfig:
	@echo "Environment variables"
	@echo "  S16_LATEST_RELEASE = $(S16_LATEST_RELEASE)"
	@echo "  S16_RELEASE_VERSION = $(S16_RELEASE_VERSION)"
	@echo "  S16_DEV_VERSION = $(S16_DEV_VERSION)"
	@echo "  SIGMASYSTEM = $(SIGMASYSTEM)"
	@echo "  COMPSYS = $(COMPSYS)"
	@echo "  SIGMA16 = $(SIGMA16)"
	@echo "  SIGSERVER = $(SIGSERVER)"
	@echo "  S16_RUN_ENV = $(S16_RUN_ENV)"
	@echo "  S16_LOCAL_PORT = $(S16_LOCAL_PORT)"
	@echo "  S16_DEV_SRC = $(S16_DEV_SRC)"
	@echo "  S16_SERVER_BUILD_DIR = $(S16_SERVER_BUILD_DIR)"
	@echo "  S16_INSTALL_DIR = $(S16_INSTALL_DIR)"
	@echo "Calculated variables"
	@echo "  VERSION = $(VERSION)"
	@echo "  MONTHYEAR = $(MONTHYEAR)"
	@echo "  YEARMONTHDAY = $(YEARMONTHDAY)"
	@echo "  S16_HOMEPAGE_REPOSITORY = $(S16_HOMEPAGE_REPOSITORY)"

#-----------------------------------------------------------------
# make SetVersion -- find version and define Version files
# All changes go into Sigma16/src/Sigma16/dev
#-----------------------------------------------------------------

# make SetVersion --- The version number is defined in
# src/package.json.  This makefile finds the number there and
# defines a make variable $(VERSION).  This is used in several
# places, including writing a VERSION file in the dev directory
# (used in the Welcome page and the User Guide) and
# Sigma16/src/Sigma16/dev/version.js (which makes the version
# number available to the JavaScript program).  make SetVersion
# should be invoked when the version or the Month/Year changes.

# This makefile runs in Sigma16/src.  It updates
# Sigma16/src/Sigma16/dev.  The release version is not affected;
# it should be changed only be copying dev to relase.

.PHONY: SetVersion
SetVersion:
	echo "export const s16version = \"$(VERSION)\";" > Sigma16/dev/base/version.mjs
	echo "Version $(VERSION), $(MONTHYEAR)" > Sigma16/dev/VERSION.txt
	echo "Copyright (c) $(YEAR) John T. O'Donnell" > Sigma16/dev/COPYRIGHT.txt
	echo "#+MACRO: S16version Version $(VERSION), $(MONTHYEAR)" > Sigma16/dev/docs/VersionMacro.org


#----------------------------------------------------------------------
# make release
#----------------------------------------------------------------------

# Remove old release, and copy current dev to release

.PHONY: release
release:
	/bin/rm -rf release/*
	cp -r dev/* release

#-----------------------------------------------------------------
# Copy editing
#-----------------------------------------------------------------

# Copy draft documents for markup on iPad
ANNOTATED_DOCS="${ICLOUD}/Sigma/doc-drafts"
# Copy draft User Guide pdf for editing on iPad
CopyEdit :
	echo $(ANNOTATED_DOCS)/$(YEAR)/$(YEARMONTHDAYTIME)-Sigma16UserGuide.pdf
	mkdir --parents $(ANNOTATED_DOCS)/$(YEAR)
	cp --no-clobber docs/UserGuide/Sigma16UserGuide.pdf \
	   $(ANNOTATED_DOCS)/$(YEAR)/$(YEARMONTHDAYTIME)-Sigma16UserGuide.pdf


#-----------------------------------------------------------------
# make assemble
#-----------------------------------------------------------------

.PHONY: assemble
assemble:
	wat2wasm src/base/emcore.wat -o src/base/emcore.wasm


.PHONY: ExIdx
ExIdx:
	node ${SIGMA16}/src/cli/exidx.mjs

.PHONY: build
build:
	make SetVersion
	node ${S16_CLI}/exidx.mjs

#-----------------------------------------------------------------
# Install home page
#-----------------------------------------------------------------

# Copy the home page index and style from dev source to the Sigma16
# home page repository.  From there it can be pushed to github.

.PHONY : installHomepage
installHomepage :
	mkdir -p $(S16_HOMEPAGE_REPOSITORY)/admin
#	cp -u protected/SIGSERVERURL.txt $(S16_HOMEPAGE_REPOSITORY)/admin
	cp -u ../docs/S16homepage/index.html $(S16_HOMEPAGE_REPOSITORY)
	cp -u ../docs/docstyle.css  $(S16_HOMEPAGE_REPOSITORY)

#-----------------------------------------------------------------
# Assemble examples
#-----------------------------------------------------------------

# Perhaps this should go into csbook/makefile for cscode/programs/Sigma16

AssembleExamples :
	bash tools/asmAll.bash

ListExamples :
	find ../Examples \( -name '*.asm.txt' \) -exec echo {} \;

