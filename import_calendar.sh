#!/bin/bash
set -euxo pipefail

# $(which wget)
WGET=/opt/homebrew/bin/wget

DIARYDIR=~/.emacs.d/
EMACS=/opt/homebrew/bin/emacs

mkdir -p /tmp/calimport
cd /tmp/calimport

# Cron doesn't load shell startup files, so pull in secrets (CALENDAR_URL)
# from ~/.zshrc.local. Disable tracing so the values don't end up in logs.
set +x
# shellcheck disable=SC1091
[ -f ~/.zshrc.local ] && . ~/.zshrc.local
set -x

# All URLs of calendars that we want to download.
# The (secret) calendar URL is read from the environment.
: "${CALENDAR_URL:?Set CALENDAR_URL to the private iCal URL of your calendar}"
CALURL=( "$CALENDAR_URL" )

# Because every URL above ends in basic.ics
# we map those to the real calendar names

ICSNAME=( cal-main.ics )

# Get the calendar ICS files
for ((i=0;i<${#CALURL[@]};i++))
do
  $WGET -O "${ICSNAME[$i]}" "${CALURL[$i]}"
done

# create an empty diary file
rm -f diary-google
rm -f icsdiary.el

# Get the calendar ICS files, and construct an elisp file that
# will import these into my diary.
for ((i=0; i<${#CALURL[@]}; i++)); do
  echo "Making icsdiary.el"
  echo "(setq calendar-week-start-day 1) (setq large-file-warning-threshold nil)(setq calendar-date-style 'iso) (icalendar-import-file \"${ICSNAME[$i]}\" \"diary.google\")" >> icsdiary.el
done

echo "Done loop "

# Do the transformation into orgfiles

$EMACS -q --batch -l /tmp/calimport/icsdiary.el
# /opt/homebrew/opt/emacs-plus@30/bin/emacsclient -nw -c -e "(setq calendar-week-start-day 1) (icalendar-import-file \"${ICSNAME[$i]}\" \"diary.google\")"

# copy all org files to your .emacs.d directory
cp diary.google $DIARYDIR
# Cleanup the mess that you did
cd /tmp
rm -rf /tmp/calimport/

