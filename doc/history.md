# History

## Release versions

### Version 1.1 (currently under development)

SnapMap version 1.1 was released on TODO.  Included:

FIXES

* crash during QuickNav navigation
* occasionally forgetting saved popout window locations
* 'smeared' mapmarkers/text/emoji when very zoomed in on large maps
* failure when printing very large 2x2 maps
* crash when using a malformed regular expression in the "RE:" box

NEW FEATURES

* single screenshot Feature Window can now be panned/zoomed
* right click single screenshot copies filename as text to clipboard, as well as png file object to clipboard, so can paste as file or text
* when Feature a zone with details, clicking a grid tile and then moving mouse away keeps that tile & details highlighted
* option in More... menu to have Feature Window be 'Always on Top'
* TODO #tag[ABC]

### Version 1.0 (initial release)

SnapMap version 1.0 was released on 2026-10-31.

## History before release

At the time I wrote this text section (Oct 2026), I'd been working on this app on and off for about five years.  I'd used some variation of the tool 
for myself on about a dozen games I played on [YouTube](https://www.youtube.com/@lorgon111/playlists) over that time; here's a smattering of suggestive screenshots:

![the tool](img/History.png)

I went back through the repository changelog to get a sense of the major feature work timeline:

```
basic screenshots post-hoc (from videos)
 - Deep Rune                        Nov 2021
 - Knytt Underground                Aug 2022
multiple screenshots and fixed markup
 - Elephantasy                      Feb 2023
cut and paste; notes and hashtags
 - Leaf's Odyssey                   Jun 2024
performance work 
 - ANIMAL WELL                      Jun 2024
clickable hyperlinks 
 - Master Key                       Aug 2024
minimap
 - Side Scape                       Sep 2024
 - Isles of Sea and Sky             Oct 2024
first 'glass' prototype
finally started factoring out a zillion per-game hardcoded 
        constants into json data, made a new-game workflow 
 - Raider Kid and the Ruby Chest    Apr 2026
experiment with auto-tracking 
 - Minit                            May 2026
improved map marker colors and shapes
 - EMUUROM                          Jun 2026
starting Jul 2026, serious work: 
    performance, usability, features, testers, documentation
```

It's been a ton of effort, but a very fun hobby project for me, as I love making maps and organizing notes
(which is probably why my favorite game genres feature exploration and puzzles-requiring-notetaking).
