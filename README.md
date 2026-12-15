[![rebol-ebml](https://github.com/user-attachments/assets/ef3e8851-f1e1-439d-8df3-8e592dffa18a)](https://github.com/Oldes/Rebol-EBML)

[![Rebol-EBML CI](https://github.com/Oldes/Rebol-EBML/actions/workflows/main.yml/badge.svg)](https://github.com/Oldes/Rebol-EBML/actions/workflows/main.yml)
[![Gitter](https://badges.gitter.im/rebol3/community.svg)](https://app.gitter.im/#/room/#Rebol3:gitter.im)
[![Zulip](https://img.shields.io/badge/zulip-join_chat-brightgreen.svg)](https://rebol.zulipchat.com/)

# Rebol/EBML

EBML (Extensible Binary Meta Language) codec for [Rebol3](https://github.com/Oldes/Rebol3) (version 3.22.23 and higher).
EBML is the format of Matroska (`.mkv`, `.mka`) and WebM (`.webm`) files.

## Usage
```rebol
import ebml               ;; import the module
data: load %source.mkv    ;; decode some data
save %temp.mkv data       ;; encode data back to file
```
It is possible to use `encode`/`decode` functions like:
```rebol
data: encode 'ebml [
    Info: [
        MuxingApp: "libebml2 v0.21.3 + libmatroska2 v0.22.3"
        WritingApp: "mkclean 0.9.0 u from Lavf57.83.100"
        DateUTC: 2024-07-10T11:29:13
    ]
]
probe data
;== #{
;1549A966DA4D80A76C696265626D6C322076302E32312E33202B206C69626D61
;74726F736B61322076302E32322E335741A26D6B636C65616E20302E392E3020
;752066726F6D204C61766635372E38332E3130304461880A4D315499011A00}

probe decode 'ebml data
;== [
;    Info: [
;        MuxingApp: "libebml2 v0.21.3 + libmatroska2 v0.22.3"
;        WritingApp: "mkclean 0.9.0 u from Lavf57.83.100"
;        DateUTC: 10-Jul-2024/11:29:13
;    ]
;]
```

## Data
Decoded data is a block of element names (set-words) and their values. Master
elements are nested blocks, and an element may repeat:
```rebol
data: load %video.webm
data/EBMLheader/DocType                 ;== "webm"
data/Segment/Tracks/TrackEntry/CodecID  ;== "V_AV1"
```
Values are decoded, and encoded, by the type of the element:

| Type                      | Rebol value |
|---------------------------|-------------|
| unsigned / signed integer | `integer!`  |
| float (4 or 8 bytes)      | `decimal!`  |
| string, UTF-8 string      | `string!`   |
| date                      | `date!`     |
| master                    | `block!`    |
| binary                    | `binary!`   |

A `binary!` value is always written as it is, whatever the element's type.
Elements unknown to the codec are decoded as binaries; they can be encoded by
their integer id. The ids are in `system/codecs/ebml/element-ids`.

Elements of unknown size, as written by live recorders (browsers'
MediaRecorder, OBS...), are decoded too. Encoding always writes the sizes.

## Identifying data
```rebol
system/codecs/ebml/identify read %video.webm  ;== true
```

## AV1 video in WebM
`av1-to-webm` wraps an AV1 stream (OBUs, each frame starting with a temporal
delimiter, as made by [Rebol/AOMedia](https://github.com/Oldes/Rebol-AOMedia)
or libaom) into a WebM file, with cues, so it can be seeked:
```rebol
aom:  import aomedia
ebml: system/codecs/ebml

enc: aom/make-encoder/with 320x240 [cpu-used: 8]
foreach frame frames [aom/encode-frame enc frame]    ;; frames: a block of images
obus: aom/encode-frame enc none                      ;; finishes the stream

write %video.webm ebml/av1-to-webm/fps obus 24       ;; 24 frames per second
```
For a variable frame rate, the time of each frame is given instead, in
milliseconds or as `time!` values:
```rebol
write %video.webm ebml/av1-to-webm/times obus [0 40 120 1000 1040]
```

## Debugging
The structure is printed while decoding with:
```rebol
system/options/log/ebml: 1  ;; 2 also shows the elements' positions
```

## Tests
```
r3 ci-test.r3
```