Rebol [
	Title:   "Rebol/EBML codec CI test"
	Needs:   3.22.23
	Purpose: {
		Exercises the EBML codec - decoding and encoding of every value type,
		nesting, unknown elements, and the round trip of a real WebM file.

		Usage:
			r3 ci-test.r3

		Exits with 1 if any assertion failed, so it can gate CI.
	}
]

print ["Running test on Rebol build:" mold to-block system/build]
system/options/quiet: false
system/options/log/rebol: 4

import %ebml.reb ;; Using path to file.
ebml: system/codecs/ebml

;;=============================================================================
;; Minimal self-contained harness
;;=============================================================================

test-count: 0
fail-count: 0
skip-count: 0
failed: copy []

group: func ["Starts a named group of tests" name [string!]][
	print ajoin [lf as-yellow "== " as-yellow name]
]

;; NOTE: plain `func` with explicit locals - `function` would collect the
;; counter set-words as locals and the totals would never move.
;;
;; A test block must EVALUATE to true; anything else counts as a failure and
;; is printed as the detail, so a check can hand back a string saying what
;; went wrong. Never use `return` inside one - it would return from
;; `--test--` itself and the result would never be counted.
--test--: func [
	"Passes when the code block evaluates to true"
	name [string!]
	code [block!]
	/local result
][
	test-count: test-count + 1
	result: try code
	case [
		error? :result [
			fail-count: fail-count + 1
			append failed name
			print [as-red "[FAIL]" name]
			print [as-red "      " mold/flat :result]
		]
		:result = true [
			print [as-green "[ ok ]" name]
		]
		true [
			fail-count: fail-count + 1
			append failed name
			print [as-red "[FAIL]" name "=>" mold/flat/part :result 80]
		]
	]
	:result
]

--skip--: func ["Counts a test which cannot run here" name [string!]][
	skip-count: skip-count + 1
	print [as-purple "[skip]" name]
]

--rejects--: func [
	"Checks that the code is refused with an error"
	label [string!]
	code  [block!]
][
	--test-- ajoin [label " is refused"] compose/only [error? try (code)]
]

;; Compares a result with what it should be and hands back the actual value
;; when they differ, so the failure line shows it.
is?: func ["Compares a value with the expected one" value expected][
	any [:value == :expected  ajoin ["got " mold/flat :value]]
]

summary: does [
	print ajoin [lf as-yellow "-----------------------------------------------------------------------------"]
	print [
		"tests:" test-count
		as-green ajoin ["passed: " test-count - fail-count - skip-count]
		either fail-count > 0 [as-red ajoin ["failed: " fail-count]][ajoin ["failed: " fail-count]]
		as-purple ajoin ["skipped: " skip-count]
	]
	if fail-count > 0 [
		print as-red ajoin ["^/Failed tests:^/  " mold/flat failed]
	]
	print ""
	quit/return either fail-count > 0 [1][0]
]

;; Encodes a block and decodes the result again.
round-trip: func [data [block!]][ebml/decode ebml/encode data]

;;=============================================================================
group "Codec surface"
;;=============================================================================

--test-- "the codec is registered"          [object? ebml]
--test-- "the codec handles .webm and .mkv" [all [did find ebml/suffixes %.webm  did find ebml/suffixes %.mkv]]
--test-- "decode is a function"             [function? :ebml/decode]
--test-- "encode is a function"             [function? :ebml/encode]
--test-- "element names map to their ids"   [is? ebml/element-ids/Segment 0#08538067]
--test-- "the codec identifies EBML data"   [did ebml/identify #{1A45DFA39F4286810142F78101}]
--test-- "the codec does not identify a PNG" [not ebml/identify #{89504E470D0A1A0A}]
--test-- "the codec does not identify empty data" [not ebml/identify #{}]

;;=============================================================================
group "Element table"
;;=============================================================================

;; Every name must belong to one id only - a repeated name makes the
;; encoder write the id of whichever entry came last.
--test-- "element names are unique" [
	names: collect [foreach [id spec] ebml/elements [keep spec/2]]
	dups: collect [foreach name unique names [if 1 < length? collect [foreach n names [if n = name [keep n]]] [keep name]]]
	any [empty? dups  reform ["repeated:" mold dups]]
]
--test-- "every name maps back to its own id" [
	bad: collect [foreach [id spec] ebml/elements [unless id = ebml/element-ids/(spec/2) [keep spec/2]]]
	any [empty? bad  reform ["wrong:" mold bad]]
]
--test-- "Projection is written with its id 0x7670" [is? ebml/encode [Projection: []] #{767080}]

;;=============================================================================
group "Header"
;;=============================================================================

header: [
	EBMLheader: [
		EBMLVersion: 1
		EBMLReadVersion: 1
		EBMLMaxIDLength: 4
		EBMLMaxSizeLength: 8
		DocType: "webm"
		DocTypeVersion: 4
		DocTypeReadVersion: 2
	]
]
header-bin: #{1A45DFA39F4286810142F7810142F2810442F381084282847765626D4287810442858102}

--test-- "the header is encoded"  [is? ebml/encode header header-bin]
--test-- "the header is decoded"  [is? ebml/decode header-bin header]
--test-- "an empty master element is decoded as an empty block" [
	is? ebml/decode #{1A45DFA380} [EBMLheader: []]
]

;;=============================================================================
group "Unsigned integers"
;;=============================================================================

foreach [value bytes] [
	0          #{00}
	1          #{01}
	127        #{7F}
	255        #{FF}
	256        #{0100}
	65535      #{FFFF}
	4294967296 #{0100000000}
][
	--test-- ajoin ["TrackNumber " value " is encoded"] compose/deep [
		is? ebml/encode [TrackNumber: (value)] (append append copy #{D7} 128 + length? bytes bytes)
	]
	--test-- ajoin ["TrackNumber " value " round trips"] compose/deep [
		is? round-trip [TrackNumber: (value)] [TrackNumber: (value)]
	]
]
--test-- "a zero-length unsigned integer is 0" [is? ebml/decode #{D780} [TrackNumber: 0]]
--test-- "a non-minimal unsigned integer is read" [is? ebml/decode #{D78400000005} [TrackNumber: 5]]

;;=============================================================================
group "Signed integers"
;;=============================================================================

;; The shortest two's complement form - a positive value with the top bit
;; set needs a leading zero byte, or it reads back as negative.
foreach [value bytes] [
	0      #{00}
	1      #{01}
	127    #{7F}
	128    #{0080}
	200    #{00C8}
	-1     #{FF}
	-2     #{FE}
	-128   #{80}
	-129   #{FF7F}
	32767  #{7FFF}
	-32768 #{8000}
][
	--test-- ajoin ["ReferenceBlock " value " is encoded"] compose/deep [
		is? ebml/encode [ReferenceBlock: (value)] (append append copy #{FB} 128 + length? bytes bytes)
	]
	--test-- ajoin ["ReferenceBlock " value " round trips"] compose/deep [
		is? round-trip [ReferenceBlock: (value)] [ReferenceBlock: (value)]
	]
]
--test-- "a negative 3-byte value is decoded" [is? ebml/decode #{FB83FF0000} [ReferenceBlock: -65536]]
--test-- "a negative 8-byte value is decoded" [is? ebml/decode #{FB88FFFFFFFFFFFFFFFF} [ReferenceBlock: -1]]
--test-- "a zero-length signed integer is 0"  [is? ebml/decode #{FB80} [ReferenceBlock: 0]]
--test-- "DiscardPadding is signed too"       [is? round-trip [DiscardPadding: -1000] [DiscardPadding: -1000]]
--test-- "TrackOffset is signed too"          [is? round-trip [TrackOffset: -1000] [TrackOffset: -1000]]

;;=============================================================================
group "Encoding by the element's type"
;;=============================================================================

;; The value is converted to the type the element is defined with.
--test-- "an integer given for a float element is written as a float" [
	is? ebml/encode [Duration: 2000] #{448988409F400000000000}
]
--test-- "a binary is written as it is, whatever the type" [
	is? ebml/encode [Duration: #{3F800000}] #{4489843F800000}
]
;; Random 64-bit UIDs above 2^63 are decoded as negative integers; they
;; must be written back as the same 8 bytes.
--test-- "a negative unsigned integer is written as 64 bits" [
	is? ebml/encode [TrackUID: -81985529216486896] #{73C588FEDCBA9876543210}
]

--rejects-- "a string for an unsigned element" [ebml/encode [TrackNumber: "1"]]
--rejects-- "a decimal for an unsigned element" [ebml/encode [TrackNumber: 1.5]]
--rejects-- "a decimal for a signed element"    [ebml/encode [ReferenceBlock: 1.5]]
--rejects-- "a string for a float element"      [ebml/encode [Duration: "1.0"]]
--rejects-- "an integer for a string element"   [ebml/encode [DocType: 1]]
--rejects-- "an integer for a master element"   [ebml/encode [Segment: 1]]
--rejects-- "an integer for a date element"     [ebml/encode [DateUTC: 1]]
--rejects-- "an unknown element name"           [ebml/encode [Nonsense: 1]]
--test-- "a refusal names the element" [
	e: try [ebml/encode [TrackNumber: "1"]]
	all [error? e  did find form e/arg1 "TrackNumber"]
]
--test-- "an unknown name is reported as such" [
	e: try [ebml/encode [Nonsense: 1]]
	all [error? e  did find form e/arg1 "Nonsense"]
]

;;=============================================================================
group "Strings, binaries and dates"
;;=============================================================================

--test-- "a string round trips"        [is? round-trip [DocType: "matroska"] [DocType: "matroska"]]
--test-- "a UTF-8 string round trips"  [is? round-trip [Title: "Žluťoučký kůň"] [Title: "Žluťoučký kůň"]]
--test-- "a binary round trips"        [is? round-trip [SimpleBlock: #{8100000102}] [SimpleBlock: #{8100000102}]]
--test-- "an empty binary round trips" [is? round-trip [SimpleBlock: #{}] [SimpleBlock: #{}]]
--test-- "a date round trips"          [is? round-trip [DateUTC: 13-Dec-2026/12:00] [DateUTC: 13-Dec-2026/12:00]]
--test-- "the date epoch is 2001-01-01" [is? ebml/decode #{4461880000000000000000} [DateUTC: 1-Jan-2001/0:00]]
--rejects-- "a date of 7 bytes"        [ebml/decode #{446187000000000000000000}]
--rejects-- "an element longer than the data" [ebml/decode #{4489883FF00000}]
--test-- "a 8-byte float is decoded"   [is? ebml/decode #{4489883FF0000000000000} [Duration: 1.0]]
;; libwebm writes the segment Duration as a 4-byte float.
--test-- "a 4-byte float is decoded"   [is? ebml/decode #{4489843F800000} [Duration: 1.0]]
--test-- "a 4-byte float keeps its fraction" [is? ebml/decode #{44898444FA1000} [Duration: 2000.5]]
--test-- "a zero-length float is 0.0"  [is? ebml/decode #{448980} [Duration: 0.0]]
--rejects-- "a float of 3 bytes"       [ebml/decode #{448983000000}]
--test-- "a decimal round trips"       [is? round-trip [Duration: 2000.5] [Duration: 2000.5]]

;;=============================================================================
group "Element sizes"
;;=============================================================================

;; 127 in one byte would be #{FF} - the reserved "unknown size" - so it
;; takes two bytes.
foreach [size size-bytes] [
	126   #{FE}
	127   #{407F}
	16382 #{7FFE}
	16383 #{203FFF}
][
	data: append/dup make binary! size 0 size
	--test-- ajoin ["the size " size " is written as " mold size-bytes] compose/deep [
		is? copy/part skip ebml/encode [SimpleBlock: (data)] 1 (length? size-bytes) (size-bytes)
	]
	--test-- ajoin ["an element of " size " bytes round trips"] compose/deep [
		is? round-trip [SimpleBlock: (data)] [SimpleBlock: (data)]
	]
]

;; A master element's header is written into a space reserved in front of its
;; children, so its size must come out minimal there too. The child is
;; 1 byte of id + its size + the data.
foreach [size size-bytes] [
	0     #{80}
	126   #{FE}
	127   #{407F}
	16382 #{7FFE}
	16383 #{203FFF}
][
	block: either size = 0 [[]][
		data: append/dup make binary! size 0 size - 1 - either size < 128 [1][2]
		compose [SimpleBlock: (data)]
	]
	--test-- ajoin ["a master element of " size " bytes has the size " mold size-bytes] compose/deep [
		bin: ebml/encode [Cluster: [(block)]]
		all [
			is? copy/part bin 4 #{1F43B675}
			is? copy/part skip bin 4 (length? size-bytes) (size-bytes)
			is? length? bin 4 + (length? size-bytes) + (size)
		]
	]
	--test-- ajoin ["a master element of " size " bytes round trips"] compose/deep [
		is? round-trip [Cluster: [(block)]] [Cluster: [(block)]]
	]
]
--test-- "masters in masters with large children round trip" [
	data: append/dup make binary! 20000 1 20000
	doc: compose/deep [
		Segment: [
			Cluster: [Timestamp: 0  SimpleBlock: (data)  BlockGroup: [Block: (data)]]
			Cluster: [Timestamp: 1000]
		]
	]
	is? round-trip doc doc
]
--rejects-- "a string for a master element" [ebml/encode [Segment: "abc"]]

;;=============================================================================
group "Nesting"
;;=============================================================================

document: compose/deep [
	EBMLheader: [DocType: "webm"]
	Segment: [
		Info: [
			TimestampScale: 1000000
			MuxingApp: "Rebol"
			WritingApp: "Rebol"
			Duration: 1000.0
		]
		Tracks: [
			TrackEntry: [
				TrackNumber: 1
				TrackUID: 1
				TrackType: 1
				CodecID: "V_AV1"
				Video: [PixelWidth: 640 PixelHeight: 480]
			]
		]
		Cluster: [
			Timestamp: 0
			SimpleBlock: #{810000800102}
			SimpleBlock: #{810021000304}
		]
		Cluster: [
			Timestamp: 1000
			SimpleBlock: #{810000800506}
		]
	]
]
--test-- "a nested document round trips" [is? round-trip document document]
--test-- "elements keep their order and repeats" [
	segment: select round-trip document 'Segment
	is? collect [foreach [name value] segment [keep name]] [Info: Tracks: Cluster: Cluster:]
]
--test-- "a path reaches a nested value" [
	data: round-trip document
	is? data/Segment/Tracks/TrackEntry/Video/PixelWidth 640
]
--test-- "encode returns a binary at its head" [
	bin: ebml/encode document
	all [binary? bin  head? bin  is? copy/part bin 4 #{1A45DFA3}]
]
--test-- "each encode has its own buffer" [
	a: ebml/encode [DocType: "webm"]
	b: ebml/encode [DocType: "webm"]
	append a #{00}
	all [not same? a b  is? b #{4282847765626D}]
]
--test-- "elements may be given by their integer ids" [
	is? ebml/encode reduce [0#0282 "webm"] ebml/encode [DocType: "webm"]
]

;;=============================================================================
group "Elements of unknown size"
;;=============================================================================

;; Live writers (browsers' MediaRecorder, OBS...) do not know the sizes in
;; advance; they write all ones instead. Such an element ends where an
;; element comes which cannot be its child, or with its parent.
unknown-size: #{01FFFFFFFFFFFFFF}
cluster:  func [ts [binary!]][rejoin [#{1F43B675} unknown-size #{E781} ts]]
info:     #{1549A966872AD7B1830F4240}  ;; Info [TimestampScale 1000000]
segment:  rejoin [#{18538067} unknown-size info cluster #{00} cluster #{01}]

--test-- "clusters of unknown size are siblings" [
	is? ebml/decode join cluster #{00} cluster #{01} [Cluster: [Timestamp: 0] Cluster: [Timestamp: 1]]
]
--test-- "a segment of unknown size holds everything after it" [
	is? ebml/decode segment [
		Segment: [
			Info: [TimestampScale: 1000000]
			Cluster: [Timestamp: 0]
			Cluster: [Timestamp: 1]
		]
	]
]
--test-- "a cluster of unknown size ends before Cues" [
	is? ebml/decode rejoin [cluster #{00} #{1C53BB6B80}] [Cluster: [Timestamp: 0] Cues: []]
]
--test-- "a cluster of unknown size ends with its parent" [
	;; a segment of 15 bytes: the cluster's header and its timestamp
	is? ebml/decode rejoin [#{185380678F} cluster #{00} #{1A45DFA380}] [
		Segment: [Cluster: [Timestamp: 0]]
		EBMLheader: []
	]
]
--test-- "a one-byte unknown size (#{FF}) is recognized" [
	is? ebml/decode #{1F43B675FFE78100} [Cluster: [Timestamp: 0]]
]
--rejects-- "an unknown size of a non-master element" [ebml/decode #{E7FF00}]
--test-- "a decoded stream is encoded with known sizes" [
	data: ebml/decode segment
	is? ebml/decode ebml/encode data data
]

;;=============================================================================
group "Unknown elements"
;;=============================================================================

;; An element missing from the table is kept as its id and raw data, and
;; written back unchanged.
unknown: #{5A1282ABCD}
--test-- "an unknown element is decoded as its id and data" [
	is? ebml/decode unknown reduce [0#1A12 #{ABCD}]
]
--test-- "an unknown element is written back unchanged" [
	is? ebml/encode ebml/decode unknown unknown
]

;;=============================================================================
group "The image codec interface"
;;=============================================================================

tmp-file: %ci-test-tmp.webm
--test-- "save writes an EBML file" [
	save tmp-file document
	is? copy/part read tmp-file 4 #{1A45DFA3}
]
--test-- "load reads it back" [is? load tmp-file document]
attempt [delete tmp-file]

;;=============================================================================
group "AV1 in WebM"
;;=============================================================================

;; Values of the children named `name` of a decoded master element.
children: func [block [block!] name [word!] /local out][
	out: copy []
	foreach [key value] block [if name = to word! key [append/only out value]]
	out
]
;; Where the Segment's data starts in the file (the base of its positions).
segment-start: func [webm [binary!] /local b][
	b: binary webm
	b/index: index? find webm #{18538067}
	binary/read b [VINT VINT]  ;; the id and the size
	b/index
]

;; Sequence headers made by SVT-AV1 for 160x96 (8-bit and 10-bit 4:2:0).
seq-8:  #{0A0B020000051DA7EF895F2008}
seq-10: #{0A0B020000051DA7EF895F2808}
td:     #{1200}
key:    #{320110}  ;; OBU_FRAME: show_existing_frame 0, KEY_FRAME, show_frame 1
inter:  #{320130}  ;; OBU_FRAME: INTER_FRAME, show_frame 1
hidden: #{320120}  ;; OBU_FRAME: INTER_FRAME, not shown (an alt-ref)
av1: rejoin [td seq-8 key  td hidden inter  td seq-8 key]

--test-- "AV1 data is muxed into WebM" [
	all [binary? webm: ebml/av1-to-webm av1  ebml/identify webm]
]
data: ebml/decode webm
track: data/Segment/Tracks/TrackEntry
blocks: collect [foreach cluster children data/Segment 'Cluster [keep children cluster 'SimpleBlock]]
--test-- "the DocType is webm"            [is? data/EBMLheader/DocType "webm"]
--test-- "the codec is V_AV1"             [is? track/CodecID "V_AV1"]
--test-- "the video size is from the sequence header" [
	is? reduce [track/Video/PixelWidth track/Video/PixelHeight] [160 96]
]
--test-- "CodecPrivate is av1C with the sequence header" [
	is? track/CodecPrivate join #{81000C00} seq-8
]
--test-- "av1C of a 10-bit stream" [
	data10: ebml/decode ebml/av1-to-webm rejoin [td seq-10 key]
	is? copy/part data10/Segment/Tracks/TrackEntry/CodecPrivate 4 #{81004C00}
]
--test-- "a block for each temporal unit" [is? length? blocks 3]
--test-- "a block is the unit without its temporal delimiter" [
	is? blocks/1 rejoin [#{81 0000 80} seq-8 key]
]
--test-- "a unit keeps its hidden frames" [is? blocks/2 rejoin [#{81 0021 00} hidden inter]]
--test-- "30 fps by default" [
	all [
		is? track/DefaultDuration 33333333
		is? data/Segment/Info/Duration 100.0
	]
]
--test-- "a cluster starts at each key frame" [
	is? collect [foreach c children data/Segment 'Cluster [keep c/Timestamp]] [0 67]
]
--test-- "the fps can be set" [
	data24: ebml/decode ebml/av1-to-webm/fps av1 24
	all [
		is? data24/Segment/Tracks/TrackEntry/DefaultDuration 41666667
		is? data24/Segment/Info/Duration 125.0
		is? data24/Segment/Cluster/SimpleBlock #{810000800A0B020000051DA7EF895F2008320110}
	]
]
--test-- "the cues point to the clusters" [
	start: segment-start webm
	all collect [
		foreach point children data/Segment/Cues 'CuePoint [
			keep #{1F43B675} == copy/part at webm start + point/CueTrackPositions/CueClusterPosition 4
		]
		keep is? length? children data/Segment/Cues 'CuePoint 2
	]
]
--test-- "the seek head points to Info, Tracks and Cues" [
	start: segment-start webm
	all collect [
		foreach seek children data/Segment/SeekHead 'Seek [
			keep seek/SeekID == copy/part at webm start + seek/SeekPosition 4
		]
		keep is? collect [foreach s children data/Segment/SeekHead 'Seek [keep s/SeekID]] [#{1549A966} #{1654AE6B} #{1C53BB6B}]
	]
]
--test-- "the seek head has a fixed space, filled up with a Void" [
	all [
		is? first next find data/Segment quote SeekHead: quote Void:
		is? data/Segment/SeekHead/Seek/SeekPosition 70  ;; Info: 68 bytes of the seek head with 8-byte positions + 2
	]
]
--test-- "the seek positions are written in as few bytes as they need" [
	;; SeekPosition (#{53AC}) with a size of 1 byte, three times
	is? length? parse webm [collect any [thru #{53AC81} keep (true)]] 3
]

;; A variable frame rate: the time of each frame is given.
cluster-times: func [data [block!] /local out][
	out: copy []
	foreach c children data/Segment 'Cluster [append out c/Timestamp]
	out
]
--test-- "the frame times can be given" [
	vfr: ebml/decode ebml/av1-to-webm/times av1 [0 100 250]
	blocks: children first children vfr/Segment 'Cluster 'SimpleBlock
	all [
		is? cluster-times vfr [0 250]
		is? binary/read at blocks/2 2 'SI16 100
		is? vfr/Segment/Info/Duration 400.0  ;; the last frame lasts as the one before it
		none? select vfr/Segment/Tracks/TrackEntry 'DefaultDuration
	]
]
--test-- "the frame times may be time! values" [
	is?
		ebml/av1-to-webm/times av1 [0:0:0 0:0:0.1 0:0:0.25]
		ebml/av1-to-webm/times av1 [0 100 250]
]
--test-- "the frame times are rounded to milliseconds" [
	is?
		ebml/av1-to-webm/times av1 [0 99.6 250.2]
		ebml/av1-to-webm/times av1 [0 100 250]
]
--test-- "a long still gap starts a cluster without a cue" [
	;; the second cluster starts with an inter frame - no seeking there
	vfr: ebml/decode ebml/av1-to-webm/times rejoin [td seq-8 key  td inter  td inter] [0 40000 40040]
	all [
		is? cluster-times vfr [0 40000]
		is? length? children vfr/Segment/Cues 'CuePoint 1
	]
]
--rejects-- "fewer frame times than frames"   [ebml/av1-to-webm/times av1 [0 100]]
--rejects-- "decreasing frame times"          [ebml/av1-to-webm/times av1 [0 100 50]]
--rejects-- "an invalid frame time"           [ebml/av1-to-webm/times av1 [0 100 "x"]]
--rejects-- "AV1 data not starting with a temporal delimiter" [ebml/av1-to-webm rejoin [seq-8 key]]
--rejects-- "AV1 data without a sequence header" [ebml/av1-to-webm rejoin [td key]]
--rejects-- "a truncated OBU"                    [ebml/av1-to-webm rejoin [td seq-8 #{3205}]]

;; A real stream: 48 frames of a square moving in a circle, encoded with
;; SVT-AV1 (keyint 24, so with hidden frames and show_existing_frame).
sample-av1: %assets/svt-160x96-24fps.obu
either exists? sample-av1 [
	--test-- "the AV1 sample is muxed" [binary? video: ebml/av1-to-webm/fps read sample-av1 24]
	data: ebml/decode video
	clusters: children data/Segment 'Cluster
	blocks: collect [foreach cluster clusters [keep children cluster 'SimpleBlock]]
	--test-- "a block for each of its 48 frames" [is? length? blocks 48]
	--test-- "its key frames start the 2 clusters" [
		all [
			is? collect [foreach c clusters [keep c/Timestamp]] [0 1000]
			is? collect [repeat i 48 [if 128 = blocks/:i/4 [keep i]]] [1 25]
		]
	]
	--test-- "its seek head points to Info, Tracks and Cues" [
		start: segment-start video
		positions: copy []
		foreach seek children data/Segment/SeekHead 'Seek [
			append positions seek/SeekPosition
			unless seek/SeekID == copy/part at video start + seek/SeekPosition 4 [positions: none break]
		]
		all [block? positions  (last positions) > 255]  ;; the Cues need two bytes
	]
	--test-- "its last frame is at 1958 ms" [
		is? binary/read at last blocks 2 'SI16 958
	]
	write %video.webm video
	print as-yellow "Saved for a visual check:"
	print ["   " to-local-file clean-path %video.webm ajoin ["(" length? video " bytes)"]]
][
	--skip-- "the AV1 sample (no assets/svt-160x96-24fps.obu)"
]

;;=============================================================================
group "Real file"
;;=============================================================================

sample: %assets/sample_640x360.webm
either exists? sample [
	--test-- "the sample decodes" [block? data: load sample]
	--test-- "the sample has a WebM header" [is? data/EBMLheader/DocType "webm"]
	--test-- "the sample has segment info" [block? data/Segment/Info]
	--test-- "the sample is encoded back byte for byte" [
		(checksum read sample 'sha1) == checksum ebml/encode data 'sha1
	]
][
	--skip-- "the sample (no assets/sample_640x360.webm)"
]

summary
