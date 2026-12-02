01:
	lake exe Dec01

02: .lake/build/bin/Day02
	@./$<

.lake/build/bin/%:
	nitrile build --only=$*
