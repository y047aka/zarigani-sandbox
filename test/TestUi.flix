// 画面の UI の並べ方。
mod TestUi {
    /// どの場面でも、字が枠からはみ出さず、省略されず、フォントに無い字も使わない。
    @Test
    def testNothingOverflows(): Unit \ {Assert, IO} =
        Assert.assertEq(expected = Nil, UiAudit.found())
}
