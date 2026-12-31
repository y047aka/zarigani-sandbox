// 画面の見た目の決まり。
mod TestTheme {
    use fge::UiTheme

    /// どの面と状態でも、字が読める明るさの差と大きさがある。
    @Test
    def testReadable(): Unit \ Assert =
        Assert.assertEq(expected = Nil, UiTheme.check(MenuTheme.build(MenuTheme.inks())))
}
