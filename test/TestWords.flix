// 長い文の Doc。
mod TestWords {
    /// どの出来事・スキル・困りごと・資料にも文があり、値を入れる所が残らない。
    @Test
    def testEveryLineIsWritten(): Unit \ Assert =
        Assert.assertEq(expected = Nil, Rehearsal.broken(Rehearsal.allLines(WordsDoc.defaults())))
}
