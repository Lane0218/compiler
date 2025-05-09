// Generated from /home/ljcwsl/sysy/src/SysY.g4 by ANTLR 4.13.1
import org.antlr.v4.runtime.tree.ParseTreeListener;

/**
 * This interface defines a complete listener for a parse tree produced by
 * {@link SysYParser}.
 */
public interface SysYListener extends ParseTreeListener {
	/**
	 * Enter a parse tree produced by {@link SysYParser#module}.
	 * @param ctx the parse tree
	 */
	void enterModule(SysYParser.ModuleContext ctx);
	/**
	 * Exit a parse tree produced by {@link SysYParser#module}.
	 * @param ctx the parse tree
	 */
	void exitModule(SysYParser.ModuleContext ctx);
	/**
	 * Enter a parse tree produced by {@link SysYParser#funcRParams}.
	 * @param ctx the parse tree
	 */
	void enterFuncRParams(SysYParser.FuncRParamsContext ctx);
	/**
	 * Exit a parse tree produced by {@link SysYParser#funcRParams}.
	 * @param ctx the parse tree
	 */
	void exitFuncRParams(SysYParser.FuncRParamsContext ctx);
	/**
	 * Enter a parse tree produced by the {@code expAsRParam}
	 * labeled alternative in {@link SysYParser#funcRParam}.
	 * @param ctx the parse tree
	 */
	void enterExpAsRParam(SysYParser.ExpAsRParamContext ctx);
	/**
	 * Exit a parse tree produced by the {@code expAsRParam}
	 * labeled alternative in {@link SysYParser#funcRParam}.
	 * @param ctx the parse tree
	 */
	void exitExpAsRParam(SysYParser.ExpAsRParamContext ctx);
	/**
	 * Enter a parse tree produced by the {@code stringAsRParam}
	 * labeled alternative in {@link SysYParser#funcRParam}.
	 * @param ctx the parse tree
	 */
	void enterStringAsRParam(SysYParser.StringAsRParamContext ctx);
	/**
	 * Exit a parse tree produced by the {@code stringAsRParam}
	 * labeled alternative in {@link SysYParser#funcRParam}.
	 * @param ctx the parse tree
	 */
	void exitStringAsRParam(SysYParser.StringAsRParamContext ctx);
	/**
	 * Enter a parse tree produced by {@link SysYParser#number}.
	 * @param ctx the parse tree
	 */
	void enterNumber(SysYParser.NumberContext ctx);
	/**
	 * Exit a parse tree produced by {@link SysYParser#number}.
	 * @param ctx the parse tree
	 */
	void exitNumber(SysYParser.NumberContext ctx);
	/**
	 * Enter a parse tree produced by {@link SysYParser#string}.
	 * @param ctx the parse tree
	 */
	void enterString(SysYParser.StringContext ctx);
	/**
	 * Exit a parse tree produced by {@link SysYParser#string}.
	 * @param ctx the parse tree
	 */
	void exitString(SysYParser.StringContext ctx);
}