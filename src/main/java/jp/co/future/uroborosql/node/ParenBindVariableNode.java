/**
 * Copyright (c) 2017-present, Future Corporation
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */
package jp.co.future.uroborosql.node;

import java.lang.reflect.Array;
import java.lang.reflect.Field;
import java.util.Arrays;
import java.util.Collections;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.stream.Collectors;
import java.util.stream.IntStream;
import java.util.stream.StreamSupport;

import jp.co.future.uroborosql.exception.ParameterNotFoundRuntimeException;
import jp.co.future.uroborosql.exception.UroborosqlRuntimeException;
import jp.co.future.uroborosql.expr.ExpressionParser;
import jp.co.future.uroborosql.parser.TransformContext;
import jp.co.future.uroborosql.utils.BeanAccessor;

/**
 * カッコつきバインド変数を表すノード （IN句で使用）
 *
 * <pre>
 * 単一列IN句： WHERE col IN /*params&#42;/(1, 2) → WHERE col IN (?, ?)
 * 複数列IN句： WHERE (col1, col2) IN /*params&#42;/((1, 'a'), (2, 'b')) → WHERE (col1, col2) IN ((?, ?), (?, ?))
 * </pre>
 *
 * 複数列IN句の場合、パラメータの各要素（行）にはJavaBean/配列/Iterableを指定できる。
 * JavaBeanの場合はフィールドの宣言順（親クラスのフィールドが先）が列の並び順になる。<br>
 * 複数列IN句の場合は副作用として、行値をフラット化したリストを「評価式（ドットはアンダースコアに置換）+ __multiColumn」
 * という名前のパラメータとしてコンテキストに登録する。
 *
 * @author H.Sugimoto
 */
public class ParenBindVariableNode extends ExpressionNode {
	/** 複数列IN句用に展開した値を再登録する際にパラメータ名へ付与するサフィックス */
	private static final String MULTI_COLUMN_SUFFIX = "__multiColumn";

	/** バインド変数置換後にバインド変数のコメント文字列を出力するかどうか */
	private final boolean outputBindComment;

	/** 複数列IN句かどうか */
	private final boolean multiColumn;

	/**
	 * コンストラクタ
	 *
	 * @param expressionParser ExpressionParser
	 * @param position 開始位置
	 * @param expression 評価式
	 * @param tokenValue トークン上の値
	 * @param outputBindComment バインドコメントを出力するかどうか
	 */
	public ParenBindVariableNode(final ExpressionParser expressionParser, final int position, final String expression,
			final String tokenValue,
			final boolean outputBindComment) {
		this(expressionParser, position, expression, tokenValue, outputBindComment, false);
	}

	/**
	 * コンストラクタ
	 *
	 * @param expressionParser ExpressionParser
	 * @param position 開始位置
	 * @param expression 評価式
	 * @param tokenValue トークン上の値
	 * @param outputBindComment バインドコメントを出力するかどうか
	 * @param multiColumn 複数列IN句かどうか
	 */
	public ParenBindVariableNode(final ExpressionParser expressionParser, final int position, final String expression,
			final String tokenValue,
			final boolean outputBindComment,
			final boolean multiColumn) {
		super(expressionParser, position, 0, expression, tokenValue);
		this.outputBindComment = outputBindComment;
		this.multiColumn = multiColumn;
	}

	/**
	 * {@inheritDoc}
	 *
	 * @see jp.co.future.uroborosql.node.Node#accept(jp.co.future.uroborosql.parser.TransformContext)
	 */
	@Override
	public void accept(final TransformContext transformContext) {
		var var = eval(transformContext);

		if (var == null) {
			throw new ParameterNotFoundRuntimeException("Parameter is not set. [" + expression + "]");
		} else if (multiColumn) {
			bindMultiColumnArray(transformContext, toArray(var));
		} else {
			bindArray(transformContext, toArray(var));
		}
		pass();
	}

	/**
	 * 値を配列に変換する
	 *
	 * @param value 変換対象の値
	 * @return 配列
	 */
	private Object toArray(final Object value) {
		if (value instanceof Iterable) {
			return StreamSupport.stream(((Iterable<?>) value).spliterator(), false).toArray();
		} else if (value.getClass().isArray()) {
			return value;
		} else {
			return new Object[] { value };
		}
	}

	/**
	 * 配列の値をIN句として加工してバインドする
	 *
	 * @param transformContext transformコンテキスト
	 * @param values バインドする値の配列
	 */
	private void bindArray(final TransformContext transformContext, final Object values) {
		var length = Array.getLength(values);
		if (length == 0) {
			throw new ParameterNotFoundRuntimeException("Parameter is not set. [" + expression + "]");
		}

		transformContext.addSqlPart("(?");
		transformContext.addBindVariable(Array.get(values, 0));
		for (var i = 1; i < length; i++) {
			transformContext.addSqlPart(", ?");
			transformContext.addBindVariable(Array.get(values, i));
		}
		transformContext.addSqlPart(")");
		if (outputBindComment) {
			transformContext.addSqlPart("/*").addSqlPart(expression).addSqlPart("*/");
		}
		transformContext.addBindName(expression);
	}

	/**
	 * 配列の値を複数列IN句として加工してバインドする。<br>
	 * 副作用として、行値をフラット化した変更不可のリストを「評価式（ドットはアンダースコアに置換）+ __multiColumn」
	 * という名前のパラメータとして transformContext に登録し、バインド名にはその名前を使用する。
	 * 登録したパラメータは変換後も transformContext に残る。
	 *
	 * @param transformContext transformコンテキスト
	 * @param values バインドする値（行）の配列
	 */
	private void bindMultiColumnArray(final TransformContext transformContext, final Object values) {
		var length = Array.getLength(values);
		if (length == 0) {
			throw new ParameterNotFoundRuntimeException("Parameter is not set. [" + expression + "]");
		}

		// 行のクラスごとのフィールドキャッシュ。行ごとにクラス階層のリフレクション走査を繰り返さないために使用する
		var fieldsCache = new HashMap<Class<?>, List<Field>>();
		var tuples = IntStream.range(0, length)
				.mapToObj(i -> toTuple(Array.get(values, i), fieldsCache))
				.collect(Collectors.toList());
		var columnCount = tuples.get(0).length;
		if (columnCount == 0) {
			throw new UroborosqlRuntimeException(
					"Multi-column IN parameter must have one or more columns. [" + expression + "]");
		}
		var mismatchIndex = IntStream.range(1, length)
				.filter(i -> tuples.get(i).length != columnCount)
				.findFirst();
		if (mismatchIndex.isPresent()) {
			var index = mismatchIndex.getAsInt();
			throw new UroborosqlRuntimeException(
					"Column count of multi-column IN parameter does not match. [" + expression + "] index:" + index
							+ ", expected:" + columnCount + ", actual:" + tuples.get(index).length);
		}
		// 列値にnullを含められるよう、null不可の Collectors.toUnmodifiableList() / List.copyOf は使用しない
		var flattenedValues = Collections.unmodifiableList(tuples.stream()
				.flatMap(Arrays::stream)
				.collect(Collectors.toList()));

		var rowSqlPart = "(?" + ", ?".repeat(columnCount - 1) + ")";
		transformContext.addSqlPart("(" + rowSqlPart + (", " + rowSqlPart).repeat(length - 1) + ")");
		if (outputBindComment) {
			transformContext.addSqlPart("/*").addSqlPart(expression).addSqlPart("*/");
		}
		transformContext.addBindVariables(flattenedValues.toArray());
		// フラット化した値を別名で再登録してバインド名にはその別名を使用する。
		// 元のパラメータ名で上書きしないのは、同じパラメータを参照する複数列IN句が
		// SQL中に複数回出現した場合に、2回目の評価がフラット化後の値を拾ってしまうため。
		// また Parameter#setInParameter をネスト対応に拡張しないのは、?の個数と
		// バインド値の個数の整合をこのノード1箇所で担保するため。
		// ドットを置換するのは、ドットを含む名前が ExecutionContext#getParam でサブパラメータ参照と解釈されるため
		var bindName = expression.replace('.', '_') + MULTI_COLUMN_SUFFIX;
		transformContext.param(bindName, flattenedValues);
		transformContext.addBindName(bindName);
	}

	/**
	 * 複数列IN句の1行分の値をタプル（列値の配列）に変換する
	 *
	 * @param row 1行分の値
	 * @param fieldsCache 行のクラスごとのフィールドキャッシュ
	 * @return 列値の配列
	 */
	private Object[] toTuple(final Object row, final Map<Class<?>, List<Field>> fieldsCache) {
		if (row == null) {
			throw new UroborosqlRuntimeException(
					"Element of multi-column IN parameter must not be null. [" + expression + "]");
		} else if (row instanceof Object[]) {
			return (Object[]) row;
		} else if (row.getClass().isArray()) {
			// プリミティブ型の配列はObject[]にキャストできないためjava.lang.reflect.Array経由で要素を取得する
			return IntStream.range(0, Array.getLength(row))
					.mapToObj(i -> Array.get(row, i))
					.toArray();
		} else if (row instanceof Iterable) {
			return StreamSupport.stream(((Iterable<?>) row).spliterator(), false).toArray();
		} else if (row.getClass().getName().startsWith("java.")) {
			// String等のJDK標準型はフィールドをリフレクションで取得しても列値にならないため明示的にエラーとする
			throw new UroborosqlRuntimeException(
					"Element of multi-column IN parameter must be a JavaBean, array or Iterable. ["
							+ expression + "] type:" + row.getClass().getName());
		} else {
			return fieldsCache.computeIfAbsent(row.getClass(), BeanAccessor::fieldsInDeclarationOrder).stream()
					.map(field -> BeanAccessor.value(field, row))
					.toArray();
		}
	}
}
