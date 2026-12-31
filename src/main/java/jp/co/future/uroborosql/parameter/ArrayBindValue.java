/**
 * Copyright (c) 2017-present, Future Corporation
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */
package jp.co.future.uroborosql.parameter;

import java.util.Arrays;

/**
 * 複数の値を1つのバインドパラメータに配列（{@link java.sql.Array}）としてバインドするための値クラス.
 *
 * @author H.Sugimoto
 */
public class ArrayBindValue {
	/** 配列要素の型名 */
	private final String typeName;

	/** 配列要素 */
	private final Object[] values;

	/**
	 * コンストラクタ
	 *
	 * @param typeName 配列要素の型名. {@link java.sql.Connection#createArrayOf(String, Object[])} に渡す型名
	 * @param values 配列要素
	 */
	public ArrayBindValue(final String typeName, final Object[] values) {
		this.typeName = typeName;
		this.values = values;
	}

	/**
	 * 配列要素の型名を取得する
	 *
	 * @return 配列要素の型名
	 */
	public String getTypeName() {
		return typeName;
	}

	/**
	 * 配列要素を取得する
	 *
	 * @return 配列要素
	 */
	public Object[] getValues() {
		return values;
	}

	/**
	 * {@inheritDoc}
	 *
	 * @see java.lang.Object#toString()
	 */
	@Override
	public String toString() {
		return typeName + Arrays.toString(values);
	}
}
