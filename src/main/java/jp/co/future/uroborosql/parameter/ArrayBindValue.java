/**
 * Copyright (c) 2017-present, Future Corporation
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */
package jp.co.future.uroborosql.parameter;

import java.util.Collections;
import java.util.List;
import java.util.stream.Collectors;
import java.util.stream.StreamSupport;

/**
 * 複数の値を1つのバインドパラメータに配列（{@link java.sql.Array}）としてバインドするための値クラス.<br>
 * 生成後に配列要素を変更することはできない.
 *
 * @author H.Sugimoto
 */
public class ArrayBindValue {
	/** 配列要素の型名 */
	private final String typeName;

	/** 配列要素（変更不可） */
	private final List<Object> values;

	/**
	 * コンストラクタ
	 *
	 * @param typeName 配列要素の型名. {@link java.sql.Connection#createArrayOf(String, Object[])} に渡す型名
	 * @param values 配列要素. 生成時にコピーするため、生成後に引数の集合を変更してもこのインスタンスには影響しない
	 */
	public ArrayBindValue(final String typeName, final Iterable<?> values) {
		this.typeName = typeName;
		// List.copyOf は使わない。null要素を許容しないため
		this.values = Collections.unmodifiableList(
				StreamSupport.stream(values.spliterator(), false).collect(Collectors.toList()));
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
	 * @return 配列要素（変更不可）
	 */
	public List<Object> getValues() {
		return values;
	}

	/**
	 * {@inheritDoc}
	 *
	 * @see java.lang.Object#toString()
	 */
	@Override
	public String toString() {
		return typeName + values;
	}
}
