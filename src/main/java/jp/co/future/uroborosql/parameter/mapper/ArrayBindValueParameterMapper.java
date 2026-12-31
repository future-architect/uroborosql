/**
 * Copyright (c) 2017-present, Future Corporation
 *
 * This source code is licensed under the MIT license found in the
 * LICENSE file in the root directory of this source tree.
 */
package jp.co.future.uroborosql.parameter.mapper;

import java.sql.Connection;
import java.util.Arrays;

import jp.co.future.uroborosql.parameter.ArrayBindValue;

/**
 * {@link ArrayBindValue}用{@link BindParameterMapper}
 *
 * @author H.Sugimoto
 */
public class ArrayBindValueParameterMapper implements BindParameterMapper<ArrayBindValue> {

	/**
	 * {@inheritDoc}
	 *
	 * @see jp.co.future.uroborosql.parameter.mapper.BindParameterMapper#targetType()
	 */
	@Override
	public Class<ArrayBindValue> targetType() {
		return ArrayBindValue.class;
	}

	@Override
	public Object toJdbc(final ArrayBindValue original, final Connection connection,
			final BindParameterMapperManager parameterMapperManager) {
		var elements = Arrays.stream(original.getValues())
				.map(value -> parameterMapperManager.toJdbc(value, connection))
				.toArray();
		return JdbcParameterFactory.createArrayOf(connection, original.getTypeName(), elements);
	}
}
