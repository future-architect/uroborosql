package jp.co.future.uroborosql.parameter.mapper;

import static org.hamcrest.CoreMatchers.is;
import static org.hamcrest.MatcherAssert.assertThat;

import java.sql.Array;
import java.sql.Connection;
import java.time.Clock;
import java.time.LocalDate;
import java.util.Optional;

import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;

import jp.co.future.uroborosql.parameter.ArrayBindValue;

public class ArrayBindValueParameterMapperTest {
	private Clock clock = null;

	@BeforeEach
	public void setUp() {
		this.clock = Clock.systemDefaultZone();
	}

	@Test
	void test() {
		var parameterMapperManager = new BindParameterMapperManager(this.clock);
		var jdbcArray = newArray();

		var conn = StringArrayParameterMapperTest.newProxy(Connection.class, (proxy, method, args) -> {
			if ("createArrayOf".equals(method.getName())) {
				assertThat(args[0], is("int4"));
				assertThat(args[1], is(new Object[] { 1, 2, 3 }));
				return jdbcArray;
			}
			return method.invoke(proxy, args);
		});

		var value = new ArrayBindValue("int4", new Object[] { 1, 2, 3 });
		assertThat(parameterMapperManager.toJdbc(value, conn), is(jdbcArray));
		assertThat(parameterMapperManager.canAcceptByStandard(value), is(true));
		assertThat(value.toString(), is("int4[1, 2, 3]"));
	}

	/**
	 * 配列の各要素が、単一の値をバインドする場合と同じ変換ルールでJDBCの型に変換されること
	 */
	@Test
	void testConvertElements() {
		var parameterMapperManager = new BindParameterMapperManager(this.clock);
		var jdbcArray = newArray();

		var conn = StringArrayParameterMapperTest.newProxy(Connection.class, (proxy, method, args) -> {
			if ("createArrayOf".equals(method.getName())) {
				assertThat(args[0], is("date"));
				assertThat(args[1], is(new Object[] { java.sql.Date.valueOf("2026-01-01"),
						java.sql.Date.valueOf("2026-12-31"), null }));
				return jdbcArray;
			}
			return method.invoke(proxy, args);
		});

		var value = new ArrayBindValue("date", new Object[] { LocalDate.of(2026, 1, 1),
				Optional.of(LocalDate.of(2026, 12, 31)), null });
		assertThat(parameterMapperManager.toJdbc(value, conn), is(jdbcArray));
	}

	private static Array newArray() {
		return StringArrayParameterMapperTest.newProxy(Array.class, (proxy, method, args) -> {
			switch (method.getName()) {
			case "equals":
				return proxy == args[0];
			case "hashCode":
				return System.identityHashCode(proxy);
			default:
				return "jdbcArray";
			}
		});
	}
}
