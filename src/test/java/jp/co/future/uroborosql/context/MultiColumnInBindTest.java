package jp.co.future.uroborosql.context;

import static org.hamcrest.CoreMatchers.is;
import static org.hamcrest.MatcherAssert.assertThat;
import static org.junit.jupiter.api.Assertions.assertThrowsExactly;

import java.lang.reflect.Proxy;
import java.sql.ParameterMetaData;
import java.sql.PreparedStatement;
import java.sql.Types;
import java.util.ArrayList;
import java.util.List;

import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;

import jp.co.future.uroborosql.UroboroSQL;
import jp.co.future.uroborosql.bean.ProductKey;
import jp.co.future.uroborosql.config.SqlConfig;
import jp.co.future.uroborosql.dialect.MsSqlDialect;
import jp.co.future.uroborosql.exception.UroborosqlRuntimeException;
import jp.co.future.uroborosql.model.Product;
import jp.co.future.uroborosql.parser.SqlParserImpl;

/**
 * {@link MsSqlDialect} を使用した場合の複数列IN句のテストケース。<br>
 * 厳密なSQLType指定が必要なDBでバインドインデックスごとのSQLTypeが適用されること、
 * および複数列IN句をサポートしないDBでエンティティAPIの呼び出しがエラーになることを確認する。
 */
public class MultiColumnInBindTest {
	private SqlConfig config;

	@BeforeEach
	public void setUp() throws Exception {
		// needsStrictSqlTypeForNullSetting() が true を返すDialectを使用する
		config = UroboroSQL
				.builder("jdbc:h2:mem:" + this.getClass().getSimpleName() + ";DB_CLOSE_DELAY=-1", "sa", "")
				.setDialect(new MsSqlDialect())
				.build();
	}

	/**
	 * 複数列IN句で展開された要素に、バインドインデックスごとのSQLTypeが適用されること。<br>
	 * 展開されたパラメータの先頭要素のSQLTypeが全要素に適用されると、
	 * INTEGER列とVARCHAR列が混在する行値のバインドで型が誤る。
	 */
	@Test
	void testBindParamsAppliesSqlTypePerElement() throws Exception {
		var ctx = config.context();
		ctx.param("keys", List.of(List.of(1, "A"), List.of(2, "B")));
		new SqlParserImpl("SELECT * FROM PRODUCT WHERE (PRODUCT_ID, PRODUCT_NAME) IN /*keys*/((0, 'name'))",
				config.getExpressionParser(), config.getDialect().isRemoveTerminator(), true)
				.parse().transform(ctx);

		var setObjectCalls = new ArrayList<String>();
		ctx.bindParams(createPreparedStatementProxy(setObjectCalls));

		// 奇数インデックス（PRODUCT_ID）はINTEGER、偶数インデックス（PRODUCT_NAME）はVARCHARでバインドされる
		assertThat(setObjectCalls, is(List.of(
				"1:1:" + Types.INTEGER,
				"2:A:" + Types.VARCHAR,
				"3:2:" + Types.INTEGER,
				"4:B:" + Types.VARCHAR)));
	}

	/**
	 * 単一列IN句でも展開された要素ごとにParameterMetaDataのSQLTypeが適用されること。<br>
	 * 従来は先頭要素のインデックスのSQLTypeしか適用されず、2要素目以降は型指定なしでバインドされていた。
	 */
	@Test
	void testBindParamsAppliesSqlTypeForSingleColumnIn() throws Exception {
		var ctx = config.context();
		ctx.param("ids", List.of(1, 2, 3));
		new SqlParserImpl("SELECT * FROM PRODUCT WHERE PRODUCT_ID IN /*ids*/(0)",
				config.getExpressionParser(), config.getDialect().isRemoveTerminator(), true)
				.parse().transform(ctx);

		var setObjectCalls = new ArrayList<String>();
		ctx.bindParams(createPreparedStatementProxy(setObjectCalls));

		// ParameterMetaDataのモックは奇数インデックスにINTEGER、偶数インデックスにVARCHARを返す
		assertThat(setObjectCalls, is(List.of(
				"1:1:" + Types.INTEGER,
				"2:2:" + Types.VARCHAR,
				"3:3:" + Types.INTEGER)));
	}

	/**
	 * 複数列IN句をサポートしないDBの場合、SQLの実行を待たず in() / notIn() の呼び出し時点で例外がスローされること。
	 */
	@Test
	void testEntityApiNotSupported() throws Exception {
		try (var agent = config.agent()) {
			agent.update("ddl/create_tables").count();
			var keys = List.of(new ProductKey(1, "A"));

			var query = agent.query(Product.class);
			var ex = assertThrowsExactly(UroborosqlRuntimeException.class, () -> query.in(keys));
			assertThat(ex.getMessage(), is("Microsoft SQL Server does not support multi-column IN condition."));
			ex = assertThrowsExactly(UroborosqlRuntimeException.class, () -> query.notIn(keys));
			assertThat(ex.getMessage(), is("Microsoft SQL Server does not support multi-column NOT IN condition."));

			var update = agent.update(Product.class).set("productName", "B");
			assertThrowsExactly(UroborosqlRuntimeException.class, () -> update.in(keys));
			var delete = agent.delete(Product.class);
			assertThrowsExactly(UroborosqlRuntimeException.class, () -> delete.in(keys));

			// 単一列のIN句は影響を受けない
			assertThat(agent.query(Product.class).in("productId", List.of(1, 2)).count(), is(0L));
		}
	}

	/**
	 * setObjectの呼び出し（インデックス:値:SQLType）を記録するPreparedStatementのプロキシを作成する。<br>
	 * ParameterMetaDataは奇数インデックスにINTEGER、偶数インデックスにVARCHARを返す。
	 */
	private PreparedStatement createPreparedStatementProxy(final List<String> setObjectCalls) {
		var loader = this.getClass().getClassLoader();
		var metaData = (ParameterMetaData) Proxy.newProxyInstance(loader,
				new Class<?>[] { ParameterMetaData.class },
				(proxy, method, args) -> {
					switch (method.getName()) {
					case "getParameterCount":
						return 4;
					case "getParameterType":
						return (int) args[0] % 2 == 1 ? Types.INTEGER : Types.VARCHAR;
					default:
						throw new UnsupportedOperationException(method.getName());
					}
				});
		return (PreparedStatement) Proxy.newProxyInstance(loader,
				new Class<?>[] { PreparedStatement.class },
				(proxy, method, args) -> {
					switch (method.getName()) {
					case "getParameterMetaData":
						return metaData;
					case "getConnection":
						// BindParameterMapperManager#toJdbcはInteger/Stringの変換でConnectionを使用しない
						return null;
					case "setObject":
						setObjectCalls.add(args[0] + ":" + args[1] + ":" + args[2]);
						return null;
					default:
						throw new UnsupportedOperationException(method.getName());
					}
				});
	}
}
