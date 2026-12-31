package jp.co.future.uroborosql;

import static org.hamcrest.CoreMatchers.containsString;
import static org.hamcrest.CoreMatchers.is;
import static org.hamcrest.CoreMatchers.not;
import static org.hamcrest.MatcherAssert.assertThat;

import java.nio.file.Paths;
import java.sql.Types;
import java.util.ArrayList;
import java.util.List;
import java.util.Optional;
import java.util.stream.Collectors;

import org.junit.jupiter.api.Assertions;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;

import jp.co.future.uroborosql.dialect.H2Dialect;
import jp.co.future.uroborosql.exception.EntitySqlRuntimeException;
import jp.co.future.uroborosql.model.Product;

/**
 * 配列バインドをサポートするDialectでの inArray / notInArray のテスト.
 *
 * PostgreSQLでの動作はマトリクステストで確認しているが、マトリクステストは通常のビルドでは実行されないため、
 * H2に配列バインドを有効にしたDialectを設定して確認する.
 */
public class SqlEntityQueryArrayBindTest extends AbstractDbTest {
	/** 実行されたSQL */
	private final List<String> executedSqls = new ArrayList<>();

	/**
	 * 配列バインドを有効にしたH2用Dialect.
	 */
	private static class ArrayBindH2Dialect extends H2Dialect {
		@Override
		public boolean supportsArrayBind() {
			return true;
		}

		@Override
		public Optional<String> getArrayElementTypeName(final int sqlType) {
			switch (sqlType) {
			case Types.NUMERIC:
			case Types.DECIMAL:
				return Optional.of("DECIMAL");
			case Types.VARCHAR:
				return Optional.of("VARCHAR");
			default:
				return Optional.empty();
			}
		}
	}

	@BeforeEach
	public void setUpArrayBindDialect() throws Exception {
		agent.close();
		var url = "jdbc:h2:mem:" + this.getClass().getSimpleName() + ";DB_CLOSE_DELAY=-1";
		config = UroboroSQL.builder(url, "sa", "").setDialect(new ArrayBindH2Dialect()).build();
		config.getEventListenerHolder().addAfterSqlQueryListener(
				evt -> executedSqls.add(evt.getExecutionContext().getExecutableSql()));
		agent = config.agent();

		cleanInsert(Paths.get("src/test/resources/data/setup", "testExecuteQuery.ltsv"));
		executedSqls.clear();
	}

	/**
	 * inArray は、値の数によらずバインドパラメータ1つの条件で検索すること
	 */
	@Test
	void testInArray() {
		assertThat(agent.query(Product.class).inArray("product_id", 0, 1, 99).count(), is(2L));
		assertThat(lastSql(), containsString("\"PRODUCT_ID\" = ANY(?/*_productId.valueArray*/)"));

		var products = agent.query(Product.class).inArray("product_id", List.of(1, 99)).collect();
		assertThat(products.size(), is(1));
		assertThat(products.get(0).getProductId(), is(1));

		assertThat(agent.query(Product.class).inArray("product_name", "商品名0", "商品名9").count(), is(1L));
		assertThat(lastSql(), containsString("\"PRODUCT_NAME\" = ANY(?/*_productName.valueArray*/)"));

		assertThat(agent.query(Product.class).inArray("product_id", List.of()).count(), is(0L));
	}

	/**
	 * notInArray は、値の数によらずバインドパラメータ1つの条件を生成すること
	 */
	@Test
	void testNotInArray() {
		// H2は "<> ALL(配列)" を解釈できず検索結果では確認できないため、発行されたSQLで確認する
		var ex = Assertions.assertThrows(EntitySqlRuntimeException.class,
				() -> agent.query(Product.class).notInArray("product_id", 0, 99).count());
		assertThat(ex.getMessage(), containsString("\"PRODUCT_ID\" <> ALL"));
		assertThat(ex.getMessage(), not(containsString("NOT IN")));
	}

	/**
	 * 配列の要素型を決められないカラム、存在しないカラムの場合は in句にフォールバックすること
	 */
	@Test
	void testFallbackByColumn() {
		assertThat(agent.query(Product.class).inArray("jan_code", "1234567890123", "dummy").count(), is(1L));
		assertThat(lastSql(), containsString("\"JAN_CODE\" IN (?, ?)/*_janCode.valueList*/"));

		assertThat(agent.query(Product.class).notInArray("jan_code", "1234567890123", "dummy").count(), is(1L));
		assertThat(lastSql(), containsString("\"JAN_CODE\" NOT IN (?, ?)/*_janCode.valueList*/"));

		assertThat(agent.query(Product.class).inArray("no_such_column", 0).count(), is(2L));
		assertThat(lastSql(), not(containsString("ANY")));
	}

	/**
	 * 一括更新後のバージョンカラムの再取得が、配列バインドによる1回の検索で行われること
	 */
	@Test
	void testUpdatesAndReturn() {
		var products = agent.query(Product.class).asc("product_id").collect();
		var versions = products.stream().map(Product::getVersionNo).collect(Collectors.toList());
		products.forEach(product -> product.setProductDescription("更新"));
		executedSqls.clear();

		var updatedProducts = agent.updatesAndReturn(products.stream()).collect(Collectors.toList());

		assertThat(updatedProducts.size(), is(2));
		for (var i = 0; i < updatedProducts.size(); i++) {
			assertThat(updatedProducts.get(i).getVersionNo(), is(versions.get(i) + 1));
		}
		assertThat(executedSqls.size(), is(1));
		assertThat(lastSql(), containsString("\"PRODUCT_ID\" = ANY(?/*_productId.valueArray*/)"));
	}

	private String lastSql() {
		return executedSqls.get(executedSqls.size() - 1);
	}
}
