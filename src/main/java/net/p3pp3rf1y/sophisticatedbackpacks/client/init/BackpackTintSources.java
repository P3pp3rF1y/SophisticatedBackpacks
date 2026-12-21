package net.p3pp3rf1y.sophisticatedbackpacks.client.init;

import com.mojang.serialization.MapCodec;
import com.mojang.serialization.codecs.RecordCodecBuilder;
import net.minecraft.client.color.item.ItemTintSource;
import net.minecraft.client.core.registries.ClientRegistries;
import net.minecraft.client.multiplayer.ClientLevel;
import net.minecraft.util.ARGB;
import net.minecraft.util.ExtraCodecs;
import net.minecraft.world.entity.LivingEntity;
import net.minecraft.world.item.ItemStack;
import net.neoforged.bus.api.IEventBus;
import net.neoforged.neoforge.registries.DeferredRegister;
import net.p3pp3rf1y.sophisticatedbackpacks.SophisticatedBackpacks;
import net.p3pp3rf1y.sophisticatedbackpacks.backpack.BackpackItem;
import net.p3pp3rf1y.sophisticatedbackpacks.upgrades.sleeping.SleepingBagService;
import net.p3pp3rf1y.sophisticatedbackpacks.upgrades.sleeping.SleepingUpgradeItem;
import net.p3pp3rf1y.sophisticatedcore.init.ModCoreDataComponents;
import net.p3pp3rf1y.sophisticatedcore.renderdata.RenderData;
import org.jspecify.annotations.Nullable;

public class BackpackTintSources {
	public static void register(IEventBus modBus) {
		DeferredRegister<MapCodec<? extends ItemTintSource>> tints = DeferredRegister.create(ClientRegistries.ITEM_TINT_SOURCE_TYPE,
				SophisticatedBackpacks.MOD_ID);
		tints.register("main", () -> Main.MAP_CODEC);
		tints.register("accent", () -> Accent.MAP_CODEC);
		tints.register("rolled_sleeping_bag", () -> RolledSleepingBag.MAP_CODEC);
		tints.register("sleeping_bag", () -> SleepingBag.MAP_CODEC);
		tints.register(modBus);
	}

	public record RolledSleepingBag() implements ItemTintSource {
		public static final MapCodec<RolledSleepingBag> MAP_CODEC = MapCodec.unit(new RolledSleepingBag());

		@Override
		public int calculate(ItemStack stack, @Nullable ClientLevel level, @Nullable LivingEntity entity) {
			RenderData data = stack.get(ModCoreDataComponents.RENDER_DATA);
			return ARGB.opaque(data == null ? SleepingUpgradeItem.DEFAULT_COLOR : SleepingBagService.getRenderColor(data));
		}

		@Override
		public MapCodec<? extends ItemTintSource> type() {
			return MAP_CODEC;
		}
	}

	public record SleepingBag() implements ItemTintSource {
		public static final MapCodec<SleepingBag> MAP_CODEC = MapCodec.unit(new SleepingBag());

		@Override
		public int calculate(ItemStack stack, @Nullable ClientLevel level, @Nullable LivingEntity entity) {
			return ARGB.opaque(SleepingUpgradeItem.getColor(stack));
		}

		@Override
		public MapCodec<? extends ItemTintSource> type() {
			return MAP_CODEC;
		}
	}

	public record Main(int defaultColor) implements ItemTintSource {
		public static final MapCodec<Main> MAP_CODEC = RecordCodecBuilder
				.mapCodec(instance -> instance.group(ExtraCodecs.RGB_COLOR_CODEC.fieldOf("default").forGetter(Main::defaultColor)).apply(instance, Main::new));

		public Main(int defaultColor) {
			this.defaultColor = ARGB.opaque(defaultColor);
		}

		@Override
		public int calculate(ItemStack itemStack, @Nullable ClientLevel clientLevel, @Nullable LivingEntity livingEntity) {
			return BackpackItem.getMainColor(itemStack);
		}

		@Override
		public MapCodec<? extends ItemTintSource> type() {
			return MAP_CODEC;
		}
	}

	public record Accent(int defaultColor) implements ItemTintSource {
		public static final MapCodec<Accent> MAP_CODEC = RecordCodecBuilder.mapCodec(
				instance -> instance.group(ExtraCodecs.RGB_COLOR_CODEC.fieldOf("default").forGetter(Accent::defaultColor)).apply(instance, Accent::new));

		public Accent(int defaultColor) {
			this.defaultColor = ARGB.opaque(defaultColor);
		}

		@Override
		public int calculate(ItemStack itemStack, @Nullable ClientLevel clientLevel, @Nullable LivingEntity livingEntity) {
			return BackpackItem.getAccentColor(itemStack);
		}

		@Override
		public MapCodec<? extends ItemTintSource> type() {
			return MAP_CODEC;
		}
	}
}
